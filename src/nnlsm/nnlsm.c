/*
   NMF, file: nnlsm.c
   Copyright (C) 2013 François Mathieu, Eric Frichot

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */
#include <R.h>


#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include "nnlsm.h"
#include "blockpivot.h"
#include "solvenormaleqcomb.h"
#include "../matrix/inverse.h"

// allocate_nnlsm

Nnlsm_param allocate_nnlsm(LeaScope *scope, int N, int K)
{
    if (!lea_int_extent(scope, N, K, "NNLS model") ||
        !lea_int_extent(scope, K, K, "NNLS inverse"))
        return NULL;
    Nnlsm_param param = lea_calloc(scope, 1, sizeof(*param), "NNLS workspace owner");
    if (!param)
        return NULL;
    param->scope = scope;
    param->P = lea_calloc(scope, N, sizeof(int), "NNLS P");
    if (!param->P)
        return NULL;
    param->Ninf = lea_calloc(scope, N, sizeof(int), "NNLS Ninf");
    if (!param->Ninf)
        return NULL;
    param->PassiveSet = lea_calloc(scope, N*K, sizeof(int), "NNLS PassiveSet");
    if (!param->PassiveSet)
        return NULL;
    param->NonOptSet = lea_calloc(scope, N*K, sizeof(int), "NNLS NonOptSet");
    if (!param->NonOptSet)
        return NULL;
    param->InfeaSet = lea_calloc(scope, N*K, sizeof(int), "NNLS InfeaSet");
    if (!param->InfeaSet)
        return NULL;
    param->NotGood = lea_calloc(scope, N, sizeof(int), "NNLS NotGood");
    if (!param->NotGood)
        return NULL;
    param->Cols3Ix = lea_calloc(scope, N, sizeof(int), "NNLS Cols3Ix");
    if (!param->Cols3Ix)
        return NULL;
    param->subX = lea_calloc(scope, N*K, sizeof(double), "NNLS subX");
    if (!param->subX)
        return NULL;
    param->subY = lea_calloc(scope, N*K, sizeof(double), "NNLS subY");
    if (!param->subY)
        return NULL;
    param->subAtB = lea_calloc(scope, N*K, sizeof(double), "NNLS subAtB");
    if (!param->subAtB)
        return NULL;
    param->subPassiveSet = lea_calloc(scope, N*K, sizeof(int), "NNLS subPassiveSet");
    if (!param->subPassiveSet)
        return NULL;
    param->selectK = lea_calloc(scope, K, sizeof(int), "NNLS selectK");
    if (!param->selectK)
        return NULL;
    param->selectN = lea_calloc(scope, N, sizeof(int), "NNLS selectN");
    if (!param->selectN)
        return NULL;
    param->breaks = lea_calloc(scope, N, sizeof(int), "NNLS breaks");
    if (!param->breaks)
        return NULL;
    param->sortIx = lea_calloc(scope, N, sizeof(int), "NNLS sortIx");
    if (!param->sortIx)
        return NULL;
    param->sAtA = lea_calloc(scope, K*K, sizeof(double), "NNLS sAtA");
    if (!param->sAtA)
        return NULL;
    param->inVsAtA = lea_calloc(scope, K*K, sizeof(double), "NNLS inVsAtA");
    if (!param->inVsAtA)
        return NULL;
    param->tempSortIx = lea_calloc(scope, N, sizeof(int), "NNLS tempSortIx");
    if (!param->tempSortIx)
        return NULL;
    param->Y = lea_calloc(scope, K*N, sizeof(double), "NNLS Y");
    if (!param->Y)
        return NULL;
    return param;
}

// free_nnlsm

void free_nnlsm(Nnlsm_param param)
{
	lea_free(param->scope, param->P);
	lea_free(param->scope, param->Ninf);
	lea_free(param->scope, param->PassiveSet);
	lea_free(param->scope, param->NonOptSet);
	lea_free(param->scope, param->InfeaSet);
	lea_free(param->scope, param->NotGood);
	lea_free(param->scope, param->Cols3Ix);
	lea_free(param->scope, param->subX);
	lea_free(param->scope, param->subY);
	lea_free(param->scope, param->subAtB);
	lea_free(param->scope, param->subPassiveSet);
	lea_free(param->scope, param->selectK);
	lea_free(param->scope, param->selectN);
	lea_free(param->scope, param->breaks);
	lea_free(param->scope, param->sortIx);
	lea_free(param->scope, param->sAtA);
	lea_free(param->scope, param->inVsAtA);
	lea_free(param->scope, param->tempSortIx);
	lea_free(param->scope, param->Y);
}

// nnlsm_blockpivot

int nnlsm_blockpivot(double* AtA, double* AtB, int N, int K, double *X, double *Y,
	Nnlsm_param param)
{
	int zeros;
	long long bigiter;
	int maxiter = 5*K;
	int* P = param->P;
	int* Ninf = param->Ninf;
	int* PassiveSet = param->PassiveSet;
	int* NonOptSet = param->NonOptSet;
	int* InfeaSet = param->InfeaSet;
	int* NotGood = param->NotGood;
	int* Cols3Ix = param->Cols3Ix;
	int NotOptCols_nb, pbar;

	// init
	pbar = 3;
	zeros = parameter_init(PassiveSet, NotGood, Ninf, P, K, N, X);
	if (!zeros) {
        if (XY_update(AtA, AtB, PassiveSet, NotGood, N, N, K, X, Y, param) < 0)
            return 0;
    } else
		update_Y(AtA, AtB, X, Y, N, K);
	// opt_param
	opt_param_update(PassiveSet, NotGood, NonOptSet, InfeaSet, X, Y,&NotOptCols_nb, N, K);
	// main loop
	bigiter = 1;
	while (NotOptCols_nb && bigiter <= maxiter) {
		bigiter ++;
		// P and PassiveSet update
		PassiveSet_update(NotGood, Ninf, P, pbar, NonOptSet, PassiveSet, InfeaSet, N, K, Cols3Ix);
		// X and Y update
		if (XY_update(AtA, AtB, PassiveSet, NotGood, NotOptCols_nb, N, K, X, Y, param) < 0)
            return 0;
		// opt_param update
		opt_param_update(PassiveSet, NotGood, NonOptSet, InfeaSet, X , Y, &NotOptCols_nb, N, K);
		bigiter++;
	}

	return 1;
}

