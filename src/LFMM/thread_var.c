/*
    LFMM, file: thread_var.c
    Copyright (C) 2012 Eric Frichot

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

#ifndef WIN32

#include "../thread_partition.h"

#include "../thread_allocation.h"
#include "../thread_lifecycle.h"
#include <stdlib.h>
#include <stdio.h>
#include "thread_var.h"
#include "LFMM.h"
#include <string.h>
#include <math.h>
#include <time.h>
#include <float.h>

// thrd_var

int thrd_var(LFMM_param param, LFMM_GS_param GS_param,
              void *(*fct)(void *), double *res, double *res2)
{
        LeaScope *scope = param->scope;
        int num_thrd = param->num_thrd;
        if (num_thrd <= 0)
                return lea_fail(scope, LEA_INPUT, "LFMM variance thread count", NULL, 0, 0, 0);
        R_CheckUserInterrupt();

        LeaThreadSlot *slots = lea_thread_calloc((size_t)num_thrd, sizeof(*slots));
        multithreading_lfmm_var *slices = lea_thread_calloc((size_t)num_thrd, sizeof(*slices));
        if (!slots || !slices) {
                free(slots);
                free(slices);
                return lea_fail(scope, LEA_MEMORY, "LFMM variance thread arguments",
                                NULL, (size_t)num_thrd, 0, 0);
        }

        for (int i = 0; i < num_thrd; ++i) {
                slices[i] = (multithreading_lfmm_var){
                        .R = param->dat, .U = param->U, .V = param->V,
                        .C = param->mC, .beta = param->beta, .D = param->mD,
                        .N = param->n, .M = param->L, .K = param->K,
                        .slice = i, .num_thrd = num_thrd
                };
        }

        LeaThreadFailure failure = lea_thread_run(slots, num_thrd, slices, sizeof(*slices), fct);

        if (failure.kind == LEA_THREAD_NO_FAILURE) {
                *res = 0.0;
                for (int i = 0; i < num_thrd; ++i)
                        *res += slices[i].res;
                if (res2) {
                        *res2 = 0.0;
                        for (int i = 0; i < num_thrd; ++i)
                                *res2 += slices[i].res2;
                }
        }

        free(slices);
        free(slots);
        return lea_thread_finish(scope, "LFMM variance", failure);
}

// slice_mean

void slice_mean(void *G)
{
        Multithreading_lfmm_var Ma = (Multithreading_lfmm_var) G;
        double *C = Ma->C;
        double *U = Ma->U;
        double *V = Ma->V;
        double *beta = Ma->beta;
        float *R = Ma->R;
        int M = Ma->M;
        int K = Ma->K;
        int D = Ma->D;
        int N = Ma->N;
        int nb_data = N;
        int s = Ma->slice;
        int num_thrd = Ma->num_thrd;
        int from = lea_thread_boundary(nb_data, s, num_thrd);
        int to = lea_thread_boundary(nb_data, s + 1, num_thrd);
        int i, j, k, d;
        double tmp1, tmp2, mean;

        mean = 0;
        for (i = from; i < to; i++) {
                for (j = 0; j < M; j++) {
                        // tmp1 = C beta
                        tmp1 = 0;
                        for (d = 0; d < D; d++)
                                tmp1 += C[i * D + d] * beta[d * M + j];
                        // tmp2 = U V
                        tmp2 = 0;
                        for (k = 0; k < K; k++)
                                tmp2 += U[k * N + i] * V[k * M + j];
                        // R - U V - C beta
                        mean += (double)(R[i * M + j]) - tmp1 - tmp2;
                }
        }
        Ma->res = mean;
}

void *slice_var(void *G)
{
        Multithreading_lfmm_var Ma = (Multithreading_lfmm_var) G;
        double *C = Ma->C;
        double *U = Ma->U;
        double *V = Ma->V;
        double *beta = Ma->beta;
        float *R = Ma->R;
        int M = Ma->M;
        int K = Ma->K;
        int D = Ma->D;
        int N = Ma->N;
        int nb_data = N;
        int s = Ma->slice;
        int num_thrd = Ma->num_thrd;
        int from = lea_thread_boundary(nb_data, s, num_thrd);
        int to = lea_thread_boundary(nb_data, s + 1, num_thrd);
        int i, j, k, d;
        double tmp1, tmp2, var, var2, tmp;

        var = 0.0;
        var2 = 0.0;
        for (i = from; i < to; i++) {
                for (j = 0; j < M; j++) {
                        // tmp1 = C B
                        tmp1 = 0.0;
                        for (d = 0; d < D; d++)
                                tmp1 += C[d * N + i] * beta[d * M + j];
                        // tmp2 = U V
                        tmp2 = 0.0;
                        for (k = 0; k < K; k++)
                                tmp2 += U[k * N + i] * V[k * M + j];
                        // tmp = R - UV - C B
                        tmp = ((double)(R[i * M + j]) - tmp1 - tmp2);
                        var += tmp;
                        var2 += tmp * tmp;
                }
        }
        Ma->res = var;
        Ma->res2 = var2;
        return NULL;
}

#endif
