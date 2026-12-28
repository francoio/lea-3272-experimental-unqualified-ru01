/*
    NMF, file: main.c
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


#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include "als.h"
#include "als_k1.h"
#include "criteria.h"
#include "print_snmf.h"
#include "register_snmf.h"
#include "../matrix/matrix.h"
#include "../matrix/rand.h"
#include "../io/io_data_double.h"
#include "../io/native_input.h"
#include "../bituint/io_geno_bituint.h"
#include "../bituint/bituint.h"
#include "../createDataSet/createDataSet.h"
#include "../crossEntropy/crossEntropy.h"

void sNMF(sNMF_param param)
{
    LeaScope *scope = param->scope;
    int K = param->K, n, loci;
    if (!lea_shape(scope, param->input_file, LEA_GENO, &loci, &n))
        return;
    if (!param->m)
        param->m = 2;
    param->nc = param->m + 1;
    const int nc = param->nc;
    if (!lea_int_extent(scope, loci, nc, "sNMF G rows") ||
        !lea_int_extent(scope, loci * nc, K, "sNMF G matrix") ||
        !lea_int_extent(scope, n, K, "sNMF Q matrix") ||
        !lea_int_extent(scope, K, K, "sNMF inverse workspace") ||
        !lea_int_extent(scope, K, 5, "NNLS iteration limit"))
        return;
    param->n = n;
    param->L = loci;
    param->Mc = nc * loci;
    if (param->I == -1)
        param->I = imin(10000, loci / 10);
    if (!*param->input_file_Q && K > 1 && param->I > loci) {
        lea_fail(scope, LEA_SHAPE, "sNMF subset size", param->input_file,
                 param->I, loci, 0);
        return;
    }

    size_t nk = (size_t)n * K, kk = (size_t)K * K;
    param->temp1 = lea_calloc(scope, kk, sizeof(double), "sNMF normal equations");
    param->tempQ = lea_calloc(scope, nk > kk ? nk : kk, sizeof(double), "sNMF Q workspace");
    param->temp3 = lea_calloc(scope, nk, sizeof(double), "sNMF product workspace");
    param->Y = lea_calloc(scope, nk, sizeof(double), "sNMF gradient workspace");
    param->Q = lea_calloc(scope, nk, sizeof(double), "sNMF Q matrix");
    if (!param->temp1 || !param->tempQ || !param->temp3 || !param->Y || !param->Q ||
        !init_mat_bituint(scope, &param->X, n, param->Mc, &param->Mp))
        return;
    if (*param->input_file_Q) {
        if (!lea_matrix_read(scope, param->input_file_Q, n, K, LEA_DOUBLES, param->Q))
            return;
        for (size_t i = 0; i < nk; ++i)
            if (param->Q[i] < 0) {
                lea_fail(scope, LEA_INPUT, "negative initial Q coefficient",
                         param->input_file_Q, i / K + 1, i % K + 1, 0);
                return;
            }
    }

    init_random(&param->seed);
    print_summary_snmf(param);
    if (param->pourcentage &&
        !createDataSet(scope, param->input_file, param->seed, param->pourcentage,
                       param->data_file, 0))
        return;
    lea_rng_begin(scope);
    if (!read_geno_bituint(scope, param->data_file, n, loci, param->Mp, nc, param->X))
        return;
    if (!*param->input_file_Q) {
        rand_matrix_double(param->Q, n, K);
        if (param->I && K > 1) {
            /* The subset borrows Q and workspaces, but owns distinct X and F. */
            snmf_param subset = *param;
            subset.L = param->I;
            subset.Mc = nc * subset.L;
            subset.X = NULL;
            subset.F = lea_calloc(scope, (size_t)K * subset.Mc, sizeof(double), "sNMF subset G");
            if (!subset.F ||
                !init_mat_bituint(scope, &subset.X, n, subset.Mc, &subset.Mp) ||
                !select_geno_bituint(scope, param->X, subset.X, n, loci, subset.L,
                                    nc, subset.Mp, param->Mp))
                return;
            ALS(&subset);
            if (scope->failure.category)
                return;
            lea_free(scope, subset.F);
            lea_free(scope, subset.X);
        }
    }

    param->F = lea_calloc(scope, (size_t)K * param->Mc, sizeof(double), "sNMF G matrix");
    if (!param->F)
        return;
    if (K == 1)
        ALS_k1(param);
    else
        ALS(param);
    if (scope->failure.category)
        return;
    double like = least_square(param);
    Rprintf("\nLeast-square error: %f\n", like);
    if (!lea_matrix_write(scope, param->output_file_Q, n, K, LEA_DOUBLES, param->Q, 0) ||
        !lea_matrix_write(scope, param->output_file_F, param->Mc, K, LEA_DOUBLES, param->F, 0))
        return;
    if (param->pourcentage &&
        !crossEntropy(scope, param->input_file, param->data_file, param->output_file_Q,
                      param->output_file_F, K, param->m, &param->all_ce, &param->masked_ce))
        return;
}
