/*
   LFMM, file: LFMM.c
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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <math.h>
#include "../matrix/rand.h"
#include "../matrix/matrix.h"
#include "../matrix/normalize.h"
#include "../matrix/inverse.h"
#include "../io/io_data_double.h"
#include "../io/io_data_float.h"
#include "../io/native_input.h"
#include "../io/file_path.h"
#include "print_lfmm.h"
#include "data_lfmm.h"
#include "beta.h"
#include "lfmm_k0.h"
#include "U.h"
#include "V.h"
#include "error_lfmm.h"
#include "register_lfmm.h"
#include "lfmm_algo.h"

int lfmm_prepare(LFMM_param param, char *dic_file, char *zscore_file,
                 size_t prefix_length)
{
        LeaScope *scope = param->scope;
        int env_n;
        if (!lea_shape(scope, param->input_file, LEA_FIELDS, &param->n, &param->L) ||
            !lea_shape(scope, param->cov_file, LEA_FIELDS, &env_n, &param->D))
                return 0;
        if (env_n != param->n)
                return lea_fail(scope, LEA_SHAPE, "LFMM ENV row count", param->cov_file,
                                env_n, 0, param->n);
        if (param->nd > param->D)
                return lea_fail(scope, LEA_SHAPE, "LFMM covariate index", param->cov_file,
                                param->nd, 0, param->D);

        int first = !param->all && param->nd ? param->nd : 1;
        int last = !param->all && param->nd ? param->nd : param->D;
        for (int d = first - 1; d < last; d++) {
                if (!lfmm_output_name(dic_file, prefix_length, param->all, d + 1, param->K, 1) ||
                    !lfmm_output_name(zscore_file, prefix_length, param->all, d + 1, param->K, 0) ||
                    !lea_path_target(dic_file, 0) || !lea_path_target(zscore_file, 0))
                        return lea_fail(scope, LEA_INPUT,
                                        "LFMM output path is invalid or already occupied",
                                        param->output_file, 0, 0, 0);
        }
        return 1;
}

int LFMM(LFMM_param param, char *dic_file, char *zscore_file, size_t prefix_length)
{
        LeaScope *scope = param->scope;
        int K = param->K, n = param->n, L = param->L, D = param->D;
        int traits = param->all ? D : 1;
        if (traits == INT_MAX || n <= (K ? 1 : 2) || n <= traits)
                return lea_fail(scope, LEA_SHAPE, "LFMM sample size and covariates",
                                param->input_file, n, traits, 0);
        int mD = traits + 1;
        if (!lea_int_extent(scope, n, L, "LFMM genotype matrix") ||
            !lea_int_extent(scope, n, D, "LFMM environment matrix") ||
            !lea_int_extent(scope, n, mD, "LFMM model environment") ||
            !lea_int_extent(scope, mD, L, "LFMM coefficients") ||
            !lea_int_extent(scope, mD, mD, "LFMM coefficient covariance") ||
            !lea_int_extent(scope, K, n, "LFMM factors U") ||
            !lea_int_extent(scope, K, L, "LFMM factors V") ||
            !lea_int_extent(scope, K, K, "LFMM covariance workspace"))
                return 0;
        if (K && trunc(param->b_epsilon) > INT_MAX - n / 2)
                return lea_fail(scope, LEA_LIMIT, "LFMM gamma shape", NULL, n, L, 0);
        param->mD = mD;

        param->U = lea_calloc(scope, (size_t)K * n, sizeof(double), "LFMM U");
        param->V = lea_calloc(scope, (size_t)K * L, sizeof(double), "LFMM V");
        param->alpha_U = lea_calloc(scope, K, sizeof(double), "LFMM alpha U");
        param->alpha_V = lea_calloc(scope, K, sizeof(double), "LFMM alpha V");
        param->beta = lea_calloc(scope, (size_t)mD * L, sizeof(double), "LFMM beta");
        param->alpha_beta = lea_calloc(scope, mD, sizeof(double), "LFMM alpha beta");
        param->C = lea_calloc(scope, (size_t)n * D, sizeof(double), "LFMM ENV");
        param->dat = lea_calloc(scope, (size_t)n * L, sizeof(float), "LFMM genotype");
        param->zscore = lea_calloc(scope, (size_t)L * traits, sizeof(double), "LFMM z-scores");
        param->mC = lea_calloc(scope, (size_t)n * mD, sizeof(double), "LFMM model ENV");
        if (!param->U || !param->V || !param->alpha_U || !param->alpha_V ||
            !param->beta || !param->alpha_beta || !param->C || !param->dat ||
            !param->zscore || !param->mC)
                return 0;
        if (!lea_matrix_read(scope, param->cov_file, n, D, LEA_DOUBLES, param->C) ||
            !lea_matrix_read(scope, param->input_file, n, L, LEA_FLOATS, param->dat))
                return 0;
        if (!normalize_cov(scope, param->cov_file, param->C, n, D))
                return 0;
        for (int i = 0; i < n * L; ++i) {
                float value = param->dat[i];
                if (value < 0 && value != -9)
                        return lea_fail(scope, LEA_INPUT, "LFMM genotype value",
                                        param->input_file, (size_t)i / L + 1,
                                        (size_t)i % L + 1, 0);
        }
        if (param->missing_data) {
                param->I = lea_calloc(scope, (size_t)n * L, sizeof(int), "LFMM missing indicators");
                if (!param->I)
                        return 0;
                create_I(param->dat, param->I, n, L);
        }

        init_random(&param->seed);
        print_summary_lfmm(param);
        lea_rng_begin(scope);
        if (param->missing_data)
                inputation_freq(param->dat, param->I, n, L);

        int first = param->all || !param->nd ? 0 : param->nd - 1;
        int last = param->all ? 1 : param->nd ? param->nd : D;
        for (int d = first; d < last; ++d) {
                if (!param->all)
                        Rprintf("\n<<<<\n\t Analyse for variable %d\n\n", d + 1);
                modify_C(param->C, n, D, param->mC, d, param->all);
                if (K)
                        lfmm_emcmc(param);
                else
                        lfmm_k0(param);
                if (scope->failure.category)
                        return 0;
                if (!write_zscore_double(scope, dic_file, zscore_file, prefix_length,
                                         L, param->zscore, traits, param->all, d,
                                         K, n, param->dev, param->DIC))
                        return 0;
        }
        return 1;
}
