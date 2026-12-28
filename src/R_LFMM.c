/*
    LFMM, file: main.c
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
#include "io/file_path.h"
#include "LFMM/LFMM.h"
#include "LFMM/register_lfmm.h"

#include "R_LFMM.h"
#include "io/rng_run.h"

typedef struct {
        lfmm_param parameters;
        char *dic, *zscore;
        size_t length;
} LfmmRun;

static void run_lfmm(void *arg)
{
        LfmmRun *run = arg;
        LFMM_param param = &run->parameters;
        if (lfmm_prepare(param, run->dic, run->zscore, run->length))
                LFMM(param, run->dic, run->zscore, run->length);
}

void R_LFMM(char **R_input_file, char **R_output_file, char **R_cov_file,
            int *R_n, int *R_L, int *R_D, int *R_nd,
            int *R_K, int *R_Niter, int *R_burn,
            int *R_num_CPU, int *R_seed, int *R_missing_data, int *R_all,
            double *R_dic, double *R_dev, double *noise_epsilon,
            double *b_epsilon, int *init)
{
        if (*R_K < 0 || *R_nd < 0 || *R_Niter <= 0 ||
            *R_burn < 0 || *R_burn >= *R_Niter || *R_num_CPU <= 0 ||
            (*R_K > 0 && *R_Niter - *R_burn < 2) ||
            !R_FINITE(*noise_epsilon) || *noise_epsilon < 0 ||
            !R_FINITE(*b_epsilon) || *b_epsilon < 0 || trunc(*b_epsilon) > INT_MAX ||
            (*R_missing_data != 0 && *R_missing_data != 1) ||
            (*R_all != 0 && *R_all != 1) || (*init != 0 && *init != 1))
                error("Invalid LFMM dimensions or fit parameters.");
#ifndef WIN32
        if (*R_num_CPU > 1 && *R_K > 0)
                error("Parallel LFMM is unavailable in LEA 3.27.2 for K > 0. Use CPU = 1.");
#endif
        char *input = lea_path_argument(R_input_file, "LFMM genotype input", 0);
        char *covariates = lea_path_argument(R_cov_file, "LFMM environment input", 0);
        char *prefix = lea_path_argument(R_output_file, "LFMM output prefix", 0);
        size_t length = strlen(prefix);
        size_t capacity = lea_path_capacity(length, LFMM_SUFFIX_CAPACITY - 1);
        if (!capacity)
                error("LFMM output path exceeds allocation limits.");
        char *dic_file = R_alloc(capacity, 1);
        char *zscore_file = R_alloc(capacity, 1);
        memcpy(dic_file, prefix, length);
        memcpy(zscore_file, prefix, length);

        LeaScope scope = {0};
        LfmmRun run = {.dic = dic_file,
                       .zscore = zscore_file, .length = length};
        LFMM_param param = &run.parameters;

        // Parameters initialization
        init_param_lfmm(param);
        param->scope = &scope;
        param->K = *R_K;
        param->nd = *R_nd;
        param->Niter = *R_Niter;
        param->burn = *R_burn;
        param->num_thrd = *R_num_CPU;
        param->init = *init;
        param->noise_epsilon = *noise_epsilon;
        param->b_epsilon = *b_epsilon;
        param->missing_data = *R_missing_data;
        param->seed = (long long)(*R_seed);
        param->all = *R_all;
        param->output_file = prefix;
        param->input_file = input;
        param->cov_file = covariates;
        param->n = *R_n;
        param->L = *R_L;

        lea_run_rng(&scope, run_lfmm, &run);
        lea_raise(&scope);

        // output
        *R_D = param->D;
        *R_n = param->n;
        *R_L = param->L;
        *R_dic = param->DIC;
        *R_dev = param->dev;

}
