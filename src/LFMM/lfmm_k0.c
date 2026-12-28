/*
   LFMM, file: lfmm_k0.c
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

#include "print_lfmm.h"
#include "lfmm_k0.h"
#include "data_lfmm.h"
#include "print_lfmm.h"
#include "error_lfmm.h"
#include "register_lfmm.h"
#include "beta_k0.h"
#include "../matrix/matrix.h"
#include "../matrix/normalize.h"
#include "beta.h"
#include "../io/io_data_double.h"
#include <stdio.h>
#include <stdlib.h>

// lfmm_emcmc

void lfmm_k0(LFMM_param param)
{
        LeaScope *scope = param->scope;
        double *var_beta;
        double *CCt;

        // temporary parameters
        int M = param->L;
        int N = param->n;
        int D = param->mD;
        float *dat = param->dat;
        int *I = param->I;
        double *C = param->mC;
        double *zscore = param->zscore;
        double *beta = param->beta;
        int missing_data = param->missing_data;
        double perc_var;

        // allocate memory
        var_beta = lea_calloc(scope, (size_t)D * M, sizeof(double), "LFMM K=0 variances");
        CCt = lea_calloc(scope, (size_t)D * D, sizeof(double), "LFMM K=0 covariance");
        if (!var_beta || !CCt)
                return;

        // input missing dat
        if (missing_data)
                inputation_freq(dat, I, N, M);

        // calculate C C^t
        create_CCt(CCt, C, D, N);

        // calculate E[beta] and var[beta] 
        if (!calc_beta_k0(scope, C, dat, beta, CCt, var_beta, M, N, D, &perc_var))
                return;

        // calculate zscore
        zscore_calc_k0(zscore, beta, var_beta, D, M);

        // check zscore
        if (check_mat(zscore, M, 0, 1)) {
                lea_fail(scope, LEA_NUMERICAL, "LFMM K=0 z-score", NULL, 0, 0, 0);
                return;
        }

        // save ED and DIC
        Rprintf("\tED: NA\t DIC: NA \n\n");

        // free memory
        lea_free(scope, var_beta);
        lea_free(scope, CCt);
}
