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
#include <limits.h>

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include "io/file_path.h"
#include "sNMF/sNMF.h"
#include "sNMF/register_snmf.h"

#include "R_sNMF.h"
#include "io/rng_run.h"

static void run_snmf(void *arg)
{
        sNMF(arg);
}

void R_sNMF(char **R_genotype_file, int *R_K, double *R_alpha, double *R_tol,
            double *R_percentage, int *R_iteration, int *R_seed,
            int *R_ploidy, int *R_num_proc, char **R_input_file_Q,
            char **R_output_file_Q, char **R_output_file_G, int *I,
            double *all_ce, double *masked_ce, int *n, int *L)
{
        const int input_seed = *R_seed;
        if (*R_K <= 0 || *R_iteration <= 0 || *R_ploidy < 0 ||
            *R_ploidy == INT_MAX || *R_num_proc <= 0 || *I < -1 ||
            !R_FINITE(*R_alpha) || *R_alpha < 0 ||
            !R_FINITE(*R_tol) || *R_tol <= 0 ||
            !R_FINITE(*R_percentage) || *R_percentage < 0 || *R_percentage >= 1)
                error("Invalid sNMF dimensions or fit parameters.");

        char *input = lea_path_argument(R_genotype_file, "sNMF genotype input", 0);
        char *initial_Q = lea_path_argument(R_input_file_Q, "sNMF initial Q", 1);
        char *output_Q = lea_path_argument(R_output_file_Q, "sNMF Q output", 0);
        char *output_G = lea_path_argument(R_output_file_G, "sNMF G output", 0);
        char *data = *R_percentage ?
                lea_path_append(input, lea_path_stem(input), "_I.geno") : input;

        if (*R_percentage && !lea_path_target(data, 0))
                error("sNMF mask path is invalid or already occupied: %s", data);

        const char *results[] = {output_Q, output_G};
        for (size_t j = 0; j < sizeof(results) / sizeof(*results); ++j) {
                if (!lea_path_target(results[j], 0)) {
                        if (lea_path_target(results[j], 1))
                                error("Invalid sNMF Q or G output path, destination already occupied: %s",
                                      results[j]);
                        error("Invalid sNMF Q or G output path: %s", results[j]);
                }
        }

        const char *paths[] = {input, initial_Q, output_Q, output_G,
                               *R_percentage ? data : ""};
        lea_distinct_paths(paths, sizeof(paths) / sizeof(*paths),
                           "sNMF input, mask and output filenames must be distinct.");

        LeaScope scope = {0};
        snmf_param parameters = {0};
        sNMF_param param = &parameters;
        // init parameters
        init_param_snmf(param);
        param->scope = &scope;
        param->K = *R_K;
        param->seed = (long long)input_seed;
        param->maxiter = *R_iteration;
        param->num_thrd = *R_num_proc;
        param->tolerance = *R_tol;
        param->pourcentage = *R_percentage;
        param->alpha = *R_alpha;
        param->I = *I;
        param->m = *R_ploidy;
        // param->missing_data = R_;
        param->seed = (long long)input_seed;
        param->input_file = input;
        param->data_file = data;
        param->input_file_Q = initial_Q;
        param->output_file_Q = output_Q;
        param->output_file_F = output_G;

        // run
        lea_run_rng(&scope, run_snmf, param);
        lea_raise(&scope);

        *all_ce = param->all_ce;
        *masked_ce = param->masked_ce;
        *R_seed = input_seed;
        *n = param->n;
        *L = param->L;

}
