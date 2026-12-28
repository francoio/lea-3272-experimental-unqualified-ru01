/*
   crossEntropy, file: R_crossEntropy.c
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

#define SEP " "

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <math.h>
#include "io/file_path.h"
#include "crossEntropy/crossEntropy.h"

#include "R_crossEntropy.h"

typedef struct {
        LeaScope scope;
        char *input, *mask, *q, *g;
        int k, ploidy;
        double all, masked;
} EntropyRun;

static void run_entropy(void *arg)
{
        EntropyRun *run = arg;
        crossEntropy(&run->scope, run->input, run->mask, run->q, run->g,
                     run->k, run->ploidy, &run->all, &run->masked);
}

void R_crossEntropy(char **R_genotype_file, char **R_missing_data_file,
                    char **R_Q_file, char **R_F_file, int *R_K, int *R_ploidy,
                    double *all_ce, double *masked_ce)
{
        char *genotype_file = lea_path_argument(R_genotype_file, "crossEntropy genotype", 0);
        char *missing_data_file = lea_path_argument(R_missing_data_file, "crossEntropy missing data", 0);
        char *Q_file = lea_path_argument(R_Q_file, "crossEntropy Q", 0);
        char *F_file = lea_path_argument(R_F_file, "crossEntropy F", 0);

        EntropyRun run = {.input = genotype_file, .mask = missing_data_file,
                          .q = Q_file, .g = F_file, .k = *R_K,
                          .ploidy = *R_ploidy};
        lea_run(&run.scope, run_entropy, &run);
        lea_raise(&run.scope);
        *all_ce = run.all;
        *masked_ce = run.masked;
}
