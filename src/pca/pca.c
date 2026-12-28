/*
    pca, file: pca.c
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

#include "../io/native_input.h"
#include "../io/io_data_double.h"
#include "../matrix/rand.h"
#include "calc_cov.h"
#include "print_pca.h"
#include "../matrix/normalize.h"
#include "../matrix/diagonalize.h"

// pca

typedef struct {
    LeaScope scope;
    char *input, *eva, *eve, *sdev, *projection;
    int n, loci, k, center, scale;
} PcaRun;

static void run_pca(void *arg)
{
    PcaRun *run = arg;
    LeaScope *scope = &run->scope;
    int n, loci;
    if (!lea_shape(scope, run->input, LEA_FIELDS, &n, &loci))
        return;
    if (run->k < 0 || run->center < 0 || run->center > 1 ||
        run->scale < 0 || run->scale > 1) {
        lea_fail(scope, LEA_INPUT, "PCA arguments", run->input, 0, 0, 0);
        return;
    }
    int k = run->k, bound = n < loci ? n : loci;
    if (!k || k > bound)
        k = bound;
    if (!lea_int_extent(scope, n, loci, "PCA input") ||
        !lea_int_extent(scope, n, n, "PCA covariance") ||
        !lea_int_extent(scope, n, k, "PCA eigenvectors"))
        return;

    double *data = lea_calloc(scope, (size_t)n * loci, sizeof(*data), "PCA matrix");
    double *cov = lea_calloc(scope, (size_t)n * n, sizeof(*cov), "PCA covariance");
    double *val = lea_calloc(scope, n, sizeof(*val), "PCA eigenvalues");
    double *vect = lea_calloc(scope, (size_t)n * k, sizeof(*vect), "PCA eigenvectors");
    if (!data || !cov || !val || !vect ||
        !lea_matrix_read(scope, run->input, n, loci, LEA_DOUBLES, data))
        return;

    for (int i = 0; i < n * loci; ++i) {
        if (data[i] < 0 && data[i] != -9) {
            lea_fail(scope, LEA_INPUT, "PCA genotype value", run->input,
                     (size_t)i / loci + 1, (size_t)i % loci + 1, 0);
            return;
        }
    }

    print_summary_pca(n, loci, k, run->center, run->scale, run->input, run->eva,
                      run->eve, run->sdev, run->projection);
    if (run->scale) {
        if (!normalize_cov_I(scope, run->input, data, n, loci))
            return;
    } else if (run->center)
        normalize_mean_I(data, n, loci);
    if (!calc_cov(scope, run->input, data, n, loci, cov))
        return;
    R_CheckUserInterrupt();

    if (!diagonalize(scope, cov, n, k, val, vect) ||
        !lea_matrix_write(scope, run->eva, n, 1, LEA_DOUBLES, val, 0) ||
        !lea_matrix_write(scope, run->eve, n, k, LEA_DOUBLES, vect, 0))
        return;
    calc_sdev(val, n);
    if (!lea_matrix_write(scope, run->sdev, n, 1, LEA_DOUBLES, val, 0))
        return;
    calc_x(vect, val, n, k);
    if (!lea_matrix_write(scope, run->projection, n, k, LEA_DOUBLES, vect, 0))
        return;

    run->n = n;
    run->loci = loci;
    run->k = k;
}

void pca(char *input_file, char *output_eva_file, char *output_eve_file,
         char *output_sdev_file, char *output_x_file, int *n, int *L, int *K,
         int c, int s)
{
    PcaRun run = {.input = input_file, .eva = output_eva_file, .eve = output_eve_file,
                  .sdev = output_sdev_file, .projection = output_x_file,
                  .k = *K, .center = c, .scale = s};
    lea_run(&run.scope, run_pca, &run);
    lea_raise(&run.scope);
    *n = run.n;
    *L = run.loci;
    *K = run.k;
}
