/*
   crossEntropy, file: crossEntropy.c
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
#include <math.h>
#include "../io/file_path.h"
#include "../io/io_data_double.h"
#include "../io/native_input.h"
#include "../io/io_error.h"
#include "../sNMF/print_snmf.h"
#include "register_ce.h"
#include "print_ce.h"
#include "error_ce.h"

// crossEntropy

int crossEntropy(LeaScope *scope, char *input, char *masked, char *q_path,
                 char *g_path, int K, int ploidy, double *all_ce, double *missing_ce)
{
    if (!ploidy)
        ploidy = 2;
    if (K <= 0 || ploidy <= 0 || ploidy == INT_MAX)
        return lea_fail(scope, LEA_INPUT, "cross-entropy K or ploidy", input,
                        K, ploidy, 0);
    int loci, individuals;
    if (!lea_shape(scope, input, LEA_GENO, &loci, &individuals))
        return 0;
    int nc = ploidy + 1;
    if (!lea_int_extent(scope, loci, nc, "cross-entropy G rows") ||
        !lea_int_extent(scope, loci * nc, K, "cross-entropy G") ||
        !lea_int_extent(scope, individuals, K, "cross-entropy Q"))
        return 0;
    int g_rows = loci * nc;

    double *Q = lea_calloc(scope, (size_t)individuals * K, sizeof(*Q), "cross-entropy Q");
    double *G = lea_calloc(scope, (size_t)g_rows * K, sizeof(*G), "cross-entropy G");
    long double *qfc = lea_calloc(scope, nc, sizeof(*qfc), "cross-entropy probabilities");
    if (!Q || !G || !qfc ||
        !lea_matrix_read(scope, q_path, individuals, K, LEA_DOUBLES, Q) ||
        !lea_matrix_read(scope, g_path, g_rows, K, LEA_DOUBLES, G))
        return 0;
    for (int i = 0; i < individuals * K; ++i)
        if (Q[i] < 0)
            return lea_fail(scope, LEA_INPUT, "negative Q coefficient", q_path,
                            (size_t)i / K + 1, (size_t)i % K + 1, 0);
    for (int i = 0; i < g_rows * K; ++i)
        if (G[i] < 0)
            return lea_fail(scope, LEA_INPUT, "negative G coefficient", g_path,
                            (size_t)i / K + 1, (size_t)i % K + 1, 0);

    FILE *original = lea_open(scope, input, "r");
    if (!original)
        return 0;
    FILE *mask = lea_open(scope, masked, "r");
    if (!mask)
        return 0;

    LeaLine x = {0}, y = {0};
    long double aE = 0.0, iE = 0.0;
    size_t total;
    if (!lea_size_multiply(loci, individuals, &total))
        return lea_fail(scope, LEA_LIMIT, "cross-entropy observation count", input,
                        loci, individuals, 0);
    size_t naE = 0, niE = 0;
    print_summary_ce(individuals, loci, K, ploidy, input, q_path, g_path, masked);
    for (int j = 0; j < loci; ++j) {
        R_CheckUserInterrupt();
        int a = lea_line_read(scope, original, input, &x);
        int b = a == 1 ? lea_line_read(scope, mask, masked, &y) : -1;
        if (a != 1 || b != 1)
            return lea_fail(scope, LEA_SHAPE, "incomplete cross-entropy input",
                            a != 1 ? input : masked, (size_t)j + 1, 0, loci);
        if (!lea_geno_line(scope, input, &x, individuals, ploidy) ||
            !lea_geno_line(scope, masked, &y, individuals, ploidy))
            return 0;

        for (int i = 0; i < individuals; ++i) {
            if (y.text[i] != '9' && x.text[i] != y.text[i])
                return lea_fail(scope, LEA_INPUT, "mask changes an observed genotype",
                                masked, y.number, (size_t)i + 1, 0);
            if (x.text[i] == '9')
                continue;
            for (int n = 0; n < nc; ++n)
                qfc[n] = 0.0;
            for (int k = 0; k < K; ++k)
                for (int n = 0; n < nc; ++n)
                    qfc[n] += Q[i * K + k] * G[(nc * j + n) * K + k];

            int observed = x.text[i] - '0';
            /* Keep the established double log and empty-group convention. */
            if (y.text[i] == '9') {
                iE += -log(qfc[observed]);
                ++niE;
            } else {
                aE += -log(qfc[observed]);
                ++naE;
            }
        }
    }
    int a = lea_line_read(scope, original, input, &x);
    int b = lea_line_read(scope, mask, masked, &y);
    if (a != 0 || b != 0)
        return lea_fail(scope, LEA_SHAPE, "extra cross-entropy record",
                        a != 0 ? input : masked, (size_t)loci + 1, 0, loci);
    lea_close(scope, original);
    lea_close(scope, mask);
    if (scope->failure.category)
        return 0;

    if (naE > total || niE > total - naE)
        return lea_fail(scope, LEA_SHAPE, "cross-entropy observation count", input,
                        loci, individuals, 0);
    *all_ce = aE / naE;
    *missing_ce = iE / niE;
    lea_free(scope, x.text);
    lea_free(scope, y.text);
    lea_free(scope, Q);
    lea_free(scope, G);
    lea_free(scope, qfc);
    return 1;
}
