/*
 * tracyWidom, file: tracyWidom.c Copyright (C) 2013 François Mathieu, Eric
 * Frichot
 * 
 * This program is free software: you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by the free
 * Software Foundation, either version 3 of the License, or (at your option)
 * any later version.
 * 
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
 * more details.
 * 
 * You should have received a copy of the GNU General Public License along with 
 * this program.  If not, see <http://www.gnu.org/licenses/>. 
 */
#include <R.h>

#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <math.h>

#include <limits.h>
#include "../io/native_input.h"
#include "../io/io_data_double.h"
#include "tracyWidom.h"
#include "twtable.h"
#include "print_tracyWidom.h"

typedef struct {
    LeaScope scope;
    char *input, *output;
} TracyRun;

static void run_tracy_widom(void *arg)
{
    TracyRun *run = arg;
    LeaScope *scope = &run->scope;
    int n, columns;
    if (!lea_shape(scope, run->input, LEA_FIELDS, &n, &columns))
        return;
    if (columns != 1 || n > INT_MAX - 2) {
        lea_fail(scope, LEA_SHAPE, "Tracy-Widom dimensions", run->input, n,
                 columns, 0);
        return;
    }

    double *values = lea_calloc(scope, n, sizeof(*values), "Tracy-Widom values");
    if (!values || !lea_matrix_read(scope, run->input, n, 1, LEA_DOUBLES, values))
        return;
    print_summary_tracyWidom(n, run->input, run->output);
    insertion_sort(values, n);
    while (n > 0 && fabs(values[n - 1]) < 1e-10)
        --n;
    if (!n) {
        lea_fail(scope, LEA_NUMERICAL, "empty Tracy-Widom spectrum after filtering",
                 run->input, 0, 0, 0);
        return;
    }

    double *pvalues = lea_calloc(scope, n, sizeof(*pvalues), "Tracy-Widom p-values");
    double *stat = lea_calloc(scope, n, sizeof(*stat), "Tracy-Widom statistics");
    double *effect = lea_calloc(scope, n, sizeof(*effect), "Tracy-Widom effects");
    if (!pvalues || !stat || !effect)
        return;
    tw(values, pvalues, stat, effect, n);

    double sum = 0;
    for (int i = 0; i < n; ++i)
        sum += values[i];
    FILE *file = lea_open_output(scope, run->output, 1);
    if (!file)
        return;
    if (fputs("N\teigenvalues\ttwstats\t\tpvalues\teffectn\tpercentage\n", file) == EOF)
        lea_write_failed(scope, run->output, 1, 0);
    for (int i = 0; i < n && !scope->failure.category; ++i) {
        if (fprintf(file, "%d\t%3.4G\t\t%3.4G\t\t%3.4G\t\t%3.8G\t%3.4G\n",
                    i + 1, values[i], stat[i], pvalues[i], effect[i],
                    values[i] / sum) < 0)
            lea_write_failed(scope, run->output, (size_t)i + 2, 0);
    }
    lea_close(scope, file);
}

void tracyWidom(char *input_file, char *output_file)
{
    TracyRun run = {.input = input_file, .output = output_file};
    lea_run(&run.scope, run_tracy_widom, &run);
    lea_raise(&run.scope);
}

// tw

void tw(double *values, double *pvalues, double *twstat, double *effectn, int M)
{
        int Mp, i;
        double nhat, lambda, mu, sigma, s, s2;

        // s & s2
        s = 0;
        s2 = 0;
        for (i = 0; i < M; i++) {
                s += values[i];
                s2 += values[i] * values[i];
        }

        for (i = 0; i < M; i++) {
                // Mp
                Mp = M - i;
                // nhat
                nhat = (Mp + 2) * s * s / (Mp * s2 - s * s);
                // lambda
                lambda = values[i] * Mp / s;
                // mu
                mu = (sqrt(nhat - 1) + sqrt(Mp)) * (sqrt(nhat - 1) +
                                                    sqrt(Mp)) / nhat;
                // sigma
                sigma = (sqrt(nhat - 1) + sqrt(Mp)) / nhat
                    * pow(1.0 / sqrt(nhat - 1) + 1.0 / sqrt(Mp),
                          (double)(1.0 / 3.0));
                // lambda
                lambda = (lambda - mu) / sigma;
                // test tracyWidom
                pvalues[i] = twtest(lambda);
                twstat[i] = lambda;
                effectn[i] = nhat;
                // udpate s & s2
                s -= values[i];
                s2 -= values[i] * values[i];
        }
}

// twtest

double twtest(double lambda)
{
        int i = 0;

        // find the correct line
        while (i < 161 && lambda >= twtable[i * 3])
                i++;

        if (i == 161)
                return (twtable[(i - 1) * 3 + 1]);
        else if (i == 0)
                return (twtable[i * 3 + 1]);
        else {
                return (twtable[(i - 1) * 3 + 1] +
                        (twtable[i * 3 + 1] - twtable[(i - 1) * 3 + 1])
                        * (lambda - twtable[(i - 1) * 3])
                        / (twtable[i * 3] - twtable[(i - 1) * 3]));
        }

}

// insertion_sort (rosetta code)

void insertion_sort(double *a, int n)
{
        int i, j;
        double value;
        for (i = 1; i < n; i++) {
                value = a[i];
                for (j = i; j > 0 && value > a[j - 1]; j--) {
                        a[j] = a[j - 1];
                }
                a[j] = value;
        }
}
