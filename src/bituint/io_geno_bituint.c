/*
   bituint, file: io_geno_bituint.c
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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include "io_geno_bituint.h"
#include "bituint.h"
#include "../io/native_input.h"
#include "../io/io_tools.h"
#include "../matrix/rand.h"
#include <errno.h>

int read_geno_bituint(LeaScope *scope, char *path, int n, int loci, int words,
                      int nc, bituint *data)
{
    LeaLine line = {0};
    double *frequency = lea_calloc(scope, nc, sizeof(*frequency), "GENO frequencies");
    if (!frequency)
        return 0;
    FILE *file = lea_open(scope, path, "r");
    if (!file)
        return 0;
    int rc;
    while ((rc = lea_line_read(scope, file, path, &line)) == 1) {
        if (line.number > (size_t)loci) {
            lea_fail(scope, LEA_SHAPE, "extra packed GENO record", path,
                     line.number, 0, loci);
            break;
        }
        if (!lea_geno_line(scope, path, &line, n, nc - 1))
            break;
        int offset = nc * ((int)line.number - 1);
        int missing = 0;
        for (int c = 0; c < nc; ++c)
            frequency[c] = 0;
        for (int i = 0; i < n; ++i) {
            int value = line.text[i] - '0';
            if (value == 9) {
                ++missing;
                continue;
            }
            int position = offset + value;
            ++frequency[value];
            data[i * words + position / SIZEUINT] |= mask[position % SIZEUINT];
        }
        if (!missing)
            continue;
        if (missing == n) {
            lea_fail(scope, LEA_INPUT, "GENO imputation without an observed genotype",
                     path, line.number, 0, 0);
            break;
        }
        for (int c = 0; c < nc; ++c)
            frequency[c] /= n - missing;
        for (int i = 0; i < n; ++i) {
            if (line.text[i] != '9')
                continue;
            int value = rand_vector(frequency, nc);
            if (value < 0 || value >= nc) {
                lea_fail(scope, LEA_NUMERICAL, "GENO imputation draw", path,
                         line.number, (size_t)i + 1, value);
                break;
            }
            int position = offset + value;
            data[i * words + position / SIZEUINT] |= mask[position % SIZEUINT];
        }
        if (scope->failure.category)
            break;
    }
    if (!rc && line.number != (size_t)loci)
        lea_fail(scope, LEA_SHAPE, "incomplete packed GENO", path, line.number, 0, loci);
    lea_close(scope, file);
    lea_free(scope, line.text);
    lea_free(scope, frequency);
    return !scope->failure.category;
}

// print_data_bituint 

void print_geno_bituint(bituint * dat, int N, int nc, int Mp, int M)
{
        int i, j, jd, jm, jc, c;

        // for all SNPs
        for (j = 0; j < M; j++) {
                // for all individuals
                for (i = 0; i < N; i++) {
                        for (c = 0; c < nc; c++) {
                                jc = nc * j + c;
                                jd = jc / SIZEUINT;     // column in dat
                                jm = jc % SIZEUINT;     // mask element
                                if (dat[i * Mp + jd] & mask[jm]) {
                                        Rprintf("%d", c);
                                }
                        }
                }
                Rprintf("\n");
        }
}

// write_geno_bituint 

void write_geno_bituint(char *file_data, int N, int nc, int Mp, int M,
                        bituint * dat)
{
        int i, j, jd, jm, jc, c;
        FILE *file = NULL;

        // open file
        file = fopen_write(file_data);

        // write data
        // for all SNPs
        for (j = 0; j < M; j++) {
                // for all individuals
                for (i = 0; i < N; i++) {
                        for (c = 0; c < nc; c++) {
                                jc = nc * j + c;
                                jd = jc / SIZEUINT;     // column in dat
                                jm = jc % SIZEUINT;     // mask element
                                if (dat[i * Mp + jd] & mask[jm]) {
                                        fprintf(file, "%d", c);
                                }
                        }
                }
                fprintf(file, "\n");
        }

        // close file
        fclose(file);
}

// select_geno_bituint 

int select_geno_bituint(LeaScope *scope, bituint *X, bituint *Xi, int N, int M, int Mi,
                         int nc, int Mpi, int Mp)
{
        int i, ji, j, jd, jm, jc, c, jdi, jmi, jci;

        // select Mi columns among 
        if (Mi <= 0 || Mi > M)
                return lea_fail(scope, LEA_SHAPE, "GENO subset", NULL, Mi, M, 0);
        int *col = lea_calloc(scope, Mi, sizeof(*col), "GENO subset indices");
        if (!col)
                return 0;
        rand_k_among_n(col, Mi, M);

        // for all in the select values
        for (ji = 0; ji < Mi; ji++) {
                j = col[ji];
                if (j < 0 || j >= M)
                        return lea_fail(scope, LEA_NUMERICAL, "GENO subset index", NULL,
                                        (size_t)ji + 1, 0, j);
                // for all individuals
                for (i = 0; i < N; i++) {
                        for (c = 0; c < nc; c++) {
                                // elements for X
                                jc = nc * j + c;
                                jd = jc / SIZEUINT;     // column in X
                                jm = jc % SIZEUINT;     // mask element
                                if (X[i * Mp + jd] & mask[jm]) {
                                        // elements for X
                                        jci = nc * ji + c;
                                        jdi = jci / SIZEUINT;   // column in Xi
                                        jmi = jci % SIZEUINT;   // mask element
                                        Xi[i * Mpi + jdi] |= mask[jmi];
                                }
                        }
                }
        }

        // free memory
        lea_free(scope, col);
        return 1;
}
