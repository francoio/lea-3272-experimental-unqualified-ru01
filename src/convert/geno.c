/*
   convert, file: geno.c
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
#include "geno.h"
#include "../io/native_input.h"

static int load_geno(LeaScope *scope, const char *path, int rows, int columns,
                     int *data)
{
    FILE *file = lea_open(scope, path, "r");
    if (!file)
        return 0;
    LeaLine line = {0};
    int rc;
    size_t warning_row = 0, warning_column = 0;
    while ((rc = lea_line_read(scope, file, path, &line)) == 1) {
        if (line.number > (size_t)rows) {
            lea_fail(scope, LEA_SHAPE, "extra GENO record", path, line.number,
                     0, rows);
            break;
        }
        if (!lea_geno_line(scope, path, &line, columns, 9))
            break;
        for (int i = 0; i < columns; ++i) {
            int value = line.text[i] - '0';
            data[(size_t)i * rows + line.number - 1] = value;
            if (!warning_row && value > 2 && value != 9) {
                warning_row = line.number;
                warning_column = (size_t)i + 1;
            }
        }
    }
    if (!rc && line.number != (size_t)rows)
        lea_fail(scope, LEA_SHAPE, "incomplete GENO", path, line.number, 0, rows);
    lea_close(scope, file);
    lea_free(scope, line.text);
    if (!scope->failure.category && warning_row)
        Rprintf("Warning: some genotypes are not 0, 1, 2 or 9.\n"
                "\t First warning at ligne %zu, column %zu.\n\n",
                warning_row, warning_column);
    return !scope->failure.category;
}

static int write_geno(LeaScope *scope, const char *path, int n, int m,
                      const int *data)
{
    FILE *file = lea_open_output(scope, path, 1);
    if (!file)
        return 0;
    for (int j = 0; j < m && !scope->failure.category; ++j) {
        for (int i = 0; i < n; ++i) {
            if (fprintf(file, "%d", data[(size_t)i * m + j]) < 0) {
                lea_write_failed(scope, path, (size_t)j + 1, (size_t)i + 1);
                break;
            }
        }
        if (!scope->failure.category && fputc('\n', file) == EOF)
            lea_write_failed(scope, path, (size_t)j + 1, 0);
    }
    lea_close(scope, file);
    return !scope->failure.category;
}

typedef struct {
    LeaScope scope;
    LeaConversion format;
    const char *input, *output;
    int n, m;
} Conversion;

static void convert_matrix(void *data)
{
    Conversion *job = data;
    LeaScope *scope = &job->scope;
    int rows, columns;
    if (!lea_shape(scope, job->input, job->format == LEA_GENO_TO_LFMM ?
                   LEA_GENO : LEA_FIELDS, &rows, &columns))
        return;
    if (job->format == LEA_GENO_TO_LFMM) {
        job->n = columns;
        job->m = rows;
    } else {
        job->n = rows;
        job->m = columns;
    }
    int ped = job->format == LEA_PED_TO_LFMM || job->format == LEA_PED_TO_GENO;
    if (ped) {
        if (columns <= 6 || (columns - 6) % 2) {
            lea_fail(scope, LEA_SHAPE, "PED field pairs", job->input, 1, columns, 0);
            return;
        }
        job->m = (columns - 6) / 2;
    }
    if (!lea_int_extent(scope, job->n, job->m, "conversion matrix"))
        return;
    int *values = lea_calloc(scope, (size_t)job->n * job->m, sizeof(*values),
                             "conversion matrix");
    if (!values)
        return;
    if (ped) {
        if (!lea_read_ped(scope, job->input, job->n, job->m, values))
            return;
    } else if (job->format == LEA_GENO_TO_LFMM) {
        if (!load_geno(scope, job->input, rows, columns, values))
            return;
    } else if (!lea_matrix_read(scope, job->input, rows, columns, LEA_INTS, values))
        return;

    if (job->format == LEA_GENO_TO_LFMM || job->format == LEA_PED_TO_LFMM)
        lea_matrix_write(scope, job->output, job->n, job->m, LEA_INTS, values, 1);
    else
        write_geno(scope, job->output, job->n, job->m, values);
}

void lea_convert_matrix(const char *input, const char *output, int *n, int *m,
                        LeaConversion format)
{
    Conversion job = {.format = format, .input = input, .output = output};
    lea_run(&job.scope, convert_matrix, &job);
    lea_raise(&job.scope);
    *n = job.n;
    *m = job.m;
}
