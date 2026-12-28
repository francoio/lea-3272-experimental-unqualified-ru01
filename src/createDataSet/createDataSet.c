/*
   createDataSet, file: createDataSet.c
   Copyright (C) 2013 François Mathieu, Eric Frichot

   This program is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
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
#include <math.h>
#include "../io/file_path.h"
#include "../io/native_input.h"
#include "../io/io_error.h"
#include "register_cds.h"
#include "print_cds.h"
#include "error_cds.h"
#include "../sNMF/print_snmf.h"
#include "../matrix/rand.h"
#include "../matrix/data.h"
#include "../matrix/matrix.h"

// createDataSet

int createDataSet(LeaScope *scope, char *input_file, long long seed, double e,
                  char *output_file, int replace)
{
    int loci, individuals;
    if (!R_FINITE(e) || e <= 0 || e >= 1)
        return lea_fail(scope, LEA_INPUT, "mask percentage", input_file, 0, 0, 0);
    if (!lea_shape(scope, input_file, LEA_GENO, &loci, &individuals))
        return 0;
    init_random(&seed);
    print_summary_cds(individuals, loci, seed, e, input_file, output_file);

    FILE *input = lea_open(scope, input_file, "r");
    if (!input)
        return 0;
    FILE *output = lea_open_output(scope, output_file, replace);
    if (!output)
        return 0;
    lea_rng_begin(scope);

    LeaLine line = {0};
    int rc;
    while ((rc = lea_line_read(scope, input, input_file, &line)) == 1) {
        R_CheckUserInterrupt();
        if (line.number > (size_t)loci) {
            lea_fail(scope, LEA_SHAPE, "extra GENO record", input_file,
                     line.number, 0, loci);
            break;
        }
        if (!lea_geno_line(scope, input_file, &line, individuals, 9))
            break;
        for (int i = 0; i < individuals; ++i) {
            if (fputc(frand() < e ? '9' : line.text[i], output) == EOF) {
                lea_write_failed(scope, output_file, line.number, (size_t)i + 1);
                break;
            }
        }
        if (scope->failure.category)
            break;
        if (fputc('\n', output) == EOF) {
            lea_write_failed(scope, output_file, line.number, 0);
            break;
        }
    }
    if (!rc && line.number != (size_t)loci)
        lea_fail(scope, LEA_SHAPE, "incomplete GENO", input_file, line.number, 0, loci);
    lea_close(scope, input);
    lea_close(scope, output);
    lea_free(scope, line.text);
    return !scope->failure.category;
}
