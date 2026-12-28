/*
 *     convert, file ped.c
 *     Copyright (C) 2013 Eric Frichot
 *
 *     This program is free software: you can redistribute it and/or modify
 *     it under the terms of the GNU General Public License as published by
 *     the free Software Foundation, either version 3 of the License, or
 *     (at your option) any later version.
 *
 *     This program is distributed in the hope that it will be useful,
 *     but WITHOUT ANY WARRANTY; without even the implied warranty of
 *     MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *     GNU General Public License for more details.
 *
 *     You should have received a copy of the GNU General Public License
 *     along with this program.  If not, see <http://www.gnu.org/licenses/>.
 */
#include <string.h>
#include "ped.h"
#include "geno.h"
#include "../io/native_input.h"

void ped2geno(char *input_file, char *output_file, int *N, int *M)
{
    lea_convert_matrix(input_file, output_file, N, M, LEA_PED_TO_GENO);
}

void ped2lfmm(char *input_file, char *output_file, int *N, int *M)
{
    lea_convert_matrix(input_file, output_file, N, M, LEA_PED_TO_LFMM);
}

static int allele(const char *field)
{
    return field && field[0] && !field[1] && strchr("01234ACTG", field[0]);
}

int lea_read_ped(LeaScope *scope, const char *path, int n, int m, int *data)
{
    char *reference = lea_calloc(scope, m, sizeof(*reference), "PED reference allele");
    if (!reference)
        return 0;
    FILE *file = lea_open(scope, path, "r");
    if (!file)
        return 0;

    LeaLine line = {0};
    int rc;
    while ((rc = lea_line_read(scope, file, path, &line)) == 1) {
        if (line.number > (size_t)n) {
            lea_fail(scope, LEA_SHAPE, "extra PED record", path, line.number, 0, n);
            break;
        }
        char *cursor = line.text;
        for (size_t j = 0; j < 6; ++j) {
            if (!lea_field(&cursor)) {
                lea_fail(scope, LEA_SHAPE, "short PED pedigree fields", path,
                         line.number, j + 1, 6);
                break;
            }
        }
        if (scope->failure.category)
            break;

        for (int j = 0; j < m; ++j) {
            char *first = lea_field(&cursor);
            char *second = lea_field(&cursor);
            if (!allele(first) || !allele(second)) {
                lea_fail(scope, LEA_INPUT, "invalid PED allele pair", path,
                         line.number, (size_t)j + 1, 0);
                break;
            }
            if (!reference[j])
                reference[j] = *second != '0' ? *second :
                    *first != '0' ? *first : 0;
            data[(line.number - 1) * (size_t)m + j] =
                *first == '0' || *second == '0' ? 9 :
                (*first == reference[j]) + (*second == reference[j]);
        }
        if (scope->failure.category)
            break;
        if (lea_field(&cursor)) {
            lea_fail(scope, LEA_SHAPE, "extra PED allele fields", path,
                     line.number, (size_t)m + 1, m);
            break;
        }
    }
    if (!rc && line.number != (size_t)n)
        lea_fail(scope, LEA_SHAPE, "incomplete PED", path, line.number, 0, n);
    lea_close(scope, file);
    lea_free(scope, line.text);
    lea_free(scope, reference);
    return !scope->failure.category;
}
