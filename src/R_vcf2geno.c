/*
   vcf2geno, file: main.c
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
#include <string.h>
#include "io/file_path.h"
#include "convert/vcf2geno.h"
#include "convert/register_convert.h"
#include "R_vcf2geno.h"

void R_vcf2geno(char **R_input_file, char **R_output_file, int *N, int *M)
{
        int removed, success;
        char *input = lea_path_argument(R_input_file, "VCF input", 0);
        char *output = lea_path_argument(R_output_file, "GENO output", 0);
        size_t length = lea_path_stem(output);
        char *snp_file = lea_path_append(output, length, ".vcfsnp");
        char *removed_file = lea_path_append(output, length, ".removed");
        char message[1024];

        if (!lea_path_target(output, 1) || !lea_path_target(snp_file, 1) ||
            !lea_path_target(removed_file, 1))
                error("Invalid GENO or auxiliary VCF output path.");

        const char *paths[] = {input, output, snp_file, removed_file};
        lea_distinct_paths(paths, sizeof(paths) / sizeof(*paths),
                           "VCF input and output filenames must be distinct.");

        success = vcf2geno_checked(input, output, N, M,
                                   snp_file, removed_file, &removed,
                                   message, sizeof(message));
        if (success) {
                print_convert(*N, *M);
                Rprintf("For SNP info, please check %s.\n\n", snp_file);
                Rprintf("%d line(s) were removed because these are not SNPs.\n", removed);
                Rprintf("Please, check %s file, for more informations.\n\n", removed_file);
        }
        if (!success)
                error("%s", message);
}
