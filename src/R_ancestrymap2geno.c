/*
   ancestrymap2geno, file: main.c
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
#include <math.h>
#include "io/file_path.h"
#include "convert/ancestrymap.h"
#include "convert/register_convert.h"

#include "R_ancestrymap2geno.h"

void R_ancestrymap2geno(char **R_input_file, char **R_output_file, int *N,
                        int *M)
{
        if (!R_input_file || !*R_input_file || !**R_input_file ||
            !R_output_file || !*R_output_file || !**R_output_file || !N || !M)
                error("Invalid ANCESTRYMAP native filename or dimension arguments.");
        char *input_file = lea_path_argument(R_input_file, "ANCESTRYMAP input", 0);
        char *output_file = lea_path_argument(R_output_file, "ANCESTRYMAP output", 0);
        if (!lea_path_target(output_file, 1))
                error("Invalid ANCESTRYMAP output path: %s", output_file);
        const char *paths[] = {input_file, output_file};
        lea_distinct_paths(paths, 2, "Conversion input and output filenames must be distinct.");

        ancestrymap2geno(input_file, output_file, N, M);

        print_convert(*N, *M);

}
