/*
   pca, file: main.c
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
#include "pca/pca.h"

#include "R_pca.h"

void R_pca(char **R_input_file, char **R_output_eva_file,
        char **R_output_eve_file, char **R_output_sdev_file,
        char **R_output_x_file, int *n, int *L, int *K, int *c, int *s)
{
        char *input_file = lea_path_argument(R_input_file, "pca input", 0);
        char *output_eva_file = lea_path_argument(R_output_eva_file, "pca output eva", 0);
        char *output_eve_file = lea_path_argument(R_output_eve_file, "pca output eve", 0);
        char *output_sdev_file = lea_path_argument(R_output_sdev_file, "pca output sdev", 0);
        char *output_x_file = lea_path_argument(R_output_x_file, "pca output x", 0);

        const char *paths[] = {input_file, output_eva_file, output_eve_file,
                               output_sdev_file, output_x_file};
        for (size_t i = 1; i < sizeof(paths) / sizeof(*paths); i++)
                if (!lea_path_target(paths[i], 0)) {
                        if (lea_path_target(paths[i], 1))
                                error("PCA output path is already occupied: %s", paths[i]);
                        error("Invalid PCA output path: %s", paths[i]);
                }
        lea_distinct_paths(paths, sizeof(paths) / sizeof(*paths),
                           "PCA input and output filenames must be distinct.");

        pca(input_file,
            output_eva_file,
            output_eve_file,
            output_sdev_file, output_x_file, n, L, K, *c, *s);
}
