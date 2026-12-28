/*
   convert, file: geno2lfmm.c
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
#include "geno2lfmm.h"
#include "geno.h"

void geno2lfmm(char *input_file, char *output_file, int *N, int *M)
{
    lea_convert_matrix(input_file, output_file, N, M, LEA_GENO_TO_LFMM);
}
