/*
   bituint, file: bituint.c
   Copyright (C) 2013 François Mathieu, Eric Frichot
   Fixed 2025 Olivier François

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

#include <stdio.h>
#include <stdlib.h>
#include <math.h>
#include "bituint.h"

int init_mat_bituint(LeaScope *scope, bituint **data, int n, int width, int *words)
{
    if (n <= 0 || width <= 0)
        return lea_fail(scope, LEA_SHAPE, "packed GENO dimensions", NULL, n, width, 0);
    int columns = width / SIZEUINT + (width % SIZEUINT != 0);
    if (!lea_int_extent(scope, n, columns, "packed GENO matrix"))
        return 0;
    *data = lea_calloc(scope, (size_t)n * columns, sizeof(**data), "packed GENO matrix");
    if (!*data)
        return 0;
    *words = columns;
    return 1;
}
