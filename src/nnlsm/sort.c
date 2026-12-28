/*
   NMF, file: sort.c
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
#include "sort.h"

typedef struct {
    int first, last, row;
} SortPartition;

int sortCols(int *breaks, int *sortIx, int *X, int K, int N, Nnlsm_param param)
{
    LeaScope *scope = param->scope;
    SortPartition *pending = lea_calloc(scope, (size_t)K + 1, sizeof(*pending),
                                       "NNLS sort partitions");
    if (!pending)
        return 0;
    int *copy = param->tempSortIx;
    for (int i = 0; i < N; ++i) {
        breaks[i] = 0;
        sortIx[i] = i;
    }
    breaks[0] = 1;
    size_t count = 0;
    pending[count++] = (SortPartition){0, N, 0};
    while (count) {
        SortPartition part = pending[--count];
        const int start = part.first, end = part.last, row = part.row;
        if (end == start + 1) {
            breaks[start] = 1;
            continue;
        }
        int left = start, right = end;
        for (int i = start; i < end; ++i)
            copy[i - start] = sortIx[i];
        for (int i = start; i < end; ++i) {
            int idx = copy[i - start];
            if (X[row * N + idx])
                sortIx[--right] = idx;
            else
                sortIx[left++] = idx;
        }
        if (left != right)
            return lea_fail(scope, LEA_NUMERICAL, "NNLS sort partition", NULL,
                            left, right, 0);
        if (left != start && right != end)
            breaks[right] = 1;

        /* Same depth-first order as the recursive partitioning. */
        if (row + 1 < K) {
            if (right < end)
                pending[count++] = (SortPartition){right, end, row + 1};
            if (start < left)
                pending[count++] = (SortPartition){start, left, row + 1};
        }
    }
    lea_free(scope, pending);
    return 1;
}
