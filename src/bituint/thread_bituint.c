/*
    sNMF, file: thread_bituint.c
    Copyright (C) 2012 Eric Frichot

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

#ifndef WIN32

#include "../thread_allocation.h"
#include "../thread_lifecycle.h"
#include <stdlib.h>
#include <stdio.h>
#include "thread_bituint.h"
#include <string.h>
#include <math.h>
#include <time.h>
#include <float.h>
#include "../bituint/bituint.h"

// thread_fct_bituint

int thread_fct_bituint(LeaScope *scope, bituint * X, double *A, double *B, int K, int Mc,
                        int Mp, int N, int num_thrd, void *(*fct)(void *))
{
        if (num_thrd <= 0)
                return lea_fail(scope, LEA_INPUT, "sNMF bituint thread count", NULL, 0, 0, 0);
        R_CheckUserInterrupt();

        LeaThreadSlot *slots = lea_thread_calloc((size_t)num_thrd, sizeof(*slots));
        multithreading_bituint *slices = lea_thread_calloc((size_t)num_thrd, sizeof(*slices));
        if (!slots || !slices) {
                free(slots);
                free(slices);
                return lea_fail(scope, LEA_MEMORY, "sNMF bituint thread arguments",
                                NULL, (size_t)num_thrd, 0, 0);
        }

        for (int i = 0; i < num_thrd; ++i) {
                slices[i] = (multithreading_bituint){
                        .X = X, .A = A, .B = B, .K = K, .N = N,
                        .Mc = Mc, .Mp = Mp, .slice = i, .num_thrd = num_thrd
                };
        }

        LeaThreadFailure failure = lea_thread_run(slots, num_thrd, slices, sizeof(*slices), fct);

        free(slices);
        free(slots);
        return lea_thread_finish(scope, "sNMF bituint", failure);
}

#endif
