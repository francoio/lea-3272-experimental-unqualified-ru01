/* Standalone oracle. It exercises only the integer partition helper. */
#include <limits.h>
#include <stdio.h>
#include "../../src/thread_partition.h"

static int check_boundary(int extent, int boundary, int workers, int expected)
{
        int got = lea_thread_boundary(extent, boundary, workers);
        if (got == expected)
                return 1;
        fprintf(stderr, "extent=%d boundary=%d workers=%d expected=%d got=%d\n",
                extent, boundary, workers, expected, got);
        return 0;
}

int main(void)
{
        /* Advance a quotient and remainder by one slice at a time.
         * This reference does not multiply extent by the slice index. */
        for (int workers = 1; workers <= 9; ++workers) {
                for (int extent = 0; extent <= 37; ++extent) {
                        int expected = 0, remainder = 0;
                        if (!check_boundary(extent, 0, workers, expected))
                                return 1;
                        for (int boundary = 1; boundary <= workers; ++boundary) {
                                remainder += extent;
                                expected += remainder / workers;
                                remainder %= workers;
                                if (!check_boundary(extent, boundary, workers, expected))
                                        return 1;
                        }
                }
        }
        /* Analytical cases for products that overflow signed int. */
        return !(check_boundary(INT_MAX, 2, 3, 2 * (INT_MAX / 3) +
                                2 * (INT_MAX % 3) / 3) &&
                 check_boundary(INT_MAX, INT_MAX - 1, INT_MAX, INT_MAX - 1) &&
                 check_boundary(INT_MAX, INT_MAX, INT_MAX, INT_MAX) &&
                 check_boundary(INT_MAX - 1, INT_MAX - 1, INT_MAX, INT_MAX - 2));
}
