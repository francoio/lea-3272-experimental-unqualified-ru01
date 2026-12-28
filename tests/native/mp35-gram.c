/* Standalone linked witness for the production Gram kernel on CPU=1. */
#include <stdio.h>
#include "../../src/matrix/matrix.h"

int main(void)
{
        double G[] = {1.0, 0.0, 0.0, 1.0};
        double gram[4];
        LeaScope scope = {0};
        if (!tBB_alpha(&scope, gram, G, 1.0, 2, 2, 1))
                return 1;
        if (gram[1] != 1.0 || gram[2] != 1.0) {
                fprintf(stderr, "expected off-diagonal entries 1, got %g and %g\n",
                        gram[1], gram[2]);
                return 1;
        }
        if (gram[0] != 2.0 || gram[3] != 2.0) {
                fprintf(stderr, "expected diagonal entries 2, got %g and %g\n",
                        gram[0], gram[3]);
                return 1;
        }
        return 0;
}
