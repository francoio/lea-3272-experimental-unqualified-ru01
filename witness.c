#include <limits.h>
#include <stdlib.h>
#include <string.h>

static __attribute__((noinline, noclone)) void store_byte(volatile unsigned char *p, int index)
{
    p[index] = 42;
}

int main(int argc, char **argv)
{
    if (argc != 2) return 2;
    if (strcmp(argv[1], "ubsan") == 0) {
        volatile int limit = INT_MAX;
        volatile int result = limit + 1;
        return result == 0;
    }
    if (strcmp(argv[1], "clean") && strcmp(argv[1], "asan")) return 2;
    volatile unsigned char *p = malloc(1);
    if (!p) return 3;
    volatile int index = strcmp(argv[1], "asan") == 0;
    store_byte(p, index);
    free((void *)p);
    return 0;
}
