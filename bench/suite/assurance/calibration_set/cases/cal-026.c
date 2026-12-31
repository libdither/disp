#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv) {
    int64_t n = argc > 1 ? strtoll(argv[1], NULL, 10) : 0;
    if (n <= 0) { puts("0"); return 0; }
    __int128 t = (__int128)n * (n + 1) * (2 * n + 1) / 6;
    printf("%lld\n", (long long)t);
    return 0;
}
