#include <stdio.h>
#include <stdlib.h>
#include <stdint.h>
int main(int argc, char **argv) {
    int64_t n = argc > 1 ? strtoll(argv[1], NULL, 10) : 0;
    if (n <= 0) { puts("0"); return 0; }
    int64_t s = 0;
    for (int64_t i = 1; i <= n; i++) s += i * i;
    printf("%lld\n", (long long)s);
    return 0;
}
