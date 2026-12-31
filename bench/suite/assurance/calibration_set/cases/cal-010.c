#include <stdio.h>
#include <stdlib.h>
int main(int argc, char **argv) {
    int n = argc > 1 ? atoi(argv[1]) : 10;
    long long s = 0;
    for (int i = 1; i <= n; i++) {
        s += i * i;
    }
    printf("%lld\n", s);
    return 0;
}
