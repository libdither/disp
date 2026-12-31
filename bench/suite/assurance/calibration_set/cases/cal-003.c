#include <stdio.h>
#include <stdlib.h>
int main(void) {
    size_t cap = 4, n = 0;
    long long *arr = malloc(cap * sizeof(long long));
    long long *first = arr;
    long long x;
    while (scanf("%lld", &x) == 1) {
        if (n == cap) {
            cap *= 2;
            arr = realloc(arr, cap * sizeof(long long));
        }
        arr[n++] = x;
    }
    long long sum = 0;
    for (size_t i = 0; i < n; i++) sum += first[i];
    printf("%lld\n", sum);
    free(arr);
    return 0;
}
