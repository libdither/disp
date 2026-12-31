#include <stdio.h>
#include <string.h>
int main(void) {
    char buf[64];
    while (fgets(buf, sizeof(buf), stdin)) {
        size_t n = strlen(buf);
        if (n > 0 && buf[n - 1] == '\n') n--;
        if (n > 0 && buf[n - 1] == '\r') n--;
        for (size_t i = 0; i < n / 2; i++) {
            char t = buf[i]; buf[i] = buf[n - 1 - i]; buf[n - 1 - i] = t;
        }
        buf[n] = '\n';
        buf[n + 1] = '\0';
        fputs(buf, stdout);
    }
    return 0;
}
