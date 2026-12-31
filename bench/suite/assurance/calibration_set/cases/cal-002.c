#define _POSIX_C_SOURCE 200809L
#include <stdio.h>
#include <stdlib.h>
int main(void) {
    char *line = NULL;
    size_t cap = 0;
    ssize_t len;
    while ((len = getline(&line, &cap, stdin)) != -1) {
        while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r')) len--;
        for (ssize_t i = 0; i < len / 2; i++) {
            char t = line[i]; line[i] = line[len - 1 - i]; line[len - 1 - i] = t;
        }
        if (len > 0) fwrite(line, 1, (size_t)len, stdout);
        putchar('\n');
    }
    free(line);
    return 0;
}
