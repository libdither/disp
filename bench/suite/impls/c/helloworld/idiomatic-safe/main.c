#include <stdio.h>

int main(void) {
    static const char msg[] = "Hello world!\n";
    if (fwrite(msg, 1, sizeof(msg) - 1, stdout) != sizeof(msg) - 1) {
        return 1;
    }
    return 0;
}
