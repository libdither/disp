// One fresh process per sample. File setup and correctness checks are outside the timer.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static void fail(const char *what) {
    perror(what);
    exit(1);
}

static long long micros(struct timeval t) {
    return t.tv_sec * 1000000LL + t.tv_usec;
}

static void build_argv(char *path, const char *arg, char *buf, size_t bufsz, char *out[16]) {
    int n = 0;
    out[n++] = path;
    if (arg && *arg) {
        size_t len = strlen(arg);
        if (len >= bufsz) {
            fprintf(stderr, "arg too long\n");
            exit(2);
        }
        memcpy(buf, arg, len + 1);
        char *p = buf;
        while (*p && n < 15) {
            while (*p == ' ' || *p == '\t') p++;
            if (!*p) break;
            out[n++] = p;
            while (*p && *p != ' ' && *p != '\t') p++;
            if (*p) *p++ = '\0';
        }
    }
    out[n] = NULL;
}

static void sample(char *path, const char *arg, int input, int output, int record) {
    char argbuf[512];
    char *args[16];
    build_argv(path, arg, argbuf, sizeof(argbuf), args);
    if (input >= 0 && lseek(input, 0, SEEK_SET) < 0) fail("rewind");
    struct timespec start, end;
    if (clock_gettime(CLOCK_MONOTONIC, &start)) fail("clock_gettime");
    pid_t pid = vfork();
    if (pid < 0) fail("vfork");
    if (pid == 0) {
        if (input >= 0 && dup2(input, STDIN_FILENO) < 0) _exit(126);
        if (dup2(output, STDOUT_FILENO) < 0) _exit(126);
        execv(path, args);
        _exit(127);
    }
    int status;
    struct rusage usage;
    while (wait4(pid, &status, 0, &usage) < 0)
        if (errno != EINTR) fail("wait4");
    if (clock_gettime(CLOCK_MONOTONIC, &end)) fail("clock_gettime");
    if (!WIFEXITED(status) || WEXITSTATUS(status)) {
        fprintf(stderr, "benchmark failed (wait status %d)\n", status);
        exit(1);
    }
    if (record) {
        long long ns = (end.tv_sec - start.tv_sec) * 1000000000LL + end.tv_nsec - start.tv_nsec;
        printf("%lld %ld %lld\n", ns, usage.ru_maxrss, micros(usage.ru_utime) + micros(usage.ru_stime));
    }
}

int main(int argc, char **argv) {
    // Usage: measure-elf <reps> <warmups> <stdin_path> <argA> <progA> [progB [argB]]
    if (argc < 6 || argc > 8) return 2;
    int reps = atoi(argv[1]), warmups = atoi(argv[2]);
    int input = -1;
    if (*argv[3] && (input = open(argv[3], O_RDONLY | O_CLOEXEC)) < 0) fail("stdin");
    int output = open("/dev/null", O_WRONLY | O_CLOEXEC);
    if (output < 0) fail("stdout");
    const char *argA = argv[4];
    const char *argB = argc == 8 ? argv[7] : argv[4];
    int paired = argc >= 7;
    for (int i = -warmups; i < reps; ++i) {
        int reverse = paired && i % 2 != 0;
        if (!reverse) {
            sample(argv[5], argA, input, output, i >= 0);
            if (paired) sample(argv[6], argB, input, output, i >= 0);
        } else {
            sample(argv[6], argB, input, output, i >= 0);
            sample(argv[5], argA, input, output, i >= 0);
        }
    }
    return 0;
}
