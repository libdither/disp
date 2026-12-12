// One fresh process per sample. File setup and correctness checks are outside the timer.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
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

static void sample(char *path, char *arg, int input, int output, int record) {
    char *const args[] = {path, *arg ? arg : NULL, NULL};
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
    if (argc != 6 && argc != 7) return 2;
    int reps = atoi(argv[1]), warmups = atoi(argv[2]);
    int input = -1;
    if (*argv[3] && (input = open(argv[3], O_RDONLY | O_CLOEXEC)) < 0) fail("stdin");
    int output = open("/dev/null", O_WRONLY | O_CLOEXEC);
    if (output < 0) fail("stdout");
    for (int i = -warmups; i < reps; ++i) {
        int reverse = argc == 7 && i % 2 != 0;
        sample(argv[5 + reverse], argv[4], input, output, i >= 0);
        if (argc == 7) sample(argv[6 - reverse], argv[4], input, output, i >= 0);
    }
    return 0;
}
