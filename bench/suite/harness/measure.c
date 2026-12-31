// Standalone low-overhead process measurement helper for bench/suite.
// Direct fork + execvp (no shell), CLOCK_MONOTONIC_RAW, full wait4 rusage
// (page faults + voluntary/involuntary context switches), Linux perf_event_open
// PMU counters with multiplexing coverage reporting, Mytkowicz env padding,
// posix_fadvise cache eviction, process-group timeout watchdog, and
// optional cgroup v2 memory.peak capture.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <limits.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

#ifdef __linux__
#include <linux/perf_event.h>
#include <sys/syscall.h>
#endif

#ifndef CLOCK_MONOTONIC_RAW
#define CLOCK_MONOTONIC_RAW CLOCK_MONOTONIC
#endif

#define MAX_PAD_BYTES (64ULL * 1024ULL * 1024ULL)

static volatile sig_atomic_t g_timed_out = 0;
static volatile pid_t g_child_pgid = 0;

static void on_alarm(int sig) {
    (void)sig;
    g_timed_out = 1;
    pid_t pg = g_child_pgid;
    if (pg > 0) {
        kill(-pg, SIGKILL);
    }
}

static void die_usage(const char *msg) {
    fprintf(stderr, "measure: %s\n", msg);
    fprintf(stderr,
            "usage: measure [--pad N] [--stdin P] [--stdout P] [--stderr P] "
            "[--cwd D] [--fadvise P]... [--pmu] [--pmu-group core4|aux4|core6|ext] "
            "[--pmu-extended] [--timeout SEC] [--cgroup-peak] -- <cmd> [args...]\n");
    exit(2);
}

static void die_errno(const char *what) {
    fprintf(stderr, "measure: %s: %s\n", what, strerror(errno));
    exit(2);
}

static int redirect_fd(int src_fd, int target_fd) {
    if (src_fd == target_fd) {
        int flags = fcntl(target_fd, F_GETFD);
        if (flags < 0) return -1;
        return fcntl(target_fd, F_SETFD, flags & ~FD_CLOEXEC);
    }
    return dup2(src_fd, target_fd) < 0 ? -1 : 0;
}

static void drop_page_cache(const char *path) {
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) return;
    (void)fdatasync(fd);
    (void)posix_fadvise(fd, 0, 0, POSIX_FADV_DONTNEED);
    close(fd);
}

enum {
    PMU_INSTRUCTIONS = 0,
    PMU_CYCLES = 1,
    PMU_BRANCH_INSTRUCTIONS = 2,
    PMU_BRANCH_MISSES = 3,
    PMU_CACHE_REFERENCES = 4,
    PMU_CACHE_MISSES = 5,
    PMU_REF_CYCLES = 6,
    PMU_L1D_LOAD_MISSES = 7,
    PMU_DTLB_LOAD_MISSES = 8,
    PMU_ITLB_LOAD_MISSES = 9,
    PMU_PAGE_FAULTS = 10,
    PMU_CONTEXT_SWITCHES = 11,
    PMU_CPU_MIGRATIONS = 12,
    PMU_COUNT = 13
};

static const bool PMU_IS_HW[PMU_COUNT] = {
    true,  // instructions
    true,  // cycles
    true,  // branch_instructions
    true,  // branch_misses
    true,  // cache_references
    true,  // cache_misses
    true,  // ref_cycles
    true,  // l1d_load_misses
    true,  // dtlb_load_misses
    true,  // itlb_load_misses
    false, // page_faults (SW)
    false, // context_switches (SW)
    false  // cpu_migrations (SW)
};

static const char *const PMU_NAMES[PMU_COUNT] = {
    "instructions",
    "cycles",
    "branch_instructions",
    "branch_misses",
    "cache_references",
    "cache_misses",
    "ref_cycles",
    "l1d_load_misses",
    "dtlb_load_misses",
    "itlb_load_misses",
    "page_faults",
    "context_switches",
    "cpu_migrations"
};

#ifdef __linux__
static long perf_event_open_sys(struct perf_event_attr *hw_event, pid_t pid,
                                int cpu, int group_fd, unsigned long flags) {
    return syscall(__NR_perf_event_open, hw_event, pid, cpu, group_fd, flags);
}

static int open_pmu_counter(pid_t child, uint32_t type, uint64_t config, int *first_err) {
    struct perf_event_attr pe;
    memset(&pe, 0, sizeof(pe));
    pe.type = type;
    pe.size = sizeof(pe);
    pe.config = config;
    pe.disabled = 1;
    pe.inherit = 1;
    pe.exclude_kernel = 1;
    pe.exclude_hv = 1;
    pe.enable_on_exec = 1;
    pe.read_format = PERF_FORMAT_TOTAL_TIME_ENABLED | PERF_FORMAT_TOTAL_TIME_RUNNING;
    errno = 0;
    long fd = perf_event_open_sys(&pe, child, -1, -1, PERF_FLAG_FD_CLOEXEC);
    if (fd < 0) {
        if (first_err && *first_err == 0) {
            *first_err = errno;
        }
        return -1;
    }
    return (int)fd;
}

static bool read_pmu_counter(int fd, uint64_t *out_val, double *out_cov) {
    if (fd < 0) return false;
    (void)ioctl(fd, PERF_EVENT_IOC_DISABLE, 0);
    struct {
        uint64_t value;
        uint64_t time_enabled;
        uint64_t time_running;
    } rf;
    memset(&rf, 0, sizeof(rf));
    ssize_t n = read(fd, &rf, sizeof(rf));
    if (n != (ssize_t)sizeof(rf)) return false;
    if (rf.time_running == 0) {
        return false;
    }
    if (rf.time_enabled > 0 && rf.time_running < rf.time_enabled) {
        double cov = (double)rf.time_running / (double)rf.time_enabled;
        double scaled = (double)rf.value / cov;
        *out_val = (uint64_t)(scaled + 0.5);
        *out_cov = cov;
    } else {
        *out_val = rf.value;
        *out_cov = 1.0;
    }
    return true;
}

static uint64_t hw_cache_cfg(uint64_t cache_id, uint64_t op_id, uint64_t res_id) {
    return cache_id | (op_id << 8) | (res_id << 16);
}
#endif

static bool read_cgroup_v2_peak_kib(uint64_t *out_kib) {
    FILE *f = fopen("/proc/self/cgroup", "r");
    if (!f) return false;
    char line[PATH_MAX + 64];
    char rel[PATH_MAX];
    rel[0] = '\0';
    while (fgets(line, sizeof(line), f)) {
        if (strncmp(line, "0::", 3) == 0) {
            char *p = line + 3;
            size_t len = strlen(p);
            while (len > 0 && (p[len - 1] == '\n' || p[len - 1] == '\r')) {
                p[--len] = '\0';
            }
            if (len < sizeof(rel)) {
                memcpy(rel, p, len + 1);
            }
            break;
        }
    }
    fclose(f);
    if (rel[0] == '\0') return false;

    char peak_path[PATH_MAX + 64];
    int n;
    if (strcmp(rel, "/") == 0) {
        n = snprintf(peak_path, sizeof(peak_path), "/sys/fs/cgroup/memory.peak");
    } else {
        n = snprintf(peak_path, sizeof(peak_path), "/sys/fs/cgroup%s/memory.peak", rel);
    }
    if (n <= 0 || (size_t)n >= sizeof(peak_path)) return false;

    FILE *pf = fopen(peak_path, "r");
    if (!pf) return false;
    unsigned long long bytes = 0;
    bool ok = (fscanf(pf, "%llu", &bytes) == 1);
    fclose(pf);
    if (!ok) return false;
    *out_kib = (uint64_t)(bytes / 1024ULL);
    return true;
}

static void print_u64_or_null(bool valid, uint64_t val) {
    if (valid) {
        printf("%" PRIu64, val);
    } else {
        fputs("null", stdout);
    }
}

static bool parse_u64(const char *s, uint64_t *out) {
    if (!s || *s == '\0' || *s == '-') return false;
    errno = 0;
    char *end = NULL;
    unsigned long long v = strtoull(s, &end, 10);
    if (errno != 0 || end == s || *end != '\0') return false;
    *out = (uint64_t)v;
    return true;
}

static bool parse_nonneg_double(const char *s, double *out) {
    if (!s || *s == '\0') return false;
    errno = 0;
    char *end = NULL;
    double v = strtod(s, &end);
    if (errno != 0 || end == s || *end != '\0' || v < 0.0 || v != v) return false;
    *out = v;
    return true;
}

int main(int argc, char **argv) {
    bool has_pad = false;
    uint64_t pad_bytes = 0;
    const char *stdin_path = "/dev/null";
    const char *stdout_path = "/dev/null";
    const char *stderr_path = "/dev/null";
    const char *cwd_path = NULL;
    bool use_pmu = false;
    bool use_pmu_ext = false;
    // PMU hardware counter group: 0=core4 (non-multiplexed 4-PMC default),
    // 1=aux4 (non-multiplexed partner group), 2=core6 (legacy 6-counter group).
    int pmu_group = 0;
    bool want_cgroup_peak = false;
    double timeout_sec = 0.0;

    const char **fadvise_paths = NULL;
    size_t fadvise_len = 0;
    size_t fadvise_cap = 0;

    int cmd_idx = -1;
    for (int i = 1; i < argc; ++i) {
        const char *arg = argv[i];
        if (strcmp(arg, "--") == 0) {
            cmd_idx = i + 1;
            break;
        } else if (strcmp(arg, "--pad") == 0) {
            if (i + 1 >= argc || !parse_u64(argv[++i], &pad_bytes) || pad_bytes > MAX_PAD_BYTES) {
                die_usage("invalid --pad value");
            }
            has_pad = true;
        } else if (strcmp(arg, "--stdin") == 0) {
            if (i + 1 >= argc) die_usage("missing --stdin path");
            stdin_path = argv[++i];
        } else if (strcmp(arg, "--stdout") == 0) {
            if (i + 1 >= argc) die_usage("missing --stdout path");
            stdout_path = argv[++i];
        } else if (strcmp(arg, "--stderr") == 0) {
            if (i + 1 >= argc) die_usage("missing --stderr path");
            stderr_path = argv[++i];
        } else if (strcmp(arg, "--cwd") == 0) {
            if (i + 1 >= argc) die_usage("missing --cwd path");
            cwd_path = argv[++i];
        } else if (strcmp(arg, "--fadvise") == 0) {
            if (i + 1 >= argc) die_usage("missing --fadvise path");
            if (fadvise_len == fadvise_cap) {
                size_t new_cap = fadvise_cap ? fadvise_cap * 2 : 16;
                const char **tmp = realloc(fadvise_paths, new_cap * sizeof(*tmp));
                if (!tmp) die_errno("realloc");
                fadvise_paths = tmp;
                fadvise_cap = new_cap;
            }
            fadvise_paths[fadvise_len++] = argv[++i];
        } else if (strcmp(arg, "--pmu") == 0) {
            use_pmu = true;
        } else if (strcmp(arg, "--pmu-group") == 0) {
            if (i + 1 >= argc) die_usage("missing --pmu-group value");
            const char *g = argv[++i];
            use_pmu = true;
            if (strcmp(g, "core4") == 0) {
                pmu_group = 0;
                use_pmu_ext = false;
            } else if (strcmp(g, "aux4") == 0) {
                pmu_group = 1;
                use_pmu_ext = false;
            } else if (strcmp(g, "core6") == 0) {
                pmu_group = 2;
                use_pmu_ext = false;
            } else if (strcmp(g, "ext") == 0) {
                pmu_group = 2;
                use_pmu_ext = true;
            } else {
                die_usage("invalid --pmu-group (expected core4, aux4, core6, or ext)");
            }
        } else if (strcmp(arg, "--pmu-extended") == 0) {
            use_pmu = true;
            pmu_group = 2;
            use_pmu_ext = true;
        } else if (strcmp(arg, "--cgroup-peak") == 0) {
            want_cgroup_peak = true;
        } else if (strcmp(arg, "--timeout") == 0) {
            if (i + 1 >= argc || !parse_nonneg_double(argv[++i], &timeout_sec)) {
                die_usage("invalid --timeout value");
            }
        } else {
            die_usage("unknown option before '--'");
        }
    }

    if (cmd_idx < 0 || cmd_idx >= argc) {
        die_usage("missing '-- <cmd> [args...]'");
    }
    char **cmd_argv = &argv[cmd_idx];

    if (has_pad) {
        char *pad_buf = malloc((size_t)pad_bytes + 1);
        if (!pad_buf) die_errno("malloc pad");
        if (pad_bytes > 0) memset(pad_buf, 'A', (size_t)pad_bytes);
        pad_buf[pad_bytes] = '\0';
        if (setenv("BENCH_PAD", pad_buf, 1) != 0) {
            free(pad_buf);
            die_errno("setenv BENCH_PAD");
        }
        free(pad_buf);
    }

    for (size_t i = 0; i < fadvise_len; ++i) {
        drop_page_cache(fadvise_paths[i]);
    }
    free(fadvise_paths);

    int fd_in = open(stdin_path, O_RDONLY | O_CLOEXEC);
    if (fd_in < 0) die_errno("open stdin");

    int fd_out = open(stdout_path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0644);
    if (fd_out < 0) die_errno("open stdout");

    int fd_err;
    bool shared_out_err = (strcmp(stderr_path, stdout_path) == 0 && strcmp(stdout_path, "/dev/null") != 0);
    if (shared_out_err) {
        fd_err = fd_out;
    } else {
        fd_err = open(stderr_path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0644);
        if (fd_err < 0) die_errno("open stderr");
    }

    int ready_pipe[2];
    int go_pipe[2];
    if (pipe2(ready_pipe, O_CLOEXEC) != 0) die_errno("pipe2 ready");
    if (pipe2(go_pipe, O_CLOEXEC) != 0) die_errno("pipe2 go");

    struct sigaction prev_pipe_sa;
    struct sigaction ign_sa;
    memset(&ign_sa, 0, sizeof(ign_sa));
    ign_sa.sa_handler = SIG_IGN;
    sigemptyset(&ign_sa.sa_mask);
    (void)sigaction(SIGPIPE, &ign_sa, &prev_pipe_sa);

    if (timeout_sec > 0.0) {
        struct sigaction alrm_sa;
        memset(&alrm_sa, 0, sizeof(alrm_sa));
        alrm_sa.sa_handler = on_alarm;
        sigemptyset(&alrm_sa.sa_mask);
        alrm_sa.sa_flags = 0; // Do not set SA_RESTART so wait4 returns EINTR.
        if (sigaction(SIGALRM, &alrm_sa, NULL) != 0) die_errno("sigaction SIGALRM");
    }

    pid_t child = fork();
    if (child < 0) die_errno("fork");

    if (child == 0) {
        (void)sigaction(SIGPIPE, &prev_pipe_sa, NULL);
        if (timeout_sec > 0.0) {
            struct sigaction dfl_sa;
            memset(&dfl_sa, 0, sizeof(dfl_sa));
            dfl_sa.sa_handler = SIG_DFL;
            sigemptyset(&dfl_sa.sa_mask);
            (void)sigaction(SIGALRM, &dfl_sa, NULL);
        }

        (void)setpgid(0, 0);

        if (redirect_fd(fd_in, STDIN_FILENO) != 0) _exit(126);
        if (redirect_fd(fd_out, STDOUT_FILENO) != 0) _exit(126);
        if (redirect_fd(fd_err, STDERR_FILENO) != 0) _exit(126);
        if (cwd_path != NULL && chdir(cwd_path) != 0) _exit(126);

        close(ready_pipe[0]);
        close(go_pipe[1]);
        char r = 'R';
        while (write(ready_pipe[1], &r, 1) < 0 && errno == EINTR) {}
        close(ready_pipe[1]);

        char g = 0;
        ssize_t rn;
        do {
            rn = read(go_pipe[0], &g, 1);
        } while (rn < 0 && errno == EINTR);
        close(go_pipe[0]);

        execvp(cmd_argv[0], cmd_argv);
        _exit(errno == ENOENT ? 127 : 126);
    }

    close(ready_pipe[1]);
    close(go_pipe[0]);
    (void)setpgid(child, child);

    char ready_byte = 0;
    ssize_t ready_n;
    do {
        ready_n = read(ready_pipe[0], &ready_byte, 1);
    } while (ready_n < 0 && errno == EINTR);
    close(ready_pipe[0]);

    int pmu_fds[PMU_COUNT];
    for (int k = 0; k < PMU_COUNT; ++k) pmu_fds[k] = -1;
    int hw_first_err = 0;

#ifdef __linux__
    if (use_pmu && ready_n == 1) {
        // 4-PMC non-multiplexed groups fit natively even when NMI watchdog reserves a PMC slot.
        pmu_fds[PMU_INSTRUCTIONS] = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_INSTRUCTIONS, &hw_first_err);
        pmu_fds[PMU_CYCLES]       = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_CPU_CYCLES, &hw_first_err);
        if (pmu_group == 0) {
            pmu_fds[PMU_BRANCH_MISSES] = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_BRANCH_MISSES, &hw_first_err);
            pmu_fds[PMU_CACHE_MISSES]  = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_CACHE_MISSES, &hw_first_err);
        } else if (pmu_group == 1) {
            pmu_fds[PMU_BRANCH_INSTRUCTIONS] = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_BRANCH_INSTRUCTIONS, &hw_first_err);
            pmu_fds[PMU_CACHE_REFERENCES]    = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_CACHE_REFERENCES, &hw_first_err);
        } else {
            pmu_fds[PMU_BRANCH_INSTRUCTIONS] = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_BRANCH_INSTRUCTIONS, &hw_first_err);
            pmu_fds[PMU_BRANCH_MISSES]       = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_BRANCH_MISSES, &hw_first_err);
            pmu_fds[PMU_CACHE_REFERENCES]    = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_CACHE_REFERENCES, &hw_first_err);
            pmu_fds[PMU_CACHE_MISSES]        = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_CACHE_MISSES, &hw_first_err);
        }

        // Optional extended microarch counters (may multiplex on <10-PMC CPUs; coverage reported).
        if (use_pmu_ext) {
            int ext_err = 0;
            pmu_fds[PMU_REF_CYCLES]       = open_pmu_counter(child, PERF_TYPE_HARDWARE, PERF_COUNT_HW_REF_CPU_CYCLES, &ext_err);
            pmu_fds[PMU_L1D_LOAD_MISSES]  = open_pmu_counter(child, PERF_TYPE_HW_CACHE,
                                                             hw_cache_cfg(PERF_COUNT_HW_CACHE_L1D, PERF_COUNT_HW_CACHE_OP_READ, PERF_COUNT_HW_CACHE_RESULT_MISS), &ext_err);
            pmu_fds[PMU_DTLB_LOAD_MISSES] = open_pmu_counter(child, PERF_TYPE_HW_CACHE,
                                                             hw_cache_cfg(PERF_COUNT_HW_CACHE_DTLB, PERF_COUNT_HW_CACHE_OP_READ, PERF_COUNT_HW_CACHE_RESULT_MISS), &ext_err);
            pmu_fds[PMU_ITLB_LOAD_MISSES] = open_pmu_counter(child, PERF_TYPE_HW_CACHE,
                                                             hw_cache_cfg(PERF_COUNT_HW_CACHE_ITLB, PERF_COUNT_HW_CACHE_OP_READ, PERF_COUNT_HW_CACHE_RESULT_MISS), &ext_err);
        }

        // Software counters consume zero HW PMC slots and quantify OS interference.
        int sw_err = 0;
        pmu_fds[PMU_PAGE_FAULTS]      = open_pmu_counter(child, PERF_TYPE_SOFTWARE, PERF_COUNT_SW_PAGE_FAULTS, &sw_err);
        pmu_fds[PMU_CONTEXT_SWITCHES] = open_pmu_counter(child, PERF_TYPE_SOFTWARE, PERF_COUNT_SW_CONTEXT_SWITCHES, &sw_err);
        pmu_fds[PMU_CPU_MIGRATIONS]   = open_pmu_counter(child, PERF_TYPE_SOFTWARE, PERF_COUNT_SW_CPU_MIGRATIONS, &sw_err);
    }
#else
    (void)use_pmu;
    (void)use_pmu_ext;
    (void)pmu_group;
#endif

    g_child_pgid = child;
    g_timed_out = 0;

    if (timeout_sec > 0.0) {
        struct itimerval it;
        memset(&it, 0, sizeof(it));
        long long sec = (long long)timeout_sec;
        long long usec = (long long)((timeout_sec - (double)sec) * 1000000.0 + 0.5);
        if (usec >= 1000000LL) {
            sec += 1;
            usec -= 1000000LL;
        }
        if (sec == 0 && usec == 0) usec = 1;
        it.it_value.tv_sec = (time_t)sec;
        it.it_value.tv_usec = (suseconds_t)usec;
        if (setitimer(ITIMER_REAL, &it, NULL) != 0) die_errno("setitimer");
    }

    struct timespec ts_start, ts_end;
    if (clock_gettime(CLOCK_MONOTONIC_RAW, &ts_start) != 0) die_errno("clock_gettime start");

    char go_byte = 'G';
    while (write(go_pipe[1], &go_byte, 1) < 0 && errno == EINTR) {}
    close(go_pipe[1]);

    int status = 0;
    struct rusage usage;
    memset(&usage, 0, sizeof(usage));
    while (1) {
        pid_t r = wait4(child, &status, 0, &usage);
        if (r == child) break;
        if (r < 0 && errno == EINTR) {
            if (g_timed_out) {
                (void)kill(-child, SIGKILL);
            }
            continue;
        }
        die_errno("wait4");
    }

    if (clock_gettime(CLOCK_MONOTONIC_RAW, &ts_end) != 0) die_errno("clock_gettime end");

    if (timeout_sec > 0.0) {
        struct itimerval zero;
        memset(&zero, 0, sizeof(zero));
        (void)setitimer(ITIMER_REAL, &zero, NULL);
    }
    g_child_pgid = 0;
    bool timed_out = (g_timed_out != 0);
    if (timed_out) {
        (void)kill(-child, SIGKILL);
    }

    bool pmu_ok[PMU_COUNT];
    uint64_t pmu_val[PMU_COUNT];
    double pmu_cov[PMU_COUNT];
    int hw_active = 0;
    double min_hw_cov = 1.0;
    bool have_hw_cov = false;

    for (int k = 0; k < PMU_COUNT; ++k) {
        pmu_ok[k] = false;
        pmu_val[k] = 0;
        pmu_cov[k] = 1.0;
#ifdef __linux__
        if (pmu_fds[k] >= 0) {
            pmu_ok[k] = read_pmu_counter(pmu_fds[k], &pmu_val[k], &pmu_cov[k]);
            close(pmu_fds[k]);
            if (pmu_ok[k] && PMU_IS_HW[k]) {
                hw_active++;
                if (!have_hw_cov || pmu_cov[k] < min_hw_cov) {
                    min_hw_cov = pmu_cov[k];
                    have_hw_cov = true;
                }
            }
        }
#endif
    }

    bool cg_ok = false;
    uint64_t cg_peak_kib = 0;
    if (want_cgroup_peak) {
        cg_ok = read_cgroup_v2_peak_kib(&cg_peak_kib);
    }

    close(fd_in);
    close(fd_out);
    if (!shared_out_err) close(fd_err);

    long long wall_ns =
        (long long)(ts_end.tv_sec - ts_start.tv_sec) * 1000000000LL +
        (long long)(ts_end.tv_nsec - ts_start.tv_nsec);
    if (wall_ns < 0) wall_ns = 0;

    long long cpu_user_us =
        (long long)usage.ru_utime.tv_sec * 1000000LL + (long long)usage.ru_utime.tv_usec;
    long long cpu_sys_us =
        (long long)usage.ru_stime.tv_sec * 1000000LL + (long long)usage.ru_stime.tv_usec;
    long peak_rss_kib = usage.ru_maxrss;

    int exit_code = 1;
    if (WIFEXITED(status)) {
        exit_code = WEXITSTATUS(status);
    } else if (WIFSIGNALED(status)) {
        exit_code = 128 + WTERMSIG(status);
    }

    printf("{\"wall_ns\":%lld,\"cpu_user_us\":%lld,\"cpu_sys_us\":%lld,\"peak_rss_kib\":%ld,"
           "\"min_flt\":%ld,\"maj_flt\":%ld,\"nvcsw\":%ld,\"nivcsw\":%ld,",
           wall_ns, cpu_user_us, cpu_sys_us, peak_rss_kib,
           usage.ru_minflt, usage.ru_majflt, usage.ru_nvcsw, usage.ru_nivcsw);
    if (want_cgroup_peak) {
        fputs("\"cgroup_mem_peak_kib\":", stdout);
        print_u64_or_null(cg_ok, cg_peak_kib);
        fputc(',', stdout);
    }
    printf("\"exit_code\":%d,\"timed_out\":%s,\"pmu\":{",
           exit_code, timed_out ? "true" : "false");
    for (int k = 0; k < PMU_COUNT; ++k) {
        if (k > 0) fputc(',', stdout);
        printf("\"%s\":", PMU_NAMES[k]);
        print_u64_or_null(pmu_ok[k], pmu_val[k]);
    }
    fputs(",\"pmu_min_coverage\":", stdout);
    if (have_hw_cov) {
        printf("%.6f", min_hw_cov);
    } else {
        fputs("null", stdout);
    }
    printf(",\"pmu_hw_active\":%d,\"pmu_errno\":", hw_active);
    if (hw_active == 0 && hw_first_err != 0) {
        printf("%d", hw_first_err);
    } else {
        fputs("null", stdout);
    }
    fputs("}}\n", stdout);
    fflush(stdout);
    return 0;
}
