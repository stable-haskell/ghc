/* SPDX-License-Identifier: Apache-2.0 */
/* Bounded process supervisor for cold-e2e measurements (Section 3).
 *
 * Owns process creation and reaping:
 *   - clock_gettime(CLOCK_MONOTONIC) for elapsed wall time,
 *   - wait4 for child ru_utime / ru_stime / ru_maxrss,
 *   - dedicated process group (setpgid + killpg) for bounded cleanup,
 *   - file-backed stdout/stderr capture with explicit size limits.
 *
 * The child writes directly to the output files (open + dup2): no
 * un-drained pipe sits between the child and the reap loop, so a child
 * that writes more than 64 KiB can never deadlock the supervisor.
 * After reaping, killpg is issued unconditionally so no lingering
 * grandchild survives even a clean child exit. The byte-capture bound is
 * enforced on the files (truncate + truncated flag).
 *
 * Normalizes ru_maxrss to bytes via -DPLATFORM_RSS_KB (Linux, value is KiB)
 * or the default Darwin-bytes convention; the caller records which policy
 * was used. A genuine re-exec retains the PID, so whole-process accounting
 * covers every image.
 *
 * Usage:
 *   bench_supervisor --out DIR [--stdout-file PATH] [--stderr-file PATH]
 *                    [--stdout-limit BYTES] [--stderr-limit BYTES]
 *                    [--timeout-ms MS] -- cmd [args...]
 * Report (JSON, single line on stdout):
 *   wall_ns, user_cpu_ns, system_cpu_ns, peak_rss_bytes,
 *   exit_kind (exit|signal|timeout), exit_code, signal,
 *   stdout_bytes, stderr_bytes, stdout_truncated, stderr_truncated.
 */
#ifdef __APPLE__
/* wait4 and ru_maxrss need the full Darwin C level, which a strict
 * _POSIX_C_SOURCE definition would hide. */
#define _DARWIN_C_SOURCE 1
#else
#define _POSIX_C_SOURCE 200809L
#define _DEFAULT_SOURCE
#endif
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static volatile sig_atomic_t g_child_pgid = 0;

static void forward_fatal_signal(int sig) {
    pid_t pg = (pid_t)g_child_pgid;
    if (pg > 0) {
        (void)kill(-pg, SIGKILL);
    }
    signal(sig, SIG_DFL);
    raise(sig);
}

static uint64_t now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static uint64_t tv_to_ns(struct timeval tv) {
    return (uint64_t)tv.tv_sec * 1000000000u + (uint64_t)tv.tv_usec * 1000u;
}

static void usage(const char *prog) {
    fprintf(stderr,
            "usage: %s --out DIR [--stdout-file PATH] [--stderr-file PATH]\n"
            "                  [--stdout-limit B] [--stderr-limit B]\n"
            "                  [--timeout-ms MS] -- cmd [args...]\n",
            prog);
}

static long parse_long(const char *s) {
    char *end = NULL;
    long v = strtol(s, &end, 10);
    if (end == s || *end != '\0' || v < 0) {
        fprintf(stderr, "bench_supervisor: bad numeric argument: %s\n", s);
        exit(2);
    }
    return v;
}

/* Enforce the byte-capture bound on a finished output file. */
static int bound_file(const char *path, long limit, long *kept, int *truncated) {
    struct stat st;
    if (stat(path, &st) < 0) {
        *kept = 0;
        *truncated = 0;
        return -1;
    }
    if ((long)st.st_size > limit) {
        if (truncate(path, (off_t)limit) < 0) return -1;
        *kept = limit;
        *truncated = 1;
    } else {
        *kept = (long)st.st_size;
        *truncated = 0;
    }
    return 0;
}

int main(int argc, char **argv) {
    const char *outdir = NULL;
    const char *stdout_path_arg = NULL;
    const char *stderr_path_arg = NULL;
    long stdout_limit = 1048576;      /* 1 MiB default (Section 16) */
    long stderr_limit = 16777216;     /* 16 MiB default */
    long timeout_ms = 30000;          /* 30 s cold default */
    int cmd_at = -1;
    for (int i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "--out") && i + 1 < argc) outdir = argv[++i];
        else if (!strcmp(argv[i], "--stdout-file") && i + 1 < argc)
            stdout_path_arg = argv[++i];
        else if (!strcmp(argv[i], "--stderr-file") && i + 1 < argc)
            stderr_path_arg = argv[++i];
        else if (!strcmp(argv[i], "--stdout-limit") && i + 1 < argc)
            stdout_limit = parse_long(argv[++i]);
        else if (!strcmp(argv[i], "--stderr-limit") && i + 1 < argc)
            stderr_limit = parse_long(argv[++i]);
        else if (!strcmp(argv[i], "--timeout-ms") && i + 1 < argc)
            timeout_ms = parse_long(argv[++i]);
        else if (!strcmp(argv[i], "--")) {
            cmd_at = i + 1;
            break;
        } else {
            usage(argv[0]);
            return 2;
        }
    }
    if (cmd_at < 0 || cmd_at >= argc) {
        usage(argv[0]);
        return 2;
    }
    if (outdir) {
        /* Best effort: the Python harness normally passes an existing dir. */
        (void)mkdir(outdir, 0700);
    }
    char out_path[4096], err_path[4096];
    if (stdout_path_arg) {
        snprintf(out_path, sizeof out_path, "%s", stdout_path_arg);
    } else if (outdir) {
        snprintf(out_path, sizeof out_path, "%s/stdout.bin", outdir);
    } else {
        usage(argv[0]);
        return 2;
    }
    if (stderr_path_arg) {
        snprintf(err_path, sizeof err_path, "%s", stderr_path_arg);
    } else if (outdir) {
        snprintf(err_path, sizeof err_path, "%s/stderr.bin", outdir);
    } else {
        usage(argv[0]);
        return 2;
    }

    /* Child output goes straight to the files: no pipe, no drain race. */
    int out_fd = open(out_path, O_WRONLY | O_CREAT | O_TRUNC, 0600);
    if (out_fd < 0) {
        perror("bench_supervisor: open stdout file");
        return 2;
    }
    int err_fd = open(err_path, O_WRONLY | O_CREAT | O_TRUNC, 0600);
    if (err_fd < 0) {
        perror("bench_supervisor: open stderr file");
        close(out_fd);
        return 2;
    }

    pid_t orig_ppid = getppid();
    uint64_t t0 = now_ns();
    pid_t pid = fork();
    if (pid < 0) {
        perror("fork");
        close(out_fd);
        close(err_fd);
        return 2;
    }
    if (pid == 0) {
        /* Child: lead a fresh process group for bounded cleanup. */
        if (setpgid(0, 0) < 0) _exit(127);
        if (dup2(out_fd, STDOUT_FILENO) < 0) _exit(127);
        if (dup2(err_fd, STDERR_FILENO) < 0) _exit(127);
        close(out_fd);
        close(err_fd);
        execvp(argv[cmd_at], &argv[cmd_at]);
        _exit(127);
    }
    /* Ensure child group is created even before parent checks, and wire
     * signal forwarding so outer SIGTERM/SIGINT/SIGHUP kills never orphan the
     * child's separate process group (e.g. outer campaign timeout). */
    (void)setpgid(pid, pid);
    g_child_pgid = pid;
    signal(SIGTERM, forward_fatal_signal);
    signal(SIGINT, forward_fatal_signal);
    signal(SIGHUP, forward_fatal_signal);
    close(out_fd);
    close(err_fd);

    /* Reap with wait4; kill the group on deadline expiry. */
    int status = 0;
    struct rusage ru;
    memset(&ru, 0, sizeof ru);
    int reaped = 0;
    int timed_out = 0;
    uint64_t deadline = t0 + (uint64_t)timeout_ms * 1000000u;
    pid_t w;
    while (!reaped) {
        w = wait4(pid, &status, WNOHANG, &ru);
        if (w == pid) {
            reaped = 1;
            break;
        }
        if (w < 0 && errno != EINTR) break;
        if (getppid() != orig_ppid) {
            /* Outer runner died (SIGTERM/SIGKILL): killpg immediately so no
             * PPID=1 child orphan can keep spinning. */
            killpg(pid, SIGKILL);
            do {
                w = wait4(pid, &status, 0, &ru);
            } while (w < 0 && errno == EINTR);
            return 143;
        }
        if (now_ns() >= deadline) {
            timed_out = 1;
            killpg(pid, SIGKILL);
            /* Synchronous reap after the kill. */
            do {
                w = wait4(pid, &status, 0, &ru);
            } while (w < 0 && errno == EINTR);
            reaped = (w == pid);
            break;
        }
        struct timespec nap = {.tv_sec = 0, .tv_nsec = 5000000};
        nanosleep(&nap, NULL);
    }
    uint64_t t1 = now_ns();

    /* No descendant may survive this supervisor, even on a clean exit. */
    g_child_pgid = 0;
    killpg(pid, SIGKILL);

    long out_kept = 0, err_kept = 0;
    int out_tr = 0, err_tr = 0;
    if (bound_file(out_path, stdout_limit, &out_kept, &out_tr) < 0)
        fprintf(stderr, "bench_supervisor: stdout bound failed\n");
    if (bound_file(err_path, stderr_limit, &err_kept, &err_tr) < 0)
        fprintf(stderr, "bench_supervisor: stderr bound failed\n");

#ifdef PLATFORM_RSS_KB
    long rss_bytes = (long)ru.ru_maxrss * 1024L;
#else
    long rss_bytes = (long)ru.ru_maxrss; /* Darwin reports bytes */
#endif
    const char *kind = "exit";
    long code = 0, sig = 0;
    if (timed_out) {
        kind = "timeout";
    } else if (WIFEXITED(status)) {
        kind = "exit";
        code = WEXITSTATUS(status);
    } else if (WIFSIGNALED(status)) {
        kind = "signal";
        sig = WTERMSIG(status);
    }
    printf("{\"wall_ns\":%llu,\"user_cpu_ns\":%llu,\"system_cpu_ns\":%llu,"
           "\"peak_rss_bytes\":%ld,\"exit_kind\":\"%s\",\"exit_code\":%ld,"
           "\"signal\":%ld,\"stdout_bytes\":%ld,\"stderr_bytes\":%ld,"
           "\"stdout_truncated\":%s,\"stderr_truncated\":%s}\n",
           (unsigned long long)(t1 - t0), (unsigned long long)tv_to_ns(ru.ru_utime),
           (unsigned long long)tv_to_ns(ru.ru_stime), rss_bytes, kind, code, sig,
           out_kept, err_kept, out_tr ? "true" : "false", err_tr ? "true" : "false");
    return 0;
}
