/* SPDX-License-Identifier: Apache-2.0 */
/* Bounded process supervisor for cold-e2e measurements (Section 3).
 *
 * Owns process creation and reaping:
 *   - clock_gettime(CLOCK_MONOTONIC) for elapsed wall time,
 *   - wait4 for child ru_utime / ru_stime / ru_maxrss,
 *   - dedicated process group (setpgid + killpg) for bounded cleanup,
 *   - file-backed stdout/stderr capture with explicit size limits.
 *
 * Normalizes ru_maxrss to bytes via -DPLATFORM_RSS_KB (Linux, value is KiB)
 * or the default Darwin-bytes convention; the caller records which policy
 * was used. A genuine re-exec retains the PID, so whole-process accounting
 * covers every image.
 *
 * Usage:
 *   bench_supervisor --out DIR --stdout-limit BYTES --stderr-limit BYTES
 *                    --timeout-ms MS -- cmd [args...]
 * Report (JSON, single line on stdout):
 *   wall_ns, user_cpu_ns, system_cpu_ns, peak_rss_bytes,
 *   exit_kind (exit|signal|timeout), exit_code, signal,
 *   stdout_bytes, stderr_bytes, stdout_truncated, stderr_truncated.
 */
#define _POSIX_C_SOURCE 200809L
#define _DEFAULT_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/time.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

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
            "usage: %s --out DIR [--stdout-limit B] [--stderr-limit B] "
            "[--timeout-ms MS] -- cmd [args...]\n",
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

/* Copy at most `limit` bytes from fd to path; report bytes kept + truncated. */
static int capture_fd(int fd, const char *path, long limit,
                      long *kept, int *truncated) {
    int out = open(path, O_WRONLY | O_CREAT | O_TRUNC, 0644);
    if (out < 0) return -1;
    char buf[65536];
    long stored = 0, seen = 0;
    for (;;) {
        ssize_t n = read(fd, buf, sizeof buf);
        if (n == 0) break;
        if (n < 0) {
            if (errno == EINTR) continue;
            close(out);
            return -1;
        }
        seen += n;
        if (stored < limit) {
            long room = limit - stored;
            ssize_t w = write(out, buf, (size_t)(n < room ? n : room));
            if (w < 0) {
                close(out);
                return -1;
            }
            stored += w;
        }
        /* Drain without storing once over the limit. */
    }
    close(out);
    *kept = stored;
    *truncated = (seen > limit);
    return 0;
}

int main(int argc, char **argv) {
    const char *outdir = NULL;
    long stdout_limit = 1048576;      /* 1 MiB default (Section 16) */
    long stderr_limit = 16777216;     /* 16 MiB default */
    long timeout_ms = 30000;          /* 30 s cold default */
    int cmd_at = -1;
    for (int i = 1; i < argc; i++) {
        if (!strcmp(argv[i], "--out") && i + 1 < argc) outdir = argv[++i];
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
    if (!outdir || cmd_at < 0 || cmd_at >= argc) {
        usage(argv[0]);
        return 2;
    }

    char out_path[4096], err_path[4096];
    snprintf(out_path, sizeof out_path, "%s/stdout.bin", outdir);
    snprintf(err_path, sizeof err_path, "%s/stderr.bin", outdir);

    int stdout_pipe[2], stderr_pipe[2];
    if (pipe(stdout_pipe) < 0 || pipe(stderr_pipe) < 0) {
        perror("pipe");
        return 2;
    }

    uint64_t t0 = now_ns();
    pid_t pid = fork();
    if (pid < 0) {
        perror("fork");
        return 2;
    }
    if (pid == 0) {
        /* Child: lead a fresh process group for bounded cleanup. */
        if (setpgid(0, 0) < 0) _exit(127);
        dup2(stdout_pipe[1], STDOUT_FILENO);
        dup2(stderr_pipe[1], STDERR_FILENO);
        close(stdout_pipe[0]);
        close(stdout_pipe[1]);
        close(stderr_pipe[0]);
        close(stderr_pipe[1]);
        execvp(argv[cmd_at], &argv[cmd_at]);
        _exit(127);
    }
    close(stdout_pipe[1]);
    close(stderr_pipe[1]);

    /* Nonblocking deadline loop: reap with wait4, kill the group on expiry. */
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

    long out_kept = 0, err_kept = 0;
    int out_tr = 0, err_tr = 0;
    /* Pipes are drained after the child exits; output beyond the deadline
     * that arrived before SIGKILL is still captured up to the limits. */
    if (capture_fd(stdout_pipe[0], out_path, stdout_limit, &out_kept, &out_tr) < 0)
        fprintf(stderr, "bench_supervisor: stdout capture failed\n");
    if (capture_fd(stderr_pipe[0], err_path, stderr_limit, &err_kept, &err_tr) < 0)
        fprintf(stderr, "bench_supervisor: stderr capture failed\n");
    close(stdout_pipe[0]);
    close(stderr_pipe[0]);
    /* Belt and suspenders: no descendant may survive this supervisor. */
    if (timed_out) killpg(pid, SIGKILL);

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
