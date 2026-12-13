/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Output-cap refusal test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-output-cap \
 *     jvm/compiler/native/test/output_cap_refusal.c
 *
 * Run (NOT run by the author: source-only slice):
 *   SUPERVISOR_BIN=/path/to/supervisor /tmp/sup-output-cap
 *
 * Contract, two halves:
 * (a) Tool stdout/stderr pass through tool-only: the supervisor never
 *     captures them, so 16MiB+1 bytes of tool output (just above the
 *     16MiB/stream scripts/procgroup.py precedent) must arrive
 *     byte-exact with the tool's exit code propagated, never silently
 *     clipped. This proves PASSTHROUGH only; it is not the refusal.
 * (b) The only stream the supervisor itself drains (the READY status
 *     pipe) REFUSES past its cap instead of truncating. That path is
 *     unreachable from outside by design (CLOEXEC, so no tool can
 *     write to it), so half (b) is asserted exactly here as unit
 *     checks against the REAL drain_would_refuse predicate and the
 *     REAL DRAIN_CAP_BYTES constant, compiled in from
 *     ../supervisor.c with only its main renamed: boundary-exact at
 *     cap-1/cap/cap+1 plus wraparound-hostile ULLONG values. A
 *     byte-count run could never exercise this path and is not
 *     presented as doing so.
 * No network, owned temp dir only, alarm(60) watchdog.
 */
/* Feature visibility for the combined TU: the included supervisor.c
 * pins _POSIX_C_SOURCE, which alone would hide mkdtemp on some
 * libcs; _XOPEN_SOURCE 700 + _DARWIN_C_SOURCE keep it visible. */
#if !defined(_XOPEN_SOURCE) || (_XOPEN_SOURCE < 700)
#undef _XOPEN_SOURCE
#define _XOPEN_SOURCE 700
#endif
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif
#include "../supervisor.h"

/* Compile the real supervisor TU in for half (b): only its main is
 * renamed so every static under test is the shipped definition. */
#define main supervisor_main_renamed
#include "../supervisor.c"
#undef main

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

/* 16MiB + 1: just above the Java-side per-stream precedent. */
#define WANT_BYTES 16777217L

/* Exact refusal assertions on the shipped predicate (half (b)). */
static int check_refusal(void)
{
    int fails = 0;

#define CHECK(cond) do { \
        if (!(cond)) { \
            fprintf(stderr, "output_cap: FAIL refusal %s\n", #cond); \
            fails++; \
        } \
    } while (0)

    CHECK(DRAIN_CAP_BYTES == 1048576UL);
    CHECK(drain_would_refuse(0, 0) == 0);
    CHECK(drain_would_refuse(0, 1) == 0);
    CHECK(drain_would_refuse(0, DRAIN_CAP_BYTES) == 0);
    CHECK(drain_would_refuse(0, DRAIN_CAP_BYTES + 1) != 0);
    CHECK(drain_would_refuse(DRAIN_CAP_BYTES - 1, 1) == 0);
    CHECK(drain_would_refuse(DRAIN_CAP_BYTES - 1, 2) != 0);
    CHECK(drain_would_refuse(DRAIN_CAP_BYTES, 0) == 0);
    CHECK(drain_would_refuse(DRAIN_CAP_BYTES, 1) != 0);
    CHECK(drain_would_refuse(DRAIN_CAP_BYTES + 1, 0) != 0);
    CHECK(drain_would_refuse(18446744073709551615UL, 0) != 0);
    CHECK(drain_would_refuse(18446744073709551615UL,
        18446744073709551615UL) != 0);
    CHECK(drain_would_refuse(1, 18446744073709551615UL) != 0);

#undef CHECK
    return fails;
}

static int join_checked(char *out, size_t cap, const char *a,
    const char *b)
{
    int n = snprintf(out, cap, "%s%s", a, b);

    if (n < 0 || (size_t)n >= cap) {
        return -1;
    }
    return 0;
}

int main(int argc, char *argv[])
{
    const char *sup = getenv("SUPERVISOR_BIN");
    char dir[1024] = "/tmp/sup-oc-XXXXXX";
    char outpath[1088];
    char cmd[128];
    int ctl[2];
    pid_t p;
    int status;
    long total = 0;

    if (argc > 1 && argv[1] != NULL && argv[1][0] != '\0') {
        sup = argv[1];
    }
    if (sup == NULL) {
        fprintf(stderr, "output_cap: set SUPERVISOR_BIN or pass argv[1]\n");
        return 2;
    }
    /* Half (b) first: exact, no subprocess needed. */
    if (check_refusal() != 0) {
        return 1;
    }
    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            if (join_checked(dir, sizeof(dir), t, "/sup-oc-XXXXXX")
                != 0) {
                fprintf(stderr, "output_cap: TMPDIR too long;"
                    " using /tmp\n");
                memcpy(dir, "/tmp/sup-oc-XXXXXX",
                    sizeof("/tmp/sup-oc-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    alarm(60);
    if (join_checked(outpath, sizeof(outpath), dir, "/out.bin") != 0) {
        fprintf(stderr, "output_cap: out path too long\n");
        return 2;
    }
    /* Deterministic zeros: byte-exactness reduces to an exact count. */
    if (snprintf(cmd, sizeof(cmd), "head -c %ld /dev/zero", WANT_BYTES)
        >= (int)sizeof(cmd)) {
        fprintf(stderr, "output_cap: command too long\n");
        return 2;
    }
    if (pipe(ctl) != 0) {
        perror("pipe");
        return 2;
    }
    if (dup2(ctl[0], STDIN_FILENO) < 0) {
        perror("dup2");
        return 2;
    }
    (void)close(ctl[0]);
    p = fork();
    if (p < 0) {
        perror("fork");
        return 2;
    }
    if (p == 0) {
        int fd = open(outpath, O_WRONLY | O_CREAT | O_TRUNC, 0600);
        if (fd < 0) {
            perror("open");
            _exit(127);
        }
        if (dup2(fd, STDOUT_FILENO) < 0) {
            perror("dup2 out");
            _exit(127);
        }
        (void)close(fd);
        execl(sup, sup, "--timeout-ms", "45000", "--cpu-seconds", "0",
            "--", "/bin/sh", "-c", cmd, (char *)NULL);
        perror("execl supervisor");
        _exit(127);
    }
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            perror("waitpid");
            return 2;
        }
    }
    (void)close(ctl[1]);
    if (!WIFEXITED(status) || WEXITSTATUS(status) != 0) {
        fprintf(stderr, "output_cap: FAIL supervisor status=%d (want 0)\n",
            WIFEXITED(status) ? WEXITSTATUS(status) : -1);
        return 1;
    }
    {
        FILE *f = fopen(outpath, "rb");
        unsigned char buf[65536];
        size_t n;
        if (f == NULL) {
            perror("fopen out");
            return 2;
        }
        while ((n = fread(buf, 1, sizeof(buf), f)) > 0) {
            size_t k;
            for (k = 0; k < n; k++) {
                if (buf[k] != 0) {
                    fprintf(stderr, "output_cap: FAIL corrupt byte\n");
                    (void)fclose(f);
                    return 1;
                }
            }
            total += (long)n;
        }
        (void)fclose(f);
    }
    if (total != WANT_BYTES) {
        fprintf(stderr, "output_cap: FAIL bytes=%ld (want %ld:"
            " silent clip forbidden)\n", total, WANT_BYTES);
        return 1;
    }
    printf("output_cap: PASS bytes=%ld exact passthrough;"
        " refusal predicate exact\n", total);
    return 0;
}
