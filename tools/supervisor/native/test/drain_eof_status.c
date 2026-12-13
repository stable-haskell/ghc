/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Drain EOF-status unit test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-drain-eof \
 *     jvm/compiler/native/test/drain_eof_status.c
 *
 * Run:
 *   /tmp/sup-drain-eof
 * (The no-clock regime -- dead monotonic clock with no EOF -- is
 * covered by clock_fail_refusal.c case A, which redirects
 * clock_gettime to a countdown fake in-process.)
 *
 * Contract: drain_bounded returns an EXPLICIT EOF status -- 0 with
 * the byte count only on observed EOF, -1 (errno ETIMEDOUT, EFBIG,
 * EIO, EINVAL) whenever EOF was not proven. A bare count returned
 * alike on timeout/error/EOF let callers accept one R byte as READY
 * proof without proof the writer exited. Cases:
 *  1. eof_one: [R]+EOF -> rc 0, total 1, head [R].
 *  2. eof_empty: immediate EOF -> rc 0, total 0.
 *  3. no_eof_timeout: [R] with the write end held open -> rc -1,
 *     errno ETIMEDOUT (the count 1 is reported but UNPROVEN; the
 *     discriminator is the nonzero return, not the count).
 *  4. invalid_fd: closed fd (poll POLLNVAL) -> rc -1, never 0.
 *     (An rc of 0 here would conflate a dead fd with clean EOF.)
 *  5. null_args: NULL out-params -> rc -1, errno EINVAL.
 *  6. over_cap: writer streams DRAIN_CAP+64 bytes without EOF ->
 *     rc -1, errno EFBIG (refuse, never truncate).
 * No network, owned fds only, alarm(60) watchdog.
 */
/* Feature visibility for the combined TU: the included supervisor.c
 * pins _POSIX_C_SOURCE, which alone would hide nothing used here,
 * but keep the stanza identical to output_cap_refusal.c. */
#if !defined(_XOPEN_SOURCE) || (_XOPEN_SOURCE < 700)
#undef _XOPEN_SOURCE
#define _XOPEN_SOURCE 700
#endif
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif
#include "../supervisor.h"

/* Compile the real supervisor TU in: only its main is renamed so
 * drain_bounded under test is the shipped definition. */
#define main supervisor_main_renamed
#include "../supervisor.c"
#undef main

#include <errno.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

static int fails = 0;

#define CHECK(cond) do { \
        if (!(cond)) { \
            fprintf(stderr, "drain_eof: FAIL %s (line %d)\n", \
                #cond, __LINE__); \
            fails++; \
        } \
    } while (0)

static void case_eof_one(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 99;
    unsigned long long total = 99;
    unsigned char r = (unsigned char)SUPERVISOR_READY_BYTE;
    ssize_t w;
    int rc;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    w = write(fds[1], &r, 1);
    (void)close(fds[1]);
    if (w != 1) {
        fprintf(stderr, "drain_eof: FAIL setup write\n");
        (void)close(fds[0]);
        fails++;
        return;
    }
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        2000);
    (void)close(fds[0]);
    CHECK(rc == 0);
    CHECK(total == 1);
    CHECK(head_len == 1);
    CHECK(head[0] == (unsigned char)SUPERVISOR_READY_BYTE);
}

static void case_eof_empty(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 99;
    unsigned long long total = 99;
    int rc;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    (void)close(fds[1]);
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        2000);
    (void)close(fds[0]);
    CHECK(rc == 0);
    CHECK(total == 0);
    CHECK(head_len == 0);
}

static void case_no_eof_timeout(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 0;
    unsigned long long total = 0;
    unsigned char r = (unsigned char)SUPERVISOR_READY_BYTE;
    int rc;
    int err = 0;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    if (write(fds[1], &r, 1) != 1) {
        fprintf(stderr, "drain_eof: FAIL setup write\n");
        (void)close(fds[0]);
        (void)close(fds[1]);
        fails++;
        return;
    }
    /* fds[1] stays open: R is readable but EOF never arrives. */
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        400);
    err = errno;
    (void)close(fds[0]);
    (void)close(fds[1]);
    CHECK(rc == -1);
    CHECK(err == ETIMEDOUT);
    CHECK(total == 1);
    CHECK(head_len == 1);
}

static void case_invalid_fd(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 0;
    unsigned long long total = 0;
    int rc;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    (void)close(fds[0]);
    (void)close(fds[1]);
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        2000);
    CHECK(rc == -1);
}

static void case_null_args(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 0;
    unsigned long long total = 0;
    int rc;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    errno = 0;
    rc = drain_bounded(fds[0], NULL, sizeof(head), &head_len, &total,
        2000);
    CHECK(rc == -1);
    CHECK(errno == EINVAL);
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), NULL, &total, 2000);
    CHECK(rc == -1);
    CHECK(errno == EINVAL);
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, NULL,
        2000);
    CHECK(rc == -1);
    CHECK(errno == EINVAL);
    (void)close(fds[0]);
    (void)close(fds[1]);
}

static void case_over_cap(void)
{
    int fds[2];
    unsigned char head[16];
    size_t head_len = 0;
    unsigned long long total = 0;
    unsigned long long want;
    pid_t w;
    int rc;
    int err = 0;
    int status;

    if (pipe(fds) != 0) {
        perror("pipe");
        fails++;
        return;
    }
    want = (unsigned long long)DRAIN_CAP_BYTES + 64ULL;
    w = fork();
    if (w < 0) {
        perror("fork");
        (void)close(fds[0]);
        (void)close(fds[1]);
        fails++;
        return;
    }
    if (w == 0) {
        /* Writer: stream past the cap, then hold the pipe open with
         * no EOF (sleep) so only the refusal can terminate the
         * drain. _exit codes are internal; the parent kills us. */
        unsigned long long sent = 0;
        unsigned char buf[4096];
        (void)close(fds[0]);
        memset(buf, 0x41, sizeof(buf));
        while (sent < want) {
            unsigned long long left = want - sent;
            size_t chunk =
                left < sizeof(buf) ? (size_t)left : sizeof(buf);
            ssize_t n = write(fds[1], buf, chunk);
            if (n < 0) {
                if (errno == EINTR) {
                    continue;
                }
                _exit(10);
            }
            sent += (unsigned long long)n;
        }
        (void)sleep(30);
        _exit(0);
    }
    (void)close(fds[1]);
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        15000);
    err = errno;
    (void)close(fds[0]);
    CHECK(rc == -1);
    CHECK(err == EFBIG);
    (void)kill(w, SIGKILL);
    while (waitpid(w, &status, 0) < 0) {
        if (errno != EINTR) {
            break;
        }
    }
}

int main(void)
{
    alarm(60);
    case_eof_one();
    case_eof_empty();
    case_no_eof_timeout();
    case_invalid_fd();
    case_null_args();
    case_over_cap();
    if (fails != 0) {
        fprintf(stderr, "drain_eof: FAIL %d checks\n", fails);
        return 1;
    }
    printf("drain_eof: PASS eof/explicit-status/refusal exact\n");
    return 0;
}
