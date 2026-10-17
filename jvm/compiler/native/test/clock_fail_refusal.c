/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Clock-failure refusal test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-clock-fail \
 *     jvm/compiler/native/test/clock_fail_refusal.c
 *
 * Run:
 *   /tmp/sup-clock-fail
 *
 * Mechanism: the test compiles the REAL supervisor TU in (only its
 * main renamed, as in output_cap_refusal.c) with clock_gettime()
 * redirected by macro to a countdown fake -- no test seam in the
 * shipped code, no dynamic interposition (which locked-down hosts
 * ignore). The first N fake calls report fabricated monotonic times
 * (+100ms per call); later calls fail, so now_ms() reports -1 from
 * that point on. Fabrication keeps the test fully deterministic and
 * needs no real-clock fallback.
 *
 * Contract (fix 2): every failed clock read gets a finite
 * clock-independent fallback -- never a disabled deadline/loop.
 *  A. Drain with no EOF and a dead clock: drain_bounded returns -1
 *     (ETIMEDOUT) via the idle-poll budget instead of looping
 *     forever. (Pre-fix code computed end = -1 + bound and never
 *     timed out: this case hanging into the alarm(30) watchdog IS
 *     the failure.)
 *  B. Full supervisor run (renamed main called in a forked child,
 *     real fork/exec of `/bin/sleep 5` inside) with the clock dying
 *     on the 4th read -- i.e. after startup, inside the event loop,
 *     with a 60s deadline pending: exit is SUPERVISOR_EXIT_ERROR
 *     (126), stderr is EXACTLY the single line
 *     "supervisor: monotonic clock failed; deadline unenforceable",
 *     and elapsed time is under 4500ms. Pre-fix code compared the
 *     failed read (-1) against the deadline and looped on, reporting
 *     the tool's own exit after ~5s as if supervision had held.
 * No network, owned temp dir/fds/pids only, alarm(30) watchdog.
 */
#if !defined(_XOPEN_SOURCE) || (_XOPEN_SOURCE < 700)
#undef _XOPEN_SOURCE
#define _XOPEN_SOURCE 700
#endif
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif
#include "../supervisor.h"

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

/* Fake-clock state: successful reads remaining. Fabricated time
 * starts at a fixed base and advances 100ms per read (monotonic by
 * construction, fully deterministic). */
static long g_clock_ok_left = 0;
static long long g_clock_tick = 0;

static int test_clock_gettime(clockid_t clk_id, struct timespec *tp)
{
    (void)clk_id;
    if (tp == NULL) {
        errno = EINVAL;
        return -1;
    }
    if (g_clock_ok_left <= 0) {
        errno = ENOSYS;
        return -1;
    }
    g_clock_ok_left--;
    g_clock_tick += 100;
    tp->tv_sec = (time_t)((1000000LL + g_clock_tick) / 1000LL);
    tp->tv_nsec = (long)((1000000LL + g_clock_tick) % 1000LL)
        * 1000000L;
    return 0;
}

/* Redirect the supervisor TU's clock reads to the fake. */
#define clock_gettime test_clock_gettime
#define main supervisor_main_renamed
#include "../supervisor.c"
#undef main
#undef clock_gettime

/* From here on, clock_gettime is the real one again. */

static long long test_now_ms(void)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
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

/* Read a whole small file; *out malloc'd, *len set. 0 on success. */
static int read_all(const char *path, char **out, size_t *len)
{
    FILE *f = fopen(path, "rb");
    long size;
    char *buf;
    size_t n;

    if (f == NULL) {
        return -1;
    }
    if (fseek(f, 0, SEEK_END) != 0) {
        (void)fclose(f);
        return -1;
    }
    size = ftell(f);
    if (size < 0 || size > 65536) {
        (void)fclose(f);
        return -1;
    }
    if (fseek(f, 0, SEEK_SET) != 0) {
        (void)fclose(f);
        return -1;
    }
    buf = malloc((size_t)size + 1);
    if (buf == NULL) {
        (void)fclose(f);
        return -1;
    }
    n = fread(buf, 1, (size_t)size, f);
    (void)fclose(f);
    buf[n] = '\0';
    *out = buf;
    *len = n;
    return 0;
}

/* Case A: no-EOF drain under a dead clock terminates. */
static int case_drain_no_clock(void)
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
        return 2;
    }
    if (write(fds[1], &r, 1) != 1) {
        fprintf(stderr, "clock_fail: FAIL drain setup write\n");
        (void)close(fds[0]);
        (void)close(fds[1]);
        return 2;
    }
    /* fds[1] stays open: R readable, EOF never arrives; the clock is
     * dead (0 reads left), so only the idle-poll budget can end it. */
    g_clock_ok_left = 0;
    errno = 0;
    rc = drain_bounded(fds[0], head, sizeof(head), &head_len, &total,
        400);
    err = errno;
    g_clock_ok_left = 0;
    (void)close(fds[0]);
    (void)close(fds[1]);
    if (rc != -1 || err != ETIMEDOUT) {
        fprintf(stderr, "clock_fail: FAIL drain rc=%d errno=%d"
            " (want -1 ETIMEDOUT)\n", rc, err);
        return 1;
    }
    if (total != 1 || head_len != 1) {
        fprintf(stderr, "clock_fail: FAIL drain count unproven\n");
        return 1;
    }
    return 0;
}

/* Case B: full supervised run with the clock dying mid-loop. */
static int case_main_no_clock(const char *dir)
{
    char errpath[1088];
    char *errout = NULL;
    size_t errlen = 0;
    int ctl[2];
    pid_t p;
    int status;
    long long t0;
    long long dt;
    static const char want_err[] = "supervisor: monotonic clock failed;"
        " deadline unenforceable\n";
    /* argv for the renamed supervisor main (tool: /bin/sleep 5,
     * deadline 60s: must never fire, the clock dies first). */
    char *args[] = {
        (char *)"supervisor",
        (char *)"--timeout-ms", (char *)"60000",
        (char *)"--cpu-seconds", (char *)"0",
        (char *)"--",
        (char *)"/bin/sleep", (char *)"5",
        NULL
    };

    if (join_checked(errpath, sizeof(errpath), dir, "/stderr.txt")
        != 0) {
        fprintf(stderr, "clock_fail: err path too long\n");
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
    /* ctl[1] stays open in the parent: control stdin never EOFs, so
     * only the (unenforceable) deadline and the dying clock matter.
     * The clock survives startup + two loop reads, then dies. */
    g_clock_ok_left = 3;
    g_clock_tick = 0;
    t0 = test_now_ms();
    p = fork();
    if (p < 0) {
        perror("fork");
        return 2;
    }
    if (p == 0) {
        int fd = open(errpath, O_WRONLY | O_CREAT | O_TRUNC, 0600);
        int rc;
        if (fd < 0) {
            perror("open errpath");
            _exit(127);
        }
        if (dup2(fd, STDERR_FILENO) < 0) {
            perror("dup2 err");
            _exit(127);
        }
        (void)close(fd);
        rc = supervisor_main_renamed(8, args);
        _exit(rc);
    }
    while (waitpid(p, &status, 0) < 0) {
        if (errno != EINTR) {
            perror("waitpid");
            return 2;
        }
    }
    dt = test_now_ms() - t0;
    (void)close(ctl[1]);
    g_clock_ok_left = 0;
    if (!WIFEXITED(status)
        || WEXITSTATUS(status) != SUPERVISOR_EXIT_ERROR) {
        fprintf(stderr, "clock_fail: FAIL exit=%d elapsed=%lldms"
            " (want %d)\n", WIFEXITED(status) ? WEXITSTATUS(status)
            : -1, dt, SUPERVISOR_EXIT_ERROR);
        return 1;
    }
    if (dt < 0 || dt > 4500) {
        fprintf(stderr, "clock_fail: FAIL elapsed=%lldms"
            " (a ~5000ms run is the disabled-deadline behavior)\n",
            dt);
        return 1;
    }
    if (read_all(errpath, &errout, &errlen) != 0) {
        fprintf(stderr, "clock_fail: FAIL cannot read stderr\n");
        return 2;
    }
    if (errlen != sizeof(want_err) - 1
        || memcmp(errout, want_err, errlen) != 0) {
        fprintf(stderr, "clock_fail: FAIL stderr not the exact refusal"
            " (got %lu bytes: %s)\n", (unsigned long)errlen, errout);
        free(errout);
        return 1;
    }
    free(errout);
    printf("clock_fail: PASS exit=126 elapsed=%lldms exact-refusal\n",
        dt);
    return 0;
}

int main(void)
{
    char dir[1024] = "/tmp/sup-cf-XXXXXX";
    int r;

    {
        const char *t = getenv("TMPDIR");
        if (t != NULL && t[0] != '\0') {
            if (join_checked(dir, sizeof(dir), t, "/sup-cf-XXXXXX")
                != 0) {
                fprintf(stderr, "clock_fail: TMPDIR too long;"
                    " using /tmp\n");
                memcpy(dir, "/tmp/sup-cf-XXXXXX",
                    sizeof("/tmp/sup-cf-XXXXXX"));
            }
        }
    }
    if (mkdtemp(dir) == NULL) {
        perror("mkdtemp");
        return 2;
    }
    alarm(30);
    r = case_drain_no_clock();
    if (r != 0) {
        return r;
    }
    return case_main_no_clock(dir);
}
