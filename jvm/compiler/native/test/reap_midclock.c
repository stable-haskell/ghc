/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Mid-reap clock-failure test for ../supervisor.c.
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-reap-midclock \
 *     jvm/compiler/native/test/reap_midclock.c
 *
 * Run:
 *   /tmp/sup-reap-midclock
 *
 * Mechanism: the REAL supervisor TU is compiled in (main renamed) with
 * clock_gettime() redirected by macro to a countdown fake: the first 4
 * reads report fabricated monotonic time (+100ms each), later reads fail,
 * so the clock dies INSIDE reap_bounded (start read + 3 loop reads
 * succeed, the 4th loop read fails) while the reaped child (sleep 30)
 * stays alive throughout. reap_bounded must then drop to its iteration
 * budget and return -1/ETIMEDOUT in ~2s instead of looping forever on
 * the unenforceable deadline. Pre-fix code never re-checks the clock
 * mid-loop, so it hangs into the alarm(30) watchdog (that hang IS the
 * failure). No network, owned temp dir/pids only.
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
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

static long g_clock_ok_left = 4;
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

#define clock_gettime test_clock_gettime
#define main supervisor_main_renamed
#include "../supervisor.c"
#undef main
#undef clock_gettime

static long long real_now_ms(void)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
}

int main(void)
{
    pid_t child;
    int status = 0;
    int r;
    int err;
    long long t0;
    long long elapsed;
    int wstatus = 0;

    alarm(30);
    child = fork();
    if (child < 0) {
        printf("FAIL reap-midclock: fork failed\n");
        return 1;
    }
    if (child == 0) {
        alarm(0);
        sleep(30);
        _exit(0);
    }
    t0 = real_now_ms();
    errno = 0;
    r = reap_bounded(child, &status);
    err = errno;
    elapsed = real_now_ms() - t0;
    if (r != -1 || err != ETIMEDOUT) {
        printf("FAIL reap-midclock: want -1/ETIMEDOUT, got r=%d errno=%d\n",
            r, err);
        (void)kill(child, SIGKILL);
        (void)waitpid(child, &wstatus, 0);
        return 1;
    }
    if (elapsed < 0 || elapsed >= 15000) {
        printf("FAIL reap-midclock: unbounded wait %lldms\n", elapsed);
        (void)kill(child, SIGKILL);
        (void)waitpid(child, &wstatus, 0);
        return 1;
    }
    /* Cleanup must still reap: no zombie left behind. */
    if (kill(child, SIGKILL) != 0 && errno != ESRCH) {
        printf("FAIL reap-midclock: cleanup kill failed\n");
        return 1;
    }
    {
        pid_t w = waitpid(child, &wstatus, 0);
        if (w != child) {
            printf("FAIL reap-midclock: child not reaped\n");
            return 1;
        }
    }
    printf("PASS reap-midclock: -1/ETIMEDOUT in %lldms, child reaped\n",
        elapsed);
    return 0;
}
