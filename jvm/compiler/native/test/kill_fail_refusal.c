/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Kill-failure refusal test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-kill-fail \
 *     jvm/compiler/native/test/kill_fail_refusal.c
 *
 * Run:
 *   /tmp/sup-kill-fail
 *
 * Mechanism: the test compiles the REAL supervisor TU in (only its
 * main renamed, as in output_cap_refusal.c) with kill() redirected
 * by macro to a toggleable fake -- no test seam in the shipped code,
 * no dynamic interposition (which locked-down hosts ignore). The
 * fake fails with EPERM when armed; killpg() is left REAL so the
 * Darwin empty-group tolerance is exercised honestly.
 *
 * Contract (fix 1): cleanup_finish returns nonzero when its gated
 * kill fails, for EVERY caller -- never a success with an optional
 * out-param hiding it.
 *  A. Zombie child (dead, unreaped: reap succeeds, isolating the
 *     kill outcome), exact_ready == 0, fake kill armed EPERM:
 *     rc == -1 with *kill_failed == 1. Pre-fix code swallowed kf and
 *     returned 0 here (reap of a zombie succeeds): the discriminator
 *     is the return value, not the reap.
 *  B. Same setup, fake disarmed: rc == 0 (a successful kill still
 *     succeeds -- the non-regression half).
 *  C. Zombie leader, no grandchildren, exact_ready == 1, all REAL
 *     syscalls: rc == 0 on every host (Linux: empty group reports
 *     0/ESRCH; Darwin: zombie-only group reports EPERM, correctly
 *     tolerated as contained -- a live same-euid member would have
 *     been signalled instead). Pins the tolerance so it cannot
 *     silently widen.
 * No network, owned pids only, alarm(30) watchdog.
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
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

/* Fake-kill arming (touched only by this TU's main flow). */
static int g_fail_kill = 0;

static int fake_kill(pid_t pid, int sig)
{
    (void)pid;
    (void)sig;
    if (g_fail_kill) {
        errno = EPERM;
        return -1;
    }
    return kill(pid, sig);
}

/* Redirect the supervisor TU's kill() call sites to the fake. Only
 * kill: killpg stays real (case C needs the true kernel behavior). */
#define kill fake_kill
#define main supervisor_main_renamed
#include "../supervisor.c"
#undef main
#undef kill

static void nap_ms(long ms)
{
    struct timespec nap;
    memset(&nap, 0, sizeof(nap));
    nap.tv_sec = ms / 1000L;
    nap.tv_nsec = (ms % 1000L) * 1000L * 1000L;
    (void)nanosleep(&nap, NULL);
}

/* Spawn a child that exits immediately; on return it is a zombie
 * (dead, unreaped), so cleanup_finish's reap is guaranteed to
 * succeed and only the kill outcome is under test. */
static pid_t spawn_zombie(void)
{
    pid_t c = fork();

    if (c < 0) {
        perror("fork");
        return -1;
    }
    if (c == 0) {
        _exit(0);
    }
    nap_ms(300);
    return c;
}

/*
 * Spawn a zombie that leads its OWN session (child setsid's, then
 * exits; no grandchildren). killpg(z) then targets exactly that
 * proven-empty group -- never the test's own. Returns -1 on failure.
 */
static pid_t spawn_session_zombie(void)
{
    pid_t c = fork();

    if (c < 0) {
        perror("fork");
        return -1;
    }
    if (c == 0) {
        if (setsid() < 0) {
            _exit(40);
        }
        _exit(0);
    }
    nap_ms(300);
    return c;
}

int main(void)
{
    alarm(30);

    /* Case A: kill fails (EPERM), reap succeeds -> must refuse. */
    {
        pid_t z = spawn_zombie();
        int ws = 0;
        int kf = 0;
        int rc;

        if (z < 0) {
            return 2;
        }
        g_fail_kill = 1;
        rc = cleanup_finish(z, -1, 0, &ws, &kf);
        g_fail_kill = 0;
        if (rc == 0) {
            fprintf(stderr, "kill_fail: FAIL A rc=0 (pre-fix swallow:"
                " kill failed yet cleanup reported success)\n");
            return 1;
        }
        if (!kf) {
            fprintf(stderr, "kill_fail: FAIL A kill_failed=0\n");
            return 1;
        }
        if (!WIFEXITED(ws) || WEXITSTATUS(ws) != 0) {
            fprintf(stderr, "kill_fail: FAIL A child not reaped"
                " exit=0\n");
            return 1;
        }
    }

    /* Case B: kill succeeds -> success (non-regression). */
    {
        pid_t z = spawn_zombie();
        int ws = 0;
        int kf = -1;
        int rc;

        if (z < 0) {
            return 2;
        }
        rc = cleanup_finish(z, -1, 0, &ws, &kf);
        if (rc != 0) {
            fprintf(stderr, "kill_fail: FAIL B rc=%d (want 0)\n", rc);
            return 1;
        }
        if (kf != 0) {
            fprintf(stderr, "kill_fail: FAIL B kill_failed set\n");
            return 1;
        }
        if (!WIFEXITED(ws) || WEXITSTATUS(ws) != 0) {
            fprintf(stderr, "kill_fail: FAIL B child not reaped\n");
            return 1;
        }
    }

    /*
     * Case C: proven-group kill on an empty (zombie-only) session
     * group with all REAL syscalls -> success on every host. The
     * zombie leads its own session, so killpg(z) can only ever touch
     * that proven group.
     */
    {
        pid_t z = spawn_session_zombie();
        int ws = 0;
        int kf = -1;
        int rc;

        if (z < 0) {
            return 2;
        }
        rc = cleanup_finish(z, -1, 1, &ws, &kf);
        if (rc != 0) {
            fprintf(stderr, "kill_fail: FAIL C rc=%d (want 0:"
                " empty proven group must clean up)\n", rc);
            return 1;
        }
        if (!WIFEXITED(ws) || WEXITSTATUS(ws) != 0) {
            fprintf(stderr, "kill_fail: FAIL C child not reaped\n");
            return 1;
        }
    }

    printf("kill_fail: PASS refusal-propagates success-preserved"
        " empty-group-contained\n");
    return 0;
}
