/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Pre-READY-kill gating unit test for ../supervisor.c (Goal 0028).
 *
 * Build:
 *   cc -std=c11 -Wall -Wextra -Werror -o /tmp/sup-preready-kill \
 *     jvm/compiler/native/test/preready_kill.c
 *
 * Run:
 *   /tmp/sup-preready-kill
 *
 * Contract: cleanup_finish kills the session GROUP only under EXACT
 * READY proof (exact_ready != 0); with exact_ready == 0 (pre-READY:
 * absent or unproven handshake) it signals at most the direct child
 * pid and a PGID is never invented. Each case builds a real session
 * group -- group leader plus a `sleep 30` grandchild in the same
 * group -- and calls the REAL cleanup_finish from the shipped TU:
 *  A. exact_ready == 0: leader reaped by SIGKILL, grandchild SURVIVES
 *     (kill(gc, 0) == 0 proves no group kill landed); the test then
 *     kills and censuses the survivor itself.
 *  B. exact_ready != 0: leader AND grandchild die (both ESRCH under a
 *     10s bound); the proven-group kill covered the grandchild.
 * Both cases assert rc == 0 (the gated kill succeeded here), so this
 * test also pins the non-regression half of the kill-failure fix: a
 * successful kill still returns success. The failure half (kill
 * failure -> nonzero return -> 126) cannot be induced on owned pids
 * without risking signals to recycled groups, so it is covered at
 * the black-box level by kill_fail_refusal.c instead.
 * No network, owned fds/pids only, alarm(60) watchdog. Orphaned
 * grandchildren are reparented to init and killed by the test, so no
 * residue survives either case.
 */
#if !defined(_XOPEN_SOURCE) || (_XOPEN_SOURCE < 700)
#undef _XOPEN_SOURCE
#define _XOPEN_SOURCE 700
#endif
#if defined(__APPLE__) && !defined(_DARWIN_C_SOURCE)
#define _DARWIN_C_SOURCE 1
#endif
#include "../supervisor.h"

/* The real supervisor TU: only its main is renamed so cleanup_finish
 * under test is the shipped definition. */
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
#include <time.h>
#include <unistd.h>

static long long test_now_ms(void)
{
    struct timespec ts;
    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
}

static void nap_ms(long ms)
{
    struct timespec nap;
    memset(&nap, 0, sizeof(nap));
    nap.tv_sec = ms / 1000L;
    nap.tv_nsec = (ms % 1000L) * 1000L * 1000L;
    (void)nanosleep(&nap, NULL);
}

/* Spawn a session group: leader (returned) + `sleep 30` grandchild
 * (reported via gc_out). The leader idles in pause() until signalled.
 * Returns 0 on success. */
static int spawn_group(pid_t *leader_out, pid_t *gc_out)
{
    int rep[2];
    pid_t leader;

    if (pipe(rep) != 0) {
        perror("pipe");
        return -1;
    }
    leader = fork();
    if (leader < 0) {
        perror("fork");
        (void)close(rep[0]);
        (void)close(rep[1]);
        return -1;
    }
    if (leader == 0) {
        pid_t gc;
        (void)close(rep[0]);
        if (setsid() < 0) {
            _exit(40);
        }
        gc = fork();
        if (gc < 0) {
            _exit(41);
        }
        if (gc == 0) {
            pid_t me = getpid();
            char *p = (char *)&me;
            size_t left = sizeof(me);
            /* Report the grandchild pid, then drop the pipe so the
             * parent's read terminates even though the leader still
             * holds the write end. */
            while (left > 0) {
                ssize_t n = write(rep[1], p, left);
                if (n < 0) {
                    if (errno == EINTR) {
                        continue;
                    }
                    _exit(42);
                }
                p += n;
                left -= (size_t)n;
            }
            if (set_cloexec(rep[1]) != 0) {
                _exit(43);
            }
            execl("/bin/sleep", "sleep", "30", (char *)NULL);
            _exit(44);
        }
        for (;;) {
            (void)pause();
        }
    }
    (void)close(rep[1]);
    {
        char *p = (char *)gc_out;
        size_t left = sizeof(*gc_out);
        while (left > 0) {
            ssize_t n = read(rep[0], p, left);
            if (n < 0) {
                if (errno == EINTR) {
                    continue;
                }
                perror("read gc pid");
                (void)close(rep[0]);
                return -1;
            }
            if (n == 0) {
                fprintf(stderr, "preready: report pipe EOF early\n");
                (void)close(rep[0]);
                return -1;
            }
            p += n;
            left -= (size_t)n;
        }
    }
    (void)close(rep[0]);
    if (*gc_out <= 0) {
        fprintf(stderr, "preready: bad gc pid\n");
        return -1;
    }
    *leader_out = leader;
    nap_ms(300);
    return 0;
}

static int probe_alive(pid_t pid)
{
    if (kill(pid, 0) == 0) {
        return 1;
    }
    return errno != ESRCH;
}

/* want_alive != 0: single probe, 0 when alive. want_alive == 0: wait
 * up to 10s for ESRCH, 0 when dead. -1 otherwise. */
static int await_state(pid_t pid, int want_alive)
{
    long long end = test_now_ms() + 10000;

    for (;;) {
        int alive = probe_alive(pid);
        if (want_alive) {
            return alive ? 0 : -1;
        }
        if (!alive) {
            return 0;
        }
        if (test_now_ms() >= end) {
            return -1;
        }
        nap_ms(20);
    }
}

int main(void)
{
    alarm(60);

    /* Case A: pre-READY (exact_ready == 0) kills the direct pid
     * only; the grandchild must survive. */
    {
        pid_t leader = -1;
        pid_t gc = -1;
        int ws = 0;
        int rc;

        if (spawn_group(&leader, &gc) != 0) {
            fprintf(stderr, "preready: FAIL setup A\n");
            return 2;
        }
        rc = cleanup_finish(leader, -1, 0, &ws, NULL);
        if (rc != 0) {
            fprintf(stderr, "preready: FAIL A rc=%d (want 0)\n", rc);
            (void)kill(gc, SIGKILL);
            return 1;
        }
        if (!WIFSIGNALED(ws) || WTERMSIG(ws) != SIGKILL) {
            fprintf(stderr, "preready: FAIL A leader not SIGKILLed\n");
            (void)kill(gc, SIGKILL);
            return 1;
        }
        if (await_state(gc, 1) != 0) {
            fprintf(stderr, "preready: FAIL A grandchild dead:"
                " group kill without READY proof\n");
            return 1;
        }
        /* The survivor is ours to clean up (reparented to init;
         * cannot waitpid it, so census by ESRCH). */
        if (kill(gc, SIGKILL) != 0 && errno != ESRCH) {
            fprintf(stderr, "preready: FAIL A cleanup kill\n");
            return 1;
        }
        if (await_state(gc, 0) != 0) {
            fprintf(stderr, "preready: FAIL A survivor lingers\n");
            return 1;
        }
    }

    /* Case B: EXACT READY proof kills the proven group: the
     * grandchild must die with the leader. */
    {
        pid_t leader = -1;
        pid_t gc = -1;
        int ws = 0;
        int rc;

        if (spawn_group(&leader, &gc) != 0) {
            fprintf(stderr, "preready: FAIL setup B\n");
            return 2;
        }
        rc = cleanup_finish(leader, -1, 1, &ws, NULL);
        if (rc != 0) {
            fprintf(stderr, "preready: FAIL B rc=%d (want 0)\n", rc);
            (void)kill(gc, SIGKILL);
            return 1;
        }
        if (!WIFSIGNALED(ws) || WTERMSIG(ws) != SIGKILL) {
            fprintf(stderr, "preready: FAIL B leader not SIGKILLed\n");
            (void)kill(gc, SIGKILL);
            return 1;
        }
        if (await_state(gc, 0) != 0) {
            fprintf(stderr, "preready: FAIL B grandchild survives:"
                " proven-group kill missed\n");
            (void)kill(gc, SIGKILL);
            return 1;
        }
    }

    printf("preready: PASS direct-only-without-proof,"
        " group-kill-with-proof\n");
    return 0;
}
