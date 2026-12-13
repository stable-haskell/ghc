/* SPDX-License-Identifier: Apache-2.0 */
/*
 * ghcjvm compiler supervisor (Goal 0028, adopted compiler-owned seam).
 *
 * The integrator launches THIS program (ProcessBuilder-equivalent launch
 * is integrator-owned Java side); this C program IS the supervisor
 * process itself: it forks the tool. There is no FFM fork, no JNI, no
 * Unsafe, no private JVM API, and no Java-side numeric group kill
 * anywhere on this path.
 *
 * Usage:
 *   supervisor --timeout-ms N --cpu-seconds M -- ABSOLUTE_TOOL ARGS...
 *
 * Protocol (no deviations):
 * - The status pipe is created BEFORE fork and is CLOEXEC on both
 *   ends. The tool's stdin is /dev/null (opened in the child, dup2'd
 *   onto fd 0): no unwritten pipe is ever handed to the tool, so a
 *   tool read on stdin sees EOF instead of blocking forever. The tool
 *   inherits neither the control stdin (supervisor fd 0) nor the READY
 *   fd; supervisor fd 0 is the control channel and its EOF cancels.
 * - Child: close status read end, setsid, dup2 /dev/null onto fd 0,
 *   optionally setrlimit RLIMIT_CPU (per-process only, never
 *   aggregated), write exactly byte 0x52 (retry EINTR only; any write
 *   failure exits WITHOUT exec), exec the absolute tool path with the
 *   status write end still open (CLOEXEC closes it on success). Only
 *   when execv returns (failure), append byte 0x45, close the write
 *   end, and _exit(127): [0x52] proves the tool started, [0x52, 0x45]
 *   proves exec failed and nothing ran.
 * - Parent: close the status write end immediately. On terminal
 *   waitid(WNOWAIT) observation (zeroed siginfo + exact child pid +
 *   terminal CLD_EXITED/CLD_KILLED/CLD_DUMPED code) drain the status
 *   pipe to EOF. EXACTLY the single 0x52 byte is the READY proof that
 *   gates the group kill: ONLY with that proof, while the child pid
 *   remains unreaped/reserved, kill the proven child PGID (== child
 *   pid, proven by the child's own setsid, never by getpgid: zombie
 *   getpgid returns ESRCH on the qualified host and getpgid of a
 *   reaped pid risks signalling a recycled, unrelated group), then
 *   waitpid-reap under a bound. Absent or invalid proof kills at most
 *   the direct still-owned child pid; a PGID is never invented.
 * - Startup-cancel path (deadline, control-stdin EOF, or SIGTERM/SIGINT
 *   to the supervisor before/while starting): kill the direct child pid
 *   first, then WNOWAIT observe, drain, kill the group ONLY with EXACT
 *   READY proof (terminal observation plus exactly [0x52]), reap.
 * - There is exactly ONE cleanup path (cleanup_finish): gated kill
 *   (group iff EXACT READY proof, else direct pid only), bounded reap,
 *   close of the owned status fd. Every post-fork exit routes through
 *   it. A failed gated kill (non-ESRCH) fails cleanup_finish itself
 *   (never an ignorable out-param), so EVERY caller REFUSES (exit 126)
 *   even when the tool status looks clean: no 124/125 "contained"
 *   claim without proven containment.
 * - Cleanup runs BEFORE diagnostics on every path: supervisor stderr
 *   is shared with the tool (inherited fds), so a blocking-stderr
 *   diagnostic emitted before kill/reap could stall containment when
 *   the pipe is full. Diagnostics are bounded best-effort (poll-gated,
 *   deadline-dropped, flags never changed) and never precede cleanup.
 * - SIGCHLD autoreap is disabled by omission: SIGCHLD stays SIG_DFL,
 *   SA_NOCLDWAIT is never set, and this process is the sole reaper.
 *   Signal handlers only set async-signal-safe sig_atomic_t flags.
 * - The event loop is a bounded monotonic (CLOCK_MONOTONIC) poll. Raw
 *   signal-status diagnostics (si_code/si_status, actual status
 *   preserved) go to supervisor stderr only; tool stdout/stderr pass
 *   through tool-only (inherited fds, never captured, never truncated).
 * - Status-pipe drain is bounded with refusal: beyond DRAIN_CAP bytes
 *   the supervisor REFUSES (exit 126), never truncates, following the
 *   scripts/procgroup.py 16MiB/stream refuse-not-truncate precedent
 *   (smaller cap here because the protocol payload is at most two
 *   bytes; anything more is already a violation). The drain reports
 *   an explicit EOF status: a count WITHOUT observed EOF (timeout,
 *   error, over-cap) is unproven and never accepted as READY proof,
 *   so the group kill stays gated on terminal observation plus an
 *   EOF-terminated exactly-[0x52] drain while the child pid is still
 *   unreaped. The drain bound is clock-independent (idle-poll budget
 *   when the monotonic clock is broken), as are the cancel-path
 *   observe/reap waits: a failed clock read can never disable a bound
 *   or a deadline (a mid-run clock failure refuses instead).
 *
 * Explicit documented limits (not handled, by design):
 * - A tool descendant that calls setsid() itself escapes the group
 *   kill (escaped-setsid): killpg reaches the proven session group
 *   only. Such tools must not be supervised, or the integrator must
 *   bound them out of band.
 * - SIGKILL to the supervisor itself cannot run cleanup: the tool
 *   group may survive. The Java owner must treat supervisor-SIGKILL
 *   as uncontained and re-establish containment itself.
 *
 * Exit codes: see supervisor.h (124 timeout, 125 cancelled,
 * 126 supervisor/launch/protocol error, tool exit N -> N, tool
 * signal S -> 128+S). Tool stdout/stderr are untouched.
 *
 * Curated C11 like jvm/rts/native/posix_signal.c: no VLAs, no Annex K,
 * no threads.h; every pointer argument NULL-checked.
 */
#if !defined(_POSIX_C_SOURCE) || (_POSIX_C_SOURCE < 200809L)
#undef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif

#include "supervisor.h"

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <poll.h>
#include <signal.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>

/* Poll slice: keeps signal/deadline latency bounded without spinning. */
#define POLL_SLICE_MS 100
/* Bounded reap/drain reserve, mirroring CLEANUP_TIMEOUT = 2.0 in
 * scripts/procgroup.py. */
#define REAP_BOUND_MS 2000
/* Status-pipe drain refusal cap (refuse, never truncate). */
#define DRAIN_CAP_BYTES 1048576UL
/* Small stack buffer for control-stdin discards and pipe reads. */
#define IO_BUF_BYTES 4096
/* Diagnostic write budget: diagnostics are best-effort and must never
 * stall containment, so each message is dropped past this deadline. */
#define DIAG_BOUND_MS 500

static volatile sig_atomic_t g_cancel_signal = 0;

static void on_cancel_signal(int sig)
{
    (void)sig;
    g_cancel_signal = 1;
}

static long long now_ms(void)
{
    struct timespec ts;

    if (clock_gettime(CLOCK_MONOTONIC, &ts) != 0) {
        return -1;
    }
    return (long long)ts.tv_sec * 1000LL + (long long)ts.tv_nsec / 1000000LL;
}

/*
 * Bounded best-effort diagnostic writer. Supervisor stderr is shared
 * with the tool (inherited fds), so its blocking flags are NEVER
 * changed here. Instead every write is gated by poll(POLLOUT) under
 * DIAG_BOUND_MS; past the deadline the remainder is dropped. Callers
 * still run cleanup BEFORE any diagnostic, so a full pipe can delay
 * only the message, never kill/reap. Residual TOCTOU note: poll
 * reporting writable does not guarantee the following small write
 * cannot block if a concurrent tool write fills the pipe in between;
 * messages are therefore kept tiny (see diag_fmt) and cleanup-first
 * ordering bounds the consequence to a delayed exit, not containment.
 */
static void diag_write(const char *text)
{
    size_t left;
    const char *p;
    long long start = now_ms();
    long long end = (start < 0) ? -1 : start + DIAG_BOUND_MS;

    if (text == NULL) {
        return;
    }
    left = strlen(text);
    p = text;
    while (left > 0) {
        struct pollfd pfd;
        long long wait_ms;
        int pr;
        ssize_t w;

        if (end >= 0) {
            long long now = now_ms();
            if (now < 0 || now >= end) {
                return;
            }
            wait_ms = end - now;
            if (wait_ms > DIAG_BOUND_MS) {
                wait_ms = DIAG_BOUND_MS;
            }
        } else {
            /* No monotonic clock: single immediate attempt only. */
            wait_ms = 0;
        }
        memset(&pfd, 0, sizeof(pfd));
        pfd.fd = STDERR_FILENO;
        pfd.events = POLLOUT;
        pr = poll(&pfd, 1, (int)wait_ms);
        if (pr < 0) {
            if (errno == EINTR) {
                continue;
            }
            return;
        }
        if (pr == 0) {
            return;
        }
        if ((pfd.revents & POLLOUT) == 0) {
            return;
        }
        w = write(STDERR_FILENO, p, left);
        if (w < 0) {
            if (errno == EINTR) {
                continue;
            }
            return;
        }
        if (w == 0) {
            return;
        }
        p += w;
        left -= (size_t)w;
    }
}

static void diag_fmt(const char *what, long long a, long long b)
{
    char buf[256];

    if (what == NULL) {
        return;
    }
    snprintf(buf, sizeof(buf), "supervisor: %s %lld %lld\n", what, a, b);
    diag_write(buf);
}

/*
 * Refusal predicate (pure, unit-tested): nonzero when accepting n more
 * bytes on top of total would exceed DRAIN_CAP_BYTES. Written without
 * total+n so no wraparound can hide an over-cap drain.
 */
static int drain_would_refuse(unsigned long long total, unsigned long long n)
{
    if (total > DRAIN_CAP_BYTES) {
        return 1;
    }
    return n > DRAIN_CAP_BYTES - total;
}

/* Strict non-negative decimal parse: no spaces, no signs, no trailing
 * garbage, no overflow. Returns 0 on success. */
static int parse_nonneg(const char *text, long long *out)
{
    long long acc = 0;
    size_t i;

    if (text == NULL || out == NULL || text[0] == '\0') {
        return -1;
    }
    for (i = 0; text[i] != '\0'; i++) {
        if (text[i] < '0' || text[i] > '9') {
            return -1;
        }
        if (acc > (9223372036854775807LL - (text[i] - '0')) / 10LL) {
            return -1;
        }
        acc = acc * 10LL + (long long)(text[i] - '0');
    }
    *out = acc;
    return 0;
}

static int set_cloexec(int fd)
{
    int flags = fcntl(fd, F_GETFD);
    if (flags < 0) {
        return -1;
    }
    if (fcntl(fd, F_SETFD, flags | FD_CLOEXEC) < 0) {
        return -1;
    }
    return 0;
}

/* Child-side: write exactly the READY byte. Only EINTR is retried;
 * any other outcome reports failure so the caller exits WITHOUT exec. */
static int write_ready(int fd)
{
    unsigned char byte = (unsigned char)SUPERVISOR_READY_BYTE;

    for (;;) {
        ssize_t w = write(fd, &byte, 1);
        if (w == 1) {
            return 0;
        }
        if (w < 0 && errno == EINTR) {
            continue;
        }
        return -1;
    }
}

/*
 * Child-side: append the exec-failure byte after execv returns. Best
 * effort (a bounded pipe always has room for one byte here); the
 * caller closes the fd and _exits either way so EOF still terminates
 * the parent drain.
 */
static void write_exec_failed(int fd)
{
    unsigned char byte = (unsigned char)SUPERVISOR_EXEC_FAILED_BYTE;

    for (;;) {
        ssize_t w = write(fd, &byte, 1);
        if (w == 1) {
            return;
        }
        if (w < 0 && errno == EINTR) {
            continue;
        }
        return;
    }
}

/*
 * Observe terminal state WITHOUT reaping. Returns 1 with *info filled
 * when the exact child pid is terminal (CLD_EXITED/CLD_KILLED/
 * CLD_DUMPED), 0 when not yet terminal, -1 on unexpected error.
 * The siginfo is zeroed before every call so a zero si_pid means
 * "no state change" rather than stale data.
 */
static int observe_terminal(pid_t child, siginfo_t *info)
{
    if (info == NULL) {
        return -1;
    }
    memset(info, 0, sizeof(*info));
    if (waitid(P_PID, (id_t)child, info, WEXITED | WNOHANG | WNOWAIT) != 0) {
        if (errno == EINTR) {
            return 0;
        }
        return -1;
    }
    if (info->si_pid == 0) {
        return 0;
    }
    if (info->si_pid != child) {
        return -1;
    }
    if (info->si_code != CLD_EXITED && info->si_code != CLD_KILLED
        && info->si_code != CLD_DUMPED) {
        return 0;
    }
    return 1;
}

/* Bounded reap of the direct child. Returns 0 reaped with *status, -1
 * on failure/timeout (never hangs: ETIMEDOUT past REAP_BOUND_MS, or
 * past an equivalent iteration budget when the monotonic clock itself
 * is broken so the clock-failure path still reaps instead of leaving
 * a zombie). */
static int reap_bounded(pid_t child, int *status)
{
    long long start = now_ms();
    long long end = (start < 0) ? -1 : start + REAP_BOUND_MS;
    unsigned long iters = 0;
    struct timespec nap;

    if (status == NULL) {
        return -1;
    }
    memset(&nap, 0, sizeof(nap));
    nap.tv_nsec = 10L * 1000L * 1000L;
    for (;;) {
        pid_t r = waitpid(child, status, WNOHANG);
        if (r == child) {
            return 0;
        }
        if (r < 0) {
            if (errno == EINTR) {
                continue;
            }
            return -1;
        }
        if (end >= 0) {
            long long now = now_ms();
            if (now < 0) {
                /* Clock broke mid-reap: drop to the iteration budget
                 * instead of looping forever on an unenforceable
                 * deadline (same fallback as drain_bounded). */
                end = -1;
            } else if (now >= end) {
                errno = ETIMEDOUT;
                return -1;
            }
        }
        if (end < 0 && ++iters >= 200UL) {
            /* ~2s at 10ms/nap with no clock to measure by. */
            errno = ETIMEDOUT;
            return -1;
        }
        (void)nanosleep(&nap, NULL);
    }
}

/*
 * Drain fd to EOF under a monotonic bound. Keeps the first bytes only
 * for diagnostics; the exact total goes to *total_out. Refuses past
 * DRAIN_CAP_BYTES (errno EFBIG) instead of truncating.
 *
 * Returns 0 with *total_out set ONLY on EOF: the count is then
 * EOF-terminated proof the writer is gone. Returns -1 (errno
 * ETIMEDOUT, EFBIG, EIO, or the underlying error) when EOF was NOT
 * observed: the count in *total_out is then unproven and callers must
 * reject it, never accept it as READY proof. Returning a bare count
 * alike on timeout/error/EOF let callers accept one R byte as READY
 * proof without proof the writer exited.
 *
 * Clock-independent: when the monotonic clock is broken the bound is
 * enforced by counting idle (timed-out) polls -- each poll times out
 * on its own without any clock -- so a missing EOF still terminates
 * instead of draining forever. Data-carrying iterations never consume
 * the idle budget.
 */
static int drain_bounded(int fd, unsigned char *head, size_t head_cap,
    size_t *head_len, unsigned long long *total_out, long long bound_ms)
{
    unsigned long long total = 0;
    long long start = now_ms();
    long long end = (start < 0) ? -1 : start + bound_ms;
    unsigned long max_idle;
    unsigned long idle = 0;
    struct pollfd pfd;

    if (head == NULL || head_len == NULL || total_out == NULL) {
        errno = EINVAL;
        return -1;
    }
    *head_len = 0;
    *total_out = 0;
    max_idle = (bound_ms < 0) ? 8UL
        : (unsigned long)(bound_ms / POLL_SLICE_MS) + 8UL;
    memset(&pfd, 0, sizeof(pfd));
    pfd.fd = fd;
    pfd.events = POLLIN;
    for (;;) {
        unsigned char buf[IO_BUF_BYTES];
        ssize_t n;
        int pr;

        if (end >= 0) {
            long long now = now_ms();
            if (now < 0) {
                /* Clock broke mid-drain: finish under the idle
                 * budget instead of disabling the bound. Only
                 * idle (no-progress) iterations consume it, so a
                 * large but flowing drain is never cut short. */
                end = -1;
            } else if (now >= end) {
                errno = ETIMEDOUT;
                *total_out = total;
                return -1;
            }
        }
        pr = poll(&pfd, 1, POLL_SLICE_MS);
        if (pr < 0) {
            if (errno == EINTR) {
                continue;
            }
            *total_out = total;
            return -1;
        }
        if (pr == 0) {
            if (end < 0 && ++idle > max_idle) {
                errno = ETIMEDOUT;
                *total_out = total;
                return -1;
            }
            continue;
        }
        if ((pfd.revents & (POLLERR | POLLNVAL)) != 0) {
            *total_out = total;
            errno = EIO;
            return -1;
        }
        if ((pfd.revents & (POLLIN | POLLHUP)) == 0) {
            if (end < 0 && ++idle > max_idle) {
                errno = ETIMEDOUT;
                *total_out = total;
                return -1;
            }
            continue;
        }
        n = read(fd, buf, sizeof(buf));
        if (n == 0) {
            *total_out = total;
            return 0;
        }
        if (n < 0) {
            if (errno == EINTR) {
                continue;
            }
            if (errno == EAGAIN || errno == EWOULDBLOCK) {
                if (end < 0 && ++idle > max_idle) {
                    errno = ETIMEDOUT;
                    *total_out = total;
                    return -1;
                }
                continue;
            }
            *total_out = total;
            return -1;
        }
        if (drain_would_refuse(total, (unsigned long long)n)) {
            errno = EFBIG;
            *total_out = total;
            return -1;
        }
        if (*head_len < head_cap) {
            size_t room = head_cap - *head_len;
            size_t take = (size_t)n < room ? (size_t)n : room;
            memcpy(head + *head_len, buf, take);
            *head_len += take;
        }
        total += (unsigned long long)n;
    }
}

static void close_quiet(int fd)
{
    if (fd >= 0) {
        int saved = errno;
        (void)close(fd);
        errno = saved;
    }
}

/*
 * THE one cleanup path for every post-fork exit. exact_ready is
 * nonzero ONLY with EXACT READY proof (drained exactly [0x52]) while
 * the child pid is still unreaped/reserved: only then is killpg(child)
 * issued, the group being == child pid by the child's own setsid.
 * With absent/invalid proof only the direct still-owned child pid is
 * signalled; a PGID is never invented, so a recycled group can never
 * be hit. Bounded reap follows in all cases; the owned status fd is
 * closed. *wstatus carries the reaped status on success.
 *
 * Returns 0 with *wstatus filled when reaped AND the gated kill
 * succeeded (or met ESRCH: group already empty being the expected
 * alternative, not an error). Returns -1 when the reap failed/timed
 * out OR when the gated kill itself failed with an errno other than
 * ESRCH. Kill failure is never swallowed into a success return: every
 * caller refuses on a nonzero return, so passing NULL for kill_failed
 * (as the cancel path does) cannot hide a containment failure behind
 * a clean 124/125. *kill_failed (when non-NULL) still reports the
 * kill outcome for honest diagnostics.
 */
static int cleanup_finish(pid_t child, int status_fd, int exact_ready,
    int *wstatus, int *kill_failed)
{
    int kf = 0;

    if (wstatus == NULL) {
        return -1;
    }
    if (exact_ready) {
        /*
         * Proven-group kill. 0 and ESRCH both mean contained (signal
         * delivered, or group already empty). On Darwin an EPERM here
         * ALSO means contained and must not refuse: while the child
         * pid is still unreaped/reserved, killpg reports EPERM when
         * the session group holds no live signallable member (only
         * the zombie leader), because every member is our own
         * same-euid descendant and a live one would have been
         * signalled (return 0). Probed Oct 2026: zombie-led group
         * with no live members -> EPERM; same group with a live
         * grandchild -> 0; reaped pid -> ESRCH. Without this, every
         * clean tool exit with no surviving grandchildren would
         * falsely refuse on Darwin. This acceptance rests on the
         * restricted transitive precondition in main (setuid/setgid
         * tool bits refuse pre-fork; callers bind the pinned tool and
         * environment): without it EPERM could hide a live
         * unsignallable member and must not certify containment.
         * Linux keeps strict refusal: there
         * the empty group reports 0/ESRCH, so EPERM stays a real
         * failure. The DIRECT pid kill below keeps strict refusal on
         * every host: kill() on an owned live-or-zombie child never
         * reports EPERM, so any failure there is genuinely alarming.
         */
        if (child <= 1) {
            kf = 1;
        } else if (kill(-child, SIGKILL) != 0) {
            int e = errno;
            if (e != ESRCH
#if defined(__APPLE__)
                && e != EPERM
#endif
                ) {
                kf = 1;
            }
        }
    } else {
        if (kill(child, SIGKILL) != 0 && errno != ESRCH) {
            kf = 1;
        }
    }
    if (kill_failed != NULL) {
        *kill_failed = kf;
    }
    if (reap_bounded(child, wstatus) != 0) {
        close_quiet(status_fd);
        return -1;
    }
    close_quiet(status_fd);
    if (kf) {
        return -1;
    }
    return 0;
}

static void usage(void)
{
    diag_write("usage: supervisor --timeout-ms N --cpu-seconds M"
        " -- ABSOLUTE_TOOL ARGS...\n");
}

int main(int argc, char *argv[])
{
    long long timeout_ms = -1;
    long long cpu_seconds = -1;
    char **tool_argv = NULL;
    int status_pipe[2] = { -1, -1 };
    pid_t child = -1;
    struct sigaction sa;
    int seen_timeout = 0;
    int seen_stdin = 0;
    int i;

    /* Required argv shape: both flags, then "--", then the tool. */
    for (i = 1; i < argc; i++) {
        if (strcmp(argv[i], "--") == 0) {
            tool_argv = &argv[i + 1];
            break;
        }
        if (strcmp(argv[i], "--timeout-ms") == 0 && i + 1 < argc
            && timeout_ms < 0) {
            if (parse_nonneg(argv[i + 1], &timeout_ms) != 0) {
                usage();
                return SUPERVISOR_EXIT_ERROR;
            }
            i++;
        } else if (strcmp(argv[i], "--cpu-seconds") == 0 && i + 1 < argc
            && cpu_seconds < 0) {
            if (parse_nonneg(argv[i + 1], &cpu_seconds) != 0) {
                usage();
                return SUPERVISOR_EXIT_ERROR;
            }
            i++;
        } else {
            usage();
            return SUPERVISOR_EXIT_ERROR;
        }
    }
    /* Both flags required; tool required and must be an absolute path. */
    if (timeout_ms < 0 || cpu_seconds < 0 || tool_argv == NULL
        || tool_argv[0] == NULL || tool_argv[0][0] != '/') {
        usage();
        return SUPERVISOR_EXIT_ERROR;
    }
    /*
     * Restricted TRANSITIVE precondition for the killpg(EPERM)-means-
     * contained acceptance in cleanup_finish: that acceptance is valid
     * only while every group member shares our euid (a live member
     * would then be signallable, so EPERM proves none is alive). This
     * gate refuses a tool binary already carrying the setuid/setgid
     * bit, but it does NOT enforce same-euid on descendants: a
     * non-setuid tool can still exec a privileged descendant,
     * replacement, or signal-policy escape, and a stat/exec swap fits
     * the same hole. Callers must bind the pinned compiler-tool and
     * environment precondition for the EPERM inference to apply; the
     * leader itself stays pid-tracked, reaped, and direct-killed
     * regardless. Do not read this gate as general containment.
     */
    {
        struct stat st;
        /* A failed stat proves nothing: fall through to the exec path,
         * which reports nonexistent/unreadable tools exactly as before.
         * Only a proven setuid/setgid bit refuses here. */
        if (stat(tool_argv[0], &st) == 0
            && (st.st_mode & (S_ISUID | S_ISGID)) != 0) {
            diag_write("supervisor: setuid/setgid tool refused\n");
            return SUPERVISOR_EXIT_ERROR;
        }
    }

    /*
     * Sole-reaper contract: SIGCHLD stays SIG_DFL (undo any inherited
     * disposition the launcher may carry); SA_NOCLDWAIT is never set.
     * SIGPIPE is ignored so a closed supervisor stderr can never kill
     * supervision; the child resets it to DFL before exec. TERM/INT
     * only raise an async-signal-safe flag polled by the main loop.
     */
    if (signal(SIGCHLD, SIG_DFL) == SIG_ERR) {
        diag_write("supervisor: cannot reset SIGCHLD\n");
        return SUPERVISOR_EXIT_ERROR;
    }
    if (signal(SIGPIPE, SIG_IGN) == SIG_ERR) {
        diag_write("supervisor: cannot ignore SIGPIPE\n");
        return SUPERVISOR_EXIT_ERROR;
    }
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = on_cancel_signal;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = 0;
    if (sigaction(SIGTERM, &sa, NULL) != 0
        || sigaction(SIGINT, &sa, NULL) != 0) {
        diag_write("supervisor: cannot arm cancel handlers\n");
        return SUPERVISOR_EXIT_ERROR;
    }

    /* Status pipe BEFORE fork, CLOEXEC both ends. No tool-stdin
     * pipe: the tool's stdin is /dev/null (child side below), so no
     * unwritten pipe can ever block a tool stdin read. */
    if (pipe(status_pipe) != 0) {
        diag_write("supervisor: pipe failed\n");
        close_quiet(status_pipe[0]);
        close_quiet(status_pipe[1]);
        return SUPERVISOR_EXIT_ERROR;
    }
    if (set_cloexec(status_pipe[0]) != 0
        || set_cloexec(status_pipe[1]) != 0) {
        diag_write("supervisor: cloexec failed\n");
        close_quiet(status_pipe[0]);
        close_quiet(status_pipe[1]);
        return SUPERVISOR_EXIT_ERROR;
    }

    child = fork();
    if (child < 0) {
        diag_write("supervisor: fork failed\n");
        close_quiet(status_pipe[0]);
        close_quiet(status_pipe[1]);
        return SUPERVISOR_EXIT_ERROR;
    }
    if (child == 0) {
        /* ---- child: become the tool's session leader, then exec. ---- */
        struct rlimit cpu;
        int devnull;
        close_quiet(status_pipe[0]);
        /* Undo inherited dispositions before exec (SIG_IGN would
         * otherwise survive exec; handlers would not, but reset
         * everything explicitly for a clean pre-exec state). */
        (void)signal(SIGTERM, SIG_DFL);
        (void)signal(SIGINT, SIG_DFL);
        (void)signal(SIGPIPE, SIG_DFL);
        (void)signal(SIGCHLD, SIG_DFL);
        if (setsid() < 0) {
            _exit(SUPERVISOR_EXIT_ERROR);
        }
        devnull = open("/dev/null", O_RDONLY);
        if (devnull < 0) {
            _exit(SUPERVISOR_EXIT_ERROR);
        }
        if (dup2(devnull, STDIN_FILENO) < 0) {
            _exit(SUPERVISOR_EXIT_ERROR);
        }
        if (devnull != STDIN_FILENO) {
            close_quiet(devnull);
        }
        /* RLIMIT_CPU is per-process by definition: it bounds this
         * tool process only, never the group aggregate. */
        if (cpu_seconds > 0) {
            memset(&cpu, 0, sizeof(cpu));
            cpu.rlim_cur = (rlim_t)cpu_seconds;
            cpu.rlim_max = (rlim_t)cpu_seconds;
            if (setrlimit(RLIMIT_CPU, &cpu) != 0) {
                _exit(SUPERVISOR_EXIT_ERROR);
            }
        }
        /* READY proves the new session exists; a write failure exits
         * WITHOUT exec so the parent never mistakes silence for a
         * started tool. The status write end stays open across exec
         * (CLOEXEC closes it on success) so that ONLY an exec failure
         * can append the 0x45 byte before EOF. */
        if (write_ready(status_pipe[1]) != 0) {
            _exit(SUPERVISOR_EXIT_ERROR);
        }
        execv(tool_argv[0], tool_argv);
        /* exec failed (bad path, ENOENT, EACCES, ...): nothing ran.
         * The [0x52, 0x45] sequence marks this unambiguously; the
         * numeric _exit status below is internal only. */
        write_exec_failed(status_pipe[1]);
        close_quiet(status_pipe[1]);
        _exit(SUPERVISOR_CHILD_EXEC_FAILED);
    }

    /* ---- parent: the supervisor. ---- */
    close_quiet(status_pipe[1]);
    status_pipe[1] = -1;
    {
        long long deadline = -1;
        long long start = now_ms();
        siginfo_t info;
        unsigned char head[16];
        size_t head_len = 0;
        unsigned long long drained;
        int wstatus = 0;
        int observed;
        int cancel_code = 0;
        int clock_failed = 0;
        int status_seen = 0;

        if (start < 0) {
            /* No monotonic clock: still reap the owned child (never
             * leave a zombie), then report. reap_bounded falls back
             * to an iteration budget without a clock. */
            int wstatus = 0;
            int ok = cleanup_finish(child, status_pipe[0], 0, &wstatus,
                NULL);
            status_pipe[0] = -1;
            diag_write("supervisor: no monotonic clock\n");
            if (ok != 0) {
                diag_write("supervisor: cleanup failed\n");
            }
            return SUPERVISOR_EXIT_ERROR;
        }
        if (timeout_ms > 0) {
            /* Saturate: start + timeout_ms must never wrap past
             * LLONG_MAX into a negative (already-past) deadline. A
             * saturated deadline simply never fires. */
            if (timeout_ms > LLONG_MAX - start) {
                deadline = LLONG_MAX;
            } else {
                deadline = start + timeout_ms;
            }
        }

        /*
         * Bounded monotonic event loop: poll control stdin (EOF
         * cancels) and the status pipe, and observe the child with
         * WNOWAIT (never reaping here). stdin data is discarded: the
         * control channel carries EOF-only semantics.
         */
        for (;;) {
            struct pollfd pfds[2];
            long long slice = POLL_SLICE_MS;
            long long now;
            int pr;

            observed = observe_terminal(child, &info);
            if (observed < 0) {
                /* No READY proof exists on this path: direct pid
                 * kill only, never a group kill. Diagnostic AFTER
                 * cleanup (cleanup-first ordering). */
                int fr = cleanup_finish(child, status_pipe[0], 0,
                    &wstatus, NULL);
                status_pipe[0] = -1;
                diag_write("supervisor: waitid failed\n");
                if (fr != 0) {
                    diag_write("supervisor: cleanup failed\n");
                }
                return SUPERVISOR_EXIT_ERROR;
            }
            if (observed > 0) {
                break;
            }
            if (g_cancel_signal) {
                /* Deferred: recorded here, diagnosed after cleanup. */
                cancel_code = SUPERVISOR_EXIT_CANCELLED;
                break;
            }
            now = now_ms();
            if (now < 0) {
                /* Monotonic clock failed mid-run: the deadline is
                 * unenforceable, so refuse via the finite
                 * clock-independent cancel cleanup below (126, never
                 * a clean timeout/cancel claim). */
                clock_failed = 1;
                break;
            }
            if (deadline >= 0 && now >= deadline) {
                cancel_code = SUPERVISOR_EXIT_TIMEOUT;
                seen_timeout = 1;
                break;
            }
            if (deadline >= 0 && deadline - now < slice) {
                slice = deadline - now;
            }
            if (slice > POLL_SLICE_MS) {
                slice = POLL_SLICE_MS;
            }
            if (slice < 0) {
                slice = 0;
            }
            memset(pfds, 0, sizeof(pfds));
            pfds[0].fd = STDIN_FILENO;
            pfds[0].events = POLLIN;
            /*
             * The status byte is NEVER consumed here: the first
             * readability (READY data or pre-exec-death HUP) only
             * drops the fd from the poll set so poll stops firing on
             * it. The byte itself is validated exactly once, at
             * drain time, where EXACTLY one 0x52 is required.
             */
            if (!status_seen) {
                pfds[1].fd = status_pipe[0];
                pfds[1].events = POLLIN;
                pr = poll(pfds, 2, (int)slice);
            } else {
                pr = poll(pfds, 1, (int)slice);
            }
            if (pr < 0) {
                if (errno == EINTR) {
                    continue;
                }
                {
                    int fr = cleanup_finish(child, status_pipe[0], 0,
                        &wstatus, NULL);
                    status_pipe[0] = -1;
                    diag_write("supervisor: poll failed\n");
                    if (fr != 0) {
                        diag_write("supervisor: cleanup failed\n");
                    }
                }
                return SUPERVISOR_EXIT_ERROR;
            }
            if (pr == 0) {
                continue;
            }
            if ((pfds[0].revents & (POLLIN | POLLHUP | POLLERR | POLLNVAL))
                != 0) {
                unsigned char discard[IO_BUF_BYTES];
                ssize_t n = read(STDIN_FILENO, discard, sizeof(discard));
                if (n == 0
                    || ((pfds[0].revents & (POLLHUP | POLLERR | POLLNVAL))
                        != 0 && n <= 0)) {
                    /* Control-stdin EOF: cancel. Diagnosed after
                     * cleanup, not here. */
                    cancel_code = SUPERVISOR_EXIT_CANCELLED;
                    seen_stdin = 1;
                    break;
                }
                if (n < 0 && errno != EINTR && errno != EAGAIN
                    && errno != EWOULDBLOCK) {
                    cancel_code = SUPERVISOR_EXIT_CANCELLED;
                    seen_stdin = 1;
                    break;
                }
            }
            if (!status_seen
                && (pfds[1].revents & (POLLIN | POLLHUP)) != 0) {
                status_seen = 1;
            }
            if (!status_seen
                && (pfds[1].revents & (POLLERR | POLLNVAL)) != 0) {
                int fr = cleanup_finish(child, status_pipe[0], 0,
                    &wstatus, NULL);
                status_pipe[0] = -1;
                diag_write("supervisor: status pipe invalid\n");
                if (fr != 0) {
                    diag_write("supervisor: cleanup failed\n");
                }
                return SUPERVISOR_EXIT_ERROR;
            }
        }

        if (observed > 0 && cancel_code == 0) {
            /*
             * Terminal path: drain to EOF, then classify. Cleanup
             * (gated kill + reap) runs BEFORE any diagnostic.
             * - exactly [0x52]: EXACT READY proof -> group kill of
             *   the proven session group (also contains grandchildren
             *   after a normal tool exit; ESRCH when already empty is
             *   the expected alternative, not an error), then reap.
             * - exactly [0x52, 0x45]: exec failed, nothing ran ->
             *   direct pid kill only (no group exists), then reap,
             *   then REFUSE with an honest diagnostic (never 127).
             * - over-cap: REFUSE (direct kill + reap, then report).
             * - anything else: protocol violation, direct kill only.
             * A failed group kill (non-ESRCH) REFUSES even when the
             * tool status looks clean: containment unverified means
             * the tool outcome must not be reported as success.
             */
            /* Drain to EOF BEFORE the gated kill: the child pid is
             * still unreaped/reserved here, so no group can be
             * recycled under us. A drain without EOF proof (timeout,
             * error, over-cap) is rejected outright: the count is
             * unproven and never accepted as READY proof. */
            drained = 0;
            {
                int derr = 0;
                int dr = drain_bounded(status_pipe[0], head,
                    sizeof(head), &head_len, &drained, REAP_BOUND_MS);
                if (dr != 0) {
                    int fr;
                    derr = errno;
                    fr = cleanup_finish(child, status_pipe[0], 0,
                        &wstatus, NULL);
                    status_pipe[0] = -1;
                    if (derr == EFBIG) {
                        diag_write("supervisor: status pipe over cap;"
                            " refusing\n");
                    } else {
                        diag_fmt("status-pipe-drain-unproven",
                            (long long)derr, (long long)drained);
                    }
                    if (fr != 0) {
                        diag_write("supervisor: cleanup failed\n");
                    }
                    return SUPERVISOR_EXIT_ERROR;
                }
            }
            if (drained == 2 && head_len >= 2
                && head[0] == (unsigned char)SUPERVISOR_READY_BYTE
                && head[1]
                    == (unsigned char)SUPERVISOR_EXEC_FAILED_BYTE) {
                int fr = cleanup_finish(child, status_pipe[0], 0,
                    &wstatus, NULL);
                status_pipe[0] = -1;
                diag_write("supervisor: tool exec failed;"
                    " nothing ran (not tool exit 127)\n");
                if (fr != 0) {
                    diag_write("supervisor: cleanup failed\n");
                }
                return SUPERVISOR_EXIT_ERROR;
            }
            if (drained != 1 || head_len < 1
                || head[0] != (unsigned char)SUPERVISOR_READY_BYTE) {
                long long got = (long long)drained;
                long long first =
                    head_len > 0 ? (long long)head[0] : -1;
                int fr = cleanup_finish(child, status_pipe[0], 0,
                    &wstatus, NULL);
                status_pipe[0] = -1;
                diag_fmt("status-pipe-protocol-violation", got, first);
                if (fr != 0) {
                    diag_write("supervisor: cleanup failed\n");
                }
                return SUPERVISOR_EXIT_ERROR;
            }
            {
                int kill_failed = 0;
                int fr = cleanup_finish(child, status_pipe[0], 1,
                    &wstatus, &kill_failed);
                long long code = (long long)info.si_code;
                long long st = (long long)info.si_status;
                status_pipe[0] = -1;
                /* Raw status preserved on stderr, then mapped. */
                diag_fmt("tool-terminal si_code si_status", code, st);
                if (kill_failed) {
                    diag_write("supervisor: group kill failed;"
                        " refusing\n");
                    return SUPERVISOR_EXIT_ERROR;
                }
                if (fr != 0) {
                    diag_write("supervisor: cleanup failed\n");
                    return SUPERVISOR_EXIT_ERROR;
                }
                if (info.si_code == CLD_EXITED) {
                    return (info.si_status & 0xFF);
                }
                return 128 + (info.si_status & 0x7F);
            }
        }

        /*
         * Startup-cancel path: kill the DIRECT child pid first (a
         * direct pid kill is safe while unreaped: no group recycled
         * under us), then WNOWAIT-observe, drain, then the ONE
         * cleanup path with a group kill ONLY under EXACT READY
         * proof (terminal observation plus an EOF-terminated drain
         * of exactly [0x52]). A drain without EOF proof never
         * authorizes the group kill. Any kill failure, or a broken
         * monotonic clock that made the deadline unenforceable,
         * refuses (126): a 124/125 "contained" claim without proven
         * containment is a lie. Applies to timeout, stdin EOF, and
         * supervisor-signal cancellation alike. All diagnostics run
         * AFTER cleanup. The observe/drain/reap steps below are all
         * clock-independent (iteration budgets), so this path stays
         * finite with no monotonic clock.
         */
        int direct_kill_failed = 0;
        int exact_ready = 0;
        int kill_failed = 0;
        int fr;
        if (kill(child, SIGKILL) != 0 && errno != ESRCH) {
            direct_kill_failed = 1;
        }
        {
            long long start2 = now_ms();
            long long end =
                (start2 < 0) ? -1 : start2 + REAP_BOUND_MS;
            unsigned long iters = 0;
            for (;;) {
                observed = observe_terminal(child, &info);
                if (observed != 0) {
                    break;
                }
                if (end >= 0) {
                    long long obs_now = now_ms();
                    if (obs_now < 0) {
                        /* Clock broke mid-observation: same iteration
                         * fallback as reap_bounded; never an
                         * unenforceable deadline. */
                        end = -1;
                    } else if (obs_now >= end) {
                        break;
                    }
                }
                if (end < 0 && ++iters >= 200UL) {
                    break;
                }
                {
                    struct timespec nap;
                    memset(&nap, 0, sizeof(nap));
                    nap.tv_nsec = 10L * 1000L * 1000L;
                    (void)nanosleep(&nap, NULL);
                }
            }
        }
        drained = 0;
        {
            int dr = drain_bounded(status_pipe[0], head, sizeof(head),
                &head_len, &drained, REAP_BOUND_MS);
            /* EXACT READY proof needs all three: terminal
             * observation, an EOF-terminated drain, and exactly one
             * READY byte. A timed-out or errored drain (dr != 0)
             * proves nothing and authorizes at most the direct pid
             * kill inside cleanup_finish. */
            exact_ready = (dr == 0 && observed == 1 && drained == 1
                && head_len >= 1
                && head[0] == (unsigned char)SUPERVISOR_READY_BYTE);
        }
        fr = cleanup_finish(child, status_pipe[0], exact_ready, &wstatus,
            &kill_failed);
        status_pipe[0] = -1;
        if (kill_failed) {
            diag_write("supervisor: cancel kill failed; refusing\n");
            return SUPERVISOR_EXIT_ERROR;
        }
        if (direct_kill_failed) {
            diag_write("supervisor: direct kill failed; refusing\n");
            return SUPERVISOR_EXIT_ERROR;
        }
        if (fr != 0) {
            diag_write("supervisor: cleanup failed\n");
            return SUPERVISOR_EXIT_ERROR;
        }
        if (clock_failed) {
            diag_write("supervisor: monotonic clock failed;"
                " deadline unenforceable\n");
            return SUPERVISOR_EXIT_ERROR;
        }
        if (cancel_code == SUPERVISOR_EXIT_TIMEOUT || seen_timeout) {
            diag_fmt("timeout-ms-exceeded", timeout_ms, 0);
            diag_write("supervisor: timeout; tool contained\n");
            return SUPERVISOR_EXIT_TIMEOUT;
        }
        if (seen_stdin) {
            diag_write("supervisor: control stdin EOF;"
                " tool contained\n");
        } else {
            diag_write("supervisor: cancel signal; tool contained\n");
        }
        return SUPERVISOR_EXIT_CANCELLED;
    }
}
