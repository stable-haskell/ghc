/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Ordinary-C POSIX signal trampoline (Goal 0028). See posix_signal.h for
 * the contract. Curated C11: no VLAs, no Annex K, no threads.h, no
 * _Generic; snprintf-only (no string formatting is needed here at all);
 * every pointer argument is NULL-checked.
 */
#if !defined(__APPLE__) && !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE 1
#endif

#include "posix_signal.h"

#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>
#include <stddef.h>
#include <string.h>
#include <unistd.h>

/* Async writer state: lock-free _Atomic globals, each verified at install. */
static _Atomic int g_write_fd = -1;
static _Atomic unsigned long g_lost_eagain = 0UL;
static _Atomic unsigned long g_lost_error = 0UL;

/*
 * TEST-ONLY one-shot (see posi_inject_restore_fail_once): non-async state,
 * touched only on the install path and by the arming call, never from the
 * trampoline.
 */
static _Atomic int g_inject_restore_fail = 0;

/*
 * Async-signal-safe trampoline: a single nonblocking write of the signo
 * byte, errno preserved. Only async-signal-safe operations appear here:
 * atomic loads/stores/adds (lock-free, verified), write(2), and plain
 * arithmetic. No stdio, no allocation, no locks, no non-reentrant calls.
 */
static void posi_trampoline(int sig, siginfo_t *info, void *ctx)
{
    int saved_errno;
    int fd;
    unsigned char byte;
    ssize_t wrc;

    (void)info;
    (void)ctx;
    saved_errno = errno;
    fd = atomic_load_explicit(&g_write_fd, memory_order_seq_cst);
    /* -1 is observable only before the first HAN/RST install (which always
     * publishes a valid fd first); the guard documents the protocol. */
    if (fd >= 0) {
        byte = (unsigned char)sig;
        wrc = write(fd, &byte, 1);
        if (wrc == -1) {
            int e = errno;
            if (e == EAGAIN
#if defined(EWOULDBLOCK) && EWOULDBLOCK != EAGAIN
                || e == EWOULDBLOCK
#endif
                ) {
                (void)atomic_fetch_add_explicit(&g_lost_eagain, 1UL, memory_order_relaxed);
            } else {
                /*
                 * Defensive recheck (mirrors native ioManagerWakeup): had
                 * the fd been republished to -1 concurrently, the expected
                 * EBADF must not count as an error. (Nothing republished
                 * to -1 under the process-lifetime contract; the check
                 * documents the protocol and costs one load.)
                 */
                int now = atomic_load_explicit(&g_write_fd, memory_order_seq_cst);
                if (now >= 0) {
                    (void)atomic_fetch_add_explicit(&g_lost_error, 1UL, memory_order_relaxed);
                }
            }
        } else if (wrc != 1) {
            int now = atomic_load_explicit(&g_write_fd, memory_order_seq_cst);
            if (now >= 0) {
                (void)atomic_fetch_add_explicit(&g_lost_error, 1UL, memory_order_relaxed);
            }
        }
    }
    errno = saved_errno;
}

int posi_abi_version(void)
{
    return POSI_ABI_VERSION;
}

int posi_install(int sig, int spi, int write_fd)
{
    return posi_install_with_nocldstop(sig, spi, write_fd, 0);
}

int posi_install_with_nocldstop(int sig, int spi, int write_fd, int no_cld_stop)
{
    sigset_t block;
    sigset_t old;
    struct sigaction action;
    int is_dfl;
    int is_ign;
    int is_han;
    int is_rst;
    int mask_err;

    if (sig < 1 || sig >= NSIG) {
        errno = EINVAL;
        return -1;
    }
    is_dfl = (spi == POSI_SPI_DFL);
    is_ign = (spi == POSI_SPI_IGN);
    is_han = (spi == POSI_SPI_HAN);
    is_rst = (spi == POSI_SPI_RST);
    if (!is_dfl && !is_ign && !is_han && !is_rst) {
        errno = EINVAL;
        return -1;
    }
    /*
     * Every object the trampoline read-modify-writes must be lock-free
     * BEFORE any HAN/RST publication (a locking atomic in async context
     * could deadlock): the published fd and both loss counters.
     */
    if (!atomic_is_lock_free(&g_write_fd)
        || !atomic_is_lock_free(&g_lost_eagain)
        || !atomic_is_lock_free(&g_lost_error)) {
        errno = ENOSYS;
        return -1;
    }
    if ((is_han || is_rst) && write_fd < 0) {
        errno = EINVAL;
        return -1;
    }
    if (is_han || is_rst) {
        atomic_store_explicit(&g_write_fd, write_fd, memory_order_seq_cst);
    }
    if (sigemptyset(&block) != 0) {
        return -1;
    }
    if (sigaddset(&block, sig) != 0) {
        return -1;
    }
    /*
     * pthread_sigmask, not sigprocmask: sigprocmask is unspecified in a
     * multithreaded process. It returns the error number directly (0 on
     * success) instead of setting errno, so map it for the FFM result.
     */
    mask_err = pthread_sigmask(SIG_BLOCK, &block, &old);
    if (mask_err != 0) {
        errno = mask_err;
        return -1;
    }
    memset(&action, 0, sizeof(action));
    if (is_ign) {
        action.sa_handler = SIG_IGN;
    } else if (is_dfl) {
        action.sa_handler = SIG_DFL;
    } else {
        action.sa_sigaction = posi_trampoline;
        action.sa_flags |= SA_SIGINFO;
        if (is_rst) {
            action.sa_flags |= SA_RESETHAND;
        }
    }
    /* See rts/posix/Signals.c. Use the native flag from signal.h. */
    if (sig == SIGCHLD && no_cld_stop != 0) {
        action.sa_flags |= SA_NOCLDSTOP;
    }
    /* Empty mask (the NULL-mask path), never SA_RESTART. */
    if (sigemptyset(&action.sa_mask) != 0) {
        int e = errno;
        (void)pthread_sigmask(SIG_SETMASK, &old, NULL);
        errno = e;
        return -1;
    }
    if (sigaction(sig, &action, NULL) != 0) {
        int e = errno;
        (void)pthread_sigmask(SIG_SETMASK, &old, NULL);
        errno = e;
        return -1;
    }
    /*
     * Post-sigaction point: the disposition IS installed from here on.
     * TEST-ONLY one-shot (see posi_inject_restore_fail_once): consume the
     * flag here — installs failing above leave it armed — then perform the
     * real restore (zero host effect) and report the injected outcome with
     * errno pinned to EINVAL explicitly. (A bad-`how` pthread_sigmask was
     * considered as a genuine failure source but OBSERVED on Darwin to
     * return 0 with the mask unchanged, so it is not a portable injector;
     * the pin keeps the probe deterministic on every host.)
     */
    if (atomic_exchange_explicit(&g_inject_restore_fail, 0, memory_order_seq_cst) != 0) {
        (void)pthread_sigmask(SIG_SETMASK, &old, NULL);
        errno = EINVAL;
        return POSI_INSTALLED_RESTORE_FAILED;
    }
    mask_err = pthread_sigmask(SIG_SETMASK, &old, NULL);
    if (mask_err != 0) {
        /*
         * Installed-but-restore-failed (pinned native order: the table
         * update belongs to the installed disposition, so the Java caller
         * records the new SPI while still reporting failure). A genuine
         * restore failure needs a corrupt saved set, unobtainable from our
         * own block call above; the injected probe above exercises this
         * exact branch deterministically.
         */
        errno = mask_err;
        return POSI_INSTALLED_RESTORE_FAILED;
    }
    return 0;
}

/* Shared DFL/IGN setter with exact flags (empty mask, no transient block). */
static int set_simple(int sig, int want_ign, int flags)
{
    struct sigaction action;

    if (sig < 1 || sig >= NSIG) {
        errno = EINVAL;
        return -1;
    }
    memset(&action, 0, sizeof(action));
    action.sa_handler = want_ign ? SIG_IGN : SIG_DFL;
    action.sa_flags = flags;
    if (sigemptyset(&action.sa_mask) != 0) {
        return -1;
    }
    if (sigaction(sig, &action, NULL) != 0) {
        return -1;
    }
    return 0;
}

int posi_restore(int sig, int kind, int flags)
{
    if (kind == POSI_KIND_DFL) {
        return set_simple(sig, 0, flags);
    }
    if (kind == POSI_KIND_IGN) {
        return set_simple(sig, 1, flags);
    }
    errno = EINVAL;
    return -1;
}

int posi_describe(int sig, int *kind, int *flags, int *mask_empty)
{
    struct sigaction old;
    int i;

    if (sig < 1 || sig >= NSIG) {
        errno = EINVAL;
        return -1;
    }
    if (kind == NULL || flags == NULL || mask_empty == NULL) {
        errno = EINVAL;
        return -1;
    }
    memset(&old, 0, sizeof(old));
    if (sigaction(sig, NULL, &old) != 0) {
        return -1;
    }
    if (old.sa_handler == SIG_DFL) {
        *kind = POSI_KIND_DFL;
    } else if (old.sa_handler == SIG_IGN) {
        *kind = POSI_KIND_IGN;
    } else if (old.sa_sigaction == posi_trampoline) {
        *kind = POSI_KIND_TRAMP;
    } else {
        *kind = POSI_KIND_OTHER;
    }
    *flags = old.sa_flags;
    *mask_empty = 1;
    for (i = 1; i < NSIG; i++) {
        int m = sigismember(&old.sa_mask, i);
        if (m < 0) {
            return -1;
        }
        if (m > 0) {
            *mask_empty = 0;
            break;
        }
    }
    return 0;
}

int posi_mask_snapshot(unsigned char *out, int out_cap, int *out_len)
{
    sigset_t cur;
    int i;

    if (out == NULL || out_len == NULL) {
        errno = EINVAL;
        return -1;
    }
    {
        /* pthread_sigmask returns the error number; map it to errno. */
        int snapshot_err = pthread_sigmask(SIG_BLOCK, NULL, &cur);
        if (snapshot_err != 0) {
            errno = snapshot_err;
            return -1;
        }
    }
    if (out_cap < NSIG) {
        errno = ERANGE;
        return -1;
    }
    for (i = 0; i < NSIG; i++) {
        if (i == 0) {
            out[i] = 0;
        } else {
            int m = sigismember(&cur, i);
            if (m < 0) {
                return -1;
            }
            out[i] = (m > 0) ? (unsigned char)1 : (unsigned char)0;
        }
    }
    *out_len = NSIG;
    return 0;
}

unsigned long posi_lost_eagain(void)
{
    return atomic_load_explicit(&g_lost_eagain, memory_order_relaxed);
}

unsigned long posi_lost_error(void)
{
    return atomic_load_explicit(&g_lost_error, memory_order_relaxed);
}

int posi_inject_restore_fail_once(void)
{
    atomic_store_explicit(&g_inject_restore_fail, 1, memory_order_seq_cst);
    return 0;
}
