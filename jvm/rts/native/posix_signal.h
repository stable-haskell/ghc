/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Ordinary-C POSIX signal trampoline for the GHC-JVM RTS (Goal 0028).
 *
 * This library owns every POSIX signal struct on the JVM side
 * (struct sigaction, sigset_t): Java reaches signals only through these
 * narrow int/byte entry points via the public JDK FFM API (ADR 0005).
 * No JNI, no Unsafe, no private JVM APIs, no generated machine code.
 *
 * Contract (pinned native rts/posix/Signals.c @ 2c2ebfa8): posi_install
 * mirrors stg_sig_install without its mask argument (the NULL-mask path:
 * empty mask, never SA_RESTART). DFL/IGN install SIG_DFL/SIG_IGN; HAN
 * installs the async trampoline with SA_SIGINFO; RST installs it with
 * SA_RESETHAND|SA_SIGINFO (one-shot: a second delivery observes OS
 * default). The trampoline body is a single nonblocking write(2) of the
 * signo byte to the current write-end fd with errno preserved; a full
 * pipe (EAGAIN) and other write failures are counted in lock-free
 * counters (loud accounting, no stdio from async context).
 *
 * Memory discipline: the write-end fd and both counters are lock-free
 * _Atomic globals (each verified with atomic_is_lock_free at install
 * before any HAN/RST publication; C11 <stdatomic.h>, sequential
 * consistency throughout — stronger than the pinned native relaxed
 * timer-fd handoff). The install path stores the write fd BEFORE the
 * sigaction call, so any delivery after a successful install observes a
 * valid fd. PROCESS LIFETIME: the fd is published once
 * by the first HAN/RST install and never cleared; the pipe fds and this
 * library stay alive until the owned JVM exits (one program per JVM), so
 * late handler writes always land safely (absorbed, or EAGAIN-counted
 * when the bounded pipe is full) and are ignored after the managed
 * ingress detaches. There is deliberately no uninstall-on-close and no
 * fd invalidation: disposition replacement is NOT claimed to quiesce
 * in-flight delivery, and no such proof is pretended anywhere. Residual
 * statement, STAGED: a delivery already in flight while the managed side
 * detaches writes a byte no one drains (or an EAGAIN count); the staged
 * scheduler-owner ingress must tolerate stray bytes. Deferred
 * native-reclamation/reuse qualification is explicitly UNPASSED.
 */
#ifndef GHCJVM_POSIX_SIGNAL_H
#define GHCJVM_POSIX_SIGNAL_H

#ifdef __cplusplus
extern "C" {
#endif

/* ABI version gate: posi_abi_version() must return this. */
#define POSI_ABI_VERSION 1

/* Logical SPIs (pinned rts/include/rts/Signals.h). STG_SIG_ERR is not installable. */
#define POSI_SPI_DFL (-1)
#define POSI_SPI_IGN (-2)
#define POSI_SPI_HAN (-4)
#define POSI_SPI_RST (-5)

/*
 * posi_install return: installed, but the mask restore failed (errno set to
 * the restore error number). The disposition IS installed; callers record
 * the new SPI and still report failure (installed-but-restore-failed).
 * Deliberately outside the -1..-5 SPI vocabulary and the 0/-1 codes so the
 * installed-but-failed outcome is unmistakable in every domain.
 */
#define POSI_INSTALLED_RESTORE_FAILED (-6)

/* Disposition kinds reported by posi_describe. */
#define POSI_KIND_DFL 0
#define POSI_KIND_IGN 1
#define POSI_KIND_TRAMP 2
#define POSI_KIND_OTHER 3

/* The ABI version. Must equal POSI_ABI_VERSION; fail closed otherwise. */
int posi_abi_version(void);

/*
 * Install the disposition for sig named by spi (DFL/IGN/HAN/RST).
 * HAN/RST require write_fd >= 0 (stored BEFORE the sigaction call);
 * DFL/IGN ignore write_fd (pass -1). Blocks sig during the install and
 * restores the previous mask before returning (also on failure: unlike
 * pinned native, no transient block is ever leaked). RST arms one-shot
 * delivery (second delivery observes OS default); note Darwin reports
 * the armed flags back WITHOUT SA_RESETHAND (XNU synthesizes get-flags
 * from ps_siginfo etc. and never consults the armed ps_sigreset bit),
 * so one-shot arming is delivery-observable only.
 * PRECONDITIONS on the HAN/RST fd, REQUIRED EVEN FOR NARROW
 * INSTALL-ONLY TESTS THAT NEVER DELIVER: (1) the fd must be O_NONBLOCK
 * (the async writer must never block; callers set the bit and verify it
 * by reading the flags back — a blocking fd is a contract violation even
 * when no delivery ever happens); (2) PROCESS LIFETIME: after any HAN/RST
 * publication the fd — and the pipe and library behind it — stays alive
 * until the owned JVM exits (never closed, invalidated, or replaced).
 * Threading: mask changes use pthread_sigmask (sigprocmask is unspecified
 * in a multithreaded process); its returned error number is mapped to
 * errno on the -1 path.
 * Returns 0 on success, -1 with errno on failure (EINVAL: bad sig/spi or
 * negative HAN/RST fd; kernel errno, e.g. EINVAL for SIGKILL/SIGSTOP),
 * or POSI_INSTALLED_RESTORE_FAILED with errno when the disposition IS
 * installed but the mask restore failed (callers record the new SPI and
 * still report failure).
 */
int posi_install(int sig, int spi, int write_fd);

/* Install with the Haskell nocldstop value sampled at the call site.
 * The original symbol remains valid for callers using its default. */
int posi_install_with_nocldstop(int sig, int spi, int write_fd, int no_cld_stop);

/*
 * Restore a previously observed DFL/IGN disposition with its EXACT flags
 * (empty mask). kind must be POSI_KIND_DFL or POSI_KIND_IGN; foreign
 * (TRAMP/OTHER) dispositions refuse with EINVAL. Callers must only use
 * this when the saved mask was empty. To uninstall a handler, install DFL
 * (there is deliberately no separate uninstall entry point). 0/-1, errno.
 */
int posi_restore(int sig, int kind, int flags);

/*
 * Observe the current disposition without changing it. kind/flags take
 * the handler classification and raw sa_flags; mask_empty is 1 when no
 * signal is a member of sa_mask (sigismember loop, no layout exposure).
 * All out-params are required (NULL refuses with EINVAL). 0/-1, errno.
 */
int posi_describe(int sig, int *kind, int *flags, int *mask_empty);

/*
 * Snapshot the calling thread's signal mask as a deterministic bitmap:
 * out[i] is 1 iff sig i is blocked (out[0] is always 0), *out_len is set
 * to NSIG. Needs out_cap >= NSIG (ERANGE otherwise). No sigset_t layout
 * crosses the boundary, so snapshots compare with plain byte equality.
 * 0/-1 with errno.
 */
int posi_mask_snapshot(unsigned char *out, int out_cap, int *out_len);

/* Cumulative async writer drops: full-pipe EAGAIN, and other write failures. */
unsigned long posi_lost_eagain(void);
unsigned long posi_lost_error(void);

/*
 * TEST-ONLY one-shot: arm a deterministic installed-but-restore-failed
 * outcome for the next posi_install that reaches the post-sigaction point.
 * The armed install performs its real mask restore (zero host effect),
 * then returns POSI_INSTALLED_RESTORE_FAILED with errno pinned to EINVAL
 * explicitly (a bad-`how` pthread_sigmask is OBSERVED on Darwin to return
 * 0, so no portable genuine failure source exists for this injector). No
 * signal is delivered, raised, or sent; the probe only flips a scratch
 * disposition (saved and restored exactly by the caller). Consumed exactly
 * once, at the post-sigaction point; installs that fail earlier leave it
 * armed. Production Java never binds this symbol. Always returns 0.
 */
int posi_inject_restore_fail_once(void);

#ifdef __cplusplus
}
#endif

#endif /* GHCJVM_POSIX_SIGNAL_H */
