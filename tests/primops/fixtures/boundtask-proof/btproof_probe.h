/* SPDX-License-Identifier: Apache-2.0 */
/*
 * Bound-task pthread/TLS acceptance probe (Goal 0028, boundproof slice).
 *
 * Narrow C11 + POSIX test surface for the Haskell FFI proof matrix
 * (BtProofEntry.hs): per-OS-thread identity tokens, thread-local storage,
 * bounded blocking primitives (sleep, gates), overlap accounting, errno
 * injection, and caller-owned span fills. Java never touches this probe;
 * the later JVM differential compares Haskell-observed outputs only.
 *
 * Design rules: every call is bounded (no unbounded wait exists; gate
 * waits take an explicit finite timeout and report 1 on expiry, never
 * hang); no heap allocation (fixed tables, sizes below); no stdio; no
 * runtime compilation (compiled once, ahead of time, with the pinned
 * Nix CC: -std=c11 -Werror=vla -pedantic -Wall -Wextra).
 *
 * Thread identity is a small registry id (0, 1, 2, ...), assigned
 * first-seen per pthread via pthread_equal. Haskell compares ids with
 * plain integer equality; no pthread_t value ever crosses the FFI
 * boundary. Registry capacity is 64 OS threads; exhaustion fails
 * closed (-1) instead of aliasing two threads to one id.
 *
 * Gate assignment (fixed by the fixture; gates are independent):
 *   gate 0: fork-progress leg (child opens while main waits inside safe C)
 *   gate 1: mask-matrix cells (sequential reuse; drained + reset per cell)
 *   gate 2: common-worker overlap leg (both children inside before open)
 *   gate 3: cap0 leg (bound main parked; helper opens from a safe call)
 */
#ifndef BTPROOF_PROBE_H
#define BTPROOF_PROBE_H

/* ABI version gate: btproof_abi_version() must return this. */
#define BTPROOF_ABI_VERSION 1

/* Number of independent gates (valid gate index: 0 .. BTPROOF_GATES-1). */
#define BTPROOF_GATES 4

/* Registry capacity: distinct OS threads before btproof_self_id fails. */
#define BTPROOF_MAX_THREADS 64

#ifdef __cplusplus
extern "C" {
#endif

/* The ABI version. Must equal BTPROOF_ABI_VERSION; fail closed otherwise. */
int btproof_abi_version(void);

/*
 * Calling thread's registry id (>= 0), assigned first-seen. Returns -1
 * with errno EAGAIN when the 64-thread table is full (never aliases).
 */
int btproof_self_id(void);

/* Per-OS-thread 64-bit cell (_Thread_local; zero on first use). */
void btproof_tls_set(unsigned long long value);
unsigned long long btproof_tls_get(void);

/*
 * Block the calling OS thread for ms milliseconds (nanosleep loop,
 * EINTR-retried). Returns 0, or -1 with errno on failure.
 */
int btproof_sleep_ms(unsigned ms);

/*
 * Set errno to err and return -1 (negative err maps to EINVAL).
 * Lets Haskell observe errno capture across unsafe/safe boundaries.
 */
int btproof_fail_errno(int err);

/*
 * Wait until gate g is opened, or timeout_ms elapses. timeout_ms must
 * be >= 0 (negative refuses with EINVAL: unbounded waits do not exist).
 * Returns 0 when opened, 1 on timeout, -1 with errno on misuse
 * (bad gate index) or waiter failure.
 */
int btproof_gate_wait(int g, int timeout_ms);

/* Latch gate g open and wake every waiter. 0 on success, -1 (EINVAL)
 * on a bad gate index. */
int btproof_gate_open(int g);

/* Snapshot of waiters currently inside gate g. -1 (EINVAL) on bad index. */
int btproof_gate_entered(int g);

/*
 * Relatch gate g closed. 0 on success, -1 (EINVAL) on a bad index.
 * Valid only when no waiter is inside (callers drain on
 * btproof_gate_entered first).
 */
int btproof_gate_reset(int g);

/*
 * Overlap accounting for the common-worker negative leg. Enter/leave
 * bracket a region expected to overlap across OS threads; leave and
 * max report the maximum depth observed since the last reset. Reset
 * is valid only when quiescent (depth zero).
 */
int btproof_overlap_enter(void);
int btproof_overlap_leave(void);
int btproof_overlap_max(void);
void btproof_overlap_reset(void);

/*
 * Fill a caller-owned span: writes byte into out[0 .. cap-2] and a NUL
 * terminator at out[cap-1]. Returns cap-1, or -1 with errno (EINVAL
 * for NULL/zero-length/absurd spans). Mirrors the lease-leg shape:
 * the span stays caller-owned for the whole safe call.
 */
int btproof_fill(unsigned char *out, unsigned cap, unsigned char byte);

#ifdef __cplusplus
}
#endif

#endif /* BTPROOF_PROBE_H */
