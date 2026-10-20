// SPDX-License-Identifier: Apache-2.0
//
// Goal 0031 S0 preparation, queue C (probe fixture), SOURCE ONLY.
// Bounded native payload-oracle prep: mirrors the exact scalar ABI of
// the four candidate labels with ORDINARY payload pointers copied
// INSIDE the call and never retained. The first native probe exposed
// two release-status mismatches; this correction remains UNRUN.
//
// This oracle CANNOT establish the JVM object path: the JVM
// intrinsic lowering must pass the managed ByteArray object through
// the unlifted lane, so the same Haskell signature does not imply
// ordinary native FFI compatibility (see ManagedSpan.hs). Native
// agreement with O0/O1/O2 fixtures is owed at the first milestone.
//
// Scope honesty: codes -3 (frozen/mutability) and -4 (destination
// lifted cells) are managed-runtime-only and documented here, not
// modeled; -7 BUSY is modeled via the activeOps counter but is
// unreachable single-threaded. See README.md (coverage-honesty note).
//
// ABI-TRUTH ADAPTER NOTE (source-level; validated-argument spec lives
// in ManagedSpan.hs as OracleCaptureArgs/OracleWritebackArgs): the
// s0_* labels below are a DIFFERENT interface from the ghcjvm_s0_*
// JVM labels, sharing only the scalar status/token domains. Arity:
// s0_capture_v1 takes FOUR arguments (payload pointer, srclen, off,
// len) where JVM cCapture takes THREE (ByteArray# object, off, len);
// s0_writeback_v1 takes SIX (realm, tok, payload pointer, dstlen,
// off, len) where JVM cWriteback takes FIVE (realm, incarnation,
// MutableByteArray# object, off, len); realm/release are both 2-arg
// but under different labels. Managed-OBJECT (JVM unlifted lane)
// versus native-payload-ptr (here) is preserved: callers supply a
// VALID payload pointer for a live array together with that array's
// ACTUAL length as srclen/dstlen, with off/len in-bounds. Negatives
// are refused in Haskell so this oracle never sees them from a
// validated caller (the defensive negative path below stays as a
// backstop only). NEVER invoke these entry points with a NULL/invalid
// pointer or a negative/out-of-bounds length. No generic FFI, no Addr
// carrier, no native library escape: the oracle cannot establish the
// JVM object path.
#ifndef JVM_GHC_S0_ORACLE_H
#define JVM_GHC_S0_ORACLE_H

#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// Bounded snapshot capacity: capture copies at most 4096 bytes.
#define S0_MAX_SNAPSHOT 4096

// Source-defined status mapping (goals/0031 S0 candidate section).
// Writeback: 0 success; -1 length mismatch; -2 offset/bounds/
// narrowing; -3 frozen destination or mutability violation;
// -4 lifted cells in DESTINATION span; -5 stale/revoked token;
// -6 realm mismatch or closed realm; -7 BUSY.
// Release: 0 invalidated; -1 stale/repeated/unknown token;
// -2 realm mismatch or closed realm; -7 BUSY while a borrow is active.
enum s0_status {
  S0_OK = 0,
  S0_WB_LENGTH_MISMATCH = -1,
  S0_WB_OFFSET_BOUNDS = -2,
  S0_WB_FROZEN_MUTABILITY = -3,
  S0_WB_DESTINATION_LIFTED = -4,
  S0_STALE_REVOKED = -5,
  S0_REALM_MISMATCH_CLOSED = -6,
  S0_BUSY = -7,
  S0_RELEASE_STALE_UNKNOWN = -1,
  S0_RELEASE_REALM_MISMATCH_CLOSED = -2
};

// Realm serial: positive 63-bit, 1..INT64_MAX. Returns 0 on refusal.
uint64_t s0_realm_v1(void);

// Capture: copies off..off+len of src (srclen bytes) into the
// one-outstanding snapshot slot. Returns the incarnation token, or 0
// (documented generic refusal) on bad source or bounded exhaustion.
uint64_t s0_capture_v1(const unsigned char *src, int64_t srclen,
                       int64_t off, int64_t len);

// Writeback: copies the live entry's bytes into dst at off. Guards
// spans; negatives are refused in Haskell so C must never see them,
// but this oracle still rejects them defensively (-2).
int32_t s0_writeback_v1(uint64_t realm, uint64_t tok, unsigned char *dst,
                        int64_t dstlen, int64_t off, int64_t len);

// Release: revokes/removes the live entry. Returns 0 invalidated,
// -1 stale/repeated/unknown, -2 realm mismatch/closed, -7 BUSY.
int32_t s0_release_v1(uint64_t realm, uint64_t tok);

#ifdef __cplusplus
}
#endif

#endif // JVM_GHC_S0_ORACLE_H
