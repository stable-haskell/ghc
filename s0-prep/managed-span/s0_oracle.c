// SPDX-License-Identifier: Apache-2.0
//
// Goal 0031 S0 preparation, queue C (probe fixture), SOURCE ONLY.
// Bounded native payload-oracle model. The first native probe exposed
// two release-status mismatches; this correction remains UNRUN.
// Portable C11 only; no
// hand crypto (no digest code of any kind here); no out-of-bounds
// calls (every copy is preflighted); no fake Hello (no stdout/exit
// claims). Must compile cleanly with:
//   GCC/Clang: -std=c11 -Werror=vla -pedantic -Wall -Wextra
//   MSVC: /std:c11 /W4
//
// Single-threaded reference model: exactly one outstanding snapshot
// per realm, one live realm at a time. Concurrent token use is
// outside the S0 compiled claim; the lease protocol gets Java
// controlled-race fixtures, not multiprogram claims.
//
// Validated-caller discipline (see the adapter note in s0_oracle.h
// and OracleCaptureArgs/OracleWritebackArgs in ManagedSpan.hs):
// pointers are valid for live arrays, srclen/dstlen are those arrays'
// actual lengths, and off/len are in-bounds and non-negative, so the
// defensive negative/bounds paths below are unreachable from a
// validated caller and remain backstops only.

#include <stdint.h>
#include <string.h>

#include "s0_oracle.h"

// Fixed-size snapshot slot: no VLAs, no heap, no retention of caller
// payload pointers (copies land here INSIDE the call).
static unsigned char s0_slot[S0_MAX_SNAPSHOT];
static uint64_t s0_realm_serial = 0; // last issued realm serial
static uint64_t s0_realm_live = 0;   // 0 when no live realm
static uint64_t s0_entry_tok = 0;    // live incarnation token, 0 = none
static int64_t s0_entry_len = 0;     // live entry length
static int32_t s0_active_ops = 0;    // borrows in flight (lease protocol)
static int s0_realm_open = 0;        // liveness of s0_realm_live

uint64_t s0_realm_v1(void) {
  if (s0_realm_serial >= (uint64_t)INT64_MAX) {
    return 0; // no 0, no overflow, no reuse: refuse instead of wrapping
  }
  if (s0_realm_open) {
    return 0; // bounded: one outstanding realm in this reference model
  }
  s0_realm_serial += 1;
  s0_realm_live = s0_realm_serial;
  s0_realm_open = 1;
  return s0_realm_live;
}

uint64_t s0_capture_v1(const unsigned char *src, int64_t srclen,
                       int64_t off, int64_t len) {
  static uint64_t incarnation_serial = 0;

  if (!s0_realm_open) {
    return 0; // closed realm behaves as closed: generic refusal
  }
  if (src == NULL || srclen < 0 || off < 0 || len < 0) {
    return 0; // bad source
  }
  if (len > S0_MAX_SNAPSHOT) {
    return 0; // bounded copy capacity
  }
  if (off > srclen || len > srclen - off) {
    return 0; // source bounds (overflow-safe: off <= srclen checked first)
  }
  if (s0_entry_tok != 0) {
    return 0; // bounded exhaustion: one outstanding snapshot per realm
  }
  if (incarnation_serial >= (uint64_t)INT64_MAX) {
    return 0; // no reuse on wrap: refuse instead
  }
  // Bounded copy INSIDE the call; no original pointer is retained.
  if (len > 0) {
    memcpy(s0_slot, src + off, (size_t)len);
  }
  incarnation_serial += 1;
  s0_entry_tok = incarnation_serial;
  s0_entry_len = len;
  return s0_entry_tok;
}

int32_t s0_writeback_v1(uint64_t realm, uint64_t tok, unsigned char *dst,
                        int64_t dstlen, int64_t off, int64_t len) {
  // Realm preflight: unknown/closed realm or mismatch.
  if (!s0_realm_open || realm != s0_realm_live) {
    return S0_REALM_MISMATCH_CLOSED; // -6
  }
  // Token preflight under the same check ordering as the candidate:
  // live-entry lookup first.
  if (tok == 0 || tok != s0_entry_tok) {
    return S0_STALE_REVOKED; // -5
  }
  // Increment activeOps BEFORE dropping any guard (single-threaded
  // model: no lock exists, but the counter mirrors the protocol).
  s0_active_ops += 1;
  // Whole preflight runs BEFORE the first store.
  if (dst == NULL || dstlen < 0 || off < 0 || len < 0) {
    s0_active_ops -= 1;
    return S0_WB_OFFSET_BOUNDS; // -2 (negatives refused defensively)
  }
  if (len != s0_entry_len) {
    s0_active_ops -= 1;
    return S0_WB_LENGTH_MISMATCH; // -1
  }
  if (off > dstlen || len > dstlen - off) {
    s0_active_ops -= 1;
    return S0_WB_OFFSET_BOUNDS; // -2 (overflow-safe ordering)
  }
  // NOTE (-3/-4): frozen/mutability and destination lifted-cell scan
  // are managed-runtime checks with no native payload meaning; this
  // oracle treats every supplied dst as mutable plain bytes.
  if (len > 0) {
    memcpy(dst + off, s0_slot, (size_t)len); // bounded copy
  }
  s0_active_ops -= 1;
  return S0_OK;
}

int32_t s0_release_v1(uint64_t realm, uint64_t tok) {
  // Invalidation is table-state only: never touches payload pins.
  if (!s0_realm_open || realm != s0_realm_live) {
    return S0_RELEASE_REALM_MISMATCH_CLOSED; // -2
  }
  if (s0_active_ops > 0) {
    return S0_BUSY; // -7: never falsely succeed while a borrow is active
  }
  if (tok == 0 || tok != s0_entry_tok) {
    return S0_RELEASE_STALE_UNKNOWN; // -1: stale/repeated/unknown
  }
  // Atomically revoke on zero active ops (single-threaded model).
  s0_entry_tok = 0;
  s0_entry_len = 0;
  return S0_OK; // 0: invalidated
}
