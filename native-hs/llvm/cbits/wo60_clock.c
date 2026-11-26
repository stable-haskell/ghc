// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
// Monotonic raw clock for WO60 warm-loop timing:
// clock_gettime(CLOCK_UPTIME_RAW) in nanoseconds.
#include <stdint.h>
#include <time.h>

uint64_t wo60_uptime_ns(void) {
  struct timespec ts;
  clock_gettime(CLOCK_UPTIME_RAW, &ts);
  return (uint64_t)ts.tv_sec * 1000000000ull + (uint64_t)ts.tv_nsec;
}

/* Opaque identity barrier for benchmark kernels: returns @x@, but the
 * compiler barrier (which clobbers the register holding @x@) keeps any
 * compilation unit that only sees the declaration from reasoning about
 * the result. Threading a kernel trip count or seed through this keeps
 * @opt -O2@ (and @clang -O2@ at link time) from constant-folding or
 * hoisting the kernel out of the timed bracket, while stdout is
 * bit-identical since the runtime value is exactly @x@. */
int64_t wo60_opaque_i64(int64_t x) {
  __asm__ volatile("" : "+r" (x));
  return x;
}
