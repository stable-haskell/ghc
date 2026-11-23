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
