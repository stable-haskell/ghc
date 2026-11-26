// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
// Minimal C RTS stub for the WO60 FFI downcall cells: two pure,
// deterministic integer helpers linked as a test .dylib. The LLVM
// modules call these directly (unsafe-downcall) or through a
// GOT-dispatch trampoline (safe-downcall) with zero casts.
#include <stdint.h>

int64_t wo60_ffi_add(int64_t a, int64_t b) { return a + b; }

int64_t wo60_ffi_muladd(int64_t a, int64_t b, int64_t c) {
  return a * b + c;
}
