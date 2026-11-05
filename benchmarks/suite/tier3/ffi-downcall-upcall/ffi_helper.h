/* SPDX-License-Identifier: Apache-2.0 */
/* Tier 3 family 21 C11 helper interface (Section 9). */
#ifndef GHCJVM_BENCH_FFI_HELPER_H
#define GHCJVM_BENCH_FFI_HELPER_H

#include <stdint.h>

typedef uint32_t (*bench_cb_t)(uint32_t);

uint32_t bench_transform(uint32_t x);
uint32_t bench_call_cb(bench_cb_t f, uint32_t x);
void bench_noop(void);

#endif
