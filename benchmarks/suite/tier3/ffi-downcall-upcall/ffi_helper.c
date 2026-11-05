/* SPDX-License-Identifier: Apache-2.0 */
/* Tier 3 family 21 C11 helper (Section 9).
 * One allowlisted hashed library with public fixed-width types, compiled
 * once outside measured runtime intervals and bound identically for both
 * targets. Provides an unsigned arithmetic downcall transform and a
 * synchronous callback trampoline.
 */
#include "ffi_helper.h"
#include <stddef.h>

uint32_t bench_transform(uint32_t x) {
    return x * 2654435761u + 1013904223u;
}

uint32_t bench_call_cb(bench_cb_t f, uint32_t x) {
    if (f == NULL) {
        return 0u;
    }
    return f(x);
}

void bench_noop(void) {
}
