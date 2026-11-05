/* SPDX-License-Identifier: Apache-2.0 */
/* Diagnostic-only native phase wrapper (Section 4).
 *
 * Ordinary cold-e2e measurements use the ordinarily linked executable.
 * This wrapper exists for phase diagnostics only: it brackets hs_init,
 * the exported Haskell bench entry point, and hs_exit with
 * clock_gettime(CLOCK_MONOTONIC) timestamps written to a sidecar file.
 * Application stdout semantics (output, exit status, flushing) must match
 * the ordinarily linked executable; the wrapper's own overhead is explicit.
 *
 * Build (diagnostic only):
 *   ghc -c BenchEntry.hs            # provides benchEntry :: IO Int
 *   cc -I$(ghc --print-libdir)/include native_main.c BenchEntry.o \
 *      -o native-phase-diag -lHSrts ...
 */
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <time.h>

#include "HsFFI.h"

/* Provided by the Haskell benchmark module:
 *   foreign export ccall benchEntry :: IO Int
 */
extern HsInt benchEntry(void);

static uint64_t now_ns(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (uint64_t)ts.tv_sec * 1000000000u + (uint64_t)ts.tv_nsec;
}

static void emit(const char *path, const char *event, uint64_t t) {
    FILE *f = fopen(path, "a");
    if (!f) {
        fprintf(stderr, "native_main: cannot open sidecar %s\n", path);
        return;
    }
    fprintf(f, "{\"clock_domain\":\"clock-monotonic\",\"event\":\"%s\",\"t_ns\":%llu}\n",
            event, (unsigned long long)t);
    fclose(f);
}

int main(int argc, char **argv) {
    const char *sidecar = getenv("GHCJVM_NATIVE_PHASE_SIDECAR");
    uint64_t t_entry = now_ns();

    hs_init(&argc, &argv);
    uint64_t t_init = now_ns();

    HsInt status = benchEntry();
    uint64_t t_main = now_ns();

    fflush(stdout);
    fflush(stderr);
    hs_exit();
    uint64_t t_exit = now_ns();

    if (sidecar && sidecar[0] != '\0') {
        emit(sidecar, "c_entry", t_entry);
        emit(sidecar, "hs_init_done", t_init);
        emit(sidecar, "haskell_main_done", t_main);
        emit(sidecar, "hs_exit_done", t_exit);
    }
    return (int)status;
}
