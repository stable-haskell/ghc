// SPDX-License-Identifier: Apache-2.0
// Standalone liblink test harness (zero mocks: real cc-built shared
// objects, real dlopen/dlsym/dlclose on the host OS).
//
// Usage:
//   test_liblink <probe.so> <dup_a.so> <dup_b.so> <scratch-dir>
//
// Prints one `ok <leg>` line per passing leg; any failure prints
// `FAIL <leg> ...` and exits nonzero.
#include <stdio.h>
#include <string.h>

#include "LibLink.h"

static int failures = 0;

#define CHECK(cond, leg)                                            \
    do {                                                            \
        if (cond) {                                                 \
            printf("ok %s\n", leg);                                 \
        } else {                                                    \
            printf("FAIL %s (line %d)\n", leg, __LINE__);            \
            failures++;                                             \
        }                                                           \
    } while (0)

int main(int argc, char **argv) {
    if (argc != 5 && argc != 6) {
        fprintf(stderr, "usage: test_liblink <probe> <dup_a> <dup_b> <dir> [archive]\n");
        return 2;
    }
    const char *probe_path = argv[1];
    const char *dup_a_path = argv[2];
    const char *dup_b_path = argv[3];
    const char *dir = argv[4];
    char err[512];

    // Positive: load + resolve + call through a relocated global.
    LibLinkHandle *probe = liblink_load(probe_path, err, sizeof err);
    CHECK(probe != NULL, "liblink-load-probe");
    int (*add)(int, int) = NULL;
    int *offset = NULL;
    if (probe != NULL) {
        add = (int (*)(int, int))liblink_resolve(probe, "liblink_probe_add");
        offset = (int *)liblink_resolve(probe, "liblink_probe_offset");
    }
    CHECK(add != NULL, "liblink-resolve-fn");
    CHECK(offset != NULL && *offset == 1000, "liblink-resolve-global");
    CHECK(add != NULL && add(40, 2) == 1042, "liblink-call-relocated");

    // Positive: duplicate symbols across handles stay independent.
    LibLinkHandle *ha = liblink_load(dup_a_path, err, sizeof err);
    LibLinkHandle *hb = liblink_load(dup_b_path, err, sizeof err);
    CHECK(ha != NULL && hb != NULL, "liblink-load-duplicates");
    int (*va)(void) = ha ? (int (*)(void))liblink_resolve(ha, "liblink_dup_value") : NULL;
    int (*vb)(void) = hb ? (int (*)(void))liblink_resolve(hb, "liblink_dup_value") : NULL;
    CHECK(va != NULL && vb != NULL, "liblink-resolve-duplicates");
    CHECK(va != NULL && vb != NULL && va() == 111 && vb() == 222,
          "liblink-duplicate-isolation");

    // Negative: missing symbol resolves to NULL, cleanly.
    void *missing =
        probe ? liblink_resolve(probe, "liblink_no_such_symbol_xyz") : NULL;
    CHECK(missing == NULL, "liblink-missing-symbol-null");

    // Negative: corrupt object bytes fail closed with a diagnostic.
    char corrupt[1024];
    snprintf(corrupt, sizeof corrupt, "%s/corrupt.so", dir);
    FILE *f = fopen(corrupt, "wb");
    if (f != NULL) {
        const char garbage[] = "this is not an object file, only garbage";
        fwrite(garbage, 1, sizeof garbage - 1, f);
        fclose(f);
    }
    err[0] = '\0';
    LibLinkHandle *bad = liblink_load(corrupt, err, sizeof err);
    CHECK(bad == NULL, "liblink-corrupt-refused");
    CHECK(err[0] != '\0', "liblink-corrupt-diagnostic");

    // Negative: empty path and NULL handle fail closed.
    CHECK(liblink_load("", err, sizeof err) == NULL, "liblink-empty-path-null");
    CHECK(liblink_load(NULL, err, sizeof err) == NULL, "liblink-null-path-null");
    CHECK(liblink_resolve(NULL, "liblink_probe_add") == NULL,
          "liblink-null-handle-null");
    CHECK(probe != NULL &&
              liblink_resolve(probe, NULL) == NULL,
          "liblink-null-symbol-null");
    CHECK(liblink_unload(NULL) == -1, "liblink-null-unload-refused");

    // Positive: the same path loads twice into independent handles
    // (mirrors GHCi reloading an object); both call, both unload.
    LibLinkHandle *probe2 = liblink_load(probe_path, err, sizeof err);
    CHECK(probe2 != NULL && probe2 != probe, "liblink-reload-independent");
    int (*add2)(int, int) = probe2 ?
        (int (*)(int, int))liblink_resolve(probe2, "liblink_probe_add") : NULL;
    CHECK(add2 != NULL && add2(1, 1) == 1002, "liblink-reload-calls");

    // Positive: unload succeeds; unloaded handles are never touched again.
    int unload_probe_ok = (probe != NULL) ? liblink_unload(probe) : -1;
    probe = NULL;
    CHECK(unload_probe_ok == 0, "liblink-unload-ok");
    int unload_probe2_ok = (probe2 != NULL) ? liblink_unload(probe2) : -1;
    probe2 = NULL;
    CHECK(unload_probe2_ok == 0, "liblink-unload-reload-ok");
    if (ha != NULL) {
        CHECK(liblink_unload(ha) == 0, "liblink-unload-dup-a");
    }
    if (hb != NULL) {
        CHECK(liblink_unload(hb) == 0, "liblink-unload-dup-b");
    }

    // Archive boundary (see Note [Static archive link path] in the
    // Makefile): a static archive is consumed at link time only. The
    // host dynamic loader cannot `dlopen` it, so `liblink_load` of an
    // archive path must fail closed with a diagnostic, never load.
    if (argc == 6) {
        const char *archive_path = argv[5];
        char aerr[512];
        aerr[0] = '\0';
        LibLinkHandle *ah = liblink_load(archive_path, aerr, sizeof aerr);
        CHECK(ah == NULL, "liblink-archive-load-refused");
        CHECK(aerr[0] != '\0', "liblink-archive-load-diagnostic");
    }

    if (failures == 0) {
        printf("liblink-harness-green\n");
    }
    return failures == 0 ? 0 : 1;
}
