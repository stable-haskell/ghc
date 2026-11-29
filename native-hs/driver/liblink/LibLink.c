// SPDX-License-Identifier: Apache-2.0
// Standalone `liblink` implementation. See LibLink.h for provenance.
//
// Deliberately RTS-free: allocation is plain malloc/free (the RTS linker
// uses `stgMallocBytes` because loaded code ranges are GC roots; a
// standalone embedding owns its handles instead, per INV-HEAP-002 the
// host object is not a Haskell heap root).
#include "LibLink.h"

#include <dlfcn.h>
#include <stdlib.h>
#include <string.h>

struct LibLinkHandle {
    void *dl_handle;
    int live;
};

static void store_err(char *errbuf, size_t errlen, const char *msg) {
    if (errbuf == NULL || errlen == 0) {
        return;
    }
    size_t n = strlen(msg);
    if (n >= errlen) {
        n = errlen - 1;
    }
    memcpy(errbuf, msg, n);
    errbuf[n] = '\0';
}

LibLinkHandle *liblink_load(const char *path, char *errbuf, size_t errlen) {
    if (path == NULL || path[0] == '\0') {
        store_err(errbuf, errlen, "liblink_load: empty object path");
        return NULL;
    }
    // Mirrors LoadNativeObjPosix.c: eager relocation (RTLD_NOW so missing
    // relocations fail here, not at first call) and RTLD_LOCAL so two
    // handles exporting the same symbol stay independent.
    // See Note [RTLD_LOCAL] in the pinned source.
    void *hdl = dlopen(path, RTLD_NOW | RTLD_LOCAL);
    if (hdl == NULL) {
        const char *dl_err = dlerror();
        store_err(errbuf, errlen,
                  dl_err != NULL ? dl_err : "liblink_load: dlopen failed");
        return NULL;
    }
    LibLinkHandle *handle =
        (LibLinkHandle *)malloc(sizeof(LibLinkHandle));
    if (handle == NULL) {
        dlclose(hdl);
        store_err(errbuf, errlen, "liblink_load: out of memory");
        return NULL;
    }
    handle->dl_handle = hdl;
    handle->live = 1;
    if (errbuf != NULL && errlen > 0) {
        errbuf[0] = '\0';
    }
    return handle;
}

void *liblink_resolve(LibLinkHandle *handle, const char *symbol) {
    if (handle == NULL || !handle->live || symbol == NULL ||
        symbol[0] == '\0') {
        return NULL;
    }
    dlerror(); // clear stale errors; dlsym reports NULL both ways
    void *addr = dlsym(handle->dl_handle, symbol);
    return addr;
}

int liblink_unload(LibLinkHandle *handle) {
    if (handle == NULL || !handle->live) {
        return -1;
    }
    handle->live = 0;
    dlclose(handle->dl_handle);
    handle->dl_handle = NULL;
    free(handle);
    return 0;
}
