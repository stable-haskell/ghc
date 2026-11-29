// SPDX-License-Identifier: Apache-2.0
// Standalone `liblink` dynamic-object loader.
//
// Extraction of the host-object loading path from pinned
// stable-haskell/ghc @ 2c2ebfa (`$GHC_JVM_SRC/rts/linker/LoadNativeObjPosix.c`
// `loadObj`/`loadNativeObj`, symbol lookup in `rts/linker/SymbolExtras.c`)
// with every RTS coupling stripped out: no `Rts.h`, no `stgMallocBytes`,
// no scheduler, no capability, no GC interaction. Plain ISO C + POSIX
// `dlfcn.h` only, so the library links standalone against libc.
//
// Provenance: see docs/architecture/ALPHA1-LIBLINK-TIMERMANAGER.md and
// patches/stable-ghc-alpha1/pr202-liblink-standalone.patch
// (stable-haskell/ghc PR #202 equivalent).
#ifndef LIBLINK_H
#define LIBLINK_H

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef struct LibLinkHandle LibLinkHandle;

// Load a native shared object (ELF `.so` / Mach-O `.dylib`), mirroring
// `loadNativeObj`'s `dlopen(path, RTLD_NOW | RTLD_LOCAL)` contract:
// dependencies relocate eagerly and the new symbols stay local to the
// handle (duplicate symbols across handles resolve independently).
// Returns NULL on failure and, when `errbuf` is non-NULL, stores a
// NUL-terminated diagnostic there (mirrors the `errmsg` out-param of the
// RTS linker's object-loading entry points).
LibLinkHandle *liblink_load(const char *path, char *errbuf, size_t errlen);

// Resolve a symbol from a loaded handle (mirrors `lookupSymbolInObj` /
// `SymbolExtras.c` lookup restricted to one object). Returns NULL when
// the handle or name is NULL or the symbol is absent.
void *liblink_resolve(LibLinkHandle *handle, const char *symbol);

// Unload a handle opened by `liblink_load` (mirrors `unloadObj`'s
// `dlclose` path). Returns 0 on success, -1 for a NULL handle.
// As with `free`, a handle must not be used after unload; pass NULL
// (never a dangling handle) to probe the refusal path.
int liblink_unload(LibLinkHandle *handle);

#ifdef __cplusplus
}
#endif

#endif // LIBLINK_H
