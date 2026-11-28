// SPDX-License-Identifier: Apache-2.0
// Fixture for the "monolithic RTS coupling fails standalone link"
// regression leg: it calls an RTS allocator the way in-tree linker
// code does (`stgMallocBytes` in `rts/linker/*.c`), so linking it
// without the full RTS fails with undefined symbols, while the
// extracted `liblink` links standalone.
#include <stddef.h>

void *stgMallocBytes(size_t n, const char *msg);

void *rts_coupled_alloc(size_t n) {
    return stgMallocBytes(n, "rts-coupled-fixture");
}
