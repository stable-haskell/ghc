<!-- SPDX-License-Identifier: Apache-2.0 -->
# libffi C source keep-relative (123900Z)

After valid-supervised wire 12 (`120500Z`) failed `host:libffi-clib`.

| Role | SHA-256 |
|------|---------|
| Base (103500Z live) | `a8dcd96f…` |
| Proposed / live | `14c75b4d…` |

## Facts (no speculation)

1. Wire 12 package log ends with `ar: …/build/src/prep_cif.o: No such file`
   after `2 warnings generated.` for deprecated `ffi_java_*`.
2. Incomplete out `3zm5xh74…`: Mach-O `.o` files exist under
   `stage2/src/libffi-clib-3.5.2/src/` (including `java_raw_api.o` and
   `prep_cif.o`); `build/.../build/src/` is absent.
3. Successful 104000Z and wire-10 libffi package logs contain the **same**
   deprecated warnings + `2 warnings generated.` then install — warnings are
   **incidental**.
4. Offline GHC 9.8.4: absolute `.c` + `-odir` writes `.o` beside the source;
   relative `.c` honors `-odir` (see `offline-ghc-odir-placement.txt`).
5. 103500Z `resolve_relative_source_filename` used full `SOURCE_SUFFIXES`
   (includes `.c`) on every `no_out_optp` transform — absolutized libffi
   `src/prep_cif.c`.

## Fix

Restrict `resolve_relative_source_filename` to `HASKELL_SRC_SUFFIXES` only.
