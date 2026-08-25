<!-- SPDX-License-Identifier: Apache-2.0 -->
# Diagnosis — wire 12 libffi prep_cif.o (123900Z)

## Exact failure (package log)

`ar` (clang-wrapper 21.1.8) missing:

`…/libffi-clib-…/build/src/prep_cif.o`

Compiler diagnostics for `java_raw_api.c` use **absolute** store paths and
print `error:` wrapping `-Wdeprecated-declarations`; log then says
`2 warnings generated.` Object `java_raw_api.o` exists under source `src/`.

## Filesystem (incomplete out `3zm5xh74…`)

| Path | Fact |
|------|------|
| `stage2/src/libffi-clib-3.5.2/src/prep_cif.o` | exists (Mach-O arm64) |
| `stage2/src/libffi-clib-3.5.2/src/java_raw_api.o` | exists |
| `…/build/src/` under package build dir | **absent** |
| Wire 10 out `47n1h5fq…` `…/build/src/prep_cif.o` | exists; src tree has **0** `.o` |

## Causal vs incidental

| Claim | Verdict |
|-------|---------|
| Deprecated `ffi_java_*` warnings caused ar failure | **False** — identical warnings on successful 104000Z/wire-10 installs |
| Absolute `.c` argv made GHC ignore `-odir` | **True** — offline GHC 9.8.4 repro |
| 103500Z broadened source absolutize to `.c` on `no_out_optp` | **True** — code + fail-first base helper |

Cabal builds libffi C via GHC `-c`/`-odir`/`-pgmc` (prior OptP capture shape).
