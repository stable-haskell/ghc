<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 flags-fingerprint causal isolation (234500Z)

Goal 0020 **active**. AC6 **false**. `fix_permitted` **false**.
No live recipe edit. No wire 20. No standing-auth retry. No push.

Parent hold: `2026-08-25T231000Z-0020-wire19-hold-census-fix-sufficiency-review`
(base `9370d56` at start of this slice).

## Verdict

**Causal input across the two `4wma2186…` realizations remains UNKNOWN.**

This slice maps the GHC algorithm, extracts wire-19 sample fingerprints,
falsifies several candidates (including the only setup-config string
diffs), and proves which DynFlags members *can* change the flags
fingerprint in bounded micro-compiles. It does **not** reproduce either
observed wire-19 Dummy/Prelude fingerprint or name the exact field that
differed between those two builds.

## Algorithm (FACT)

Pinned stable-ghc-9.14 `2c2ebfa8…` —
`compiler/GHC/Iface/Recomp/Flags.hs` → `fingerprintDynFlags` builds an
`IfaceDynFlags` and `computeFingerprint`s it. Field order (Binary put_):

1. `ifaceMainIs` — main-is when this module is main
2. `ifaceSafeMode`
3. `ifaceLang` / `ifaceExts` — language + extension flags
4. `ifaceCppOptions` — includes (`flattenIncludes` minus implicit quote
   paths, `normalise`d), `picPOpts`, `opt_P_signature`
5. `ifaceJsOptions` — same includes/pic; `opt_JSP_signature`
6. `ifaceCmmOptions` — same includes/pic; `opt_CmmP_signature`
7. `ifacePaths` — only `[hcSuf]` (see Note [path flags…]: `-i`/`-odir`/…
   omitted from this list; **but** `-outputdir` still affects includes via
   `setStubDir` → `addGlobalInclude`)
8. `ifaceProf` / `ifaceTicky` / `ifaceCodeGen` / `ifaceFatIface` /
   `ifaceDebugLevel` / `ifaceCallerCCFilters`

Separate hashes (not the “flags fingerprint” line): `fingerprintOptFlags`,
`fingerprintHpcFlags`.

GHC 9.8.4 counterpart (stage1 host compiler family): same conceptual
inputs, but fingerprints a tuple rather than a named `IfaceDynFlags`
record; still hashes includes + `opt_P_signature` + codegen/ticky/etc.
Sources: `sources/GHC.Iface.Recomp.Flags.hs.9.14` and `.9.8.4`.

`--show-iface` exposes the fingerprint as `flags: fingerprint: <md5>`.
Detailed `IfaceDynFlags` requires `-fwrite-if-self-recomp-flags` at
compile time. Wire-19 `.hi` files have **no** detailed flags
(`flags: no detailed info…`).

## Wire-19 sample fingerprints (FACT)

| Path | baseline FP | check FP | ABI/src/opt |
|------|-------------|----------|-------------|
| `lib/.../ghc-prim/.../Dummy.hi` | `d5aff65c…` | `ad5e2fcd…` | equal |
| `lib/.../base/.../Prelude.hi` | `11e6bb7c…` | `91ff9e96…` | equal |
| stage2 build `Dummy.hi` | same as lib | same as lib | equal |

See `forensics/sample-fingerprints.json`.

## Setup-config / argv reconstruction (FACT)

`ghc-prim` `setup-config` differs by **60 bytes / 3 strings only**:
sandbox package source, `-optc-ffile-prefix-map`, `-ghcversion-file`
(`nix-16175-…` vs `nix-42115-…`). After nonce normalization, string sets
are **identical**. Both embed registered out `1jsdhs6s…` (not
`vpfkzw57…`). `e4-host-ghc/bin/ghc` byte-identical across outs.
`cabal_macros.h` identical. `lib/settings` identical.

## Micro-experiments (FACT) — shared `-outputdir`

Preserved 9.14 compiler; temp dir; offline; 60s timeout; `-fwrite-if-self-recomp-flags`.
Results: `micro/results.json`.

| Candidate | Result |
|-----------|--------|
| Identical argv twice | **equal** FP (repeatable) |
| `-ghcversion-file` path A vs B | **equal** to control (not hashed) |
| `-optc-ffile-prefix-map` A vs B | **equal** to control (not hashed) |
| `-i` importPaths A vs B | **equal** to control (not hashed) |
| `-I` include A vs B | **differ** (hashed) |
| `-optP-DFOO=1` vs `=2` | **differ** (hashed) |
| `-fobject-determinism` on/off | **differ** (hashed) |
| Distinct absolute `-outputdir` A vs B | **differ** (hashed via stub include) |
| Match wire-19 Dummy/Prelude FPs | **not reproduced** |

## Labels

- **FACT:** Algorithm + ordering documented; wire-19 FPs extracted; setup-config
  only-nonce diffs; micro falsifies ghcversion/prefix-map/`-i` as hashed;
  micro proves `-I` / `-optP-D` / `-outputdir` / `-fobject-determinism` change FP.
- **FALSIFIED as wire-19 setup-config cause:** the three nonce strings (not
  members of `fingerprintDynFlags`; micro confirms).
- **HYPOTHESIS (not cause):** compile-time absolute stub/`-outputdir` (or
  another hashed include/`opt_P` member) differed between realizations even
  though nonce-normalized setup-config strings match — **unproven** without
  fwrite capture from both builds.
- **UNKNOWN:** which `IfaceDynFlags` member differs on wire-19 Dummy/Prelude.

## AC6 / gates

AC6 false. `fix_permitted` false. UUID/codesig-only and sandbox-nonce OptP
remain rejected as AC6-sufficient. No recipe edit authorized.
