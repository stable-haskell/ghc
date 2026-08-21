<!-- SPDX-License-Identifier: Apache-2.0 -->
# E5 `.hi` field-by-field semantic diff

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe **not** edited.
No native-ghc derivation build. Check compiler **not** executed.
E6/E7 **not** started.

## Result

No live-recipe proposal. Six corresponding E5 `.hi` pairs differ in
exactly two pretty-printed fields: **flags fingerprint**
(`mi_sr_flag_hash`) and **interface hash** (`mi_iface_hash`). ABI,
src, opt/hpc/plugin, usages, exports, package deps, and decl
fingerprints are equal on every pair.

Pretty-print order prints interface hash **before** Self-Recomp
flags. The first *displayed* DIFF is therefore the interface hash.
The first *causal* field is the flags fingerprint. Interface hash is
`computeFingerprint (ABI, IfaceSelfRecomp, deps)`; with ABI, deps,
usages, and src equal, it follows the flags hash.

Usage hashes of importers are the imported module's **ABI**
(`mi_mod_hash`), not its interface hash and not its flags hash.
`Data.Maybe` and `Distribution.Backpack.Id` keep equal usages while
their imported modules still have unequal flags. The mismatch is a
**shared per-module flags root**, not downstream ABI/usage
propagation.

`IfaceDynFlags` is not stored in these `.hi` files
(`Opt_WriteSelfRecompFlags` off). The flags fingerprint cannot be
expanded to concrete include paths or DynFlags from the E5 bytes.

## Pairs

| id | kind | bytes orig/copy | first binary offset | flags orig | flags copy |
|---|---|---|---|---|---|
| ghc-bignum Dummy | dummy | 850/848 | 13 (RelBin layout) | `ece2d2f5…` | `0b108357…` |
| ghc-prim Dummy | dummy | 823/826 | 13 (RelBin layout) | `45ed78cd…` | `8344e60b…` |
| Data.Maybe | ordinary | 1070/1069 | 13 (RelBin layout) | `4be7eedd…` | `52af40e1…` |
| GHC.Internal.Data.Maybe | usage target | 3620/3623 | 13 (RelBin layout) | `f6a4fd85…` | `a2edd52a…` |
| Distribution.Backpack.Id | home usages | 9524/9524 | 31 (payload ULEB) | `891ebf7c…` | `b543c9d6…` |
| Distribution.Simple.Compiler | usage target | 151054/151054 | 31 (payload ULEB) | `37cee61a…` | `73630d24…` |

Original `.hi` files were not modified. Reader:
`llniv2pm…/bin/ghc --show-iface` only.

## Binary offsets are not the semantic field

Do not stop at byte 13. Magic `0x01FACE64` + version `"9140"` + empty
way occupy the first bytes. `writeBinIface` then writes a RelBin
forward pointer to ext-fields. Size-changing pairs move those
pointers (Dummy/Maybe offset 13 tracks the payload size delta).
Same-size pairs first differ later in fingerprint ULEB bytes.

Fingerprint `Binary` is two `Word64` via `putULEB128`. The file-size
delta on every pair equals
`uleb(flags_copy)-uleb(flags_orig) + uleb(iface_copy)-uleb(iface_orig)`.

## Recurse of opaque hashes

- **flags fingerprint** → `fingerprintDynFlags` / `IfaceDynFlags`
  (includes, `picPOpts`, `opt_P_signature`, `hcSuf`, `codeGenFlags`,
  `debugLevel`, …). Value **not** in E5 `.hi`.
- **interface hash** → `(mi_abi_mod_hash, mi_self_recomp_info, mi_deps)`.
- **ABI hash** → decls, export avails, orphan-like, anns, warns
  (equal on these pairs).
- **src hash** → source file (equal; Dummy `a0ab9e42…` matches E5).
- **usage mod hash** → imported `mi_mod_hash` (ABI). Confirmed:
  `Data.Maybe` uses `60eb1fdc…` = `GHC.Internal.Data.Maybe` ABI;
  `Id` uses `36b3cbfa…` = `Distribution.Simple.Compiler` ABI.

## Branch (secondary; recorded before workflows)

`stable-ghc-9.14` tip SHA
`2c2ebfa8a18a017f023d3681efc98e6731281abd` (GitHub API, recorded
before workflow inspection). Matches `flake.lock`. Branch `ghc-9.14`
is **rejected** (ADR 0007). See `quarantine/` and `ci-secondary/`.

## Layout

- `raw/orig`, `raw/copy` — `--show-iface` dumps
- `hex/` — first 64 bytes of originals
- `decoded/semantic-diff.json` — field-by-field decode
- `sources-ghc/` — excerpts bound to `2c2ebfa8`
- `ci-secondary/` — `stable-ghc-9.14` only
- `quarantine/` — `ghc-9.14` and 084600
- `proposal.md`, `conclusion.json`, `measurements.json`
