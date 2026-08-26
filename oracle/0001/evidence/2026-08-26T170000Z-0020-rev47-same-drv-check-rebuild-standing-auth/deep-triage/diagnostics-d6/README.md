<!-- SPDX-License-Identifier: Apache-2.0 -->
# D6 — GHC 9.14 Self-Recomp / ABI / interface hash characterization

Goal 0020 active. Read-only. No oracle build. No recipe edit. No retry/wire20/commit.

Parent: `2026-08-26T025500Z-0020-rev47-d5-paths-usage-hash-adversarial-review` (D6 permitted).

## Pin (FACT)

| Item | Value |
|------|-------|
| Profile | `stable-ghc-9.14` (ADR 0007) |
| Rev | `2c2ebfa8a18a017f023d3681efc98e6731281abd` |
| narHash | `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=` |
| Store | `/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source` |
| Lock | `flake.lock` + `sources/manifest.json` |

## Source-backed field meanings (citations)

| show-iface label | GHC field | Writer / formula | Citation @ `2c2ebfa8…` |
|------------------|-----------|------------------|-------------------------|
| `src hash` | `mi_sr_src_hash` | `= ms_hs_hash` ← `getFileHash(source)` = **MD5 of file bytes** | `Recomp/Types.hs:65-66`; `Make.hs:127`; `Execute.hs:731,751`; `Fingerprint.hs:74-87` |
| `ABI hash` | `mi_mod_hash` = `mi_abi_mod_hash` | Fingerprint of sorted decl hashes + export avails + orphan-like + … | `ModIface.hs:177-183,524-525`; `Recomp.hs:1462-1473`; `Load.hs:1144` |
| `interface hash` | `mi_iface_hash` | `computeFingerprint (abi_mod_hash, mi_self_recomp_info, mi_deps)` | `Recomp.hs:1213-1221`; `Load.hs:1145` |

Self-Recomp on-disk order (`Recomp/Types.hs:86-102`): `src_hash`, lazy `usages`, `flag_hash`, `opt_hash`, `hpc_hash`, `plugin_hash`.

Recomp check compares `mi_sr_src_hash` to current `ms_hs_hash` (`Recomp.hs:399-400`).

## Paths_* findings (FACT)

| Module | Preserved `.hs` MD5 | `.hi` src hash baseline | `.hi` src hash check |
|--------|---------------------|-------------------------|----------------------|
| Paths_Cabal | `eafa2c921a78178169d018b0f386ab51` | **same** | `569b96ae469fabf37c7da88f942da80b` ≠ file |
| Paths_haddock_api | `f86ae5413fd67d6a5b707e07108c6b52` | **same** | `080a2e0c8d4dfa6316284c6f95158491` ≠ file |

- Preserved autogen `.hs` byte-identical baseline vs check.
- Check `.hi` **src hash does not MD5-match** any searched `.hs/.h/.hi/.o` under those package trees.
- Per formula, different `src hash` ⇒ different `mi_self_recomp_info` ⇒ different **interface hash** even if ABI were equal. Observed: ABI + interface + src all differ.
- Binary: first divergence at **offset 13** (post version/table header); ~9k differing bytes.

## GHC.Internal.Base / Types (FACT)

| Module | ABI | src | flags/opt/hpc/plugin | show-iface line diffs | Binary first diff |
|--------|-----|-----|----------------------|-----------------------|-------------------|
| Base | equal | equal | equal | **1** (interface hash only) | offset **13**, ~105k bytes |
| Types | equal | equal | equal | **1** (interface hash only) | offset **13**, ~102k bytes |

Printed Self-Recomp + deps equal. Large on-disk divergence fits dictionary emission (`Binary.hs:1744-1745` `nonDetEltsUFM` with indices). Interface-hash-only drift with equal printed `(ABI, Self-Recomp, deps)` remains open between: unprinted fingerprint-input difference vs nondeterministic fingerprinting of equal-looking structures.

## Gates

`fix_permitted` / `retry` / `wire20` / AC6: **false** pending review.

## Artifacts

- `d6-summary.json`, `citations.json`
- `excerpts/*.txt` (verified line excerpts from pinned tree)
- `bindiff/*.{bindiff.json,orig.norm.txt,check.norm.txt}`
