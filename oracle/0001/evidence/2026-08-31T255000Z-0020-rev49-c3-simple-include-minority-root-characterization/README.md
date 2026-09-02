# 255000Z — minority-root characterization (16 seeds)

Read-only on preserved `6i4sqadh` vs `s2cc547l`. Follows 254000Z permitted action.

## Headline

| item | value |
| --- | --- |
| minority seeds covered | 16/16 |
| true independent roots (usage-imports equal) | 5 |
| import propagation / mixed | 11 |
| all 16: equal `.hs` + equal `.o` | yes |
| `fix_surface_named` | false |

### Independent roots
- host `Data.Format` (no `$out` UsageFile token)
- host `Data.Time.Calendar.MonthDay` (no token)
- host `Data.Time.LocalTime.Internal.Foreign` (token + local ABI)
- haskeline `.../Posix/Encoder` (token + local ABI)
- build/build `MonthDay` (GHC 9.8.4 reader)

### Candidate fix surfaces (stated, not authorized)
1. **CANDIDATE_A** — iface ABI / declaration-fingerprint determinism over equal Core/.o
2. **CANDIDATE_B** — UsageFile `$out` path stabilization (token portion only)

Package-db / cabal / setup / non-host-ghc tools remain **open**. No impl/build/retry/Rule-14/AC6/push.

## Correction — 2026-09-02T12:13:00Z (additive, does not replace the above)

H1 above ("same family as prior Unique/-j1 / object-determinism investigations")
was retracted by `2026-09-01T010000Z-…-source-under-out-abi-control/conclusion.json`
(`errata_to_255000Z`) and that retraction was accepted with errata by
`2026-09-01T011000Z-…-review/conclusion.json`. **That reclassification is now
itself superseded and H1 is restored.** A delete-and-rebuild (not a same-drv
`--check` comparison, so the scratch-path rewrite mechanism the 010000Z
package investigated cannot apply) of the identical native-GHC oracle
derivation at the identical `$out`, done as part of an adversarial review
dated 2026-09-02, came back negative (`bin/ghc` differs, `lib/` differs) and
identified two real, source-verified Unique-order-dependent defects: `Ord
Name` sorting export warnings by Unique (`compiler/GHC/Tc/Gen/Export.hs:663`,
verified directly against `.cache/ghc-native/src/compiler/GHC/Types/Name.hs`'s
`cmpName = … nonDetCmpUnique …`), and a Core-level join-point-vs-duplication
flip in `GHC.Cmm.Info.Build` outside `-fobject-determinism`'s guarantee. Full
FACT/INFERENCE/HYPOTHESIS detail, with UNVERIFIED markers where this
correction did not independently re-derive a claim, is in
`conclusion.json`'s `correction_2026-09-02` block. Neither the original
16-seed characterization above nor the 010000Z/011000Z packages are deleted
or rewritten; both intermediate packages now carry their own dated
`superseded_2026-09-02` cross-reference to this correction. No
impl/build/retry/Rule-14/AC6/push is authorized by this correction.
