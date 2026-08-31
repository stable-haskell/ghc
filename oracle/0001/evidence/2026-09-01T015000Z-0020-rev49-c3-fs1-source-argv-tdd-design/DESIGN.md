<!-- SPDX-License-Identifier: Apache-2.0 -->
# FS1 TDD design — source argv path control (015000Z)

Authorized by `013000Z` (`tdd_design_step_permitted`) and `014000Z` /
`review-596` (`fs1_tdd_design_permitted_after_tag`). **No production edit.**

## Intent

Encode failing-first obligations for **FS1_L1_source_under_out_abi**:

After `ghc_argv_after_transform` / `transform`, the GHC source-file argv token
for `$out`-rooted Haskell sources must be either:

1. a **relative** module path with `cwd` = module directory, or  
2. a **shared equal-length stable absolute prefix**

— not distinct realization-`$out` absolute `.hs` paths that embed into
SrcLoc/CallStack unfoldings at `-O` (012000Z offline FACT).

Must survive **both** absolutize sites (`transform` and
`ghc_argv_after_transform` ≈3891–3892). Does **not** cover `-I`/UsageFile
(**FS2** already present — preserve).

## Tests

`tests/provenance/test_optp_fs1_source_argv_tdd_015000Z.py`

- Green: design/permissions binding; current gap characterization; FS2 preserve.
- `@expectedFailure`: desired FS1 argv stabilization (red until implement).

## Permissions

`implementation_permitted=false`. Fresh review must decide whether to open
implementation. No Rule-14 / build / AC6 / push.
