# Next-GHC Version-Adapter Drill (Goal 0019)

Executable maintenance-model drill for INV-COMP-002: a structured
`9.16-preview` drifted STG input AST is translated
field-by-field through the thin `adapt_ghc916_preview_to_jstg(...)`
adapter into a complete JSTG document and validated with the real
repository JSTG validator (`jstg2/validate.py`). A single-field
variant input must validate under a different digest, proving the
adapter genuinely translates its input. An unmapped experimental
construct must be refused fail-closed through the real adapter text
classifier (`patches/ghc/adapter/refuse.py`). The drill is
adapter-only: `jvm/compiler/` and `jvm/rts/` require zero changes.

## Drill specification

- adapter function: `adapt_ghc916_preview_to_jstg` in `scripts/build_release_manifest.py`
- validator: `jstg2/validate.py` (real JSTG v2 validator)
- text classifier: `patches/ghc/adapter/refuse.py:classify_text+forms_in_dump`
- pinned post-unarise fixture `jstg2/fixtures/pos.C5Unar-O0.json`:
  structural reference for the translator code only, never read at runtime

## Drift table (simulated 9.16 post-unarise changes)

| id | 9.16 shape | adapter action |
|---|---|---|
| drift-version-tag | post-unarise STG input carries version tag 9.16-preview | validate ghc_version == 9.16-preview and record it in producer.ghc; any other version is refused fail-closed |
| drift-node-tags | 9.16-specific node tags StgRhsClosureV916, StgOpAppV916, StgConAppV916, StgLitV916 | translate each known tag into its canonical JSTG node; any unknown tag is refused fail-closed |
| drift-primop-renames | 9.16-renamed primop spellings IntAdd916#, IntSub916#, IntMul916# | map to canonical +#, -#, *#; any unmapped primop (e.g. GHC916ExperimentalUnmappedOp#) is refused fail-closed |
| drift-algtype-reps | 9.16 algebraic datatype declarations with con_tag_v916 and arg_prim_reps_v916 (e.g. IntRep) | translate into canonical constructors/tycons entries; unknown rep tags are refused fail-closed |
| drift-literals | integer literal operands carried as StgLitV916 lit_int fields | translate verbatim into canonical number literals, so the output digest depends on every input literal |

## 9.16 primop renames

- `IntAdd916#` maps to `+#`
- `IntSub916#` maps to `-#`
- `IntMul916#` maps to `*#`

## Leg A: positive input-driven adaptation

- canonical JSTG sha256: `a8fe86b38ed92233e4f5eb43e4a6c6021dc23a82536ccb58eca69072b5d2e284` (1821 bytes)
- two adapter runs byte-identical: `True`
- real-validator errors: `0`
- sensitivity variant (lhs_lit 40 -> 99 in drillAdd):
  sha256 `9f03aa139a50d0dfe601a0b2c8f6e6a6b646abd3879de383589df09cfac915b7`,
  validation errors `0`,
  digests differ `True`
- backend/RTS files modified: `0`
- leg verdict valid: `True`

## Leg B: negative unmapped-construct refusal

- input primop: `GHC916ExperimentalUnmappedOp#`
- negative dump sha256: `10d1fa9bc0f7c91d4b005d59f686a6f9690d0bbe6fe500d2dc447a1e58bf9371`
- forms extracted by the real adapter classifier: `+#, GHC916ExperimentalUnmappedOp#`
- unmapped form visible to classifier: `True`
- classification verdict: `refuse`
- classification reason: `unclassified-stg-form`
- classification unclassified forms: `GHC916ExperimentalUnmappedOp#`
- adapter ValueError on unmapped primop: `True`
- refused: `True`
- diagnostic: `REFUSE module=Drill916 source=Drill916.hs:missing form=GHC916ExperimentalUnmappedOp# reason=unclassified-stg-form (R4.1)`
