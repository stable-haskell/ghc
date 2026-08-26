<!-- SPDX-License-Identifier: Apache-2.0 -->
# 021500Z — Rev47 check-rebuild mismatch adversarial review

Read-only cleared-context review of **170000Z** Rev47 same-drv `nix-build --check`
mismatch evidence after deep census (`deep-triage/`, wall 987.4s).

## Verdict (summary)

| Gate | Value |
|------|-------|
| Mismatch accepted | **true** |
| Nix nondeterminism | **proved** |
| AC6 | **false** |
| fix_permitted | **false** |
| retry_permitted | **false** |
| wire20_permitted | **false** |
| check_rebuild_consumed | **true** (163500Z single attempt used) |

**P0:** 2 · **P1:** 4

## Census validation

Independent recount of `deep-triage/hi-census.ndjson` matches
`triage-summary.json` (9558 rows; parse_ok 8301; parse_fail 1257).
See `census-validation.json`.

## Primary .hi buckets (parse_ok only, n=8301)

| Primary class | Count | Rate |
|---------------|------:|-----:|
| abi_or_src_changed | 3905 | 47.0% |
| flags_fingerprint_class | 3473 | 41.8% |
| interface_hash_only | 923 | 11.1% |

**raw_only_layout:** 0 (no parse_ok pair has all extracted hash fields equal).

### Why `ppr_norm_eq=0`

Among parse_ok pairs, **every** pair has at least one differing hash field in
`--show-iface` output. Path/nonce normalization does not remove hash lines.
This is **expected**, not a failed normalization.

### Why 1257 parse failures

All 1257 are **version_mismatch** (parser wanted 9140, file is 9084).
Location: `stage2` (644) + `cabal-store/stage2` (613). Bootstrap 9.8.4-format
interfaces under stage2 trees parsed with ghc-9.14. **Excluded** from semantic
rates per W19-ADV-P0-01. Complete with ghc-9.8.4 re-parse (diagnostic D1).

### lib/ Paths_* exceptions

`lib/.../Paths_Cabal.hi` and `Paths_haddock_api.hi`: **abi_or_src_changed**
with **flags fingerprint equal**; ABI + interface + src hash differ;
`first_diff_offset` 13. Not flags-fp-only (prior `run_forensics.py` empty-field
artifact corrected in deep census).

## bin/ghc vs wire-19

| | Wire-19 | Rev47 170000Z |
|--|---------|---------------|
| outside uuid/codesig diff | 0 | **84916** |
| masked payload equal | true | **false** |

## Contaminants

- setup-config changed: 78; **0** under `lib/` or `bin/`
- 48/78 equal after store+nonce norm (build-dir nonce only)

## Smallest next diagnostics

1. **D1:** ghc-9.8.4 re-parse of 1257 stage2 paths (read-only)
2. **D2:** bin/ghc payload region map at offset 1864+
3. **D3:** Paths_Cabal src-hash input forensics (read-only)

No build, retry, wire20, or recipe edit authorized by this review.
