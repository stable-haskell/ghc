<!-- SPDX-License-Identifier: Apache-2.0 -->
# D7 — Check Paths src-hash MD5 provenance hunt

Goal 0020 active. Read-only. No oracle build. No recipe edit. No retry/wire20/commit.

Parent: `2026-08-26T030500Z-0020-rev47-d6-src-hash-characterization-adversarial-review` (D7 permitted).

## Targets (FACT)

| Module | Check `.hi` `src hash` (MD5 hex) | Preserved `.hs` MD5 (baseline hi src) |
|--------|----------------------------------|----------------------------------------|
| Paths_Cabal | `569b96ae469fabf37c7da88f942da80b` | `eafa2c921a78178169d018b0f386ab51` |
| Paths_haddock_api | `080a2e0c8d4dfa6316284c6f95158491` | `f86ae5413fd67d6a5b707e07108c6b52` |

Per D6 @ pin `2c2ebfa8…`, `src hash` = MD5 of the bytes of the path GHC hashed at compile time (`getFileHash`).

## Scope (FACT)

| Tree | Path | Regular files hashed | Symlinks seen (not followed) | Target MD5 matches |
|------|------|----------------------|------------------------------|--------------------|
| baseline_out | `/nix/store/rrrvffhf…-ghc-jvm-native-oracle-9.14` | 23474 | 7 | **0 / 0** |
| check_out | `/nix/store/mbc1anad…-ghc-jvm-native-oracle-9.14` | 23474 | 7 | **0 / 0** |
| check_preserved_copy | `.cache/forensics/rev47-170000Z/mbc1anad…` | 23474 | 7 | **0 / 0** |
| ghc_src_pin | `/nix/store/vxm9dwf6…-source` @ `2c2ebfa8…` | 25544 | 0 | **0 / 0** |
| evidence_170000Z | this evidence dir (build logs, rsp/config candidates, diagnostics) | 163 | 0 | **0 / 0** |

- **Symlink policy:** `os.walk(followlinks=False)`; hash only `S_ISREG`; symlink entries counted, not hashed as link targets.
- **Skipped dir names:** `.git`, `.cache`, `__pycache__`, `node_modules` (none present under the store outs).
- **Fabricated variants:** none. No synthetic Paths_*.hs / preprocessor temps / rsp-derived content invented for hashing.
- **Preserved build artifacts:** only the forensics check-out copy exists under `.cache/forensics/rev47-170000Z/`; it was fully hashed. Evidence tree includes logs/JSON/ndjson/show-iface extracts.

Wall ≈ 59.4s. Driver: `run_diagnostics_d7.py`.

## Absence conclusion (FACT)

**ABSENT:** Neither check Paths `src hash` MD5 appears as the content hash of any regular file in the complete baseline out, complete check out, preserved check copy, pinned GHC source tree, or 170000Z evidence tree.

Negative control (hasher correctness): preserved Paths_*.hs MD5s **were** found under the check out (e.g. `…/Cabal-…/build/autogen/Paths_Cabal.hs` → `eafa2c92…`; haddock autogen → `f86ae541…`).

## Hex-string search (FACT; not content MD5)

Bounded text scan of `evidence_170000Z` + D6 review dir (2568 files; skip >50 MiB; text-ish suffixes only):

| Hex | Files mentioning string |
|-----|-------------------------|
| `569b96ae…` | 46 |
| `080a2e0c…` | 44 |
| baseline controls `eafa2c92…` / `f86ae541…` | 46 each |

Hits are **diagnostic/census/review JSON and show-iface extracts** that *record* the hashes — not a file whose bytes MD5 to those values. No source-backed candidate content variants beyond preserved Paths_*.hs were available to hash.

## Inference (labeled)

**INFERENCE:** The bytes GHC MD5'd for check Paths_Cabal / Paths_haddock_api Self-Recomp `src hash` are **not** present in any preserved post-build tree searched here. They were compile-time-only inputs (path and/or content no longer in outs), or were never materialised into the surviving filesystem. This does **not** name a recipe fix.

## Gates

`fix_permitted` / `retry` / `wire20` / AC6: **false** pending fresh adversarial review.

## Artifacts

- `d7-summary.json`
- `md5-scan-{baseline_out,check_out,check_preserved_copy,ghc_src_pin,evidence_170000Z}.json`
- `hash-string-search.json`
