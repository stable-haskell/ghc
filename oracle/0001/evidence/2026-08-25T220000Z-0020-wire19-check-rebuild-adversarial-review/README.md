<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire 19 check-rebuild — cleared-context adversarial review

Read-only review of
`oracle/0001/evidence/2026-08-25T112500Z-0020-p-det-optp-stage2-native-ghc-check-rebuild-standing-auth-wire-19/`
against HEAD `e754d222e3e7301f4266be798ae857e8750b159a`.

## Verdict

**Characterization is sufficient to prove AC6 failure and a real same-drv
check rebuild. It is not sufficient to authorize a bounded recipe fix.**

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |

## Confirmed (FACT)

1. Supervised argv was `nix-build …4wma2186….drv --check` with substitutes
   disabled; stderr opens with `checking outputs of '…4wma2186….drv'…` and
   ends with Nix `may not be deterministic`; wall ≈2562.4s; exit 1.
   This is a real check rebuild, not store-path reuse.
2. Baseline `1jsdhs6s…` NAR `sha256:1ppavbj5…` / `bin/ghc` `d48ea772…`
   still valid. Check `vpfkzw57…` invalid in Nix DB; NAR base32
   `095gbjnd…` independently re-hashed on preserved copy and on-disk
   invalid path; `bin/ghc` `c6627d61…` matches preserved copy.
3. Tree lists equal (22080); **13556** content diffs; **every** `.hi`
   differs (11367/11367); 1665 `.o`; `bin/ghc` among them.
4. For `bin/ghc` only: byte diffs are LC_UUID (16) + LC_CODE_SIGNATURE
   (1053) = 1069; zero payload outside those regions; zero sandbox
   `/nix/var/nix/builds/` nonces in either binary; both embed registered
   out `1jsdhs6s…` 323×.
5. Sample lib `.hi` (`Dummy.hi`, `Prelude.hi`): ABI equal; flags
   fingerprint + interface hash differ; first binary diff often offset 13
   (5418 files). Distinct from the early sandbox-nonce OptP class
   documented in `2026-08-20T192200Z-0020-rebuild-forensics`.
6. Wire 19 / Goal / progress correctly leave AC6 false and forbid retry /
   wire 20 / fix until this review.

## Defects (see `findings.json`)

- **P0 (2):** (1) cabal-store “identical `--show-iface` / identical parsed
  fields” claim is methodological false (version mismatch errors compared);
  (2) dominant `.hi` causal input not isolated — flags-fingerprint drift is
  a symptom class, not a root cause permitting a fix.
- **P1 (5):** sample bias / “ABI often equal” overclaim; multi-class `.hi`
  under-stated in Goal/progress; `.o`/other binaries uncharacterized;
  parent-commit label inconsistency; progress “Root cause” OptP note can
  be misread as current wire-19 cause.

## Must be true before any bounded fix may be proposed

1. Population census of `.hi` semantic classes (flags-fp-only vs ABI/src
   drift vs other), not sample slogans.
2. Falsifiable isolation of the **input** that changes flags fingerprint
   across two builds of drv `4wma2186…` (not merely restate that the
   fingerprint differs).
3. Explicit rejection of UUID-only or sandbox-nonce-OptP “fixes” as
   sufficient for AC6 on this evidence.
4. Honest disposition of Paths_* ABI/src-hash samples and of stage1
   cabal-store `.hi` (iface version 9084 vs lib 9140).
5. Coordinator-recorded `fix_permitted=true` only after the above; this
   review does **not** grant it.

Prior class context (`192200Z` nonce OptP; `071800Z` E5 flags-fp/UUID)
is lineage only — not current truth for a recipe edit.
