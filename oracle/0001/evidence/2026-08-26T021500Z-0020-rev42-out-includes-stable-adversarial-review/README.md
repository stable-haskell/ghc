<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev42 out-includes stable — adversarial review (021500Z)

Cleared-context read-only review of the tested Revision 42 fix at HEAD
`4fffd35` (“Implement Rev42 out-includes stable rewrite for Dummy
flags-fp”), against parent cause evidence `014500Z` / `015500Z` and the
`020000Z` host-measurement package. No recipe/nix/helper edit in this
review. No wire 20. No standing-auth retry executed here. No push. No
full native-ghc build.

## Verdict

**Fix accepted for standing-auth retry consideration.** Rev42 stops
realization `$out` from entering `fingerprintDynFlags` includes for both
Cabal `-I$out/…` and outdir/stubdir-family paths (relative
`.p-det-optp-out-stable/…` + autogen materialize + outdir copy-back),
without hardcoding wire-19 store hashes or substituting the check store
output. Live suite
`tests.provenance.test_optp_stage2_out_includes_stable_020000Z` passed
(10/10), including Dummy two-realization flags-fp equalization +
copy-back.

| Gate | Value |
|------|--------|
| AC6 | **false** |
| `fix_accepted_for_retry_consideration` | **true** |
| `retry_permitted` | **true** (supervised standing-auth check-rebuild only) |
| `wire20_permitted` | **false** |
| Goal complete | **false** (not marked) |

## Adversarial Q&A

1. **Correctness (both path families, no hash hardcode)?** **FACT:** yes
   for the Dummy/`$out`-optP library path. Helper SHA-256 `8bfec1bb…`
   contains neither wire-19 store prefixes nor Dummy FP literals;
   `stabilize_out_rooted_includes_and_outdirs` maps via
   `out_relative_suffix` + `hashed_rel(suffix)`. Second
   `absolutize_non_optp_path_args` preserves SHADOW tokens. Dummy FPs
   equalize across two synthetic realization outs (live GHC).
2. **Concurrency?** **FACT:** per-cwd (or writable `source_dirs`/`roots`)
   SHADOW trees; concurrent transform smoke (suite + reviewer probe) shows
   no shared mutable collision across distinct cwds. **INFERENCE:**
   same-cwd parallel jobs sharing one outdir suffix share one shadow
   outdir (intended). `last_copyback` is process-local (one helper
   process per wrap).
3. **Copy-back / no RO store `.hi` into shadow?** **FACT:** outdir
   copy-back delivers `.hi`/`.o` (and listed suffixes) to the requested
   real trees; build-tree `-I` uses `include_dir` (no store artifact
   copy); autogen materialize skips `.hi`/`.o`/`.a`. Reviewer probe:
   planted store `.hi`/`.o` under `$out/build` did not appear in shadow.
4. **Response files?** **FACT:** suite
   `test_rsp_expansion_preserves_stabilize` — unique `@rsp` under SHADOW;
   body retains SHADOW tokens and does not reintroduce `$out` include
   paths.
5. **hsc2hs / `no_out_optp`?** **FACT:** suite
   `test_no_out_optp_hsc2hs_branch_not_stabilized` — empty `out_files` →
   no stabilize / empty copyback; `-odir` stays absolute under `$out`.
6. **Evidence hygiene?** **FACT:** P1-02 closed at `d8915db` (driver
   regenerates path-subset/strict-one-var). `test_optp_out_stable.py`
   byte-identical to `870c296` (`4d4eed15…`); LiveRecipeWiredTests
   baseline failures recorded in
   `020000Z/baseline-live-recipe-wired-failures-on-870c296.json` without
   editing that test file.
7. **retry / wire20?** **INFERENCE:** `retry_permitted=true` —
   residual risk acceptable for Goal 0020 standing-auth supervised
   retry. `wire20_permitted=false` — missing prerequisite: a completed
   standing-auth check-rebuild with Rev42 plus adversarial triage;
   wire-19 ABI-src class (~31%) remains unaddressed; AC6 remains false.

## Finding counts

- P0 / critical: **0**
- P1 / high: **2** (do not block retry; keep wire20 false)

## Constraints honored

Recipe/nix/live-helper/tests (except this evidence dir + new
characterization test) untouched by this review. No push. No wire 20.
No standing-auth retry run. No full build.
