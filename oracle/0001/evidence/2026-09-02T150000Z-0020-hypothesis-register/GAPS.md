<!-- SPDX-License-Identifier: Apache-2.0 -->
# GAPS: hypotheses with no regression test, and confirmed mechanisms not gated in `make check`

Companion to `HYPOTHESES.md`/`hypotheses.json`. This is the operator's
actual ask: fixes come with tests. For each gap: the smallest concrete test
that would catch a recurrence, the file it should live in, and the
Makefile target it should be wired into.

## 0. The single biggest structural gap: `native-ghc-recipe` is not part of `make check`

`Makefile:77` defines `native-ghc-recipe`, which runs **65 test modules**
(≈576 individual test methods, per `agent-scratch/2026-09-02-c3-host-link-slice.goal`:
*"native-ghc-recipe went from 10 failures to 0 over 576 tests"* — currently
all passing) covering nearly the entire rev42–rev49 reproducibility-wrapper
history, including the one landed regression test closest to H4
(`test_optp_stage2_rev49_t1b_check_stage1_macho_locus_003000Z.py`).

**None of it runs as part of `make check` or `make ready`.** Confirmed by
direct read of `Makefile:48` (`check:` deps) and `:101-102`
(`review-status:` calls only `scripts/review_status.py`, nothing else).
`native-ghc-recipe` is a fully standalone, manually-invoked target.

**Proposal:** add `native-ghc-recipe` to `check:`'s prerequisite list
(`Makefile:48`), or — if its runtime is too long for the fast `check` path
(untimed by this investigation; measure first with `time make
native-ghc-recipe`) — add a new, explicitly slower target (e.g. `check-full:
check native-ghc-recipe`) and document in `AGENTS.md`/the goal file that
`check-full` is the actual pre-completion gate, not `check` alone. Either
way, the current state — dozens of passing, load-bearing regression tests
that nothing in the documented workflow (`AGENTS.md` step 10: "Run narrow
tests, then `make check`, then `make ready`") actually requires — is itself
the gap.

---

## 1. H3 (Export.hs `Ord Name` sort, Root 1) — CONFIRMED mechanism, NO regression test

- **What exists:** `agent-scratch/2026-09-02-proxy-root1/CONCLUSION.json`
  (the confirming fixture) and `agent-scratch/2026-09-02-root1-fix/root1-stable-sort.patch`
  (the proposed one-line fix), both untracked scratch.
- **What's missing:** no file under `tests/` or `testsuite/` at all.
- **Smallest test to add:**
  1. `tests/provenance/test_export_warn_stable_name_cmp_root1.py` —
     recipe-pinning (no build): assert the pinned source at
     `compiler/GHC/Tc/Gen/Export.hs:663` (path resolved via
     `.cache/ghc-native/src/`) reads `stableNameCmp`, not `compare`, once
     the fix lands. Model on
     `tests/provenance/test_phase0_ac6_check_unsoundness_recipe.py`'s
     recipe-pinning style.
  2. Promote `agent-scratch/2026-09-02-proxy-root1/ProxyRoot1.hs` into a
     tracked fixture and add a live-compile assertion: compile it under the
     two opposed seeds used in the original proxy run, and assert warning
     order and ABI hash are now **identical** (currently: flip). This is
     the actual falsification test for the fix — the recipe-pin above only
     catches an accidental revert of the source line.
- **Makefile wiring:** new target `root1-export-warn-order-check:`, added
  to `check:`'s dependency list once the fix is verified to build.

## 2. H4 (`GHC.Cmm.Info.Build` join-point flip, Root 2) — UNVERIFIED, no test possible yet

This is not a "write the test" gap — it's a "the underlying claim has never
been independently checked" gap, which is worse. Order of operations:

1. **First:** independently verify the claim before writing anything.
   `agent-scratch/2026-09-02-second-realization/PRESERVATION.json` already
   preserves a hash-verified NAR of one side of the pair
   (`.cache/second-realization-preservation/yazzhana.nar`); the other side
   (`frvy7jwa`) is preserved similarly per `phase1-comparison`. Run the
   already-existing `agent-scratch/2026-09-02-phase1-comparison/compare_objects.py`
   (or `agent-scratch/2026-09-02-second-realization/compare_second.py`,
   which per the H2/H6 sub-investigation has never actually been run)
   between them, extract `GHC/Cmm/Info/Build.o` from both stage1 and
   stage2, and confirm or refute the 193,656/193,336-byte claim with
   `objdump`/`nm`. **No new build is required for this** — it's pure
   analysis of already-preserved artifacts.
2. **If confirmed:** add a recipe-pinning test analogous to
   `tests/provenance/test_optp_stage2_rev49_t1b_check_stage1_macho_locus_003000Z.py`,
   naming the exact join-point/duplication decision site once it is
   identified in `GHC.Cmm.Info.Build`'s source, and wire it into `check:`.
3. **If refuted:** formally mark H4 REFUTED in this register and, more
   importantly, in `oracle/0001/evidence/2026-08-31T255000Z-…/conclusion.json`'s
   correction chain and `agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`'s
   — three documents currently cite it as live; none should keep doing so
   uncorrected.

## 3. H5 (152-file nonce census) — count exists only as prose

- **What's missing:** a committed scan script and a pinned expected-output
  artifact. The only test that currently exists
  (`tests/provenance/test_phase0_ac6_check_unsoundness_recipe.py`) pins a
  trivial synthetic `selfref-nonce` proxy, not the real 152-file oracle
  measurement.
- **Smallest test to add:**
  1. `scripts/census_build_dir_nonce.py` — a small, reusable scan (already
     effectively written ad hoc by whoever produced `PLAN.md:165`; formalize
     it) that walks a given output tree and reports files containing the
     literal build-dir nonce string, with basename histogram and top-level
     subtree split.
  2. `oracle/0001/evidence/…/nonce-census-152.json` — the pinned expected
     output (152 total, 56/96/0/0 split, basename histogram) captured
     against a preserved tree.
  3. `tests/provenance/test_build_dir_nonce_census.py` — re-runs the scan
     offline against a checked-in small fixture tree (not a 7GB real
     realization) reproducing the same basenames at a handful of paths, and
     separately pins the full-scale numbers as recorded, historical FACT
     values (recipe-pinning style, like H1's test) rather than re-deriving
     them live every run.
- **Bonus, lower priority:** the classifier limitation found by the
  independent cross-check (8/152 caught by a literal-text nonce mask,
  because Cabal binary caches also encode the nonce's *length* as a binary
  field) is itself worth a regression test if `agent-scratch/2026-09-02-phase1-comparison/compare_objects.py`
  or a similar comparator is ever promoted to tracked code — the classifier
  should either learn to mask length-sensitive binary fields too, or
  explicitly document the limitation in its own docstring with a test
  pinning the current under-count.
- **Makefile wiring:** at minimum add to `native-ghc-recipe`; consider
  `check` if the small-fixture version of the scan is fast (it should be —
  no build involved).

## 4. H6/H9 (single-draw determinism claims) — no gate prevents recurrence of the fallacy

This is the most important *process* gap, not a code gap, and the
coordinator specifically asked that it be named as a hypothesis with its
own validation rule (H9). Two concrete proposals, one cheap and immediate,
one requiring new test infrastructure:

1. **Immediate, no new build, no compiler runs — a schema/lint gate.**
   `scripts/check_determinism_verdict_schema.py`: scan
   `oracle/0001/evidence/**/conclusion.json` for any document whose text
   asserts a determinism/byte-identity verdict as a standing property
   (heuristics: contains "deterministic", "byte-identical" outside a
   per-pair fact block, or a boolean verdict field like `proof_holds`/`ac6`
   generalized in prose beyond the one pair measured) and require either
   (a) an accompanying by-construction source citation (the H1/H2
   pattern — a *mechanism* proven to preclude variation, not merely
   *observed* not to vary), or (b) explicit `n_trials`/`n_flips`/
   `confidence_bound` fields. Fail the lint if neither is present. Wire as
   a new `evidence-determinism-schema-check` target, added to `check:` —
   this one is genuinely cheap enough for the fast path.
2. **A real confidence-bound test, using the cheap fixture, not the full
   oracle build.** `tests/provenance/test_root1_flip_rate_confidence.py`:
   run a `proxy-root1`-style single-module compile fixture N≥300 times
   under *realistic* (not maximally-adversarial) Unique-order variation —
   e.g. real `-jN` scheduling noise across repeated multi-module compiles,
   the way `agent-scratch/2026-09-02-linkorder-experiment/` did for link
   order (N=20) — count flips, compute the Clopper-Pearson upper bound on
   the flip rate, and log/assert it against a documented threshold. At
   N=300 and ~1–2s/compile this is minutes of wall-clock, not hours.
   Wire into a new, explicitly slow, opt-in `determinism-confidence-check`
   target — measure its actual runtime before deciding whether it belongs
   in `check` or only `native-ghc-recipe`/`check-full`.
3. **Retire H6 properly.** Until (2) exists and produces a real bound, no
   test or evidence document should assert "the bootstrap-built half is
   always byte-identical" as a standing fact — the existing single-pair
   basis for that claim is already superseded in the tree itself
   (`agent-scratch/2026-09-02-phase1-comparison/CONCLUSION.json`'s own
   `correction_2026-09-02`).

## 5. H7 (`ghc-iserv` nonce leak) — no test, claim itself unconfirmed

- **Smallest test to add (only if the validation step below finds
  something — do not write a test for an unconfirmed leak):**
  `tests/provenance/test_ghc_iserv_include_dirs_nonce.py` asserting (a)
  `ghc-iserv.cabal.in:64` still reads `include-dirs: .` (cheap, no build),
  and (b) a specific `ghc-iserv` `.hi` extracted from a preserved oracle NAR
  contains neither the nonce string nor an `$out`-rooted `-I` path.
- **First, do the validation step** (no new build): grep a preserved
  output tree for `stage2/build/host/*/ghc-iserv-*/build/ghc-iserv/ghc-iserv-tmp/*.hi`
  and `--show-iface` it. If clean, formally downgrade/retire H7 in the
  register rather than leaving it as an open, untested, evidence-free claim.

## 6. H8 (withdrawn "five ABI roots") — evidence-integrity gaps, not code gaps

1. `oracle/0001/evidence/2026-09-02T12:13:00Z` correction (embedded in
   `255000Z/conclusion.json`) claims the 2026-09-01T010000Z/011000Z
   documents "now carry their own dated `superseded_2026-09-02`
   cross-reference." **They do not** — checked directly. Fix: add the
   missing field to both files (additive, per this tree's own errata
   convention), or correct the claim in the 2026-09-02 correction block.
2. The "authorizing review" the correction is entirely built on cannot be
   found. Fix: either locate/commit it, or downgrade the correction's
   Root-2 (H4) citation from "FACT with a disclaimer" to explicit
   `HYPOTHESIS` in its own JSON `label` field until it can be produced —
   currently the disclaimer is prose ("UNVERIFIED-BY-THIS-CORRECTION")
   inside a block whose top-level facts are labeled `"label": "FACT"`,
   which is exactly the kind of label/status mismatch INV-TEST-002 exists
   to prevent.

## 7. Sub-hypotheses (S/P series) most in need of a test or formal closure

From the full sweep (`hypotheses.json` → `sub_hypotheses`), the clearest
gaps, smallest next step each:

| ID | Gap | Smallest next test |
|---|---|---|
| S1 | Quietly abandoned across 5 review rounds, never formally closed | Re-read the 5 files, either produce the confirming/refuting test the last round deferred, or add one line to the newest of the 5 marking it formally superseded-by-S3-pivot so a future reader doesn't reopen it as new |
| S3 | "Unresolvable without live argv or `-fwrite-if-self-recomp-info`" — and neither was ever run | Run `-fwrite-if-self-recomp-info` once on the relevant stage1 package under supervision and diff against the D13/D14 prediction — this is exactly the experiment the evidence itself names as sufficient and never executes |
| S9 | Author-acknowledged "failure scenario if hypothesis is false," never checked | A unit test on `nix/optp_out_stable.py`'s O3 absolutize-then-inject ordering for an attached `-ghcversion-file=$out/...` token, asserting the `=` survives and no duplicate/spurious relative token is injected |
| S10 | D9c supervisor race, mechanism UNKNOWN, could mask real gate failures as flaky | At minimum, add retry-with-logging around the flaky assertion and record occurrence rate before assuming it's unrelated to build determinism |
| P2 | Load-bearing for "reject CA builds" decision, never tested against a real CA build | A Phase-0-style CA proxy fixture (`selfref` built with `__contentAddressed = true`), checked for the predicted byte-equal-but-self-inconsistent `.hi` |
| P4/P5/P6 | Each load-bearing for a future "Goal 0020 complete" claim, none executed | Not urgent individually, but the completion record for Goal 0020 must not silently assume any of these three hold — the goal record should state explicitly which of P4/P5/P6 remain unverified at completion time, per PLAN.md's own honesty standard in §3.3 |

---

## Summary: what's gated today vs. what should be

| Mechanism | Test exists? | Wired into `check`? |
|---|---|---|
| H1 (AC6 `--check` unsoundness) | ✅ | ✅ |
| H2 (link-order race, unit-level) | ✅ | ✅ |
| H3 (Export.hs Root 1) | ❌ | ❌ |
| H4 (Cmm.Info.Build Root 2) | ❌ (claim unverified) | ❌ |
| H4-adjacent (stage1 SRT, bootstrap) | ✅ | ❌ (only in `native-ghc-recipe`) |
| H5 (152-file nonce census) | ❌ (only trivial proxy pinned) | ❌ |
| H6/H9 (determinism-verdict discipline) | ❌ | ❌ |
| H7 (`ghc-iserv` leak) | ❌ (claim unconfirmed) | ❌ |
| ~63 other `native-ghc-recipe` modules | ✅ (passing) | ❌ (whole target unwired) |
