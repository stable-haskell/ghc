<!-- SPDX-License-Identifier: Apache-2.0 -->
# review-646 — cleared-context architecture/correctness/security/resource review

**Verdict:** ACCEPT-WITH-ERRATA
**fifth_green_found:** true
**Window:** `review-596` (`0625545c4e75f51add91668acab315825c67c03c`) → HEAD `c2ba7b9bf20e2ef7829dc079ae7b31deb090abec` (`c2ba7b9`).
**Commit count:** FACT: `git rev-list --count review-596..HEAD` = **46**. The reservation commit `5e3e70c` is 45; HEAD is one commit later. TASK/RESERVATION said 45.

This review did not write, commit, push, tag, or run `nix build` / `nix-build` / `nix store delete` / `nix store gc`. `git status --porcelain=v1 -uno` was empty at start and at finish. HEAD was not advanced. The only writes are under `agent-scratch/review-646/`. `agent-scratch/review-646/grok-out.json` was not used as a source.

INV-TEST-002: every claim below is marked FACT, INFERENCE, or HYPOTHESIS.

## Verified from the tree vs taken from a record

**Verified from the tree (this review):** window identity and log; Makefile `check` / `native-ghc-recipe` wiring vs `tests/`; live `nix/optp_out_stable.py` SHA-256 vs `REV*_SHA` SkipTest pins; `scripts/verify_native_ghc_provenance.py` and `schemas/native-ghc-artifact.schema.json`; three `outcome.json` files; live store file `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc` SHA-256; H9 wording in the Goal 0020 completion record, the manifest `not_proof` field, and `nix/optp_out_stable.py`; 255000Z / 010000Z supersession blocks; helper comment that link-order coercion was not sufficient for `bin/ghc`; `MEASUREMENT.json` for Root 2 `Build.o`; `scripts/agent_env.py` / `scripts/run_agent.py`; greps for `Unsafe` / JNI / `sun.misc` / `| tail` / `skipUnless` / `SkipTest("Rev`.

**Taken from a record only as a pointer, then re-checked:** RESERVATION.md's list of four greens and seven attack priorities (attack list, not evidence). Commit messages `a555a44`, `7047796`, `839d269`, `e4dbab9`, `9c2b5c7`, `75c6720` (pointers to files). The 095000Z provenance review's P1/P2 list (re-opened against the live tree).

**Not used:** `agent-scratch/review-646/grok-out.json`; conversation-only measurements; any claim that could not be re-derived.

**Not run:** `make check`, `make ready`, Nix realizations. Read-only hashing of an already-present store path is not a Nix realization.

---

## Priority 1 — a fifth green-that-was-not

**fifth_green_found: true**

The four named classes were re-derived as historical (and, in part, remaining) facts. A fifth class, distinct from those four, is still live at HEAD.

### The four named classes (re-derived, not taken on faith)

1. **`make check` passing without running the new tests.** FACT: commit `a555a44` added `native-ghc-recipe` to `check` (`Makefile:63`) because that target held the provenance suite and was previously outside `check`. Remaining instance: three tests added in this window are still not named in `Makefile` at all (Finding P1-2).
2. **Background exit code taken from `tail`.** FACT: grep of `scripts/` and `oracle/0001/evidence/**/*.{sh,py}` found no `| tail` pipeline. No remaining instance in the live supervisor (`scripts/supervise_nix_realization.py` uses `proc.wait()` / `proc.poll()`).
3. **`skipUnless` that could never fail.** FACT: `oracle/0001/evidence/2026-09-03T100000Z-0020-ghc-upstream-findings/root1-tests-provenance/test_export_warn_stable_name_cmp_root1.py:160-175` documents the old module-level `skipUnless(EV.exists())` and replaces it with `assertTrue(EV.exists())`. Remaining `skipUnless` in `tests/` skip on missing GHC / missing preserved outs, not on the thing the test exists to pin. Negative for a remaining never-fail `skipUnless`.
4. **Gates reported green from runs predating the commit under test.** FACT: `oracle/0001/evidence/2026-09-03T090000Z-0020-completion-gates/GATES.json:7-12` records `CHECK_EXIT: 0` for `head_before_completion_commit` `839d269`, with `tests_run: 578`. HEAD is `c2ba7b9`, which adds `goal-status-consistency-check` to `check`. Remaining instance of class 4 (Finding P2-4).

### The fifth class (distinct)

**SHA-gated class-level `SkipTest`: once the live helper moves past a frozen revision SHA, the entire test class is skipped; `unittest` treats skips as non-failures, so `make check` stays green while the tests no longer run.**

This is not class 1 (the tests *are* invoked). It is not class 3 (`skipUnless` on missing evidence). It is not class 4 (stale logs). The skip condition is "live helper SHA ≠ historical rev SHA", which becomes permanently true after the next legitimate helper edit.

FACT: live `nix/optp_out_stable.py` SHA-256 is `4dc4e509e351af66ccfcf952a5dfbaa3e135cb3fff1eb13cef4fd4dfca77ae35`.

FACT: `tests/provenance/test_optp_stage2_rev43_build_include_materialize_060000Z.py:42-44` pins `REV43_SHA = d0919f64ecab63599c5f574532e37aa8f39e6638243bf89d0b1978dcb5a77cf3`. Lines 179-180: `if _sha256(HELPER) != REV43_SHA: raise unittest.SkipTest("Rev43 helper not wired")`. HELPER is `nix/optp_out_stable.py` (line 25). The SHAs differ, so the class skips at HEAD.

FACT: that module name appears on `Makefile:92` (`native-ghc-recipe`), and `native-ghc-recipe` is a dependency of `check` (`Makefile:63`).

FACT: the sibling characterization file *was* re-anchored: `tests/provenance/test_optp_stage2_rev43_build_include_characterization_060000Z.py:159-166` hashes a frozen snapshot and still loads the live helper for behavioral asserts. The materialize sibling was not repaired.

FACT: the same SkipTest shape remains in six unwired files (rev44 characterization + rev44–47/49 materialize).

**Failure scenario:** a regression in Rev43 `build/include` header materialization (or later materialize classes) does not fail `make check`. The wired materialize suite skipped itself the moment the helper moved past `8fba538`.

**Proposed fix:** do what 7047796 did for the characterization sibling: keep behavioral asserts against the live helper; pin historical SHAs only to frozen snapshots; delete the class-level SHA `SkipTest`. Optionally fail (do not skip) if a named materialize predicate is missing from the live helper.

Finding: **P1-1**.

---

## Priority 2 — remaining snapshot pins

The three named generalisations were re-derived:

- Helper SHA pins: `7047796` re-anchored wired tests to frozen snapshots; `assertNotEqual` still runs against the live file. FACT: wired fail-pins of live helper SHA (no reanchor, no SkipTest) = 0 at HEAD.
- review-346 tamper guard: `tests/provenance/test_review_346_window_reassessment_050000Z.py:82-89` now pins an operator-authorized SHA of the protected *test* file, not the live helper. Historical `870c296` fact is preserved separately (lines 91-102).
- 0001/0020 lifecycle: `tests/foundation/test_goal_graph.py:23-54` and `tests/foundation/test_0001_contract.py:161-173` no longer assert `0001 == blocked` / `0020 == active`.

### Remaining snapshot pins

**P1-1 is also a snapshot pin of the worse kind:** it does not block a legitimate helper transition; it *stops guarding after one* by skipping.

**P2-1.** FACT: 32 unwired tests still `assertEqual(_sha256(LIVE|HELPER), <frozen SHA>)` against `nix/optp_out_stable.py` with no reanchor and no SkipTest. Example: `tests/provenance/test_optp_stage2_diag.py:21-26,75`. They are not in `Makefile`, so they do not fail `check`; if someone runs them they fail on any helper edit. Same shape 7047796 repaired for the wired set.

**Failure scenario:** a legitimate helper change either (a) is invisible to `check` because these tests are unwired, or (b) fails a manual `unittest` run for a stale SHA rather than a behavioral miss.

**Proposed fix:** re-anchor to frozen snapshots as in 7047796, or drop the live-file SHA equality and keep behavioral asserts. Do not leave a third population of live SHA pins.

**P2-2.** FACT: `tests/foundation/test_0001_contract.py:151-154` pins the entire `sources/manifest.json` SHA-256 to `962988f652980005835396980339ceebf0f81321e89b15db930b819a6c607083` (matches the file today). That is "state is exactly this file" rather than "ghc-src rev/narHash still match Goal 0000".

**Failure scenario:** a reviewed pin-bump that adds an unrelated hashed source fails this test even if `ghc-src` is unchanged.

**Proposed fix:** assert the Goal 0000 identity fields (`ghc-src` rev/narHash), not the whole-file digest.

**P2-3 / overlap with P1-2.** FACT: `tests/provenance/test_optp_unit_backpack_host_make_exclusion.py:60-65` says the hermetic half "trips" if `-unit`/`--backpack` exclusion changes. The file is not named in `Makefile`. The pin cannot trip.

---

## Priority 3 — claims whose only source is a summary

Named example (Build.o): FACT: a committed primary record now exists at `oracle/0001/evidence/2026-09-02T130000Z-0020-root2-build-o-primary-measurement/MEASUREMENT.json` (SHA-256 `df866a0b…` / `80bdd894…`, 193656 vs 193336 bytes). That named hole was filled.

### Remaining

**P1-3.** FACT: Goal 0020 completion (`goals/0020-native-ghc-reproducible-oracle-provenance.md:271-274`) states: every future realization is compared to `binary_sha256` **and the subtree hashes** by `make native-ghc-provenance`. FACT: `scripts/verify_native_ghc_provenance.py:105-144` hashes the live `binary_path` against `binary_sha256` and does not mention subtree hashes. Grep of `tests/provenance` for `subtree` in provenance tests is empty except an unrelated comment.

**Failure scenario:** a future realization keeps `bin/ghc` bytes and drifts `lib/` or `share/`. `make native-ghc-provenance` stays green. The completion record's standing tripwire does not exist.

**Proposed fix:** either implement subtree SRI checks in `verify()`, or delete the subtree clause from the completion record and the "standing tripwire" sentence. Do not leave a gate description that the verifier does not implement.

**P1-4.** FACT: commit `839d269` and `oracle/0001/evidence/2026-09-03T080000Z-0020-c3-host-all-pair2-clean/README.md:32-36` say the schema gained a **required** `reproducibility` object. FACT: `schemas/native-ghc-artifact.schema.json:7-19` top-level `required` does **not** include `reproducibility`. Lines 96-109 make inner fields required only if the object is present. `additionalProperties: false` allows omitting it.

**Failure scenario:** a future manifest drops `reproducibility` entirely. `jsonschema.validate` still passes. The hole 839d269 claimed to close ("a manifest could satisfy every check while saying nothing about this goal's central question") is still open at the schema layer.

**Proposed fix:** add `"reproducibility"` to the top-level `required` array. Keep the inner required fields. Add a negative test that omits the object.

**P2-5.** FACT: the three realization `outcome.json` files record `bin_ghc_ok: true` (file exists) and `wall_seconds`, not the SHA-256 of `bin/ghc`. `scripts/supervise_nix_realization.py:386-399` writes `bin_ghc_ok: bin_ghc.is_file()` and never hashes. The hash `4239868a…` appears in READMEs, the manifest, and untracked `agent-scratch/2026-09-03-step9/PRESERVATION-*.json` (not in `git ls-files`). `harvest_proof.py` `proof_holds=true` is stated in those READMEs; no committed harvest-proof JSON sits in the AC6 / pair-2 packages.

This review **did** hash the live store file (read-only) and got `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`, matching `artifacts/native-ghc/manifest.json:10`. So the *current* bind is not conversation-only. The *per-realization* committed record is still a boolean plus README prose. 095000Z already filed this as P2; it remains.

**Proposed fix:** write `bin_ghc_sha256` (and optionally subtree SRIs) into `outcome.json` from the supervisor; commit those objects next to each realization.

---

## Priority 4 — retracted root causes

### Link order as a sufficient explanation of `bin/ghc`

**Negative for remaining reliance.** FACT: `nix/optp_out_stable.py:4541-4546` states the host-link-only bound "was not sufficient: a preserve/delete/rebuild at an identical $out still gave bin/ghc d1dfe946... -> feb755257...". FACT: `oracle/0001/evidence/2026-09-02T140000Z-0020-c3-host-link-delete-rebuild-NEGATIVE/README.md` states link order was never a sufficient explanation. Goal 0020 completion lists link order as one *removed variation*, next to Root 1 and Root 2, not as the sole cause. No live production comment treats link order as sufficient for `bin/ghc`.

### `255000Z` `--check` reclassification

**Negative for remaining reliance as a current explanation.** FACT: `oracle/0001/evidence/2026-08-31T255000Z-0020-rev49-c3-simple-include-minority-root-characterization/conclusion.json:145-150` carries `correction_2026-09-02` restoring H1. FACT: `oracle/0001/evidence/2026-09-01T010000Z-0020-rev49-c3-simple-include-source-under-out-abi-control/conclusion.json:106-110` carries `superseded_2026-09-02` (`RETRACTION_OF_255000Z_H1_SUPERSEDED`). The 010000Z body still contains `errata_to_255000Z` (line 104); that is historical text under an additive supersession block, not a live claim.

`--check` / `makeFallbackPath` remains the correct diagnosis of the *instrument* (Phase 0 AC6 unsoundness; manifest `reproducibility.method`). That is not the retracted 255000Z Unique reclassification.

255000Z `F11` still describes Nix `--check` rewrite as a fact about *that package's* baseline-vs-check outs. INFERENCE: that is a measurement-method description of a `--check` comparison, not a claim that `--check` explains Unique roots.

---

## Priority 5 — H9 discipline

**Negative.** Nothing in the Goal 0020 completion record, the bound manifest, or the live helper states or implies that two clean pairs establish zero flip rate.

FACT: `artifacts/native-ghc/manifest.json:130` `not_proof`: "two clean pairs BOUND the per-pair flip rate; they do not establish zero."
FACT: `goals/0020-native-ghc-reproducible-oracle-provenance.md:256-259` same bound; 95% upper bound ≈0.78 for N=2 is the Clopper-Pearson one-sided value `1 - 0.05^(1/2)`.
FACT: `nix/optp_out_stable.py:4565-4566` "a clean realization pair BOUNDS the flip rate; it does not establish zero."

INFERENCE: AC6 `MET` on the binary clause plus two clean pairs is recorded as repeatability on this host/toolchain, not as proof of determinism. That matches H9.

---

## Priority 6 — security

**No P0/P1.**

FACT: grep of `*.{java,py,nix,hs}` found no `sun.misc`, `jdk.internal.misc`, JNI, or `System.load`. Window diff has no Java. INV-FFI-001 surface was not opened.

FACT: `scripts/run_agent.py:194` calls `sanitize_env`. `scripts/agent_env.py:10-35` denies API keys, tokens, `AWS_`, `OPENAI_`, `ANTHROPIC_`, `XAI_API`, `GROK_API`, `CACHIX_AUTH`, SSH agent, browser vars.

FACT: tests do not open live HTTP; URL strings in tests are pin/identity asserts or denylist checks.

**P2-6.** FACT: `scripts/supervise_nix_realization.py:278-279` `Popen`s `nix build` with the inherited environment (`env` not passed; `sanitize_env` not imported). The envelope is `--offline --option substitute false` (lines 217-221), which blocks substituter exfil. Credentials can still appear in builder env / logs if a derivation dumps the environment.

**Failure scenario:** a future builder or wrapper prints `os.environ`; a cloud key in the launching shell lands in a committed `nix-build.stderr.log`.

**Proposed fix:** pass `env=sanitize_env()` (plus the Nix/PATH keep-list this host needs) into `Popen`. Add a unit test that a denied key is absent from the child env.

No secrets were found in committed window files by the greps above. HYPOTHESIS: a full entropy/secret scan of 934 oracle paths was not performed line-by-line; only pattern greps.

---

## Priority 7 — missing peak RSS / process counts

FACT: Goal 0020 resource budget (`goals/0020-native-ghc-reproducible-oracle-provenance.md:177`) requires recording peak RSS, disk, processes, wall time, and log bytes. `docs/operations/RESOURCE-BUDGETS.md:39` requires recording peak RSS for heavy goals. Host-memory hard stop is 88% of physical RAM (`RESOURCE-BUDGETS.md:32-35`).

FACT: the three C3-HOST-ALL `outcome.json` files record `wall_seconds` (6673.5 / 3257.6 / 2912.6) and no `peak_rss`, no process counts. `scripts/supervise_nix_realization.py:387-402` does not sample RSS or nproc. Goal 0020 completion (`goals/0020-native-ghc-reproducible-oracle-provenance.md:268-270`) states this as a deviation.

**P2-7.** Severity P2, not P1/P0: the gap is disclosed; wall times are under the 4-hour cap; there is no evidence of a hard-cap breach; the review cannot prove a breach without the missing series. The gap *does* mean the three realizations cannot be shown to have stayed under the 88% RSS / 24-descendant process caps.

**Failure scenario:** a later realization silently approaches the RSS hard stop; heartbeats still look healthy (log bytes grow); the cap is not checked because it was never recorded.

**Proposed fix:** sample `peak_rss_bytes` and `peak_nproc` on each supervisor poll (the D9c sampler already exists in-tree); write them into `outcome.json`; refuse to call a heavy goal complete without those fields.

---

## Other window facts (not findings)

- FACT: live `bin/ghc` SHA-256 matches the manifest bind `4239868a…`. AC6 binary-clause *bind* is not a conversation-only claim on this host.
- FACT: census.json in the AC6 package records 28880 compared / 248 differing. README classifies 0 under `bin/`/`lib/`/`share`.
- FACT: `Makefile:4` lists `goal-status-consistency-check` twice in `.PHONY`. Harmless.
- FACT: `test_manifest_inputs_match_live_drv.py:42-43` `skipTest`s if the bound drv is absent. On a machine without that store path the new two-derivation guard does not run. Not filed separately; same skip-is-green family as P1-1 at lower severity because the drv is present on this host.

---

## Findings summary

| ID | Sev | One-line |
| --- | --- | --- |
| P1-1 | P1 | Fifth green: SHA-gated SkipTest silences wired Rev43 materialize (and six unwired siblings) after helper evolution |
| P1-2 | P1 | Remaining class 1: F1, O3, and `-unit`/`--backpack` tests added this window are not in `Makefile` |
| P1-3 | P1 | Completion "standing tripwire" claims subtree-hash checks that `verify()` does not perform |
| P1-4 | P1 | `reproducibility` is not top-level `required` in the schema, contrary to the 839d269/pair-2 record |
| P2-1 | P2 | 32 unwired live-helper SHA equality pins remain after the wired reanchor |
| P2-2 | P2 | `test_0001_contract` pins whole `sources/manifest.json` SHA |
| P2-3 | P2 | `-unit`/`--backpack` pin cannot trip (unwired); folded with P1-2 |
| P2-4 | P2 | Remaining class 4: `GATES.json` is for `839d269`, not HEAD `c2ba7b9` |
| P2-5 | P2 | Per-realization SHA-256 / harvest-proof JSON still not in committed `outcome.json` |
| P2-6 | P2 | New supervisor does not `sanitize_env` the `nix build` child |
| P2-7 | P2 | Three realizations recorded no peak RSS / process counts (disclosed) |

No P0.

## Verdict rationale

ACCEPT-WITH-ERRATA. The AC6 binary-SHA-256 clause is re-derived from a live store file that matches the committed manifest. H9 is stated correctly. Link-order-as-sufficient and the 255000Z `--check` Unique retraction are not still load-bearing. The window's defects remain **enforcement and record gaps**, including a fifth green-that-was-not. None of the P1s falsify the bound binary on this host; they do falsify several gate descriptions and leave coverage holes that `make check` will not catch.

Feature work may continue until 50 commits since `review-596` (AGENTS.md rule 5). This review is not a tag placement and does not lift the 50-commit freeze.
