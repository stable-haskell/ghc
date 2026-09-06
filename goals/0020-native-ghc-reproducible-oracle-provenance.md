# Goal 0020 — Bind the Native GHC Oracle Binary to the Pinned Source by a Reproducible Artifact Chain

- **Status:** complete
- **Mode:** foundation remediation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0000
- **Phase:** Phase A — foundation remediation (inserted; Goals 0000–0019 are not renumbered)
- **Created:** 2026-08-20
- **Remediates:** review F13 / INV-TEST-001 native-oracle identity

## Context

Goal 0000 pinned `github:stable-haskell/ghc` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd` (`narHash`
`sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`) and produced a
host-local native compiler under `.cache/ghc-native/`. Review F13
showed that `ghc --info` reports `Project Git commit id` =
`GIT_COMMIT_ID`, that `oracle/expected/smoke.json` copies `ghc_rev`
from the pin rather than from the binary, and that the bootstrap used
live Cabal/Hackage fetches. Goal 0000 remains complete. Goal 0001
acceptance criteria are unchanged and stay blocked until this
remediation completes.

Evidence: `oracle/0001/evidence/2026-08-20T110000Z-native-ghc-provenance-f13/`.

## Objective

Produce a reproducible native GHC oracle artifact whose exact compiler
binary is cryptographically bound to the pinned Stable Haskell GHC
revision, fully pinned/offline Cabal/Hackage/bootstrap inputs, and a
deterministic Nix derivation/output identity. Setting `GIT_COMMIT_ID`
alone is not proof.

## Hypotheses or required outcomes

- The flake-locked `ghc-src` rev and `narHash` remain the superproject
  identity.
- Every Cabal, Hackage, SRP, and bootstrap input used to build the
  oracle compiler is immutable, hashed, and available offline.
- A documented Nix derivation (or equivalent content-addressed recipe)
  builds that compiler without network.
- A committed artifact manifest binds: source rev, source narHash,
  derivation/output identity, compiler binary SHA-256, toolchain
  identities, and the recipe/flags.
- If the upstream build can embed the git revision, the binary may
  report `2c2ebfa8…`; that string is corroboration only when the
  manifest hashes match.

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing
   documents, this goal, Goal 0000 completion, F13 evidence, and Git
   history.
2. Verify Goal 0000 is complete and Goal 0001 is blocked on this goal.
   (STALE AS OF 2026-09-07: a pre-execution instruction from when 0020 was
   active. 0020 and 0001 are both complete; kept as the record of what was
   required then.)
3. Run `make doctor`, `make review-status`, `make resources`,
   `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Freeze interface/ownership for `artifacts/native-ghc/` before the
   first build.
6. Mark this goal `active` in a dedicated commit. Do not capture
   `oracle/expected/0001/` or activate Goal 0001.

Do not proceed around a dirty prerequisite, unresolved critical/high
finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No Goal 0001 activation.
- No `oracle/expected/0001/` capture.
- No change to Goal 0001 acceptance criteria, seeds, thresholds, or
  named oracle sources.
- No reopen of Goal 0000 as incomplete.
- No JVM backend, JSTG, or runtime implementation.
- No opportunistic GHC/JDK upgrade.
- No treating `--version` or `GIT_COMMIT_ID` env as identity.

## Protected surfaces

- Goal 0001 criteria, `oracle/0001/contract.json`, `oracle/0001/src/`,
  `oracle/expected/`, and Goal 0000 acceptance criteria.
- `sources/manifest.json` pins for `ghc-src` rev/narHash unless a
  separately reviewed pin-bump ADR says otherwise (not this goal).
- `AGENTS.md`, accepted ADRs, `state/goal-state.json`.

## Deliverables

- [ ] Schema and committed `artifacts/native-ghc/` manifest.
- [ ] Documented Makefile targets for the reproducible native build and
      provenance verification (`make native-ghc-provenance` at minimum).
- [ ] Fully pinned/offline Cabal/Hackage/bootstrap inputs with hashes.
- [ ] Deterministic Nix derivation/output identity for the compiler.
- [ ] Failing-first provenance tests: missing manifest, hash mismatch,
      placeholder `GIT_COMMIT_ID` as sole identity, network during
      recorded build.
- [ ] Supervised clean rebuild record: log, wall time, hashes.
- [ ] Fresh read-only adversarial provenance review before completion.
- [ ] Goal 0001 returned to `ready` only in the completion commit of
      this goal, criteria unchanged.

## Implementation sequence

1. Commit this goal graph (done as the first revision).
2. Add failing-first provenance tests and Makefile targets.
3. Pin remaining Cabal/Hackage/bootstrap inputs; fail closed if a
   fetch lacks a hash.
4. Express the oracle compiler as a Nix derivation from those inputs.
5. If `flake.nix` / `flake.lock` change requires a shell reload, write
   a handoff and stop for the operator before using the new shell.
6. Supervised clean rebuild under `docs/operations/RESOURCE-BUDGETS.md`
   (one heavy job; wall cap from the budget).
7. Record binary SHA-256, Nix output identity, and source narHash in
   the artifact manifest.
8. Embed the source revision in the binary only if the upstream build
   supports it **and** the manifest hashes already bind the binary.
9. Fresh read-only adversarial review of the chain.
10. Complete this goal and mark Goal 0001 `ready` without activating it.

At each step, keep the tree buildable. Do not add provenance tests to
`make check` until they pass.

## Multi-agent decomposition

- Governor owns the artifact manifest, pins, flake, and Goal 0001
  status transition.
- At most one write agent for the Nix/build recipe; file-disjoint
  tests may proceed only after the schema freeze.
- One read-only adversarial reviewer after the clean rebuild.
- No recursive agents. Do not push.

## Acceptance criteria

- [ ] A committed artifact manifest names the exact compiler file used
      by the native oracle runners and records its SHA-256.
- [ ] That SHA-256 matches the file bytes.
- [ ] The manifest records `ghc-src` rev
      `2c2ebfa8a18a017f023d3681efc98e6731281abd` and narHash
      `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=` (or a
      separately reviewed pin-bump ADR if those values change).
- [ ] The manifest records a Nix derivation/output identity whose
      inputs are the pinned source and hashed Cabal/Hackage/bootstrap
      artifacts.
- [ ] A recorded build of that derivation used network `disabled`.
- [ ] A second clean build (or Nix substitution from the same
      derivation identity) reproduces the binary SHA-256 or the Nix
      output hash.
- [ ] `GIT_COMMIT_ID` as a compile-time string is never the only bind.
- [ ] Provenance tests cover missing manifest (−), hash mismatch (−),
      matching manifest (+), and placeholder-only identity (−).
- [ ] `make native-ghc-provenance` is documented and passes.
- [ ] Independent reviewer reports no unresolved critical/high
      provenance finding.
- [ ] Goal 0001 status is `ready`, depends on 0000 and 0020, and its
      acceptance criteria text is unchanged. Goal 0001 is not `active`.
- [ ] `oracle/expected/0001/` remains absent.

A criterion is not satisfied by source presence or an agent assertion.
Record exact executable evidence and hashes.

## Test and evidence matrix

- [ ] Unit tests for manifest schema, hash match, and fail-closed
      missing/mismatch cases.
- [ ] Negative test: version string / `GIT_COMMIT_ID` placeholder is
      not accepted as a bind.
- [ ] Positive test: recorded binary SHA-256 equals file bytes.
- [ ] Build log showing network disabled and recipe identity.
- [ ] Adversarial review report under `oracle/0001/evidence/` or
      `artifacts/native-ghc/`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- One heavy GHC/Nix job at a time.
- Wall-clock hard cap 4 hours; no-output 20 minutes.
- One infrastructure retry from a fresh tree; retain both attempts.
- Record peak RSS, disk, processes, wall time, and log bytes.

## Escalation and stop conditions

- A required Hackage/Cabal input cannot be hashed and fetched
  offline.
- The upstream recipe cannot be made network-free without private
  GHC APIs or an unreviewed pin change.
- Two clean rebuilds disagree on binary or output hash.
- `flake.nix` changes require a Nix shell reload: write a handoff and
  stop for the operator.

After two failed implementation/diagnosis attempts, stop and obtain a
fresh read-only adversarial review.

## Commit plan

1. Goal graph revision (this file, state, indexes) — no build.
2. Failing-first provenance tests and Makefile targets.
3. Pin remaining inputs / Nix derivation (stop for reload if required).
4. Supervised clean rebuild and artifact manifest.
5. Adversarial review evidence.
6. Completion: Goal 0020 complete, Goal 0001 ready, not active.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool
attribution. Do not push.

## Completion record

- **Outcome:** pending (Goal 0020 remains active; native oracle binary is not bound)
  (STALE AS OF 2026-09-07: this records the outcome at the time of writing.
  Goal 0020 is complete. Left as written rather than rewritten, because a
  record edited to match today is no longer a record.)
- **Prerequisite commits/artifacts verified:** Goal 0000 complete at `244aa76802020e7fbbd512f602fc2c9eb187a93d`; `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd` narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`
- **Initial commit:** Goal graph `2d7906c`; this activation commit on `master`
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** prior provenance review `e5436dd1…` after two stage0-cabal Nix failures. CI-path Nix attempt 1 failed (drv `ipvf1gaz…`). Cabal CLI review `0020-cabal-cli-review` report SHA-256 `69239456b446375ed79aed653cd16888ee48058aac61bf60477b68346a26e062` at base `65b90f1`. No completion review; Goal 0020 not complete.
- **Exact commands/results:** At HEAD `f950df4d192b97fcddd84cad2561a372829388f9`, `nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline` built `/nix/store/ipvf1gazcs6qi1hb0nv1cm464z94262p-ghc-jvm-native-oracle-9.14.drv` (`nix-store --query --hash` `sha256:170w5zsyvjw5irk08h24ijwbqnkbg2xs2j0xdiqp3zbgnc7bz7z1`; drv file SHA-256 `bbdf270e1c123ba079b516b46aff0766db4b205b17d9a8630d1c0032c34a3fdc`). Network disabled. Exit 2. Stage1: nixpkgs cabal-install 3.16.1.0 rejected `--with-build-compiler`. Log SHA-256 `33cc96126f7271f945e310d12911b6cedf63664930574a64323adf24590b155a`. Evidence `oracle/0001/evidence/2026-08-20T120620Z-0020-ci-path-nix-failure/`. `artifacts/native-ghc/manifest.json` absent.
- **Positive/negative/regression/differential tests:** provenance tests remain fail-closed without a manifest (`make native-ghc-provenance`). CI-path characterization tests record the falsifier. Goal 0001 sources/contract unchanged. `oracle/expected/0001/` absent.
- **Artifact/source/profile hashes:** source pin unchanged. No compiler binary SHA-256 to record.
- **CPU/RSS/disk/process/model use:** CI-path Nix job ~46s wall; failed at stage1; one heavy job.
- **Defects and permanent regressions:** selected CI cache-hit mapping (nixpkgs cabal-install as `USE_SYSTEM_CABAL`) is falsified. Not a Goal 0001 oracle defect.
- **Architecture/security review:** pending until a reproducible binary exists; do not treat this failure as provenance proof.
- **Target-defined behavior introduced:** none.
- **50-commit gate:** annotated `review-146` on `7edd669` after isolated review `0020-review-146` (evidence `oracle/0001/evidence/2026-08-22T280000Z-0020-review-146/`); subsequent OPTP slices (including P-DET-OPTP-SHADOW-LIFECYCLE) under bounded MAY discipline. **Reserved `review-196` at 45 commits since `review-146`** (evidence `oracle/0001/evidence/2026-08-22T560000Z-0020-review-196-reserved/`): freeze feature wiring/builds until cleared-context architecture/correctness/security/resource review completes and annotated `review-196` is placed. At 50 commits since `review-146`, feature work stops until that review completes. No snapshot-unsafe critical/high from review-146 waived; AC6 empty and OPTP carry-forwards remain.
- **Remaining uncertainty:** **Wire 18** (`1jsdhs6s…` / drv `4wma2186…`): one successful realization — **not** Goal completion. **Wire 19**: Nix proved nondeterminism (`vpfkzw57…` vs `1jsdhs6s…`). Hold census (`census-hold`): flags-fp **7790 (68.53%)** / ABI-src **3577 (31.47%)**. **231000Z** census ≠ fix. **234500Z**/`fingerprintDynFlags`; **235500Z** isolation insufficient; **001500Z** P1 closed; **002500Z** review hold. **011500Z** LBI argv capture: baseline≡check argv. **012500Z** LBI recovery ≠ isolation; cause then **UNKNOWN** → `fix_permitted` false. **014500Z wrapper-boundary replay** (`oracle/0001/evidence/2026-08-26T014500Z-0020-wire19-flags-fp-wrapper-boundary-replay/`): Rev41 `h2010_library_make`; Dummy pair `d5aff65c…→ad5e2fcd…` via `$out`-absolute **-I** + **-outputdir family** → includes. **015500Z cause-ID review** (`oracle/0001/evidence/2026-08-26T015500Z-0020-wire19-flags-fp-014500Z-cause-identification-review/`): 0 P0 / 2 P1 (non-blocking for design); keep `fix_permitted` true for bounded includes/$out design; `retry_permitted`/`wire20_permitted` false. **Causal flags-fp input: named includes ($out).** **020000Z Revision 42** (`8bfec1bb…`): live `stabilize_out_rooted_includes_and_outdirs` equalizes Dummy flags-fp across two realization outs with copy-back; suite `test_optp_stage2_out_includes_stable_020000Z`. **P1-02 hygiene closed** in 014500Z driver. **021500Z Rev42 adversarial review:** `retry_permitted` **true** for one supervised standing-auth check-rebuild; `wire20_permitted` **false** until that retry completes and is triaged (ABI-src residual; AC6 false). **030000Z standing-auth check-rebuild preflight hold** (`oracle/0001/evidence/2026-08-26T030000Z-0020-rev42-standing-auth-check-rebuild-preflight-hold/`): HEAD `3055597`; helper `8bfec1bb…`; Rev42 drv `jcw89klg…` / out `qr3aa9a41…` **not valid**; **HOLD_NO_LAUNCH** (first realization required; outside 021500Z exact check-rebuild permission); `retry_permitted` **not consumed**; `wire20_permitted` false. **031500Z hold adversarial review** (`oracle/0001/evidence/2026-08-26T031500Z-0020-rev42-check-rebuild-preflight-hold-adversarial-review/`): HOLD accepted; `first_realization_permitted` **true**; `check_rebuild_after_first_realization_permitted` **true** (after valid out only); `wire20_permitted` **false**; 0 P0 / 1 P1 (50-commit gate unpaid). **032000Z Rev42 first realization** (`oracle/0001/evidence/2026-08-26T032000Z-0020-rev42-first-realization-standing-auth/`): `done exit=1` wall≈1291.6s; stage2 `ghc-internal` HsCpp `HsBaseConfig.h`/`EventConfig.h` not found (headers present under `build/include`); out not valid; no check-rebuild; no wire 20; no fix edit. **033500Z failure adversarial review** (`oracle/0001/evidence/2026-08-26T033500Z-0020-rev42-first-realization-failure-adversarial-review/`): `fix_permitted` **true** (bounded Rev43 include_dir header materialization); `retry_permitted` **false**; `wire20_permitted` **false**; 1 P0 / 4 P1. **AC6 false.** **No wire 20.** No push. **070000Z Rev43 first realization** (`oracle/0001/evidence/2026-08-26T070000Z-0020-rev43-first-realization-standing-auth/`): standing-auth attempt consumed; `done exit=1` wall≈1372.3s; drv `0apd2s2z…` / out `1rx48znv…` **not valid**; ghc-internal **Completed**; failed `time-1.15` HsCpp `HsTimeConfig.h` (`build/lib/include` layout); no check-rebuild. **073500Z failure adversarial review** (`oracle/0001/evidence/2026-08-26T073500Z-0020-rev43-first-realization-failure-adversarial-review/`): `rev43_partial_success` **true**; `fix_permitted` **true** (bounded `build/lib/include`); `standing_auth_attempt_consumed` **true**; `retry_permitted`/`wire20_permitted` **false**; 1 P0 / 3 P1. **080000Z Rev44 causal characterization** (`oracle/0001/evidence/2026-08-26T080000Z-0020-rev44-build-lib-include-causal-characterization/`): 070000Z INFERENCE closed to **FACT** (Rev43 argv replay; `HsTimeConfig.h` under real `build/lib/include`; empty Rev43 shadow). **081500Z Rev44 implementation** (`a962967f…`): bounded `.../build/lib/include` materialization alongside `.../build/include`. **084500Z Rev44 adversarial review** (`oracle/0001/evidence/2026-08-26T084500Z-0020-rev44-build-lib-include-materialize-adversarial-review/`): `fix_accepted` **true**; `first_realization_permitted` **false** until operator authorizes one supervised Rev44 attempt; `retry_permitted`/`check_rebuild_permitted`/`wire20_permitted` **false**; 0 P0 / 2 P1. **090000Z Rev44 first realization** (`oracle/0001/evidence/2026-08-26T090000Z-0020-rev44-first-realization-standing-auth/`): standing-auth attempt consumed; `done exit=1` wall≈1423.7s; drv `rmfri7zw…` / out `wgnl1s17…` **not valid**; **ghc-internal Completed**; **HsTimeConfig.h cleared** (modules 1–14); failed `CTimespec` **C Compiler** `HsTime.h` (source `lib/include`). **093500Z failure adversarial review** (`oracle/0001/evidence/2026-08-26T093500Z-0020-rev44-first-realization-failure-adversarial-review/`): `rev44_partial_success` **true**; `hstimeconfig_class_production_cleared` **true**; next class isolated; `fix_permitted` **true** (bounded source `lib/include` C Compiler); `standing_auth_attempt_consumed` **true**; `retry_permitted`/`wire20_permitted` **false**; 1 P0 / 3 P1. **100000Z Rev45 causal characterization** (`oracle/0001/evidence/2026-08-26T100000Z-0020-rev45-stage2-src-lib-include-causal-characterization/`): 090000Z INFERENCE closed to **FACT** (Rev44 argv replay; `HsTime.h` under real `stage2/src/time-1.15/lib/include`; empty Rev44 source shadow; `HsTimeConfig.h` materialized in build/lib shadow). **101500Z Rev45 implementation** (`74777d73…`): bounded `stage2/src/<package>/lib/include` materialization (`len(parts)==5`) alongside `build/include` and `build/lib/include`. **104500Z Rev45 adversarial review** (`oracle/0001/evidence/2026-08-26T104500Z-0020-rev45-stage2-src-lib-include-materialize-adversarial-review/`): `fix_accepted` **true**; operator may authorize one supervised Rev45 attempt; `retry_permitted`/`check_rebuild_permitted`/`wire20_permitted` **false**; 0 P0 / 3 P1. **110000Z Rev45 first realization** (`oracle/0001/evidence/2026-08-26T110000Z-0020-rev45-first-realization-standing-auth/`): standing-auth attempt consumed; `done exit=1` wall≈1504.9s; drv `87drw9s2…` / out `2vr9lgrr…` **not valid**; **time-1.15 host Completed** (47/47 incl. CTimespec — **HsTime.h cleared**); unix, file-io, ghc-internal host **Completed**; failed `host:directory-1.3.10.0` HsCpp `HsDirectoryConfig.h` (package `build/` root; not `build/include`). **113500Z failure adversarial review** (`oracle/0001/evidence/2026-08-26T113500Z-0020-rev45-first-realization-failure-adversarial-review/`): `rev45_partial_success` **true**; `hstime_hscpp_and_c_compiler_production_cleared` **true**; next class isolated; `fix_permitted` **true** (bounded package dist `build/` root configure headers); `standing_auth_attempt_consumed` **true**; `retry_permitted`/`wire20_permitted` **false**; 1 P0 / 3 P1. **120000Z Rev46 causal characterization** (`oracle/0001/evidence/2026-08-26T120000Z-0020-rev46-build-root-configure-header-causal-characterization/`): 110000Z INFERENCE closed to **FACT** (Rev45 argv replay; `HsDirectoryConfig.h` at real `.../build/`; Rev43 `build/include` suffix distinct; empty Rev45 shadow). **131500Z Rev46 implementation** (`645e0eef…`): bounded six-part `stage2/build/<host|build>/<platform>/<package>/build` configure-header materialization (top-level regular `.h` only); outdir/include alias materialize on cache hit. **134500Z Rev46 adversarial review** (`oracle/0001/evidence/2026-08-26T134500Z-0020-rev46-package-dist-build-configure-header-adversarial-review/`): `fix_accepted` **true**; operator may authorize one supervised Rev46 attempt; `retry_permitted`/`check_rebuild_permitted`/`wire20_permitted` **false**; 0 P0 / 2 P1. **140000Z Rev46 first realization** (`oracle/0001/evidence/2026-08-26T140000Z-0020-rev46-first-realization-standing-auth/`): standing-auth attempt consumed; `done exit=1` wall≈1604.5s; drv `wqy6rcff…` / out `8a2v95l9…` **not valid**; **directory host Completed** (`HsDirectoryConfig.h` cleared); hpc, hpc-bin, process, runghc, hsc2hs, ghci host **Completed**; failed `host:ghc-9.14` HsCpp missing primop `.hs-incl` at same six-part `build/` topology. **143500Z failure adversarial review** (`oracle/0001/evidence/2026-08-26T143500Z-0020-rev46-first-realization-failure-adversarial-review/`): `rev46_partial_success` **true**; `hsdirectoryconfig_production_cleared` **true**; `fix_permitted` **true** (bounded Rev47 top-level `.hs-incl` on same topology; named-only three files **unsafe**); `standing_auth_attempt_consumed` **true**; `retry_permitted`/`wire20_permitted` **false**; 1 P0 / 3 P1. **141500Z Rev47 causal characterization** (`oracle/0001/evidence/2026-08-26T141500Z-0020-rev47-primop-hs-incl-build-root-causal-characterization/`): 140000Z INFERENCE closed to **FACT** (20 top-level `.hs-incl` at real `ghc-9.14/build/`; Rev46 shadow empty; directory control materializes `HsDirectoryConfig.h`). **151500Z Rev47 implementation** (`799e680d…`): extend Rev46 materializer to top-level regular `.hs-incl` alongside `.h` on unchanged six-part predicate. **154500Z Rev47 adversarial review** (`oracle/0001/evidence/2026-08-26T154500Z-0020-rev47-package-dist-build-hs-incl-adversarial-review/`): `fix_accepted` **true**; operator may authorize one supervised Rev47 attempt; `retry_permitted`/`check_rebuild_permitted`/`wire20_permitted` **false**; 0 P0 / 2 P1.
- **Next permitted goal:** still Goal 0020 (active). **160000Z Rev47 first realization** (`oracle/0001/evidence/2026-08-26T160000Z-0020-rev47-first-realization-standing-auth/`): standing-auth attempt consumed; `done exit=0` wall≈2241.7s; drv `4q5aj1ps…` / out `rrrvffhf…` **valid**; host ghc-9.14, ghc-bin, haddock, and all stage packages **Completed**; 20 top-level `.hs-incl` at real `ghc-9.14/build/`; Rev43–46 classes production-cleared; **one successful realization only** — **not AC6**; manifest not rebound. **163500Z success adversarial review** (`oracle/0001/evidence/2026-08-26T163500Z-0020-rev47-first-realization-success-adversarial-review/`): `success_accepted` **true**; `check_rebuild_permitted` **true** for exactly one supervised offline same-drv `nix-build --check` (wire-19-shaped; **not wire 20**); `wire20_permitted`/`retry_permitted` **false**; compare protocol per wire-19 on mismatch; 0 P0 / 3 P1. Forensics preserved: `rev42-first-032000Z` through `rev46-first-140000Z`. No push.

## Completion record (2026-09-03)

- **Outcome:** complete. AC6 satisfied on the **binary-SHA-256 clause** (AC6 is
  a disjunction). The Nix-output-hash clause is **not met** and is unreachable
  with this recipe: the build tree carries a per-build nonce (139 files),
  autoconf `config.log` files recording live machine load, and Cabal `Binary`
  caches embedding timestamps. **0** differing files under `bin/`, `lib/`,
  `share/`.
- **Artifact:** drv `/nix/store/9zvzh4aylg7fbrxzkr7096b0bxc9060l-ghc-jvm-native-oracle-9.14.drv`,
  out `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14`,
  `bin/ghc` `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`
  on **three** realizations; subtrees `bin sha256-jQC+yIHibPltdNZD9Le2njAljo8WKiWiH4f4X9Y9SGU=`,
  `lib sha256-5zE8zOpxILG08rwIy2hpAhQkOyoQ0ziA4Nj5d7IJTAk=`,
  `share sha256-M5QYdZ/kvANYIq3qk79oiz7i9GJ4PyU8wR6WQZxyzE0=` identical across
  two clean pairs. `nix_output_hash` `sha256:11i3ib8j…` is the third
  realization's NAR and is **not** reproducible.
- **Method:** preserve → delete → rebuild at the identical declared `$out`.
  Never `nix-build --check`: on aarch64-darwin it builds into a
  `makeFallbackPath` scratch path and blind-rewrites hash parts afterwards
  (Nix 2.35.2 `derivation-builder.cc:417-430`), so it manufactures mismatches
  for any self-referential output. **Every pre-2026-09-02 mismatch package
  measured the instrument, not the build.**
- **Causes removed as variation:** `--make` executable link order
  (compile-completion order under `-j`; `Pipeline.hs:413`,
  `PackageTable.hs:245-249`); Root 1, `Export.hs:662` sorting export warnings
  through `Ord Name` → `nonDetCmpUnique` with warnings in the ABI fingerprint
  (confirmed by opposed-seed proxy — **a real GHC bug whose fix belongs
  upstream**); Root 2, a Core join-point flip in `GHC.Cmm.Info.Build`
  (phenomenon FACT, **mechanism OPEN**; `unique_values` ruled out by seed and
  stride proxies, `shared_state_order` untested). C3-HOST-ALL coerces `-j1` on
  every make-mode host compile, which **pins the Unique sequence without
  fixing GHC's sensitivity to it**.
- **What this establishes:** repeatability on **this host, this Nix 2.35.2,
  this toolchain**. Two clean pairs **bound** the per-pair flip rate (95%
  upper bound ≈0.78); they do **not** establish zero (H9). At the observed
  ≈0.7 `-j` flip rate, one clean pair occurs ≈30% of the time by chance and
  two ≈9%. Confidence rests on the mechanism — a single worker removes every
  schedule-dependent input — and on the bootstrap half of the tree being
  byte-identical in every pair examined. **Cross-host reproducibility is not
  claimed or tested.**
- **Open:** Root 2's mechanism; Root 1 and the link-order `sortOn` fix to file
  with Stable Haskell; the NAR clause (needs the build tree in a second
  output); H7 `ghc-iserv` `include-dirs: .` nonce-rooted `-I` (one build-tree
  `.hi`; its `.o` and binary identical); `-unit`/`--backpack` latent
  exclusion; wall-time spread 6673/3258/2913 s unexplained (contention
  excluded; thermal, E-core scheduling and page cache remain candidates); no
  peak-RSS or process-count records for these three builds, a stated deviation
  from the resource budget.
- **Standing tripwire:** every future realization is compared to
  `binary_sha256` and the subtree hashes by `make native-ghc-provenance`. Any
  mismatch reopens this goal under its own stop condition, "two clean rebuilds
  disagree".
- **Superseded binding:** `zj7chm3v…`/`fwm0rr1n…`, binary `7152296f…` — never
  shown reproducible, kept under `reproducibility.supersedes`.
- **Evidence:** `oracle/0001/evidence/2026-09-03T010000Z…`, `…060000Z…`,
  `…070000Z…-third-realization`, `…070000Z…-AC6-BINARY-CLAUSE-MET`,
  `…080000Z…-pair2-clean`, `…090000Z…-completion-gates`,
  `…095000Z…-final-provenance-review`, and the Phase 0 unsoundness package
  `2026-09-02T010000Z…`.
- **Gates at the certified HEAD:** `make check` 0, `make ready` 0,
  `make native-ghc-provenance` 0, 578 tests, 0 failures, 0 live launch markers.
