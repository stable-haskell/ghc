# Goal 0005 — Compile a Strict, Prelude-Light Haskell Subset End to End

- **Status:** complete
- **Mode:** vertical-slice implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0002, Goal 0003, Goal 0004, Goal 0021, Goal 0022
- **Phase:** Phase B — compiler spine
- **Created:** 2026-08-20

## Context

The pipeline pieces must be joined before the runtime grows. A deliberately strict, prelude-light corpus can validate source→GHC→JSTG→JVM lowering, linking, primitive results, and diagnostics without hiding failures behind a full lazy runtime or boot-library port.

Dependency revision, 2026-09-14: Goal 0022 was inserted before this goal. JSTG v1 carries no program bodies and the Goal 0004 backend has no call, frame or status, so Goal 0022 builds the JSTG v2 frontend and the dispatcher kernel (ADRs 0010–0012) that this goal widens. The acceptance criteria below are unchanged.

Carried from Goal 0022, operator decision 2026-09-14 (finding R2 of the periodic review at `c6d5c74d`): at `-O1` GHC's worker/wrapper removed the cross-module constructor from Goal 0022's S08, so that corpus exercises a constructor from another module only at `-O0`. This goal's positive corpus must include at least one program whose reachable code, at `-O0` and at `-O1`, builds and matches a constructor defined in another module, shown from the frontend's JSTG v2 documents before the corpus freezes. This adds a corpus requirement under the existing cross-module criterion; it does not change the acceptance criteria.

## Objective

Compile and execute a bounded source subset from actual Haskell through the pinned GHC frontend and JVM backend, with differential native results, deterministic artifacts, and precise rejection of unsupported lazy/runtime forms.

## Hypotheses or required outcomes

- End-to-end driver and launcher.
- Source fixtures using concrete unboxed/strict representations, functions, constructors, cases, local loops/SCCs, and selected pure primops.
- Known saturated calls, self recursion loops, flattened multiple results, and cross-module linking.
- Unsupported closure/effect forms diagnosed rather than miscompiled.
- Differential runner and minimized reproduction bundles.

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing documents, this goal, prerequisite completion records, and relevant Git history.
2. Verify every prerequisite goal is complete in `state/goal-state.json` and its final commit/artifact hashes match its completion record.
3. Run `make doctor`, `make review-status`, `make resources`, `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Fill in and commit an interface/path/ownership map for existing relevant code before broad changes.
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses.
7. Mark this goal `active` in a dedicated commit. Do not alter its acceptance criteria after implementation results are visible except through an explicit invalidating revision.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No general thunk entry, PAPs, exceptions, IO manager, concurrency, weak pointers, TH, FFI, or full `base`.
- No performance optimization beyond loop lowering required for host-stack safety.
- No support percentage claim.

## Protected surfaces

- Native-GHC expected results/normalizers.
- JSTG/RTS ABI and profile manifests.
- Unsupported-feature list cannot be reduced without tests.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] `ghc-jvm` end-to-end compile command and deterministic module/JAR output.
- [ ] Preludeless/minimal-source harness and launcher invocation protocol.
- [ ] Strict lowering for literals, constructor values, case, let/rec, self/local SCC loops, known calls, selected integer/word/float/double/char operations, and flattened returns.
- [ ] At least 60 positive source cases across modules and representations.
- [ ] At least 30 negative cases for unsupported/invalid/profile/link behavior.
- [ ] Native/JVM differential runner with protected normalizers.
- [ ] Reproduction bundle command and CI target.

## Implementation sequence

1. Freeze the allowed subset and expected unsupported diagnostics before adding lowering.
2. Join adapter, validator, backend, runtime launcher, and profile manifests in one Make target.
3. Add source cases incrementally by feature; preserve native/JVM raw outputs.
4. Implement self/local SCC loops and multiple-result consumption without generic thunk/apply.
5. Add cross-module/package-unit linking cases.
6. Add deliberate unsupported lazy/PAP/effect forms and ensure clear compile-time rejection.
7. Run deterministic clean builds and adversarial review for accidental Java-stack dependency.
8. Complete vertical-slice evidence before Goal 0006.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: source corpus/differential harness in oracle-owned public paths.
- Writer B: disjoint lowering feature group after governor freezes allowed subset.
- Reviewer: read-only end-to-end trace and unsupported-form audit.
- Governor owns integration and expected-result normalizer.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] At least 60 positive source cases compile with pinned GHC, emit validated JSTG, pass verifier, and match native normalized results.
- [ ] At least 30 negative/unsupported cases fail at the correct phase with stable diagnostics and no partial executable artifact.
- [ ] Self and local SCC recursion exceed normal Java stack depth without `StackOverflowError`.
- [ ] Flattened unboxed tuple/sum-style results are consumed without allocating a composite Haskell tuple solely for the ABI.
- [ ] Cross-module symbols and profile manifests link reproducibly.
- [ ] Repeated detached builds produce identical JSTG/class/JAR hashes.
- [ ] No general lazy semantics is accidentally approximated; unsupported thunk/PAP forms are explicit.
- [ ] Generated programs run in the bounded sandbox and cleanup succeeds after crash/timeout cases.
- [ ] No unresolved critical/high end-to-end, oracle, verifier, or stack finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] 60+ positive differential source cases.
- [ ] 30+ negative/unsupported diagnostics.
- [ ] Deep loop/recursion stress.
- [ ] Cross-module/profile/link cases.
- [ ] Determinism and detached build.
- [ ] Sandbox crash/timeout cleanup.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- The strict subset still requires unimplemented general thunk semantics; narrow explicitly or move required minimum into Goal 0006 through revision.
- Native/JVM comparison cannot be normalized without hiding semantic output.
- End-to-end driver bypasses validated JSTG or verifier.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze strict subset/corpus contract.
2. Join end-to-end driver/launcher.
3. Add first primitive/function/case cases.
4. Add loops/multiple results/cross-module linking.
5. Add negative/unsupported and sandbox cases.
6. Add determinism/reproduction tooling.
7. Review and completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

**Status: complete.** Nine of nine criteria met at the signing pin `a1fe744e`,
the parent of the commit carrying this record. The verdict and evidence of each
criterion are in `oracle/0005/AC-STATUS.md`, which is authoritative over this
summary. Every figure below was taken from the tree, its evidence or the gate
logs while this record was written, not carried from an earlier draft; a figure
that rests on an AC-STATUS row says so by pointing to it.

- **Outcome:** nine of nine criteria met. AC1: 69 positive programs build
  through the pinned GHC, emit JSTG v2 that validates, pass `-Xverify:all` and
  print their frozen native output byte for byte at `-O0` and `-O1` (138
  outputs), in `make check`. AC2: 37 negative cases refused at the phase their
  `EXPECT` names, with no partial JAR; 35 of them are counted under freeze §7.4,
  and every §7.3 category meets its minimum with counted cases alone. AC3: every
  deep-recursion program runs at 1,000,000 or more under `-Xss256k`, also under
  `-Xint`. AC4: no allocation instruction outside constructors in any P11
  program. AC5 and AC6: the §10 determinism rerun at `9bac4b9b`:
  three fresh clones of 212 builds each, identical in every status and digest
  (the 12 multi-module P12 builds among them, link manifests included), and 560
  varied subset builds, each identical to build 0 of its program and level.
  AC7: the audit over every positive program, and N01/N02 refused with the
  refused identity named. AC8: every run inside the
  deny-default sandbox, with crash and timeout cleanup tested. AC9: review rounds
  P and Q are freeze §5 clause 1's consecutive clean pair, and every MEDIUM is
  closed or declared.
- **Prerequisite commits/artifacts verified:** in `state/goal-state.json` at the
  signing pin, Goals 0002 (`5336d6a4`), 0003 (`e3b741e2`), 0004 (`7d0d5362`),
  0021 (`270c2ba7`) and 0022 (`7751e09d`) are `complete`. The reconciliation
  gate is `oracle/0005/evidence/2026-09-14-reconciliation-gate/` and the freeze
  review `oracle/0005/evidence/2026-09-14-freeze-review/`.
- **Initial active-goal commit:** `c25ab89c` "Activate Goal 0005." (2026-09-14).
- **Final commit:** the commit carrying this record. Signing-pin gate:
  `oracle/0005/evidence/2026-09-18-completion-gate/`.
- **Commits:** 68 from `c25ab89c` to the signing pin, this record's commit
  excluded. 48 change a freeze §5
  source path (the eighteen paths read from §5 itself); the last is `a7707ada`,
  round Q's pin, so round Q covers every source commit. 33 change a §7.4
  lowering path (`jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`, the
  classifier or the audit), and every one of the 33 carries a
  `Goal-0005-Category:` trailer, which `tests/goal0005/test_order.py` checks in
  `make check`. 22 commits change product code (`jvm/`, `frontend/`, `jstg2/`,
  `scripts/ghc_jvm.py`, `scripts/jvm_sandbox.py`, `scripts/procgroup.py`,
  `docs/spec/` or the JSTG v2 schema); the last is `554ce346` (2026-09-16).
  Two operator commits in the span change no §5 path: `add0ad2c` adds the
  research documents under `docs/research/`, `GROK_HANDOFF.md`'s operator
  section and `handoff/goal-0006/GROUNDWORK-POINTER.md`, and `b731feba` hashes
  them into the manifest. (They first landed as `7d06817a` and `717e4402`, and
  were replayed with identical content when round C's HIGH, C-1, was closed by
  rewording `f144bb09` as `6cceccc9`.)
- **Interfaces and protected paths reconciled:** freeze §13, measured with
  `git rev-list --count c25ab89c..a1fe744e -- <path>`: 0 commits change
  `docs/adr/`, `docs/policy/`, `jvm/rts/src/ghcjvm/rts/Abi.java` (the RTS ABI),
  `profiles/initial-profile.json`, `schemas/profile.schema.json`,
  `oracle/0022/corpus/` or `oracle/0022/expected/`. One commit, `6509ac68`,
  changes `docs/spec/` and `schemas/jstg-v2.schema.json`: JSTG v2 V1.2 and the
  new V2.7 (interface hashes), a separately pinned spec change made on the
  operator's decision under freeze §14 revision 2. The freeze has two
  invalidating revisions, both on the operator's decisions: revision 1 (the P04
  predicate, `78af6bf4`) and revision 2 (`6509ac68`). The goal file is
  unchanged from activation to the signing pin (blob `e1d8f089` at both), and
  its "Acceptance criteria" section, heading included, has sha256 prefix
  `1f3a2084037dbfdf` at `c25ab89c` and at the signing pin. This record's commit
  changes the goal's status line and this section only, so the criteria stay
  byte-identical and their boxes are left as written; the normative pin in
  `tests/foundation/test_normative_documents_frozen.py` moves with it, as §13
  requires. No generated class initializer evaluates Haskell code: the loader
  rejects a class with `<clinit>` (`tests/e2e/test_runtime.py`, in
  `make check`).
- **Delegated runs, branches, budgets, and integration verdicts:** no write
  agent was used; every change was made and integrated by the governor on
  `master`. Before activation, three fresh read-only reviewers reviewed the
  freeze and interface-map drafts (`oracle/0005/evidence/2026-09-14-freeze-review/`:
  round 1 HIGH 7, round 2 HIGH 5, round 3 HIGH 0). After activation, twenty
  read-only review agents, each in a fresh context: round A
  (`e4b3ed1d`, launched without a task file or role prompt, recorded as an
  incident), the periodic review (`3217a684`), and rounds A2, A3, B2 and C to Q,
  each with a `schemas/subagent-task.schema.json` task file and
  `goal-prompts/roles/ADVERSARIAL_REVIEWER.goal`. Reports and task files are in
  `oracle/0005/evidence/*-review-round-*/` and
  `oracle/0005/evidence/2026-09-15-periodic-review-1268/`. No review agent
  edited the tree; round C disclosed writing throwaway profiles under `/tmp`
  outside its allow list, which it removed. One further fresh read-only agent
  was commissioned after round L to audit AC-STATUS row by row; its six
  findings are recorded there as AUDIT-1 to AUDIT-6, and no evidence directory
  holds its report.
- **Independent reviewer and findings:** measured over every findings table in
  AC-STATUS: CRITICAL 0, HIGH 8, MEDIUM 57, LOW 59, questions 3. The eight HIGHs
  are round A 1 (Char# orderings compared signed), periodic 2 (H1, static
  constructor chains linked on the Java stack; H2, no instrument caught a broken
  yield path in local self-tail loops), A2 3 (A2-1 and A2-2, the result check
  crashing on, or wrongly refusing, a callee without a fixed result
  representation; A2-3, stale documents accepted after a lifted type
  changed), C 1 (C-1, the governor's own `Goal-0005-Category: AC8` trailer)
  and governor finding G2 (a stale caller's constructor accepted). All eight
  are closed; C-1 by rewording the commit on the operator's decision, the other
  seven by the commits AC-STATUS names with their regressions. Every MEDIUM is
  closed or declared with its measurement (freeze §5 clause 2). Rounds D to Q
  each returned 0 CRITICAL and 0 HIGH. The
  MEDIUM series over rounds C to Q is C 2, D 4, E 2, F 1, G 2, H 2, I 3, J 4,
  K 3, L 4, M 2, N 1, O 1, P 4, Q 1; it does not converge and no convergence is
  claimed. No commit after `554ce346`, round D's pin, changes product code as
  the Commits field defines it; the repairs after it are to instruments, tests,
  the classifier and records. Round Q's five findings were all in records.
- **Exact commands and results:**
  - `make check`, with a timeout, on the staged tree before each commit (rule
    4); corpus files are committed first and gated after, and each such gate
    was red for exactly the new program, as USAGE requires. Gate logs are kept
    outside the tree. The killed and failed attempts are rows in AC-STATUS
    "Incidents", and none is combined with its re-run.
  - `make goal0005-heavy EVIDENCE=<outside the tree>` at `9bac4b9b`, inside
    `nix develop --impure --offline`, launched detached with a 10,800 s wall
    limit: exit 0 after 1,440.34 s wall (1,244.71 s user, 257.02 s system;
    largest single process 224,854,016 bytes resident). Whole corpus 3 clones ×
    212 builds, clones 1 and 2 equal to clone 0; subset 560 builds, all equal to
    build 0. Records, copied in unchanged:
    `oracle/0005/evidence/2026-09-18-determinism/`.
  - `make ready` at the signing pin, from the main tree, detached, output and
    exit code captured outside the repository and then copied in: rc 0,
    "ready: scaffold gates and spike gates passed", 27 unittest suites and
    2,451 tests with 0 FAIL or ERROR lines, 1,458.73 s wall, `ready.log`
    sha256 `9c7197bacc9f58af8f432a7f39d903ed5669206adfd728073be6d6a1369a99f2`
    (`oracle/0005/evidence/2026-09-18-completion-gate/`). It is also the
    signing pin's rule-4 gate.
  - Detached clean checkout: see the field below.
- **Positive/negative/regression/differential/stress tests:** 69 positive
  programs in 12 categories at `-O0` and `-O1`; 37 negative cases in 11
  categories; 38 test files in `tests/goal0005/`, run as `make goal0005-tests`
  (202 tests at the signing pin, 819.94 s within `make ready`); stack depth of
  at least 1,000,000 frames and 10,000,000 backedges (freeze §9); live extent
  over the whole corpus; sandbox drop-one probes; replayed reproduction bundles.
  The regressions for the repairs are recorded with their findings in
  AC-STATUS.
- **Oracle/profile/source/artifact hashes:** `MANIFEST.json` and `SHA256SUMS`
  regenerated in every commit (8,838 files at the signing pin).
  Frozen native outputs: `oracle/0005/expected/` (208 files, from the oracle
  `ghc` through `scripts/goal0005_expected.py`). Classifier verdicts:
  `oracle/0005/verdict-digest.json`. Determinism digests at `9bac4b9b`:
  `oracle/0005/evidence/2026-09-18-determinism/`. Profile
  `profiles/initial-profile.json` unchanged.
- **CPU/RSS/disk/process/model/log use:** one aarch64-darwin host with 32 GiB,
  shared with other sessions and with other repositories' gates, and often
  short of memory: the swap samples taken during this goal's last runs showed
  14,187 to 16,926 MiB in use. Harness-tracked background gates were killed for
  low system memory, so from 2026-09-18 every gate and heavy run was launched
  detached. `make ready` at the signing pin: 1,458.73 s wall, 1,374.62 s user,
  largest single process 1,160,249,344 bytes resident. Determinism rerun:
  1,440.34 s wall, largest process 224,854,016 bytes. Clean checkout:
  1,143.48 s wall, largest process 422,920,192 bytes. Round Q's gate
  (`check-155`) ran 2,451 tests in 43 min 6 s wall; the one-minute load
  averages sampled during it were 9.32 at its start, 24.26 and 16.08.
- **Infrastructure retries/incidents:** AC-STATUS "Incidents" lists each one.
  In summary: round A launched without a task file; the Goal 0020/0021
  supervisor test `test_identity_verification_failure_enriches_exact_proc`
  failed in 3 of the 41 gate logs in which it reached a verdict (`check-106` to
  `check-155`), and passed on each re-run, with no cause established; a
  different test in the same suite raised `PermissionError` once
  (`check-145`); gates killed by the harness for low system memory; one lost
  log (the gate after `45c0fe39`); a remote gate host (`aarch64-darwin-4.lan`)
  that exposed the repository's only tracked symlink (fixed in `09eb4b75`) and
  tests that read machine-local `.cache` data (see the clean checkout below);
  on that host, a rule-5 guard that could not see missing inputs let 14 nixpkgs
  derivations begin to build before they were stopped by hand, with no GHC
  among them; four stale GC roots removed as a side effect of
  `nix-store --query --roots`. From 2026-09-18 every gate and heavy run was
  launched detached from the agent harness, which had killed tracked runs
  under low system memory.
- **Defects and permanent regressions:** product defects found and repaired
  (each finding's regression is recorded with it in AC-STATUS): signed Char# orderings (P01CharUnsigned,
  `01fe94d1`); the driver timeout leaving a partial JAR (`de440370`); register
  overflow refusing a whole module (`f6e6aba3`); cross-module representation
  skew accepted (`ca65d7fa`); `OPTIONS_GHC` bypassing refused flags
  (`dcfb5cbc`); floating literal alternatives compared by bits (`1c4a3ec0`);
  a quadratic live-extent scan (`e435c804`); a too-deep document refused without
  a name, and callers whose continuation takes another result (`3217a684`);
  static constructor chains linked on the Java stack (`2fb062fe`); stale
  callers' constructors accepted (`aa95f0fc`); the result check crashing on a
  polymorphic callee and refusing a consistent build (`2ad427f7`); stale
  documents after a type change (`6509ac68`, `e935e362`); unsorted interface
  imports accepted (`22846923`); an unbounded run heap and launcher JSON depth,
  and the process table readable from the sandbox (`6cceccc9`); sandbox claims
  wider than the profile grants, and a reaped pid signalled (`554ce346`).
  Instrument and record defects found by rounds C to Q are listed with their
  dispositions in AC-STATUS; the repository's only tracked symlink, which broke
  `make validate` on every fresh clone, was converted in `09eb4b75`.
- **Architecture/security/licensing decisions:** freeze §14 revisions 1 and 2;
  JSTG v2 V2.7, interface hashes, with the re-captured validator fixtures; the
  run-time sandbox (§8) and credential-stripped build steps; the declared bounds
  of every instrument (AC-STATUS "Declared bounds"). No dependency or licence
  changed.
- **Target-defined/unsupported behavior introduced:** none that any corpus
  program exercises beyond freeze §6; out-of-scope forms are refused (N01 to
  N11). Four edges are undefined by GHC and so resolved by the JVM here
  (`docs/research/OPERATOR-DECISION-BRIEFS-2026-09-16.md`, brief B): division by
  zero in `quot*`/`rem*` (JVM `ArithmeticException`, launcher exit 4),
  `double2Int#`/`float2Int#` on NaN or out of range (0 and saturation), shift
  counts at or beyond the width (masked mod 64), and NaN payloads across the
  bit-level conversions (which the JVM may canonicalise). Brief B found that no
  corpus program crosses any of them: no zero divisor appears, shift counts run
  from 2 to 61, and `double2Int#` never receives NaN or an out-of-range value.
  On that finding "none" is exact for this corpus and says nothing about those
  edges. Recording them as
  target-defined would change `profiles/initial-profile.json`, a protected
  surface, and is the operator's decision.
- **Remaining uncertainty:** the intermittent supervisor test above sits in
  `make check` and `make ready`, so a green gate is the usual outcome, not a
  deterministic one. Declared findings and every instrument's declared bounds
  (AC-STATUS). V2.7's bound: a change that GHC's ABI hash does not record leaves
  the hash unchanged, so a stale document of that shape is not detected. The
  determinism evidence is one host, one user, one Nix store and one JDK and GHC
  build. Three operator decisions are open and none blocks this goal (briefs A,
  B and C). The FFI-005 start-order flake in `spikes-build-check` is a second
  intermittent risk in `make ready`. Four tests of other goals read files that
  git does not carry, so the full gate is not green on a clean checkout (next
  field); changing them is an existing-test change and the operator's
  decision.
- **Hello, Haskell:** `module Main where main = putStrLn "Hello, Haskell"` is
  outside this goal (freeze §6). It needs CAFs, `Addr#` literals, function
  values, `ghc-internal` Handle/stdout IO, foreign writes and an IO entry ABI,
  and `:Main.main` fails V3.2. It is to be proposed as a positive case in the
  first freeze that covers all of those forms, starting with Goal 0006's draft.
- **Detached clean-checkout result:** a fresh `git clone --no-local` of the
  signing pin outside the repository, with no `.cache`, `.build`, `.gcroots`
  or `.worktrees`, ran `make check-report` detached: 19 of 21 targets pass,
  exit 2, 1,143.48 s wall. **Every Goal 0005 suite passes there:**
  `goal0005-tests` 202 tests `OK`, `e2e` 55 `OK`, `jstg2-tests` 64 `OK`. The
  two failing targets belong to other goals, and each failing test reads a file
  git does not carry: `adapter-tests` fails in
  `patches/ghc/sentinel/test_observe.py`'s `test_real_evidence_passes`, which
  reads the ignored `patches/ghc/sentinel/build/` products (its `jstg` suite
  therefore did not run), and `native-ghc-recipe` fails 3 of 632 tests that
  read `.cache/forensics/` or an ignored `Hub.o` under `oracle/0001/evidence/`.
  All four pass in the main tree. Controls in the clone establish the cause:
  as cloned they fail; with those files supplied the three provenance tests
  pass; the sentinel test passes only when its products also keep their
  original times, because `observe.check_disabled` refuses a product newer
  than the tracked exit file a checkout has just stamped. Evidence:
  `oracle/0005/evidence/2026-09-18-clean-checkout/`.
- **Next permitted goal or remediation:** Goal 0006, which depends only on this
  goal, becomes `ready`. Its reconciliation gate and a dedicated activation
  commit are owed. The 106 registered worktrees (none prunable) are kept, as the
  governor's rules forbid pruning them; no agent or process of this goal is
  left running.
