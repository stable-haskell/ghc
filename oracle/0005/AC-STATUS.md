<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 — acceptance status

**This file is authoritative** over every other document in this goal. A row is
not satisfied by source presence or by an agent's report. Freeze:
`docs/testing/GOAL-0005-FREEZE.md` (pin `b1e18a70428cdbac` since `78af6bf4`, revision 1;
`06128cc8d7592d9f` before). Activated at `c25ab89c`.

The goal is not complete. Rows marked *pending* wait for their commit, run or
review round. "This file's commit" is `7ef8218a`, the commit that added this
file, 49 commits after `review-1222`.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | ≥ 60 positive programs build through the pinned GHC, emit validated JSTG, pass the verifier and match native output | *pending gate at the final pin* | 69 programs in `oracle/0005/corpus/` (P01 9, including P01CharUnsigned added in `86707788`; P02 6, P03 7, P04 7, P05 5, P06 3, P07 5, P08 4, P09 4, P10 6, including P10LocalRefLoop added in `98ea7310`; P11 7, P12 6; each at or above its §7.2 minimum). `tests/goal0005/test_corpus_differential.py`, in `make check` since `3bcfbf32`, builds each through `ghc_jvm.py build` (frontend, `jstg2`, compiler, link), runs it at -O0 and -O1 plain and under `-Xverify:all`, compares output byte for byte with the 138 frozen outputs, classifies every program into its primary category, and audits the manifests. |
| 2 | ≥ 30 negative cases fail at the right phase, with stable diagnostics and no partial artifact | *pending gate at the final pin* | 32 cases (N01 4, N02 4, N03 3, N04 3, N05 3, N06 3, N07 2, N08 3, N09 2, N10 3, including N10StaleConstructor added in `60f0f6a4`; N11 2; each at or above its §7.3 minimum). `tests/goal0005/test_corpus_negative.py`, in `make check` since `69a08ea0`, checks tool, argv, status, phase and diagnostic at both levels, and that a failed build leaves no partial JAR; `tests/goal0005/test_negative_leftovers.py` (this file's commit, periodic M4) checks the same for the cases that run the compiler directly. Repairs made for this: F4 `f6e6aba3`, F2 `ca65d7fa`, `OPTIONS_GHC` `dcfb5cbc`, driver timeout `de440370`, stale constructors (G2) in the commit after `60f0f6a4`. |
| 3 | self and local SCC recursion exceed normal Java stack depth without `StackOverflowError` | *pending gate at the final pin* | `tests/goal0005/test_stack.py` (`944dda03`): every P08 program with a non-tail self call and every P10 program with a recursive local group runs at ARGS ≥ 1,000,000 under `-Xss256k`, and under `-Xint` with `-Xss256k` (periodic L6); P08 and P09 tail loops take over 10,000,000 backedges with yields and constant `frames=`; `goal0005_classify.loops` finds no non-tail call in any loop body. `tests/goal0005/test_local_loops.py` (this file's commit, periodic H2) applies the same loop rules to the P10 tail loop. `tests/goal0005/test_static_chain.py` (`2fb062fe`, periodic H1) links a 3,000-link static constructor chain under `-Xss256k`. |
| 4 | flattened unboxed results consumed without an ABI tuple | *pending gate at the final pin* | `cb0e70d3`: `tests/goal0005/test_no_abi_tuple.py` finds no allocation instruction outside constructors in any of the 7 P11 programs at either level; control: P05MultiField's `new Con$ConN` and `newarray long`. Not covered: runtime allocation, and other categories' multi-value returns. |
| 5 | cross-module symbols and profile manifests link reproducibly | *pending §10 records at the completion pin* | P12 (6 programs, including the R2 program) pass AC1; reproducibility rests on the §10 whole-corpus clone builds. |
| 6 | repeated detached builds give identical JSTG, class and JAR hashes | *pending a rerun at the completion pin* (periodic L5: the records predate `01fe94d1`, `3217a684` and `2fb062fe`) | `0e839015`: `scripts/goal0005_determinism.py` `whole` (3 fresh clones of HEAD; every corpus program at both levels) and `subset` (20 builds per level under varied cwd, module order, TMPDIR, PYTHONHASHSEED, LC_ALL, TZ, umask and unique flags); `build --initial-unique/--unique-increment`; controls in `tests/goal0005/test_determinism_tooling.py` (JSTG byte, class byte, JAR entry order). Records: `oracle/0005/evidence/2026-09-15-determinism/`. Whole corpus at `0e839015`: 3 clones × 196 builds identical in every status and digest (144 built, 50 refused at link, 2 by the frontend; 162 documents, 324 JAR entries, 144 JARs). Subset at `e4b3ed1d`: 14 programs (12 category firsts, the first R2 program, three multi-module) × 20 builds × 2 levels = 560 builds, all status 0, all equal to build 0 under the varied dimensions. Three clones and 20 builds are counts, not rates (§3). |
| 7 | no general lazy semantics approximated; unsupported forms explicit | *pending gate at the final pin* | `scripts/goal0005_audit.py` over every positive program (in the differential runner); N01 (thunks, CAFs) and N02 (function values, PAPs, unknown calls) refused at compile or link with the refused identity named. |
| 8 | programs run in the bounded sandbox; cleanup after crash and timeout | *pending gate at the final pin* | `93a7a75c`: `scripts/jvm_sandbox.py` runs every `ghc_jvm.py run` (and so every corpus, stack and live-extent run) and the native capture harness under one deny-default profile, with a fixed environment, a wall timeout, a 16 MiB output cap and `RLIMIT_CPU`. `tests/goal0005/test_sandbox.py`, 16 tests: drop-one of each allow; the planted probe's six attempts succeed unsandboxed and fail sandboxed; bounds; SIGKILL (-9) and SIGSEGV (SIGABRT with HotSpot's report) leave no process of the group and no run directory. This file's commit: a profile path holding a quote, a backslash or a line break is refused (periodic L2); `run` exits 128 + N for a signal (L3); build steps get the credential-stripped environment (M2, `tests/goal0005/test_build_env.py`). Declared: macOS only; sandbox-exec cannot report denied paths; exec and fork rules each suffice alone; build steps run outside the sandbox. |
| 9 | no unresolved critical or high finding | *pending rounds A3 and B2* | Freeze §5: two consecutive rounds, A then B, with different stated coverage whose union names every criterion. Round A, the periodic review and round A2 each reported HIGHs; the rule restarted with round A3. |

## Deliverables outside the criteria table

| Deliverable | Evidence |
|---|---|
| Reproduction bundle command and CI target (§12) | `e4b3ed1d`: `ghc_jvm.py bundle` and `replay`, `scripts/goal0005_bundles.py`, `make goal0005-bundles BUNDLES=DIR`; `tests/goal0005/test_bundle.py`, 6 tests: a planted mismatch replays from the bundle alone, an altered output is not reproduced, another tool set is refused. |
| Source commits before round A's pin | `ce01a5ad`..`e4b3ed1d`, 26 commits; `e4b3ed1d` is the last that changes a §5 source path before round A's pin. |

## Findings inherited (freeze §11)

| Finding | Disposition | Evidence |
|---|---|---|
| F4 register overflow in a join or continuation | closed | `f6e6aba3`; N08 cases; `tests/goal0005/test_register_capacity.py` |
| F2 call-site representations across modules | closed | `ca65d7fa`; N10StaleDocument; `tests/goal0005/test_stale_document.py` |
| F7 live extent over one program; the scan misses array stores | closed | `e435c804` repairs the check's cost (it scanned to the array's length, quadratic in depth); `7f5d7b86` adds `tests/goal0005/test_state_and_extent.py`: live extent over all 67 programs of that commit at both levels, and a scan that sees array stores, with a planted control |
| `OPTIONS_GHC` bypasses refused flags | closed | `dcfb5cbc`; N11 cases; `tests/goal0005/test_frontend_options.py` |
| driver timeout exits 1 and leaves a partial JAR | closed | `de440370`; the stub-root timeout tests in `tests/e2e/test_execution.py` |
| A6 floating literal alternatives compare bits | closed | `ad843fe5` (P04DoubleLitCase, P04FloatLitCase: ±0, NaN, ±infinity, subnormals, via Template Haskell) and `1c4a3ec0` (dcmpl/fcmpl, as `mk_float_switch`) |
| F6, F8, A3, A4, L5, compiler depth, `:Main.main`, Goal 0021 mode-1 | declared | as the freeze's table states |

## Declared bounds

Freeze §2: every instrument states what it does not cover, in its own
docstring. This table points to each list and abridges it; the docstring is the
statement.

| Instrument | Where the list is | Abridged |
|---|---|---|
| differential runner | `tests/goal0005/test_corpus_differential.py` (added for G1) | one `ARGS` per program; -O0/-O1 only; stderr not compared; native not re-run; `-Xmx1g` and `-Xverify:all` only; distinctness is the §7.5 declared bound; one host and JDK |
| classifier | `scripts/goal0005_classify.py` | reads documents, not sources; an unboxed sum that unarises into a tuple is not recognised; reachability does not model evaluation order; `within_category` is the §7.5 declared bound |
| audit | `scripts/goal0005_audit.py` | trusts the manifests given; reads documents, not bytecode; forms JSTG v2 does not represent are not seen |
| order test | `tests/goal0005/test_order.py` | a `none` trailer on a lowering change is visible only to review; uncommitted local state is not visible |
| negative-phase check | `tests/goal0005/test_corpus_negative.py` (added for G1; `scripts/goal0005_negative.py` points to it) | diagnostic substring; direct-tool cases skip earlier phases; oracle status present, not compared; leftovers per `test_negative_leftovers.py`; the governor's mutations only |
| stack test | `tests/goal0005/test_stack.py` | yields bound backedges from below; P09NestedJoins' N/10 run is about N/100; `loops` does not look inside local known functions (P10 tail loops: `test_local_loops.py`); -Xint for depth runs only |
| P10 tail loops | `tests/goal0005/test_local_loops.py` | yields over a whole run, not one loop entry; a self call through a join point or another local function is not recognised |
| live extent | `tests/goal0005/test_live_extent_scan.py`, `test_state_and_extent.py` | wall time not asserted; counts read by reflection; the word stack not checked; the array-store scan reads `javap` text, not data flow |
| allocation scan (AC4) | `tests/goal0005/test_no_abi_tuple.py` | generated classes only, not the runtime; P11 programs only |
| sandbox | `scripts/jvm_sandbox.py`, `tests/goal0005/test_sandbox.py` | macOS only; denials not reported; no in-process security manager; one path, port and command per probe kind; build steps outside the sandbox (M2) |
| build environment | `tests/goal0005/test_build_env.py` | build steps run unsandboxed; only names matching `agent_env` deny patterns are stripped |
| determinism | `scripts/goal0005_determinism.py`, `tests/goal0005/test_determinism_tooling.py` | one host, user, store, JDK and GHC build; the native harness; files outside `jstg/` and `program.jar`; counts, not rates |
| bundles | `tests/goal0005/test_bundle.py` | the whole-corpus target outside `make check`; a failed build's bundle; replay on another machine; `actual.err` not compared |
| static linking (H1) | `tests/goal0005/test_static_chain.py` | chains through several modules; over 3,000 links; the link-only step of `build`; other manifest edits |
| driver run paths | `tests/goal0005/test_driver_run_paths.py` | every launcher option with a relative path; a JVM really ended by a signal through `run` |
| leftovers (M4) | `tests/goal0005/test_negative_leftovers.py` | artifacts other than `{out_jar}` and its `.tmp`; cases whose argv names no JAR |
| round A repairs | `test_round_a_instruments.py`, `test_continuation_capacity.py`, `test_deep_document_named.py`, `test_stale_result.py`, `test_r2_counted.py` | as each file states |

## Review rounds

| Round | Pin | Reviewer and coverage | CRITICAL | HIGH | Result |
|---|---|---|---|---|---|
| A | `e4b3ed1d` | fresh read-only agent, no builds; corpus, lowering, refusal (AC1, AC2, AC5, AC7, §7.4); report in `oracle/0005/evidence/2026-09-15-review-round-a/` | 0 | 1 | restarts clause 1 |
| periodic | `3217a684` | fresh read-only agent with a validated task file and the adversarial-reviewer role, method only; tree-wide review of `review-1222..3217a684` (46 commits), required by `make review-status`; report and task in `oracle/0005/evidence/2026-09-15-periodic-review-1268/` | 0 | 2 | not fit to tag at `3217a684`; restarts clause 1. With H1 and H2 closed and the rest closed or declared below, the range is tagged `review-1271` at this file's commit |
| A2 | `aa95f0fc` | fresh read-only agent with a validated task file and the adversarial-reviewer role; round A coverage over the commits since `e4b3ed1d`, including the periodic review's repairs and G2; report and task in `oracle/0005/evidence/2026-09-15-review-round-a2/` | 0 | 3 | restarts clause 1 |
| A3 | *pending* | fresh reviewer; round A coverage over the commits since `aa95f0fc`, with round A2's repairs | | | |
| B2 | *pending* | fresh reviewer; round B coverage (runtime, stack, allocation, determinism, sandbox, bundles) over `c25ab89c`..pin | | | |

## Round A findings

| # | Sev | Finding | Disposition |
|---|---|---|---|
| 1 | HIGH | Char# orderings compared signed; GHC compares unsigned | closed: `86707788` adds P01CharUnsigned (oracle 3222; the gate after that commit failed exactly for it, 3225 on the JVM); `01fe94d1` makes the four orderings unsigned (gate green, P01CharUnsigned passes at both levels) |
| 2 | MEDIUM | classifier ignores sized shift counts | closed in `78af6bf4`: every unchecked shift with its width; `tests/goal0005/test_round_a_instruments.py` (red on the old classifier, green after) |
| 3 | MEDIUM | P04 predicate counts across the program, tuples included | closed in `78af6bf4`: freeze revision 1 (§14), on the operator's decision. Verdicts before and after (68 programs) differ only in P11Chained and P12R2Result losing secondary P04; `oracle/0005/evidence/2026-09-15-classifier-round-a/` |
| 4 | MEDIUM | §7.1 floating-result rule unimplemented | closed in `78af6bf4`: a floating value may reach an integer only through the casts, comparisons or literal-only conversions; nothing in the corpus is flagged |
| 5 | MEDIUM | audit misses constructor workers used as values | closed in `78af6bf4`, with a control |
| 6 | MEDIUM | N08 has no continuation case | Operator's decision (2026-09-15): test and declare. Measured: none of the 68 positive programs of that time has a case whose scrutinee is a multi-alternative case at either level (the shape `Codegen.materialize` turns into a continuation block), and a source candidate became a join point `$j` at both levels. `tests/goal0005/test_continuation_capacity.py` rewrites N08JoinOverflow's join point into a nested case in its document. The refusal then names a continuation needing more than 32 registers at both levels, and the control names the join point. The test fails at both levels with the check removed from Codegen, and passes with it (`3a8e229e`). The N08 corpus has no continuation case (declared). |
| 7 | MEDIUM | deep-document refusal names no input | closed in `3217a684`: the refusal names the file (reader) or module (admission, code generation) and keeps the frozen phrase; `tests/goal0005/test_deep_document_named.py`, red on the old compiler |
| 8 | MEDIUM | RTS ABI mismatch status undocumented | closed in `3a8e229e`: USAGE's launcher status 3 names a manifest built for another RTS ABI |
| 9 | MEDIUM | F2 checks arguments only, not results | closed in `3217a684`: Admission compares a known call's result representations with its case continuation or, in tail position, with the caller's result; `tests/goal0005/test_stale_result.py`, red on the old compiler; the -O1 worker/wrapper shape is refused as a missing worker (boundary test) |
| 10 | MEDIUM | order test keyed on CATEGORY; totals not asserted | closed in `3a8e229e`, a test change approved by the operator: the adding commit is keyed on EXPECT or the -O0 output; the repository asserts at least 60 and at least 30 counted; two new controls, red on the old code |
| 11 | LOW | classifier docstring names a missing function | closed in `78af6bf4` |
| 12 | LOW | freeze §7.1 "below 2^170" claim is false | declared, on the operator's decision: IEEE infinity and NaN bits are exact on both sides. No committed program produces an infinity or a NaN (round A2, finding 4); a probe within §7.1's rules that produces +infinity and NaNs, cast to bits, matches native at both levels (round A2 findings table) |
| 13 | LOW | no make-check test that the counted P12 program meets R2 | closed in `3a8e229e`: `tests/goal0005/test_r2_counted.py`, with the P12CrossCall control |

## Round A2 findings

| # | Sev | Finding | Disposition |
|---|---|---|---|
| A2-1 | HIGH | round A finding 9's result check (`3217a684`) threw a NullPointerException for a known callee whose result type has no representation (`type_reps` absent), so a well-formed program failed to build. Reproduced: RepPolyUsed (a diverging `loop :: forall (r :: RuntimeRep) (a :: TYPE r). Int# -> a`) exits 4 from the build at -O0 and -O1; native prints 6 | closed in the commit that adds `tests/goal0005/test_polymorphic_result.py`: the check compares a callee's result only when its representations are present and not `boxed` (red before: both programs failed to build at both levels) |
| A2-2 | HIGH | the same check refused a consistent build as stale. Reproduced: LevPolyUsed (a diverging levity-polymorphic `pick`, result `boxed`, used at `[lifted]` and, after -O1's worker/wrapper, at `[int]`) is refused at both levels; native prints 6 | closed in the same commit, by the same check and test |
| A2-3 | HIGH | a stale document compiled with the current library's is still accepted when a lifted type changes. Reproduced: E5b (a case over another module's static whose type changed) prints 1000100 where the current pair prints 107; E3b (a parameter type changed between two one-field types) compiles and prints 7. JSTG v2 records representations and constructor descriptions but no types and no interface hash, so E3b cannot be seen from the documents. `ghc_jvm.py build` clears `jstg/` and exports every module together, so only a direct compiler run over mixed documents is affected | *open*, on the operator's decision (2026-09-15): JSTG interface hashes. A pinned JSTG v2 spec change comes first (freeze §13); then each document records its module's interface hash and the hashes of the program modules it imports, and the compiler refuses a document whose recorded import hash differs from the imported module's own |
| A2-4 | LOW | round A finding 12's declaration says the P02 sweeps exercise infinity against the oracle; no committed program produces an infinity or a NaN | closed in the same commit: finding 12's row now cites a measurement. The governor rebuilt the reviewer's probe P02NanBits on `aa95f0fc`: the classifier gives P01, P02 and P03 at both levels with no well-formedness error; it produces `Float#` +infinity, a `Float#` NaN (and its `negateFloat#` and `fabsFloat#`) and a `Double#` NaN from `sqrtDouble# -1.0##`, cast to bits; the JVM prints -9211831833379995648 at -O0 and -O1, as native does. Not a committed program (declared) |

## Periodic review findings (review-1222..3217a684)

| # | Sev | Finding | Disposition |
|---|---|---|---|
| H1 | HIGH | Linker builds static values by recursion; a 3,000-link constructor chain overflows the launcher under -Xss256k (reproduced: exit 1 at both levels; 3005 with the default stack) | closed in `2fb062fe`: `staticValue` builds with an explicit stack of frames, visiting arguments in the recursion's order; `tests/goal0005/test_static_chain.py`: 3,000 links under -Xss256k against native (a StackOverflowError at both levels before), and the static refusals on edited link manifests with the recursive linker's messages, including a word-field refusal before a later argument's refusal (a draft that deferred that check failed it) |
| H2 | HIGH | no instrument catches a broken yield path in local self-tail loops with a reference lifted variable (reproduced: T6 150007 clean, exit 4 with the planted compiler) | closed: `98ea7310` adds P10LocalRefLoop (ARGS 6,000,000; native 18000021 at both levels), which the reviewer's planted compiler makes exit 4 at both levels, so the differential runner catches the break. This file's commit adds `tests/goal0005/test_local_loops.py`: freeze §9's tail-loop rules for P10 (10,000,000 backedges by yields at two fuels, equal frames at N and N/10, no non-tail call in the loop body); with the planted compiler it fails at both levels. A first commit with ARGS 150,000 (`45c0fe39`) failed its gate in test_stack's depth rule and was undone with `git reset --soft HEAD~1`, as USAGE requires |
| M1 | MEDIUM | `run` fails on a relative JAR path (exit 5) | closed with this file's commit: `run` resolves `.jar` arguments; `tests/goal0005/test_driver_run_paths.py` (exit 5 before) |
| M2 | MEDIUM | build-time code (frontend TH splices, oracle `ghc --make`, link-only JVM) runs unsandboxed with the inherited environment | closed with this file's commit: the driver's build steps and the capture's oracle build get `agent_env.sanitize_env()`; `tests/goal0005/test_build_env.py` (before: a TH splice saw a planted secret-shaped variable through `build` at both levels and through the capture build; control: an inherited native build sees it). Declared bound: build steps still run outside the sandbox (freeze §8 bounds it to runs) |
| M3 | MEDIUM | 3a8e229e cites AC-STATUS, which does not exist; round A's report and finding 12's disposition are not in the tree | closed with this file's commit: this file, with the reports in `oracle/0005/evidence/2026-09-15-review-round-a/` and `oracle/0005/evidence/2026-09-15-periodic-review-1268/` |
| M4 | MEDIUM | the negative verdict checks leftover JARs only for `build` | closed with this file's commit: `tests/goal0005/test_negative_leftovers.py` checks `{out_jar}` and its `.tmp` for every case that writes one; it adds a check, so it passed on the unchanged runner; its control builds a JAR at `{out_jar}` from unmutated documents |
| L1 | LOW | 3217a684's trailer says `none` though it adds N10/N11 refusal behaviour | declared: the order outcome is unchanged; history is not rewritten |
| L2 | LOW | SBPL profile text pastes paths; a quote could inject rules | closed with this file's commit: `jvm_sandbox.UnsafePath` for a quote, a backslash or a line break, and `run` exits 2 (before: `sandbox-exec` failed on the profile text, exit 65) |
| L3 | LOW | signal-ended runs exit 256 − N, undocumented | closed with this file's commit: `run` exits 128 + N, with a USAGE row |
| L4 | LOW | jstg2 validate on N11's deep document: 50.8 s, 1.94 GB peak RSS, no memory bound | declared, with that measurement |
| L5 | LOW | determinism README says "each build hashes 34 documents and 68 entries" (totals across 28 pairs); records predate 01fe94d1/3217a684 | wording corrected with this file's commit; the rerun at the completion pin is open (AC6) |
| L6 | LOW | test_stack runs -Xint without -Xss256k | closed with this file's commit, an existing-test change approved by the operator (2026-09-15): the depth runs use `-Xss256k`, and `-Xint` with `-Xss256k`. In the same decision round the operator approved correcting the "not covered" clause "P10 tail loops: the corpus has none" (text only) |
| Q1 | question | a stale caller building a constructor the callee no longer has | answered: yes, it was accepted, and it can print a wrong result; recorded as governor finding G2. Before the probe, reading showed (Linker.java constructor collection, plan): the linker collects constructor descriptions from every manifest and refuses only when two descriptions of one identity disagree on tag or field representations. A constructor that the defining module no longer describes is accepted from the caller's own description. The compiler takes a constructor's descriptor from the caller's own document. The input needs a stale document (not §7.1 input), like F2. The probe settled it (G2). |
| Q2 | question | round A finding 12's disposition | answered in this file (round A findings table) |

## Governor findings

| # | Sev | Finding | Disposition |
|---|---|---|---|
| G2 | HIGH | a stale caller's document compiled with the current library's is accepted when it builds a constructor the library describes otherwise. Probed (periodic Q1): with `B` removed, the run faults (exit 4, "no case alternative matched"); with `B`'s tag given to `C`, the program prints `C`'s result (1000005 for 5) and exits 0 at both levels. Freeze §11 records F2 closed by a compile refusal of stale documents, which this contradicts | closed: `60f0f6a4` adds N10StaleConstructor (corpus first; the gate after it failed for exactly that case); the next commit checks each constructor of another program module against that module's document (tag, representation arity, field representations, the type's constructors) and refuses a mismatch with exit 3; `tests/goal0005/test_stale_constructor.py` (removed, swapped, field changed, constructor added; red before, with a control). Graded HIGH by the governor, conservatively: the input is a stale document, as for F2, and the shipped result was wrong |
| G1 | MEDIUM | freeze §2 names the differential runner and the negative-phase check, but neither carried a written list of uncovered dimensions; round A and the periodic review did not report it (found while collecting the declared bounds above) | closed with this file's commit, on the operator's decision (2026-09-15, "Instrument docstrings"): text-only lists in `test_corpus_differential.py` and `test_corpus_negative.py`, with a pointer in `goal0005_negative.py`; no assertion changes |

## Incidents

| Date | What | Evidence | Disposition |
|---|---|---|---|
| 2026-09-15 | Review round A was launched through the Agent tool with a prompt, but without a `schemas/subagent-task.schema.json` task or the `goal-prompts/roles/ADVERSARIAL_REVIEWER.goal` role text, as AGENTS rule 9 and the orchestrator require | The Agent call's prompt stated the scope, paths, no-edit and no-build rules, and the report format, but no task file exists | Process gap, recorded. The periodic review and rounds A2 and B2 get validated task files and the role prompt. Round A's findings stand on their own evidence: each was reproduced or read by the governor. |
| 2026-09-15 | make check on the staged Primops fix (86707788 + staged) exited 2 in `d9c-attribution-probe-check`: `test_identity_verification_failure_enriches_exact_proc` failed (`retain_incomplete` returned False) | The test is listed as intermittent in `oracle/0003/evidence/2026-09-06-ac10-review-15/REPORT.md` §7. It passed 12/12 when run alone right afterwards. Worktree rehearsals ran during that gate. | The gate was re-run with no concurrent jobs. The flake belongs to the Goal 0020/0021 supervisor suite, not Goal 0005, and no cause is established; it is reported to the operator. |
| 2026-09-15 | The re-run of that gate (check-101b) was killed by the harness: "the system is running low on memory" | Host: 32 GiB; swap 5.2 of 6.1 GiB in use; other long-running sessions and applications. Before the kill, every Goal 0005 suite had passed, and so had the intermittent supervisor test; the kill came inside `e2e`. 0 FAIL/ERROR lines. | Infrastructure incident, not a test result. The gate was re-run in full (check-101c) with nothing concurrent. |
| 2026-09-15 | The gate after `45c0fe39` failed in `tests/goal0005/test_stack.py` Depth: "150000 not greater than or equal to 1000000" for P10LocalRefLoop. The differential and live-extent runs passed. | The failure line was quoted in the governor's session. The raw log was overwritten when the gate after `98ea7310` reused its file name. | Undone with `git reset --soft HEAD~1`. Recommitted as `98ea7310` with ARGS 6,000,000 (its gate after the commit passed). The lost log is recorded here; later gate logs get unique names. |
| 2026-09-15 | make check on the staged H1 repair exited 2 in `d9c-attribution-probe-check`: the same `test_identity_verification_failure_enriches_exact_proc` failed (`False is not true`) | The governor ran no build or test during this gate, only file reads and operator questions; another session's unit tests were seen on the host. Just after the failure the host's load average was 5.3 (15 min: 6.9) and swap use was 8.7 of 10.2 GiB. The Goal 0005 suites did not run, because make stopped at that target. | The second occurrence in this goal, so concurrent governor rehearsals are not a sufficient explanation. Re-run in full with nothing concurrent from the governor: rc 0, no FAIL or ERROR; the supervisor test passed and the new static chain tests ran; committed as `2fb062fe`. Reported to the operator as a Goal 0020/0021 supervisor-suite flake; no cause established. |

## MEDIUM findings

Freeze §5 clause 2: each is closed or declared here with its measurement (see
the round A, periodic and governor findings above).
