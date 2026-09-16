# GHC-JVM Implementation Review

**Date:** 2026-09-15
**Reviewed state:** commit `2ad427f7` (HEAD of `master`) **plus the staged worktree amendment** (V2.7 `interface` in `docs/spec/JSTG-V2.md`, its pin update in `tests/foundation/test_normative_documents_frozen.py`, regenerated `MANIFEST.json`/`SHA256SUMS`). Untracked scratch (`agent-scratch/`, `oracle/0003/evidence/2026-09-06-ac10-review-13..15/`) exists but was excluded from review except where cited by its owners.
**Concurrent-work note:** the worktree is under active modification by the ongoing Goal 0005 work. At the report's initial verification the staged set was exactly the four files above; while the review's quality passes ran, the staged set had expanded to the M1 completing changeset (validator `TOP_KEYS`/logic, schema `required`/property, `frontend/app/Main.hs` interface emission, regenerated `jstg2/fixtures/*` incl. `INDEX.json`/`PROVENANCE.json`, and `docs/testing/GOAL-0005-FREEZE.md`) — still uncommitted at HEAD `2ad427f7` at last check. Findings M1/M-frontend-2 therefore describe an in-flight repair and must be re-read against the tree at reading time; every other finding's citation targets files that were not part of the staged drift. **Resolution observed at sign-off (pass 3):** the M1 completing changeset landed as commit `6509ac68` ("Record ABI interface hashes in JSTG v2: spec, frontend, readers and re-captured fixtures"), and HEAD has since advanced to `ddd1680b`; M1 should accordingly be read as resolved at HEAD, with the register row retained as the record of the reviewed state.
**Scope note:** the completed Goal-0002/0003 overlay `patches/ghc/` (sentinel, v1 `jstg` validator, identity, adapter, AC8 plugin; 347 gate-wired tests) was cited where relevant (e.g. `HOOK.md`) but not re-analyzed in depth; the same applies to `spikes/` (Goal-0001 falsification evidence, gate-checked via `spikes-build-check`), `goal-prompts/`, `handoff/`, and the untracked `adv-rev-z1wb6_w1/`.
**Method:** six independent read-only analysis passes over disjoint areas (frontend/JSTG, Python backend, Java compiler, Java RTS, tests/oracles, build/governance), followed by coordinator spot-verification of the highest-impact claims and three full review passes over this report. **No code was changed.** Every finding cites `file:line` at the reviewed state. Claims are labeled **FACT** (verified against the tree or by read-only execution), **INFERENCE** (derived from cited mechanism), or **HYPOTHESIS** (plausible, unverified), per AGENTS.md INV-TEST-002.

---

## 1. Executive summary

The repository implements a GHC-compatible Haskell compiler whose executable code is JVM bytecode and whose semantics come from a JVM-hosted Haskell runtime. The goal graph stands at: Goals 0000–0004, 0020, 0021, 0022 **complete**; Goal 0005 (strict, Prelude-light end-to-end subset) **active**; Goals 0006–0019 blocked behind it (`goals/INDEX.md`, `state/goal-state.json`). 1274 commits on `master`; the 50-commit review clock is healthy (3 commits since tag `review-1271`).

**Overall verdict: this is an unusually disciplined implementation for the subset it covers, with no critical or high findings found anywhere in the reviewed tree.** The architectural invariants that are in scope for the implemented subset — the Java stack never being load-bearing (INV-STACK-001..005), no `<clinit>`-based Haskell state (INV-RTS-003), the post-unarise JSTG handoff seam (INV-COMP-001/002), verifier-safe emission, deterministic artifacts, and oracle integrity (INV-TEST-001..003) — are not merely present but structurally enforced and empirically tested. The evidence culture (failing-first regressions, planted controls for every check, counts-never-rates, self-narrowing claims) is exceptional and consistent across the whole tree.

The defects that do exist concentrate in three themes:

1. **Untyped crashes on malformed input** (robustness, not semantics): several components parse untrusted or hostile data and, on malformed input, escape their typed-refusal discipline into raw `RuntimeException`/`Error`/exit-1 paths — the RTS JSON parser's unbounded recursion (M4), the RTS linker's parse paths (L-rts-2), the Java compiler's literal parsing outside the validator-shielded driver (M-compiler-1), and the Python backend's emit-path recursion (M2).
2. **Spec/code drift in flight:** at the reviewed state, the staged V2.7 `interface` amendment made the spec inconsistent with the validator, schema, and frontend — `make jstg2-tests` was red at that exact tree state until the completing changeset lands (M1). This is deliberate in-flight work, not corruption: while this review's quality passes ran, the completing changeset (validator, schema, frontend emission, fixtures) was itself staged; it had not been committed at HEAD `2ad427f7` at last check.
3. **Process-mechanization gaps in oracle protection:** INV-TEST-001 is enforced strongly at capture time and procedurally for committed edits, but there is no mechanical per-file digest pin for `oracle/0005/expected`, and no gate ever re-runs the native oracle leg after capture (M5, M6). No history violation was found — this is risk, not an observed breach.

There are also two governance facts worth the operator's attention: the repository carries **two parallel bytecode backends** (the frozen Goal-0004 Python kernel and the Goal-0022 Java compiler that ADR 0011 makes normative for lowering/emission; retirement of the Python kernel awaits an operator decision), and 118 provenance test modules run in no gate, of which ~46 currently fail (M7). The remaining medium findings — M3 (silent-empty primitive case), M8 (a known-intermittent gate member), M-frontend-2 (the known-open arity/representation gap), and M9/M10 (reproducibility caveats) — are registered in section 5.

---

## 2. What was reviewed, and by what

| Area | Scope | Verdict headline |
|---|---|---|
| Frontend + JSTG (`frontend/`, `jstg2/`, `schemas/`, `docs/spec/`) | GHC `stgToCmmHook` adapter, canonical JSON, v2 validator, fixtures | Compliant with INV-COMP-001/002; in-flight V2.7 amendment red as staged |
| Python backend (`backend/`) | Goal-0004 kernel: admit → lower → name → split → emit → verify | Frozen per ADR 0011; two verified Medium robustness findings; exemplary test culture |
| Java compiler (`jvm/compiler/`, 7 files) | JSTG v2 → classfile compiler (ADR 0011/0012) | No high findings; invariant-compliant; crash-path and defense-in-depth lows |
| Java RTS (`jvm/rts/`, 14 files) | Dispatcher kernel, Fiber, Loader, Linker per ADR 0012 | Faithful ADR implementation; hostile-jar robustness theme |
| Tests & oracles (`tests/`, `oracle/`) | Gates, differential corpus, freeze discipline, evidence records | Oracle integrity holds in all sampled history; mechanization gaps identified |
| Build & governance (`Makefile`, `flake.nix`, `nix/`, `scripts/`, `docs/`) | Reproducibility, review cadence, security, docs coherence | Compliant on rules 1/3/5/11/12/13; two reproducibility caveats |

Coordinator spot-verification (performed directly against the tree, all **FACT**):

- HEAD is `2ad427f7`; the staged diff at initial verification was exactly the V2.7 `interface` spec amendment plus its pin/hash updates; `jstg2/header.py:27-42` `TOP_KEYS` still listed 12 keys (no `interface`) — the three-way inconsistency was real at that tree state (see the Concurrent-work note for the staged completing changeset observed later).
- `backend/emit/emit.py:227-231` runs `_check_plans_by_identity` before the recursion-limit raise at `emit.py:247-250`, which wraps only `encode_block` — the ordering defect behind M2 is real.
- `jvm/rts/src/ghcjvm/rts/Json.java:201-219` `value()` recurses without a depth limit, and `jvm/rts/src/ghcjvm/rts/Main.java:75-85` catches only `Linker.Refused | Loader.Rejected | Json.Refused | IOException` around linking — M4 is real.
- `jvm/rts/src/ghcjvm/rts/Loader.java:160` admits `name.equals(prefix)`, and `Linker.java:245` passes the module class name itself as its own reference-check prefix — the namespace finding is real.
- `backend/emit/Emit.java:719-725`: a primitive case with no default emits `clearResults; return` — the silent-empty finding is real.
- `git rev-list review-1271..HEAD --count` = 3; the review clock is inside the window.

---

## 3. System architecture as implemented

The end-to-end pipeline (all **FACT** from code):

1. **GHC → JSTG (Haskell frontend).** `ghc-jvm-frontend` (`frontend/app/Main.hs`) drives the pinned oracle GHC's library API and installs a `stgToCmmHook` (`Main.hs:162-187`), which serializes post-`stg2stg` (post-unarise) STG into JSTG v2 canonical JSON, writes it atomically, then **chains to the real `codeGen`** so `.hi`/`.o` remain byte-identical to an unhooked build (ADR 0010 hook transparency). The serializer (`frontend/src/GhcJvm/Frontend/Export.hs`) exports no GHC uniques, uses ordered maps keyed by canonical renderings, and refuses rather than drops unknown constructs (`Export.hs:135-138`).
2. **Validation (independent Python validator).** `jstg2/` re-parses canonical bytes (byte-exact round-trip check, `jstg2/canonical.py:214-220`), checks structure against `schemas/jstg-v2.schema.json` with an iterative shallow walk cross-checked against full jsonschema on every fixture, then semantics (identity/ordinal/resolution, features exactness, header rules). It mechanically refuses to import anything from `frontend`/`jvm` (`jstg2/test_independence.py`). Every spec rule must have positive *and* negative fixtures refused for exactly their rule (`jstg2/test_fixtures.py`, driven by reading the spec text itself).
3. **Compilation (Java, normative).** `jvm/compiler/` (ADR 0011) reads validated JSTG v2 fail-closed (`Reader.java`), admits/refuses per binding (`Admission.java`), and emits one final class per module extending `ghcjvm.rts.Code`, plus a `.link.json` manifest, into a byte-reproducible JAR (`Main.java:184-201`). Generated code uses no `<clinit>`, no static fields/methods; every block is an instance method returning a status to `Dispatcher.run` — a constant-depth trampoline (ADR 0012).
4. **Runtime (Java RTS).** `jvm/rts/` links the program (reachability, import agreement, static construction on an explicit frame stack — `Linker.java`), loads classes through a checked `ClassLoader` that bans `<clinit>`, verifies before define, and confines constant-pool references to the module, `Con$*`, an RTS allowlist, and seven `java.lang` classes (`Loader.java:32-36`). Execution is a single fiber on a two-lane register file (`long[32]`/`Object[32]`, `Fiber.java:19-21`) with explicit stack lanes and a per-lane limit fault.
5. **Frozen Python kernel (`backend/`).** Goal 0004's admit→lower→split→emit pipeline remains in-tree, frozen by ADR 0011 item 5, still owning the independent-verifier role and a large adversarial/negative corpus; it is not on the Goal 0005 qualification path. Its retirement is a recorded, open operator decision (`goals/0022-executable-jstg-and-dispatcher-kernel.md:466-468`).
6. **Oracles.** A native GHC oracle is bound by hash + Nix derivation to pinned source (`artifacts/native-ghc/manifest.json`, Goal 0020). Goal 0005's expected outputs (`oracle/0005/expected/`) were captured once from the oracle under a sandbox, are write-once at capture, and are compared byte-for-byte against JVM output in-gate (`tests/goal0005/test_corpus_differential.py:148`).

---

## 4. Findings by area

### 4.1 Frontend and JSTG pipeline

**Strengths (FACT unless noted).**
- The hook is exactly INV-COMP-001's seam: `patches/ghc/HOOK.md:14-35, 77-111` documents the pass order (unarise first, codegen-input splice) with pinned-revision line citations; the hook serializes the same binds `codeGen` consumes and chains to it (`Main.hs:178`).
- Fail-closed throughout: unknown keys/versions/features/profiles refused (`jstg2/header.py:77-112`, schema enum `schemas/jstg-v2.schema.json:41`); the serializer refuses unknown STG forms rather than dropping (`Export.hs:135-138`); nondeterminism-prone GHC flags refused (`Main.hs:88-97`); the `-dinitial-unique` regression is fixed and test-pinned (`Main.hs:119-122`).
- Canonical encoding enforced twice with an iterative reader/renderer that verifies `render(parse(b)) == b` (`canonical.py:214-220`); depth-invariance tested to 3000 nesting (`jstg2/test_depth.py:41-83`).
- Determinism engineered: ordered Maps/Sets, `nubSort`ed `opt_flags` (`Main.hs:154-160`), atomic single-writer output; spec §11 forbids normalizing differences away (`docs/spec/JSTG-V2.md:355-359`).
- Fixture discipline: `make_fixtures.py:96-107, 1192-1203` refuses any negative not refused for exactly its rule; `make jstg2-tests` runs `make_fixtures --check` so stale fixtures fail the gate.
- Validator independence mechanically enforced with self-tests of the scanner (`jstg2/test_independence.py:19-65`).

**Defects.**
- **M1 (MEDIUM, FACT at the reviewed state, in-flight): the staged V2.7 `interface` amendment was unimplemented in code, schema, fixtures, and frontend — `make jstg2-tests` was red at that exact tree state.** The staged spec added `interface` to the V1.2 key set and rule V2.7 (`docs/spec/JSTG-V2.md` staged diff; `jstg2/test_fixtures.py` reads the spec and demands pos/neg fixtures per rule). `jstg2/header.py:27-42` had 12 keys; `schemas/jstg-v2.schema.json:8` did not require `interface`; `Export.hs:169-182` emitted no `interface` key. The coordinator reproduced the guard's own logic read-only: `index_problems` = `['V2.7 has no positive fixture', 'V2.7 has no negative fixture']`. The pin move in `test_normative_documents_frozen.py:163` in the same staged change showed deliberate in-flight work; the completing changeset (frontend emission, `TOP_KEYS`, schema, fixtures) was staged during this review — see the Concurrent-work note — and the completing commit had not reached HEAD at last check.
- **M-frontend-2 (MEDIUM, FACT, known/open): no arity/representation agreement check between call sites and `externals` in the validator.** Goal 0022's completion record names it F2 (`goals/0022-...md:449-452`); the staged `interface` hash is evidently the intended structural fix (INFERENCE). Mitigation today: the driver regenerates all documents in one run, and the Java compiler performs partial cross-document checks (`Admission.java:519-532, 580-588`).
- **L-frontend-1 (LOW): negative `bignat` literals and surrogate code points pass validation** (`validate.py:606-618`; schema pattern `schemas/jstg-v2.schema.json:318` allows a leading `-` for all number types). Unreachable from the pinned producer (GHC never produces them — INFERENCE); fail-open only for non-producer inputs.
- **L-frontend-2 (LOW): duplicate case alternatives and case exhaustiveness are not validator rules** (`validate.py:695-738` checks other properties only). Spec-compliant; the Java compiler faults at runtime on empty alt lists rather than refusing at compile time (see L-compiler-4).
- **L-frontend-3 (LOW): stale defensive header-schema shim.** `header.py:16-21` claims the schema predates `profile`; the schema fully defines it. The `SCHEMA_ADDED_KEYS` injection is a no-op (`validate.py:107-109`). Harmless; comment misstates the artifact relationship.
- **L-frontend-4 (LOW): the frontend accepts `-O2`/`-O<n>` directly** (`Main.hs:150-152`); enforcement of the -O0/-O1-only profile lives in the driver (`scripts/ghc_jvm.py:312-313`). Direct-binary users can produce documents whose flag inventory was never profiled.
- **L-frontend-5 (LOW): `generalFlagsOn` termination depends on the pinned fork's bounded `GeneralFlag` `Enum` instance** (`Main.hs:157-160`). Demonstrably terminates on this pin (31 sorted `opt_flags` in committed fixtures); failure mode if a rebase changes it is loud (exception), not silent. Worth a sentence in the GHC rebase notes.
- **L-frontend-6 (LOW): no check that current frontend output still equals the frozen fixture captures** (`make_fixtures.py:58-62` pins captures from an earlier frontend build than the Goal-0022 signed one). E2E tests cross-run the validator on fresh documents instead; a serialization change in a rebuild would not fail the fixture pin (HYPOTHESIS on drift risk; the captures are deliberately frozen per `PROVENANCE.json`).
- **L-frontend-7 (INFO): minor code quality.** `_unused = throwIO ...` import keeper (`Main.hs:189-191`); `--jstg-out` would silently consume an adjacent `-O1` flag (`Main.hs:76-79`).

**Invariant assessment.** INV-COMP-001 **compliant**; INV-COMP-002 **compliant** (no uniques, stable vocabulary, per-release adapter, mechanically independent validator; caveat: `producer.ghc` is informational only, so behavioral drift detection rests on fixtures/e2e — consistent with draft-stage policy). INV-TEST-002 respected in the spec's own bound statements.

### 4.2 Python backend kernel (`backend/`)

Context (FACT): frozen by ADR 0011 item 5 (`docs/adr/0011-java-jstg-to-classfile-compiler.md:44-50`); the Java compiler supersedes it for lowering/emission; Python retains the independent validator, differential harness, and tooling.

**Strengths.**
- Fail-closed, rule-named typed refusals everywhere; a source-grep test enforces the discipline (`test_lower.py:418-423`).
- Determinism engineered at two independent sites (Python sort `emit.py:242`; Java sort `Emit.java:382-383`) and mutation-tested: a two-site control produced 10 variations in 20 builds while single-site controls survived (`test_determinism.py:22-27`); byte-compare over N=20 runs with hash-seed permutation.
- Cross-language twins bound by differential tests, including a demonstrated live split (`test_identity_agree.py:121-129`, `test_terminates_agree.py`, `test_ldc_agree.py`).
- Historical 64-bit/parallel-move/two-lane bugs pinned by failing-first tests (`Emit.java:677-679`, `:596-619`, `:540-548`; `test_execute.py:351-458`).
- Verifier gate is double and load-bearing: emit refuses to write an unverifiable class (`Emit.java:152-157`); the loader refuses pre-define with typed reasons (`Loader.java:67-96`); both arms have planted failing controls.
- Negative-control culture with plants observed failing (`test_sandbox.py:510-517`, `test_soak.py:95-137`, `test_loader_door.py`).

**Defects.**
- **M2 (MEDIUM, FACT — reproduced read-only by the analysis agent): untyped `RecursionError` on the emit path for deeply nested branching-case blocks.** `lower()` admits nesting up to depth 4096 and raises the recursion limit only inside itself (`lower.py:93, 343-347, 496-505`); `emit_class` runs `check_plan` → recursive `terminates()`/`estimate_ops` at the *ambient* limit (`emit.py:227-231` → `plan.py:517-541` → `ir.py:243-248`) *before* raising the limit for `encode_block` (`emit.py:247-250`). A 600-deep two-alt case nesting plus one join binder reproduces it. This is exactly the failure class the kernel itself grades HIGH elsewhere ("RecursionError is not a refusal", `plan.py:146, 346-349`). Fix is mechanical ordering; uncovered by tests because all deep-nesting tests reach emit only via `plan_block`'s iterative pre-check.
- **M3 (MEDIUM, FACT mechanism / INFERENCE reachability): a primitive case with no default lowers and silently returns empty results.** `_lower_case` requires ≥1 alt but not exhaustiveness (`lower.py:398-480`); `Emit.emitCase` emits `clearResults; return` when `defAlt < 0` (`Emit.java:719-725`) — coordinator-verified. The same "silently empty answer" shape is graded HIGH by the project's own doctrine for shard/join fall-through (`plan.py:504-541`). Real GHC `Int#` case always carries DEFAULT, so live corpus input likely cannot trigger it (INFERENCE); at minimum it deserves a typed refusal or a documented bound with a control.
- **L-backend-1 (LOW): `Launch` argument buffer overflows at the 33rd `--set-*` flag** (`Launch.java:33-37, 44-75`); loud failure, untested bound.
- **L-backend-2 (LOW): third copy of the naming inverse; the Java side is looser** (`Loader.java:149-181` accepts shard text Python refuses, `names.py:172-173`). Pinned by `test_identity_agree.py`; diagnostic-only surface today but a live three-way twin.
- **L-backend-3 (LOW): quadratic dedupe scans** in `build_manifest` (`manifest.py:96-101`) and pool estimation (`plan.py:354-443`) — O(n²) in unique literals; determinism unaffected.
- **L-backend-4 (LOW): `(#,#)` copy is sequential, not a parallel move** (`Emit.java:540-548` applied at `:497-500`) — a hand-built permuted-dest `OpApply` would clobber; unreachable from `lower()` (fresh dests, `lower.py:363`) but inconsistent with the project's own convention of pinning hand-built-IR hazards (the F2 fix).
- **L-backend-5 (LOW): admission seal is in-process only** (`admit.py:60, 95, 133-137`); appropriate, pinned by tests; the AST-scan guard has stated bounds.
- **L-backend-6 (LOW): `sys.path` pollution** — `admit.py:41-43` introduces top-level module names `canonical`/`features`/`validate` process-wide.
- **L-backend-7 (INFO): RETURN stores results in the `dests` field** (`Emit.java:325-328, 626`) — correct today; a rename or comment would remove the trap. Estimate margins are fitted constants (`plan.py:85-86`), declared as such.

**Invariant assessment.** INV-STACK-004: compliant in the weak current-subset sense (bounded per-binding shard chains; the trampoline/bounce does not exist in this kernel and is a declared gap deferred to the dispatcher — `plan.py:29-31`). INV-STACK-003: compliant (transient temps only; jump arity pinned). Verifier safety and determinism ACs: compliant with planted controls.

### 4.3 Java compiler (`jvm/compiler/`)

**Strengths.**
- **Constant Java-stack depth is structural** (FACT): no generated block ever invokes another; all transfers are status returns through `Dispatcher.run` (`Codegen.java:54-68, 358-389`; `Dispatcher.java:15-50`); deep recursion (S4/S5 at 1,000,000) passes under `-Xss256k`/`-Xint`.
- **State conservation at safe points is explicit and tested**: every block exit writes continuation-live state to registers/stack/`f.next` (`call` 724-762; self-tail yield 779-793; transfer 872-891); the push/pop order is exactly LIFO (`Codegen.java:739-757` vs `:1099-1120`); the checking-mode live-extent scan runs over the whole corpus (`Fiber.java:175-188`; `tests/goal0005/test_live_extent_scan.py`).
- **Fail-closed reader** refusing unknown keys/kinds/reps/literals (`Reader.java:124-306`).
- **Layered cross-module integrity**: admission `Inconsistent` checks (constructor descriptions `Admission.java:248-270`; call/result reps `:519-532, 580-588`), linker import agreement (`Linker.java:196-209`), global constructor two-description check (`Linker.java:100-118`), entry result check (`Linker.java:143-147`). The stale-constructor refusal is frozen with a negative corpus entry (N10StaleConstructor, commit `60f0f6a4`).
- **Per-binding refusal with reachability** (`Linker.reach` 152-179; codegen retry loop `Main.java:157-177`), with owner attribution traced sound to the enclosing top-level binding.
- **Primop semantics carefully matched to GHC**: unsigned `Char#`/`Word64#` ordering via `Long.compareUnsigned` with a `StgToCmm/Prim.hs` citation (`Primops.java:416-429`); NaN via deliberate `dcmpg`/`dcmpl` per operator; float literal matching by value with `-0.0 ≡ 0.0`, NaN matches nothing (`Codegen.java:1013-1035`); sign/zero-extension re-established after every sized op, including the three-step logical-shift emulation (`Codegen.java:275-347`). The unsigned→floating conversion trick was independently analyzed and is correctly round-to-nearest-even (INFERENCE from analysis).
- **Determinism and hygiene**: reproducible JARs (sorted entries, fixed timestamps, `Main.java:184-201`); `javac --release 25 -Xlint:all -Werror` (`Makefile:155-164`); SPDX headers; failing-first regression culture pairing every recent fix with a frozen corpus reproducer.

**Defects.**
- **M-compiler-1 (MEDIUM, FACT mechanism / INFERENCE reachability): undocumented crash exit (1) on malformed literals/hex, contradicting the documented exit contract.** `Main.run` catches only `Json.Refused | Codegen.Failure | Admission.Inconsistent | IOException | StackOverflowError` (`Main.java:73-83`, statuses 0/2/3/4 documented at `:40-42`). `HexFormat.parseHex` throws bare `IllegalArgumentException` on bad hex (`Reader.java:207, 262`); `Long.parseLong` throws `NumberFormatException` (NFE), and inside a static-constructor definition it escapes `Codegen.compile`'s `Failure`-only catch (`Codegen.java:1641-1647`) and `Main.compileModule`'s (`Main.java:166-176`) → exit 1 with a stack trace. The normal driver is shielded by `jstg2` (`scripts/ghc_jvm.py:151-153`), so reachability is compiler-CLI-only (the compiler documents standalone use, `Main.java:29-31`).
- **L-compiler-1 (LOW): NPE on a zero-width let-bound constructor binder.** `Admission.reps` loops vacuously over an empty reps list (`Admission.java:210-218`); `Codegen.let` dereferences the null returned by `bind()` for zero-width binders (`Codegen.java:450-453` vs `:213-217`) where every other call site null-checks. Presumably validator-refused (HYPOTHESIS); fails loud.
- **L-compiler-2 (LOW): local known functions' result representations are never checked against the consuming continuation** (`Admission.callResult` returns early for local callees, `Admission.java:520`; the return block sizes params from the continuation's reps, `Codegen.java:1559-1579`). Defense-in-depth gap; unreachable from well-typed documents.
- **L-compiler-3 (LOW): admission and codegen disagree on which alternative is the `multi` continuation** (first data alt `Admission.java:503-517` vs last alt `Codegen.java:932, 1565-1575`); converges to a codegen refusal but the two passes read the document differently. Empty alt lists are admitted and only fault at runtime (`Codegen.java:1037-1046`).
- **L-compiler-4 (LOW): JVM-defined/GHC-undefined edges are neither tested nor documented beyond `Primops.java:26`**: division by zero → `ArithmeticException` fault with a launcher diagnostic differing from GHC's text; `double2Int#` NaN/overflow via `d2l` (JVM saturates, x86 gives INT64_MIN); shift counts ≥ width; NaN payload canonicalization.
- **L-compiler-5 (LOW): `conKeyOfWorker` assumes worker name == constructor name, ns `"d"`** (`Admission.java:624-627`); divergence fails safe (typed refusal).
- **L-compiler-6 (LOW): compile-time complexity smells** — linear binding scans per lookup, whole-module re-emission per refused binding (documented as terminating, worst-case quadratic), `LocalFunctions.of` computed twice per body (`Admission.java:137`, `Codegen.java:405`). No performance claim is made by ADR 0011.
- **L-compiler-7 (LOW): dead/duplicated code** — unread `reps` list in the local join-jump path (`Codegen.java:656-662`); duplicated `isConWorker`; unreachable static-def failure branch; dead `failures.isEmpty()` guard.
- **L-compiler-8 (LOW/HYPOTHESIS): a unit-id containing `.` would crash class naming** (`classNameOf` only replaces dots in the module part, `Codegen.java:152-154`; cross-unit references are refused today, `Admission.java:308-314`).
- **L-compiler-9 (LOW): contract roughness** — `ATOMIC_MOVE` platform dependence (`Main.java:200`); non-`singleton` `ccs` admitted silently (`Admission.java:204-208`); `null` vs `[]` fieldReps would read as a contradiction (`Admission.java:258`) — harmless while one serializer produces both documents.

**Invariant assessment.** INV-STACK-001 **compliant** (structural trampoline; linker-side static-chain recursion removed in `2fb062fe`, tested to 3,000 links under `-Xss256k`). INV-STACK-002 **compliant for the subset** (update/catch/mask refused, not approximated). INV-STACK-003 **compliant with evidence** (liveness machinery `freeExpr`/`freeInto` is the most intricate code in the component — an under-approximation would silently drop live state; protection is the empirical live-extent scan over the corpus, not a proof — INFERENCE). INV-STACK-004 **trivially compliant** (ADR 0012 §3 forbids direct calls in this version). INV-STACK-005 **compliant** (typed `reserve` fault; host `StackOverflowError` (SOE) caught and labeled an ADR violation, `rts Main.java:103-107`). INV-RTS-003 **compliant** (no `<clinit>`, no static fields; statics built by the RTS at link; planted-write detection test). INV-COMP-005 **compliant** (no interop surface; seven-class allowlist covers all compiler references).

### 4.4 Java RTS (`jvm/rts/`)

**Strengths.**
- **Constant Java depth is structural, not hoped for**: the only JVM call chain is dispatcher → `Code.run` → block (`Dispatcher.java:15-50`; `Code.java:5-9`); `Linker.staticValue` builds static constructor chains on an explicit `StaticFrame` stack specifically so a static chain cannot overflow the Java stack (`Linker.java:256-319`).
- **INV-STACK-005 honored positively**: explicit `reserve` limit fault (`Fiber.java:68-89`); host `StackOverflowError` caught at the launcher and labeled an ADR violation (`Main.java:103-107`).
- **Link-before-any-construction ordering is real and tested both directions** (`Linker.java:182-254`; `SelfCheck.java:274-281`).
- **Live extent well designed and measured**: `popR`/`takeR` clear slots they read (`Fiber.java:120-146`); the `rhw` high-water mark bounds each check to slots pushed since the last passing check, with the historical O(n²) defect documented in place (`Fiber.java:27-33, 164-188`); `LiveExtentScan` proves 200k-deep unwinds scan ≤2 slots per push against a 1000× control.
- **INV-RTS-003 by construction**: `<clinit>` banned (`Loader.java:108-112`, tested `SelfCheck.java:157-158`); CAF-like statics built by the RTS at link; a throwing generated constructor is typed-rejected, not sticky (`Linker.java:247-251`).
- **Strict canonical JSON with offset-precise refusals** (`Json.java:197-346`); unmodifiable collections returned.
- **Profile drift structurally prevented**: `AbiReport` renders runtime constants for `test_profile.py` to diff against `profiles/initial-profile.json` (values match today).
- **Honest Java-Memory-Model (JMM) note on the one `this`-escape**: `Code.java:10-14` documents publication safety via the single-threaded linker plus final-field freeze (INFERENCE: valid today; see the INV-RTS-004 caveat below).

**Defects.**
- **M4 (MEDIUM, FACT mechanism / INFERENCE symptom): `Json.parse` recursion is unbounded — a deeply nested manifest in a (hostile or corrupted) jar crashes with the wrong exit path.** `value()` recurses per nesting level (`Json.java:201-219`); the launcher's catch list around linking omits `Error` (`Main.java:75-85`) → raw `StackOverflowError`, exit 1, instead of the documented typed statuses 3/4/5. The project fixed this exact class once already in the Python validator ("RecursionError is not a refusal"); the RTS parser did not get the same guard.
- **L-rts-1 (LOW): module class names are not namespaced.** `Linker.instance` passes the class name itself as its own reference-check prefix (`Linker.java:245`, `Loader.java:160` — coordinator-verified), so a jar can define a class named `ghcjvm/rts/Main` and its constructor runs at link time (within the reference allowlist). Blast radius is small: `java.*` is excluded, parent-first delegation keeps resolution on the real RTS classes, and the `(Code)` cast constrains shape (INFERENCE from the ClassLoader contract, not demonstrated on JDK 25). Still contradicts the Loader's own javadoc intent (`Loader.java:26-29`); the module class should live under its unit/module namespace.
- **L-rts-2 (LOW): malformed manifests produce uncaught `RuntimeException`s instead of typed refusals** — `Long.parseLong` on a static `"word"` (`Linker.java:295`); NPE for a `static_def` naming an unknown binding (`Linker.java:337`); null `info`/`reps` for a `static_def` with an unknown constructor (`Linker.java:347` → `:283/:293`); `super_class = 0` raising `IllegalStateException` (`Loader.java:99-101`). All escape the typed catch → exit 1. The typed-refusal discipline should cover every parse of jar-provided data.
- **L-rts-3 (LOW): `plan`/`instance` recurse per module-import depth on the Java stack** (`Linker.java:210, 242`) — cycles are caught, depth is not; the same file's static builder explicitly avoids this pattern (`Linker.java:256-262`).
- **L-rts-4 (LOW): duplicate module names and duplicate entry candidates are silently last-wins** (`Linker.java:90-92, 125-130`) — should be refusals; resolution order is HashMap-order in principle.
- **L-rts-5 (LOW): static-argument representation cross-check is asymmetric** — a `"word"` arg is placed in the word lane regardless of declared rep (`Linker.java:294-296`), the converse is refused (`:311-313`), and accumulated counts are never validated against `info.fieldCount()` before `Con.make` (`:279-283`; `Con.java:49-59`). Only manifestable via a buggy/hostile compiler; the RTS should refuse rather than mis-shape.
- **L-rts-6 (LOW): `topInfo()` clearing depends on the return block's contract; live-extent enforcement is opt-in** (`Fiber.java:127-129`; `Dispatcher.java:21-26`) — in a normal run a compiler bug leaving a stale Info is a silent reachability leak the default never checks.
- **L-rts-7 (LOW): `pushW`/`pushR`/`pushInfo` are unbounded without a prior `reserve`** (`Fiber.java:96-114`) — contract-only safety; the contract is stated on `reserve` but not at the push sites.
- **L-rts-8 (LOW/HYPOTHESIS): the default 64,000,000-slot stack limit could OOM before the typed fault under `-Xmx1g`** (`Abi.java:78`; `tests/e2e/test_runtime.py:38`) — final lane doubling growth vs the fault; not demonstrated.
- **L-rts-9 (LOW/INFO): `readJar` loads every entry fully into memory with no size cap** (`Main.java:130-144`).
- **L-rts-10 (LOW, test gaps)**: no in-process test drives RETURN/`topInfo`, YIELD, or the unknown-status fault (`Dispatcher.java:45-47`); `Linker` refusal classes are thin in-process (covered instead by the Python e2e/goal0005 suites); `Con` W2/R1/R2 shapes untested in-process; `Loader.load`/`findClass`/duplicate-define untested in-process; the three test mains duplicate helper logic.

**Invariant assessment.** INV-STACK-001..005 **compliant** (host-recursion items M4/L-rts-3 are robustness defects, not Haskell-state-on-the-Java-stack). INV-RTS-001 **compliant** (no threads/interruption; single-fiber dispatcher by declaration). INV-RTS-002 **not yet applicable** (kinds/statuses reserved; Goals 0006–0009). INV-RTS-003 **compliant and enforced**. INV-RTS-004 **vacuously compliant with an undocumented assumption**: there is zero `volatile`/`VarHandle`/`synchronized`/`Thread` usage in `jvm/rts` — the single-thread confinement of `Fiber`/`Linker`/`Loader` is real but nowhere stated as a contract, and `Fiber`'s fields are public and plain. When Goals 0008/0009 add a scheduler, every one of these becomes shared state; the confinement contract should be recorded now. INV-HEAP-001 **compliant**; INV-HEAP-002 **mostly compliant** (live-extent mechanism is contract + opt-in check — L-rts-6); INV-HEAP-003/004 **compliant** (no weak-reference claims made, no packed heap; ephemeron semantics are Goal 0012, blocked); INV-HEAP-005 **compliant for now** via the reference allowlist, with L-rts-1 as the residual identity gap.

### 4.5 Tests and oracles

**Gate structure (FACT).** `make check` (Makefile:106) runs 21 literal prerequisites, led by `validate` (full-tree MANIFEST/SHA256SUMS check) and `source-verify` (fail-closed pin verification); `make ready` = `spikes-build-check check review-status resources`. The gate list is kept literal because a test parses it (`tests/foundation/test_gate_covers_all_suites.py:182`). `check-report` runs every check independently without fail-fast. Off-gate heavy targets exist for determinism clones, bundles, and native-GHC provenance.

**Oracle mechanics (FACT).** The native oracle binary is bound by SHA-256 + Nix derivation to pinned source; runners refuse missing/unbound/`.cache` binaries (`tests/foundation/test_oracle.py:54-135`). Expected outputs were captured once under a sandbox with a write-once tool (`scripts/goal0005_expected.py:159-164`). The gate compares JVM output byte-for-byte against frozen bytes, re-runs under `-Xverify:all`, and checks classifier category, feature-vector distinctness, and audit cleanliness (`test_corpus_differential.py:148-163`). Both corpus runners first refuse a dirty worktree over `oracle/0005/{corpus,expected}` (`:87-89, 133`). The order test (`test_order.py`) recomputes from git history that expected outputs were frozen before any lowering-path commit that could have been steered by them, marks mixed-commit programs uncounted, and enforces ≥60 positive / ≥30 negative counts.

**Oracle integrity in history (FACT).** Zero commits ever modified any frozen expected output (`git log --all --diff-filter=M` over all expected dirs is empty). All 7 commits touching `oracle/0005/{corpus,expected}` are "Freeze …" commits touching only oracle files + manifests — never implementation files (verified per-commit). No threshold/classifier weakening after failure was found anywhere in sampled history; every instrument change found was a repair with red-first controls, and the one corpus-contract relaxation (P04 predicate) went through an explicit invalidating revision with before/after measurements (`GOAL-0005-FREEZE.md` §14).

**Strengths.**
- Oracle-order enforcement is mechanically recomputable from git with synthetic-repo controls for both failure shapes — the strongest implementation of INV-TEST-001 in the tree.
- Every instrument documents its own uncovered dimensions; an undeclared gap is graded ≥MEDIUM by the freeze (`GOAL-0005-FREEZE.md:43-49`).
- Controls everywhere: "a check is trusted only after its control is seen failing" (freeze §4) — expected-output distinctness, yield-bound controls, sandbox drop-one probes, planted classifier/audit controls, two-site determinism mutation.
- Evidence honesty is exceptional and sometimes unflattering: self-flagged stale sections, "third wrong citation on this row", counts-vs-rates discipline, explicit not-established lists in Goal 0020 (including "Cross-host reproducibility is not claimed or tested").
- Review-round protocol with a fixed two-round stopping rule, a self-recorded incident table, and genuinely adversarial reviewer reports naming exact lines and minimal reproductions.

**Defects.**
- **M5 (MEDIUM, FACT): committed (not dirty-worktree) edits to `oracle/0005/expected` are invisible to the runners** — `unclean()` diffs against HEAD (`test_corpus_differential.py:87-89, 133`), and no per-file digest table exists for the oracle corpus (unlike `tests/foundation/test_corpus_observed_frozen.py` for the patches corpus). The remaining mechanical layer is the full-tree MANIFEST check — which `make hashes` regenerates silently. Residual protection is ownership declarations, the mixed-commit uncounted rule, and diff review: procedural, not mechanical. No history violation found; this is risk, not breach.
- **M6 (MEDIUM, FACT): no gate ever re-verifies the frozen expected outputs against the native oracle.** `goal0005_expected.py --check/--check-status` exist but no Makefile target invokes them; the native leg is a one-time capture. Binary bytes are hash-pinned (Goal 0020), so this is drift-of-record rather than drift-of-binary — but the freeze's "native normalized results" claim is enforced only at capture time.
- **M7 (MEDIUM, FACT per the guard's own docstring, last re-measured 2026-09-07): 118 of 215 tracked `tests/provenance` modules run in no gate, and 46 of the 118 FAIL when run individually** (per the guard's own three-class breakdown: 43 stale assertions, 2 stale `-optP` output-stability pins, 1 missing evidence path; one of the 46, `test_d9c_supervision_contract_characterization`, is stated by the guard to be outright wrong). Many are Goal 0020 `-optP` tests whose implementation lives on other branches. Risk: INV-TEST-003 pressure would most plausibly materialize here someday — a future "fix the red tests" pass over modules nobody runs.
- **M8 (MEDIUM, FACT): a known-intermittent gate member** — `test_identity_verification_failure_enriches_exact_proc` (inside `make check`) failed twice in one day under load, passed solo, "no cause established" (`oracle/0005/AC-STATUS.md:140,143`), consuming two full gate reruns. Erodes the meaning of a green `make ready`.
- **L-tests-1 (LOW, all declared bounds): stderr is not compared; one ARGS per program; negative `.status` parity is presence-checked only** (`test_corpus_differential.py:24-29`; `test_corpus_negative.py:20-21`) — the largest unexplored differential surface.
- **L-tests-2 (LOW, declared): the sandbox is macOS-only** (`sandbox-exec`), cannot report denials, and build steps run outside it (`AC-STATUS.md:63-64`); on non-macOS hosts the property is untested (the wrapper errors rather than skipping, per Goal 0004 AC9).
- **L-tests-3 (LOW/INFO): guard-apparatus churn** — AC10 of Goal 0003 took 18 review rounds with each round refuting the previous repair (`oracle/0003/AC-STATUS.md:33-36`), and of 6,666 lines inserted since `review-877`, 128 were production Python with three of five HIGHs being errors in the guards themselves (`oracle/0003/AC-STATUS.md:56-59`). The operator question of pruning the redundant half of the guard suite is recorded but unresolved.
- **L-tests-4 (INFO): determinism evidence for Goal 0005 AC6 predates three later source commits** and is honestly marked "pending a rerun at the completion pin" (`AC-STATUS.md:22`).
- **L-tests-5 (INFO): WIP test duplicates exist untracked** in `tests/e2e/__pycache__/` (`wip_test_*`); harmless to gates.

**Coverage matrix** (required categories, AGENTS.md test policy; FACT unless noted):

| Category | Status | Evidence |
|---|---|---|
| Unit & schema | Present | `tests/foundation`, `jstg2`, `backend/tests` (260+ methods), schema-enforced validator |
| Verifier/classfile | Present | planted unverified classes refused on both emit and load paths; `-Xverify:all` re-runs on every corpus program |
| Positive language/primop | Present | 69 positive programs P01–P12 in `oracle/0005/corpus` |
| Negative/invalid-JSTG | Present | 32 negative cases N01–N11 with expected tool/status/diagnostic; jstg2 per-rule fixtures; adversarial corpus ("never a crash, never silence") |
| Regression | Present | failing-first discipline with named closing tests per finding (`AC-STATUS.md:34-44`) |
| Native-GHC differential | Present | Goal 0005 corpus runner vs frozen outputs; Goal 0022 frozen native corpus; smoke corpus (weakness M6 applies) |
| Deterministic scheduler | Partial (fuel/yield determinism now; full semantics = Goal 0009, blocked) | `test_stack.py:181-210`, `test_execution.py:289` |
| JMM/concurrency litmus | Planned-absent (Goals 0009–0011 blocked) | out-of-scope forms refused (N05) |
| Reachability/ephemeron/deadlock | Planned-absent (Goal 0012; spike evidence exists from Goal 0001) | `mkWeak#` refused (N05) |
| FFI ABI/lifetime/callback | Planned-absent (Goal 0015) | FFI refused (N03) |
| Package/ecosystem | Planned-absent (Goal 0016) | nearest artifact is the Goal 0020/0021 cabal toolchain provenance chain |
| Bounded performance baselines | Planned-absent (Goal 0018) | wall-times appear only as evidence records |

Every absent category maps to an explicitly `blocked` goal, and Goal 0005 converts most out-of-scope forms into negative coverage — absence is declared, not silent (FACT).

**Invariant assessment.** INV-TEST-001 **largely complied; enforcement procedural for committed edits** (M5, M6). INV-TEST-002 **strongly complied** (no overclaiming found; the recurring failure mode is self-narrowing). INV-TEST-003 **complied in all sampled history**.

### 4.6 Build, governance, documentation

**Strengths.**
- Self-documenting Makefile: `help` is the default goal, every target carries `##` help text parsed by the recipe, and several targets embed design-rationale comments (rule 3 compliant, FACT).
- Fail-closed governance reflexes: `review_status.py:26-29` refuses to report a pass it did not measure; `source-verify` runs `--require-hashes`; the guard list is literal because a test parses it.
- Honest declared bounds in the subagent runner: `network_compliant` hard-set `False` because unobserved (`run_agent.py:228-235`); verdict disagreements resolve toward failure (`:123-159`).
- Reproducible JARs (fixed timestamps, sorted entries, `LC_ALL=C` sort on javac inputs, `Makefile:155-164`) matching ADR 0011.
- A real sandbox: deny-default `sandbox-exec`, refuse-unsafe profile paths, fixed environment, `RLIMIT_CPU`, output caps, process-group kill, planted control probe (`scripts/jvm_sandbox.py`).
- Review cadence healthy now: 3 commits since `review-1271`; annotated review tags carry full reports. One historical overshoot (54 commits at `review-1222`, with the review snapshot itself taken at 47) noted as Low.
- Goal status triple-consistency (goal file / `state/goal-state.json` / `oracle/0005/AC-STATUS.md` all say 0005 active, not complete) enforced by a dedicated gate.
- Security posture: single commit author, no attribution trailers, exhaustive SPDX sweep clean (`grep -rL` over scripts/, jvm/, backend/, frontend/ returns nothing), argv-style execution throughout, secret-grep hits limited to strip-pattern definitions and policy text (all FACT).
- Rule 12/13 compliant: no LLM attribution anywhere sampled; no push workflow.

**Defects.**
- **M9 (MEDIUM, FACT): `nixpkgs` is a moving branch ref** (`flake.nix:6`), lockfile-pinned at rev `07e1d92cdc0e`. The JDK (`temurin-bin-25`), Python 3.12, and bootstrap GHC 9.8.4 all float with the next `nix flake update`. AGENTS.md's pinning rule is stricter than the mechanism; the effective pin is lockfile-transitive, not semantic.
- **M10 (MEDIUM, FACT, declared): the frontend — the product output — is buildable only on `aarch64-darwin` and requires a local `builtins.storePath` oracle binding** (`flake.nix:73-81`; `Makefile:153`), so a clean checkout on another machine cannot build it without first realizing the exact oracle derivation. Deliberate and documented (with an `oracle-gcroot` target), but a reproducibility gap on the critical path; Goal 0020 explicitly does not claim cross-host reproducibility.
- **L-build-1 (LOW): `clean` removes only `.cache`** while builds write `.build/`, `.gate-run/`, `.agent-runs/` (`Makefile:253-254` vs `:71, 152-163`).
- **L-build-2 (LOW): the architecture plan's §6.3 still presents the retired per-fiber result-bank ABI as universal** (`docs/architecture/GHC-JVM-Architecture-and-Implementation-Plan.md:186-198`), superseded by ADR 0012's two-lane registers, without an annotation. A reader of the plan alone gets the retired ABI.
- **L-build-3 (LOW): `docs/operations/RESOURCE-BUDGETS.md` reads as if caps bind when only a subset is enforced** — subagent wall/no-output/process/log caps and sandbox CPU/output/network are enforced; disk budgets, host memory thresholds, and model tokens are reported-only or reported-as-`None` (`run_agent.py:222`); Goal 0000 admits `max_worktree_bytes` is unenforced (`goals/0000:163`).
- **L-build-4 (LOW/INFO): the `jvm` target invokes `javac`/`jar` from PATH** (`Makefile:155`) — pinned inside `nix develop`, silently host-JDK outside. Consistent with documented usage; worth a guard.

**Documentation coherence (FACT unless noted).** High. The §5.1 pipeline matches the implementation exactly; ADRs 0011/0012 cite exact `file:line` evidence from the tree and name what they replace; the worktree's modified spec has its manifest hashes regenerated in the same change (the freeze mechanism is being exercised, not evaded — INFERENCE). The one stale spot is L-build-2.

---

## 5. Consolidated defect register

Severity uses the repository's own scale. No Critical and no High findings were found in any area.

**Medium (12):**

| ID | Area | Finding | Where |
|---|---|---|---|
| M1 | Frontend/JSTG | At the reviewed state the staged V2.7 `interface` amendment was unimplemented in validator/schema/frontend (`make jstg2-tests` red); the completing changeset was staged mid-review (see Concurrent-work note) and must land as one commit with its gates green | `docs/spec/JSTG-V2.md` (staged) vs `jstg2/header.py:27-42`, `schemas/jstg-v2.schema.json:8`, `Export.hs:169-182` (citations describe the reviewed state) |
| M2 | Python backend | Emit-path `RecursionError` at ambient limit before `encode_block`'s limit raise — "RecursionError is not a refusal" violated on its own path (reproduced read-only) | `backend/emit/emit.py:227-231` vs `:247-250`; `plan.py:517-541` |
| M3 | Python backend | Non-exhaustive primitive case lowers and silently returns empty results (verified mechanism) | `backend/lowering/lower.py:398-480`; `backend/emit/Emit.java:719-725` |
| M4 | Java RTS | Unbounded `Json.parse` recursion on jar-provided manifests → `StackOverflowError`, exit 1, wrong exit path | `jvm/rts/src/ghcjvm/rts/Json.java:201-219`; `Main.java:75-85` |
| M5 | Tests/oracles | Committed edits to `oracle/0005/expected` not mechanically pinned (no per-file digest table; `make hashes` regenerates silently) | `tests/goal0005/test_corpus_differential.py:87-89, 133` |
| M6 | Tests/oracles | Native oracle leg never re-run in any gate; `--check` modes ungated | `scripts/goal0005_expected.py:18-26`; Makefile (absence) |
| M7 | Tests | 118 ungated `tests/provenance` modules, ~46 failing (stale pins; one declared wrong) | `tests/foundation/test_gate_covers_all_suites.py:13-28` |
| M8 | Tests | Known-intermittent gate member (d9c supervisor test), two same-day failures, cause unestablished | `oracle/0005/AC-STATUS.md:140,143` |
| M9 | Build | `nixpkgs` branch-ref floating pin; JDK/Python/bootstrap-GHC float on `flake update` | `flake.nix:6` |
| M10 | Build | Frontend buildable only on `aarch64-darwin` against a local store-path oracle; no cross-host build claim (declared) | `flake.nix:73-81`; `Makefile:153` |
| M-compiler-1 | Java compiler | Crash exit 1 on malformed hex/literals in compiler-CLI-only paths, contradicting the documented exit contract | `Main.java:73-83, 166-176`; `Reader.java:207, 262`; `Codegen.java:1641-1647` |
| M-frontend-2 | Frontend/JSTG | Validator lacks cross-module arity/representation agreement (known open F2; staged `interface` is the intended fix) | `goals/0022-...md:449-452`; `validate.py:812-822` |

**Low (selected, grouped by theme):**

- *Typed-refusal gaps on malformed input:* L-rts-2 (manifest parse paths → exit 1), L-compiler-1 (zero-width binder NPE), L-backend-1 (Launch 33rd flag), L-frontend-1 (negative bignat/surrogates), L-rts-5 (static arg rep asymmetry).
- *Recursion/depth on host stacks:* L-rts-3 (linker import-depth recursion), L-frontend-5 (`GeneralFlag` enum reliance), gap between the tested 3000-depth and the 100,000 cap in the validator.
- *Contract/defense-in-depth:* L-compiler-2 (local-function result reps unchecked), L-compiler-3 (first-vs-last alt disagreement; empty alts fault at runtime), L-rts-6 (live-extent opt-in), L-rts-7 (unbounded pushes), L-rts-8 (stack limit vs heap ceiling), L-rts-1 (module class namespace), L-backend-4 (`(#,#)` permuted-copy hazard), L-backend-2 (naming inverse triplication).
- *Undocumented JVM-defined/GHC-undefined edges:* L-compiler-4 (div-by-zero diagnostic, `d2l` saturation, shift masking, NaN payloads).
- *Hygiene/perf:* L-compiler-6/7 (complexity and dead code), L-backend-3 (quadratic scans), L-compiler-8 (dotted unit-id), L-frontend-3/4/6/7, L-rts-9, L-build-1/2/3/4, L-tests-1..5.

---

## 6. Architectural invariant compliance matrix

| Invariant | Verdict | Key evidence |
|---|---|---|
| INV-COMP-001 (post-unarise JSTG handoff) | Compliant | `stgToCmmHook` splice; `patches/ghc/HOOK.md:14-35, 77-111`; chains to real `codeGen` |
| INV-COMP-002 (stable contract, not GHC dump) | Compliant | No uniques exported; §10 complete mapping; validator independence mechanically enforced |
| INV-COMP-003 (compatibility claims name profile tuple) | Compliant for subset | ABI/profile refused on mismatch (`Reader.java:63-79`; V2.6); full claim machinery is Goal 0017 (blocked) |
| INV-COMP-004 (GHC plugins in GHC) | Consistent | Frontend is a GHC plugin-style hook in the pinned GHC; no independent frontend on the critical path |
| INV-COMP-005 (no Java interop; private closures) | Compliant | No interop surface; 7-class allowlist covers all compiler references (`Loader.java:32-36`) |
| INV-STACK-001 (Java stack not load-bearing) | Compliant (structural) | Trampoline; no cross-block calls; static chains on explicit frames; tested under `-Xss256k` |
| INV-STACK-002 (explicit Haskell stack) | Compliant for subset | Two-lane Fiber stack; update/catch/mask refused, not approximated |
| INV-STACK-003 (state at safe points) | Compliant with evidence | Continuation-live writes at every block exit; corpus-wide live-extent scan; rests on `freeExpr` correctness (empirical, not proven) |
| INV-STACK-004 (bounded accelerators/bounce) | Compliant (vacuous/declared gap) | No direct calls exist; ADR 0012 §3 forbids them this version; trampoline is future work (declared) |
| INV-STACK-005 (SOE ≠ Haskell overflow) | Compliant | Typed `reserve` fault; host SOE labeled an ADR violation |
| INV-RTS-001 (RTS owns scheduling) | Compliant | No Java threads/interruption anywhere; single-fiber dispatcher by declaration |
| INV-RTS-002 (throwTo/masking/blackhole conformance) | Not yet applicable | Kinds/statuses reserved; Goals 0006–0009 blocked |
| INV-RTS-003 (no `<clinit>` CAF state) | Compliant and enforced | Loader ban + test; RTS-built statics; typed constructor-failure rejection |
| INV-RTS-004 (documented JMM ordering) | Vacuously compliant; discipline undocumented | Zero shared mutable state today; confinement implicit; record the contract before Goals 0008/0009 |
| INV-HEAP-001 (ordinary JVM objects) | Compliant | No packed heap, no off-heap |
| INV-HEAP-002 (semantic reachability) | Mostly compliant | Slot-clearing pops; live-extent rule; enforcement opt-in (L-rts-6) |
| INV-HEAP-003/004 (no false weak claims; no packed heap) | Compliant / Compliant | No weak-reference claims made; no packed heap; ephemeron semantics are Goal 0012 (blocked) |
| INV-HEAP-005 (no closure escape to arbitrary Java) | Compliant for now | Reference allowlist + `Con$*` + module confinement; L-rts-1 residual identity gap |
| INV-FFI-001..003 | Not yet applicable | FFI refused at admission (N03); Goal 0015 blocked |
| INV-TEST-001 (oracle protection) | Largely complied; procedural for committed edits | Write-once capture, order test, ownership declarations; M5/M6 mechanization gaps; clean history |
| INV-TEST-002 (labeled claims) | Strongly complied | Facts/inferences/hypotheses labeled throughout; self-narrowing culture; no overclaiming found |
| INV-TEST-003 (no weakening after failure) | Complied in all sampled history | Zero expected-output modifications; repairs with red-first controls; one explicit invalidating revision |

---

## 7. Strengths worth preserving (cross-cutting)

1. **Fail-closed as a reflex, everywhere, in three languages** — unknown input is refused with a named rule, never guessed at; in several places a *test greps the source* to keep it that way.
2. **Determinism engineered and mutation-tested**, not asserted: two independent canonicalization sites per artifact, byte-comparison across permuted environments, and measured controls proving the tests can fail.
3. **The control discipline**: no check is trusted until its control is seen failing — planted bad classes, planted stale slots, planted leaks, sandbox probes shown succeeding unsandboxed first, two-site mutation controls.
4. **Structural rather than ceremonial invariant enforcement**: the Java stack cannot become load-bearing because generated code has no mechanism to call itself; `<clinit>` cannot carry Haskell state because the loader refuses the class; the oracle cannot be steered after the fact because the order test recomputes freeze-before-lowering from git history.
5. **Evidence honesty that survives adversarial reading**: counts never billed as rates, bounds declared on every instrument, incidents recorded including unflattering ones, and completion records that state what is *not* established.
6. **Reproducibility mechanics**: hash-pinned oracle binary bound to source by a Nix derivation chain; byte-reproducible JARs; manifest/hash gates as the first `check` prerequisite.

---

## 8. Recommendations (priority order; no code changed in this review)

1. **Land M1 as one completing commit** (spec V2.7 + `TOP_KEYS` + schema + frontend emission + pos/neg fixtures + pin update) and re-run `make check` — the tree was red at the reviewed state, and the staged completing changeset must not be split across commits or integrated with any gate left red. *(Observed at sign-off: landed as `6509ac68`; confirm `make check` green at that pin.)*
2. **Fix the three typed-refusal regressions in the robustness theme** (each is small, and each has a natural failing-first test): M2 (ordering in `emit_class`), M4 (depth limit or iterative parser in RTS `Json`), M-compiler-1/L-rts-2 (wrap jar/literal parse failures in typed refusals with documented statuses).
3. **Decide and record M3** (non-exhaustive primitive case): typed refusal in `lower()`, or a documented bound plus a control, consistent with the kernel's own HIGH-grading of silent-empty shapes.
4. **Mechanize INV-TEST-001 for committed edits** (M5): add a digest-freeze test for `oracle/*/expected` mirroring `test_corpus_observed_frozen.py`; consider gating `goal0005_expected.py --check` as an off-gate target (M6).
5. **Triage M7**: either gate or explicitly archive the 46 failing ungated provenance modules before INV-TEST-003 pressure materializes there; diagnose M8's flake or quarantine it with a recorded cause hypothesis.
6. **Record the RTS single-thread confinement contract** (INV-RTS-004 preparation) and require module classes to live under their unit namespace (L-rts-1) before the loader meets untrusted corpora.
7. **Pin `nixpkgs` semantically** (M9) — a specific rev or release in `flake.nix`, with the lock as a consequence rather than the mechanism — or record the lockfile-transitive policy explicitly.
8. **Operator decisions already queued by the repo itself**: retirement of the frozen Python backend (`goals/0022:466-468`), F4 refusal granularity, and whether GHC-undefined edges (L-compiler-4) get pinned behavior or documented JVM-default behavior.
9. **Docs**: annotate architecture-plan §6.3 with the ADR 0012 supersession (L-build-2) and align `RESOURCE-BUDGETS.md` wording with what is actually enforced (L-build-3).

---

## 9. Open questions and remaining uncertainty

- The exact SOE depth for M4 under default and `-Xss256k` stacks is inferred, not measured (read-only review; no crafted jar was executed).
- L-rts-1's exploitability analysis rests on the parent-first delegation contract, not demonstrated against the exact JDK 25 build; likewise L-compiler-8's `ClassDesc` rejection.
- Whether the jstg2 validator refuses every input behind L-compiler-1/2/3 (literal ranges, empty reps/alts) was not exhaustively cross-checked; the compiler-side fixes are cheap defense regardless.
- M7's 46/118 numbers are the guard's own, last re-measured 2026-09-07; they were not independently re-run in this review.
- All "byte-identical to native" evidence is bounded to this host/toolchain: Goal 0020 explicitly does not claim cross-host oracle reproducibility, and any future release claim inherits that bound.
- Goal 0002's AC-STATUS was sampled, not fully audited; 0003/0004/0005 were reviewed in depth.
- The pinned fork's bounded `GeneralFlag` `Enum` instance (L-frontend-5) is inferred from working fixtures; the GHC source is not in the tree.

---

## 10. Review provenance

Six read-only area analyses (frontend/JSTG; Python backend; Java compiler; Java RTS; tests/oracles; build/governance) were performed by independent subagents with disjoint scopes; the highest-impact claims (M1, M2, M3, M4, L-rts-1, L-compiler exit paths, review cadence, staged-diff contents) were independently re-verified by the coordinator against the tree before inclusion. This report then received three dedicated review passes (citation spot-checks; internal-consistency and completeness audit; final water-tightness sign-off), each performed by a fresh GLM-5.3 reviewer subagent, with each pass's findings incorporated before the report was finalized. No file outside this report and its review notes was created, modified, or deleted by this review.
