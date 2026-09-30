<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0005 freeze — fixed BEFORE implementation

Frozen at `5d8d716d` on 2026-09-14, before activation and before any lowering
or refusal change for this goal. Nothing below changes after implementation
results are visible except by an explicit invalidating revision that states
what was learned, as `GOAL-0003-FREEZE.md` and `GOAL-0004-FREEZE.md` require.
**A result cannot choose the bar it is measured against.**

This goal runs on the route Goal 0022 built: the frontend, `jstg2`, the Java
compiler and the dispatcher kernel. `docs/architecture/GOAL-0005-INTERFACE-MAP.md`
maps the goal's older wording onto it. Three fresh read-only review rounds of
the drafts are answered point by point in
`oracle/0005/evidence/2026-09-14-freeze-review/`; the third found no critical
or high finding.

## 1. Severity, in artifact terms

* **CRITICAL** — a generated program or native harness escapes the sandbox
  (§8), or the end-to-end driver runs a program without validated JSTG or
  without the verifier.
* **HIGH** — the shipped path exhibits the defect on a well-formed input
  (§7.1): output that differs from the oracle; an out-of-scope form (§6)
  compiled instead of refused; a `StackOverflowError` or a Java-stack
  dependency in the launcher or in generated code; a shipped class the verifier
  rejects; builds not byte-identical under §10, except a difference caused only
  by `-dinitial-unique`/`-dunique-increment`, which is MEDIUM against ADR 0010
  section 4; a crash, a timeout or an undocumented exit status where a typed
  refusal is required. **Or** a plausible non-adversarial change introduces one
  that no instrument catches.
* **MEDIUM** — a defect in an instrument, a record or a diagnostic that does
  not make a shipped result wrong: an undeclared instrument gap, a refusal at
  the wrong phase, a diagnostic that does not name what it refused.
* **LOW** — robustness or clarity with no effect on any criterion.
* **BOUND** — a finding that needs an input built to evade a named instrument
  whose uncovered dimensions are stated (§2) and lands outside them. Recorded,
  never waived.

A **typed refusal** is a documented exit status (`USAGE.md`) with a diagnostic
that names the refused identity or input and the reason. Severity attaches to
the artifact, never to how the reviewer found it.

## 2. Every instrument states what it does not cover, when it lands

The differential runner, the classifier and its well-formedness check (§7.1,
§7.5), the audit (§7.8), the order test (§7.4), the bytecode scans, the
determinism check, the sandbox and the negative-phase check each enter the gate
with a written list of uncovered dimensions. An undeclared gap found later is at
least MEDIUM.

## 3. Rates carry N and a bound

N clean observations bound a failure rate at about 3/N, and only when they are
independent draws. A claim that is not an independent sample states a count and
its configuration.

## 4. A check is trusted only after its control is seen failing

## 5. Stopping rule for review rounds, fixed before the first round

A **source commit** changes tracked files under `frontend/`, `jstg2/`, `jvm/`,
`nix/ghc-jvm-frontend.nix`, `flake.nix`, `flake.lock`, `Makefile`,
`profiles/`, `schemas/jstg-v2.schema.json`, `docs/spec/`, `tests/e2e/`,
`tests/goal0005/`, or the scripts `ghc_jvm.py`, `jvm_sandbox.py`,
`procgroup.py`, `goal0005_expected.py`, `goal0005_classify.py`,
`goal0005_audit.py`.

1. **Two consecutive rounds, A then B, return no CRITICAL or HIGH.** A and B
   use different reviewers with stated, different coverage whose union names
   every acceptance criterion. Each covers, against its own stated coverage,
   every source commit since activation, or since the last round with a
   CRITICAL or HIGH, up to its pin. B names the commits since A's pin, repairs
   included; if there is none, B reviews A's pin.
2. **Every MEDIUM is closed or declared** in `oracle/0005/AC-STATUS.md` with the
   measurement behind it.

A source commit after B's pin needs one more round that covers it against every
acceptance criterion; that round and B are then the pair. A CRITICAL or HIGH in
any round restarts clause 1. The verdict is bounded by the union of the pair's
coverage, not a claim of absence.

## 6. Out of scope

Not built by this goal: general thunk entry beyond Goal 0006's admitted
thunks/CAFs/PAPs/function values, exceptions, the IO manager, concurrency,
weak pointers, STM, Template Haskell, FFI, full `base`, and performance work
beyond host-stack safety. Those with a JSTG v2 form that remain outside this
goal's admitted set (`raise#`, `catch#`, `fork#`, `mkWeak#`, `compactNew#`,
foreign operations, calls into other units, oversaturated known applies as
still refused) are exercised as negative cases (§7.3). Updatable thunks, CAFs,
function values, PAPs and unknown/under-saturated applies reachable from
`entry` are no longer Goal 0005 negatives: after §14 Revisions 3–4 they are
Goal 0006 positive corpus members under `oracle/0006/`. Template Haskell, the
IO manager and performance work do not appear in codegen-input STG and are not
graded. **Vector representations** are not graded either: the pinned oracle
cannot compile them on aarch64 at `-O0` (a panic in
`GHC/CmmToAsm/AArch64/CodeGen.hs`) or at `-O1` ("SIMD operations on AArch64
currently require the LLVM backend"). After §14 Revision 7, `atomically#` is
no longer a Goal 0005 negative; it is a conformance/stm positive (W1.4).

## 7. The corpus contract

### 7.1 Protocol, pass rule and well-formed input

* A **program** is a directory under `oracle/0005/corpus/`: modules, a native
  harness `Main.hs`, `CATEGORY` (§7.5), and `ARGS` for a positive program or
  `EXPECT` for a negative one.
* A positive program exports `entry :: Int# -> Int#`. `ARGS` is a decimal
  integer in the signed 64-bit range. Its modules carry no `OPTIONS_GHC` or
  `OPTIONS` pragma, found by a case-insensitive scan (a pragma with a
  non-general flag does not change `opt_flags`; declared bound). The native
  harness, built by the oracle `ghc` with only `-O<level>`, and the JVM launcher
  each print `I# (entry n)` in decimal, one line.
* **Pass** at a level: both runs exit 0, standard output is byte-identical,
  standard error is recorded, and the JVM run also exits 0 once under
  `-Xverify:all`. A timeout or crash is never a pass. The normalizer is the
  identity: that is how this goal meets "native normalized results".
* **A positive program passes only when it passes at `-O0` and at `-O1`.**
* **Well-formed input** is checked by `scripts/goal0005_classify.py` over the
  documents at both levels:
  - every divisor of an integer `quot`/`rem` primop is a literal other than 0
    and -1;
  - every shift count is a literal in `[0, bits)` or an `andI#`/`and#` with
    `bits - 1`;
  - `/##`, `sqrtDouble#`, their `Float#` forms, and every `Double#`/`Float#`
    to integer conversion take only literal operands;
  - every operand of `+##`, `-##`, `*##` and their `Float#` forms is a literal
    of magnitude at most 2^53, the result of an integer-to-`Double#`/`Float#`
    conversion, or the result of at most one other such operation whose own
    operands meet this rule. The magnitude then stays below 2^170, so no
    infinity or NaN arises.
* A floating-point result reaches `entry`'s result through
  `castDoubleToWord64#` or `castFloatToWord32#`, checked in the documents.

### 7.2 Positive corpus: at least 60 programs

Minimums count **primary categories** (§7.5) only.

| Id | Primary category | At least |
|---|---|---|
| P01 | Int#, Word#, Char#: arithmetic, comparison, bit and shift primops, wrap-around | 7 |
| P02 | Double#, Float#: `+ - *` under §7.1, `sqrt` and `/` of literals, negate, fabs, comparisons, integer-to-floating conversions, casts | 5 |
| P03 | narrow representations: Int8# to Int64#, Word8# to Word64# | 4 |
| P04 | literal and algebraic case, with default alternatives | 5 |
| P05 | local data types: nullary, one-field, multi-field constructors, strict construction | 5 |
| P06 | constructors of another unit (for example `I#`, `W#`, `True`, `False`) built and matched, with no lazy field; a `Bool` produced locally, since `isTrue#` is an external call at `-O0` | 2 |
| P07 | known saturated calls within a module | 5 |
| P08 | self recursion: tail (checked by §9) and non-tail at depth 1,000,000 | 4 |
| P09 | local loops: recursive join points | 4 |
| P10 | local known functions (§7.6): non-tail local recursion, and local SCCs of at least two local known functions (local `NOINLINE` allowed) | 4 |
| P11 | flattened multiple results consumed without allocation | 5, of which 2 return an unboxed sum in source that survives as a multi-value return at both levels |
| P12 | cross-module linking: calls and constructors across two or more modules; at least one program builds and matches a constructor from another module at both levels (Goal 0022 R2) | 5 |

### 7.3 Negative corpus: at least 24 cases

A **negative case** is a triple (program, mutation, argv). The mutation is
frozen with the case: none, or a named script that alters a built JAR or a
document. The argv is the exact invocation of one documented tool: the driver
`build`, the launcher, `ghcjvm.compiler.Main`, or `python3 -m jstg2`. A document
mutation runs the compiler or the validator directly, because the driver
regenerates every document. `EXPECT` names, per level, the tool, its argv, the
exit status, the phase and a diagnostic substring that includes the reason and,
wherever the tool reports one, the refused identity. **A case counts only if it
is refused as `EXPECT` states at both `-O0` and `-O1`.** (§14 Revision 7:
N05Atomic→positive + N05Compact replacement; floor stays 24. Revision 6:
floor 25→24 after W1.11 MutVar admission; do not restore 25. Revision 5:
floor 26→25 after W1.10; N05Raise `CATEGORY` N05→N09 — do not restore 26.)

Phases and exit statuses, each documented in `USAGE.md` before a case that uses
it is frozen: driver `build` — `frontend` 1, `validator` 3, `compiler` 4,
`link` 5, `timeout` (a status of its own); launcher — `link` 3, `load` 5,
`fault` 4; compiler — `refused` 3; validator — `refused` 3. A timeout never
matches another phase. After any build-phase failure, no `program.jar`,
`program.jar.building` or `program.jar.building.tmp` remains, and the output
directory holds nothing but `src/`, `jstg/` and `ghc/`.

The oracle builds every case outside N11; `EXPECT` records the oracle run's exit
status, which may be non-zero (for example `raise#`).

| Id | Category | At least |
|---|---|---|
| N03 | foreign calls and labels | 3 |
| N04 | calls into another unit (`base`, `ghc-internal`), not inlined away at either level | 3 |
| N05 | `raise#`, `catch#`, `fork#`, `mkWeak#`, `compactNew#` and other `State# RealWorld` effects | 3 |
| N06 | unboxed sums with a pointer slot (`absentSumFieldError` filler), `Addr#` values | 3 |
| N07 | libm primops (`sinDouble#`, `expDouble#`, `**##`, …) | 2 |
| N08 | register capacity per binding, including in a join point, a continuation, and a local known function's lifted free variables (F4) | 3 |
| N09 | link and load: tampered manifests, missing identities, a JAR built for another RTS ABI | 2 |
| N10 | cross-module representation mismatch from a stale document (F2), and the explicit stack limit (the argv passes `--stack-limit`, since ADR 0012 section 6 forbids the default refusing a program native GHC runs) | 2 |
| N11 | invalid inputs: `OPTIONS_GHC` flags the frontend refuses, documents too deep to compile | 2 |

### 7.4 Oracle order, checkable from git

* Every commit after the commit that adds this document and that changes
  `jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`,
  `scripts/goal0005_classify.py` or `scripts/goal0005_audit.py` carries one or
  more `Goal-0005-Category: <id>` trailers naming the §7.2 or §7.3 ids it
  affects, or `Goal-0005-Category: none` with a reason.
* A test in `tests/goal0005/` over `git log <that commit>..HEAD` checks that
  every such commit has a trailer; that no commit names an id which no
  committed program has at that commit; and it lists every program whose adding
  commit (the commit that first added `oracle/0005/corpus/<program>/` with its
  `EXPECT` or its expected outputs) is not an ancestor of every commit naming
  its id. Such a program is **uncounted**. Commits that change only the
  classifier or the audit carry trailers but do not enter this order predicate.
  Controls: a commit without a trailer, and a commit naming an id before its
  program exists, each fail the test.
* A commit that changes both one of those paths and `oracle/0005/corpus/**` or
  `oracle/0005/expected/**` makes the programs it adds or changes uncounted; the
  test lists them.
* Expected outputs come only from the oracle `ghc` binary through
  `scripts/goal0005_expected.py`, which refuses before writing if any output
  exists. The differential runner refuses a program whose corpus files or
  expected outputs are untracked or modified at `HEAD`.
* Declared bounds: a `none` trailer on a lowering change is visible only to
  review; a run on uncommitted local state is not visible in git.

### 7.5 Categories are decided by a committed classifier

* `CATEGORY` holds one id from §7.2 or §7.3.
* `scripts/goal0005_classify.py`, committed with a control before the first
  corpus program, defines each positive category as a predicate over the
  bindings reachable from `entry` in the JSTG v2 documents, at both levels. It
  refuses a document whose `opt` is not the level it was built at, or whose
  `opt_flags` differ from those of a pragma-free reference module built at that
  level.
* **Feature vector**, fixed with the classifier: the sets of primop names,
  representations and alternative types; and 0/1/many counts of known tail
  calls, known non-tail calls, join points, recursive join points, local known
  functions, the largest local recursive group, multi-value returns,
  constructors by owner (same module, other module, other unit) and modules.
  Whether a multi-value return came from an unboxed sum is read from the source,
  a declared dimension (after unarisation the documents do not mark it).
* A positive program counts only if the classifier confirms its primary
  category at both levels. No two counted positive programs, in any category,
  share a feature vector at either level; two programs in one category also
  differ at both levels in a component that category's predicate names. Where a
  predicate names primops, this can reduce to a different primop set: a declared
  bound.
* After the first corpus program is committed, a change to a category predicate
  or to the feature vector is an invalidating revision of this document. Any
  other classifier change records, in its commit, the verdicts before and after
  on every committed program at both levels; a changed verdict is an
  invalidating revision.
* A program that needs an out-of-scope form at either level is narrowed before
  its freeze commit, never after.

### 7.6 Local known functions (ADR 0012 sections 3 and 7)

GHC turns many non-tail local recursions into a let-bound `reentrant` closure,
lists a recursive local function in its own `free` list, and at `-O1` may lift
local functions to top level or merge a mutual group into one closure (review
probes P1A, P1C, Q1, Q2, Q3, Q14, Q15, L1, L2, L4, L5). The compiler refuses
let-bound closures today. ADR 0012 section 7 excludes function values from this
ABI version.

**Decision, recorded under AGENTS.md rule 7 after three fresh reviews.** A
*local known function* is a `let` (not `let-no-escape`) binding whose right-hand
side is a `reentrant` closure with at least one argument, where every use of its
identity is the `fun` of an `app` with exactly its argument count, or an element
of the `free` list of a join point, of another local known function, or of its
own closure. Any other use disqualifies it: an argument, a constructor field, an
`app` with another argument count (zero included), or the `free` list of a
closure that is neither a join point nor a local known function. The classifier
takes the largest set of bindings that meets this rule; `updatable` and
`single-entry` closures never qualify.

Each local known function becomes a block with its own `Info`. Its extra
parameters are its **lifted free variables**: the union of the `free` lists of
every local known function reachable from it through `free` lists, minus the
local known functions themselves, in `free`-list order. A join point whose
`free` list names a local known function carries that function's lifted free
variables in its place. Calls follow ADR 0012 section 3: a tail call pushes no
frame; a non-tail call pushes its frame first. No closure object exists at run
time, so no function value exists, and ADR 0012 section 7 is not amended. Lifted
free variables count against register capacity, in a join point's expanded list
too; an overflow refuses the enclosing top-level binding (N08). If an
implementation needs a run-time closure for such a binding, it stops and amends
ADR 0012 first, in a separately reviewed commit.

### 7.7 Ownership

`oracle/0005/corpus/**`, `oracle/0005/expected/**`,
`scripts/goal0005_expected.py`, `scripts/goal0005_classify.py` (with its
well-formedness check) and `scripts/goal0005_audit.py` are governor-owned. An
implementation slice may add a public failing regression elsewhere; it may not
edit these paths (`docs/testing/ORACLE-POLICY.md`). The unsupported forms of §6
and §7.3 are not reduced without a positive test for each form removed.

### 7.8 No lazy semantics is approximated

`scripts/goal0005_audit.py` reads every corpus document at both levels and, for
each top-level binding reachable from `entry`, lists each still-out-of-scope
form: an oversaturated known apply; a reference to an external whose `lf` is
not `constructor`; a constructor of arity above 0 used as a value. Updatable
and single-entry closures, function values, PAPs, unknown and under-saturated
applies, and let-bound re-entrant closures used as heap function values are
admitted under Goal 0006 (§14 Revisions 3–4) and are not audit violations. For
each listed form, the enclosing top-level binding must be recorded as refused
in its link manifest. Control: a compiler that admits one still-refused
external/`lf` form is caught.

## 8. Sandbox contract

* Generated programs and native harnesses run under one deny-default
  `sandbox-exec` profile, written for this route from Goal 0004's measured
  profile (`backend/tests/test_sandbox.py`), with a sanitized environment.
* The JARs, the RTS JAR, the harness binary and the profile live outside every
  writable path (Goal 0004's MEDIUM-R: a launch could rewrite a later launch's
  profile). Writes go only to the run's work directory.
* Bounds: `-Xmx1g`, a wall timeout, `RLIMIT_CPU`, an output cap enforced by the
  reader, and no child process. The profile allows `process-exec` only for
  `java` and the harness and denies `process-fork`; each is checked by drop-one.
* Controls use a **planted Java probe**, launched through the same function, JVM
  options, environment and profile as the differential runner; only the main
  class and classpath differ. It reads a canary outside the work directory,
  writes outside it, binds a socket, connects outbound, execs `/bin/sh`, and
  reads a secret-shaped environment variable. Each is shown succeeding
  unsandboxed and failing sandboxed.
* Crash cases send the JVM SIGKILL and SIGSEGV. Before cleanup the run record
  keeps the exit status, the capped outputs and the `hs_err` file when present
  (`-XX:ErrorFile` in the work directory). Cleanup then leaves no process of the
  group or session and no work directory.
* Declared bound: macOS only; `sandbox-exec` cannot report denied paths; JDK 25
  has no in-process security manager; HotSpot handles SIGSEGV itself.

## 9. Stack

* Non-tail self recursion and local known-function recursion run at depth
  1,000,000 under `-Xss256k` and under `-Xint`; no run raises
  `StackOverflowError`.
* Every counted P08 tail program, every P09 program and every P10 tail loop runs
  10,000,000 backedges; the classifier confirms that none makes a non-tail call
  inside its loop body. The launcher's `frames=` count (`--stats`) is equal at N
  and at N/10, and `yields=` is at least ⌊N / fuel⌋ at fuel 65,536 and at fuel
  1,000.

## 10. Determinism

* **Whole corpus:** 3 detached builds, each in a fresh `git clone` in its own
  temporary directory, compared by SHA-256 of every JSTG document, class and
  JAR. Three builds are a count, stated as such, not a rate bound.
* **Subset:** the first program, in lexical order, of every §7.2 category; the
  lexically first program that meets the R2 predicate; and at least three
  multi-module programs; 20 builds each, varying working directory, module
  argument order, `TMPDIR`, `PYTHONHASHSEED`, `LC_ALL`, `TZ`, umask, and
  `-dinitial-unique`/`-dunique-increment`.
* Controls: a planted change of one JSTG byte, one class byte and the JAR entry
  order each fail the comparison.
* These builds run in `goal0005-heavy`, outside `make check`; their results are
  recorded in `oracle/0005/evidence/`.

## 11. Findings inherited from Goal 0022 and its reviews

| Finding | Disposition | Observable test |
|---|---|---|
| F4 register overflow in a join or continuation refuses the module | **closed** | N08: the refusal names the binding; an unreachable offender links and runs |
| F2 call-site representations across modules unchecked | **closed** | N10: a current and a stale document compiled together are refused by the compiler, exit 3, naming the call and both representations |
| F7 live-extent coverage relies on one program; the hidden-state scan misses `aastore` | **closed** | live-extent runs cover every positive program with reference values; the scan reports array stores into a generated class's own arrays, with a planted control |
| `OPTIONS_GHC` bypasses the frontend's refused flags | **closed** | refused flags are checked on each module's effective flags; N11 |
| driver timeout exits 1 and leaves a partial JAR | **closed** | a planted slow step ends in the timeout phase with no partial JAR (§7.3) |
| A6 Double literal alternatives compare bits | **closed** | a program matching `0.0##` against `-0.0##` agrees with the oracle |
| F6 size refusals per module | declared | the refusal names the limit |
| F8 linker lookups ignore namespace | declared | — |
| A3, A4 loader and linker hardening | declared | — |
| L5 frontend warnings, stale documents, fixed temp name | declared | — |
| compiler depth bounded by its own Java stack (`2479aa08`) | declared; the compiler refuses with exit 3 | — |
| `:Main.main` fails V3.2 | declared out of the corpus: programs use `entry` in named modules | — |
| Goal 0021 mode-1 gate failure (about 1 run in 4) | declared, not this goal's | — |

## 12. Reproduction bundles

`ghc_jvm.py` gains a command that writes, for one failing program and level, a
**minimized** bundle: a directory holding only that program's modules (no other
corpus file), `ARGS`, the argv of every step, the tool and JAR hashes, the
profile, the JSTG documents and both runs' outputs; and replays it from a fresh
directory. A Make target runs it in CI form over the corpus. Control: a planted
mismatch reproduces from the bundle alone.

## 13. Protected surfaces, unchanged by this goal

JSTG v2 semantics and version, except by a separately committed and pinned spec
change made before the code that needs it; ADRs 0010–0012, read as §7.6 states;
the RTS ABI and the profile, except by a profile update with its test; Goal
0022's corpus and expected outputs; and the rule that no generated class
initializer evaluates Haskell code.

This document and `goals/0005-strict-end-to-end-subset.md` are added to
`NORMATIVE_FILES` and pinned in `NORMATIVE_DOCS`
(`tests/foundation/test_normative_documents_frozen.py`) in the commit that adds
this document. The goal is re-pinned at activation and at completion; each
re-pin states that its acceptance criteria are byte-identical.

## 14. Invalidating revisions

### Revision 1 — the P04 predicate names one case expression (2026-09-15)

**What was learned.** Review round A (pin `e4b3ed1d`, finding 3, MEDIUM) showed
that the P04 predicate held for a program with no literal or algebraic case
that has a default. It counted default, literal and data alternatives across
the whole program, and it counted unboxed-tuple alternatives as data
alternatives. At `-O0` every primop result is a case with a default, so the
predicate reduced to "any literal alternative, or two constructor alternatives
anywhere". A reviewer's synthetic program with one primop case and two
single-alternative unboxed-tuple matches classified as P04. All seven P04
programs committed at the pin do have a real literal or algebraic case with a
default (read from their sources).

**Revision.** On the operator's decision of 2026-09-15, the P04 predicate holds
when at least one case expression reachable from `entry` has a default
alternative and either a literal alternative or at least two alternatives whose
constructors are not unboxed tuples or sums. The §7.2 row, the feature vector
and every other predicate are unchanged. The acceptance criteria are unchanged.

**Measured effect.** Of the 68 committed positive programs, two lose P04 as a
secondary category at both levels: P11Chained and P12R2Result. Neither has a
single case expression with a default and a literal or two ordinary data
alternatives. No program gains P04, no primary category changes, and no feature
vector changes. §7.2 counts minimums by primary category, so no count changes.

**Record.** The verdicts of every committed positive program at both levels,
before and after the revision, from the same exported documents, are in
`oracle/0005/evidence/2026-09-15-classifier-round-a/`, with the classifier's
other round A repairs (sized shift widths, and the floating-result rule of
§7.1). The controls are in `tests/goal0005/test_round_a_instruments.py`.

### Revision 2 — a JSTG v2 change lands with its producer, validator and fixtures (2026-09-15)

**What was learned.** Review round A2 (pin `aa95f0fc`, finding 3, HIGH) needs a
JSTG v2 change: an `interface` header that records ABI hashes, so the compiler
can refuse a document compiled against another version of a module it imports
(operator decision of 2026-09-15). §13 allowed a change to JSTG v2 only "by a
separately committed and pinned spec change made before the code that needs
it". Such a commit cannot pass `make check`. The validator's spec guard
(`jstg2/test_fixtures.py`) requires every rule to have a positive and a
negative fixture. The positive fixtures are frontend captures, re-captured on
the operator's decision. And a new required header key makes every earlier
capture invalid. The gate on the spec change alone failed on exactly that
guard: "V2.7 has no positive fixture", "V2.7 has no negative fixture".

**Revision.** On the operator's decision of 2026-09-15, §13's clause on JSTG v2
reads: JSTG v2 semantics and version change only in one commit that changes the
spec, pins it, and brings the producer, the validator and the fixtures that the
spec guard requires, made before any code that consumes the change. The rest of
§13, every other section and the acceptance criteria are unchanged.

**Effect.** The interface-hash change lands in three steps:
1. one commit with the spec (V1.2 and V2.7), the frontend, the validator, the
   compiler's reader, the schema and the re-captured fixtures;
2. N10StaleType, corpus first;
3. the compiler's refusal of a mismatched import hash, the first code that
   consumes the hashes.

### Revision 3 — laziness boundary moves under Goal 0006 (2026-09-18)

**What was learned.** Goal 0006 lands thunk/CAF admission and codegen (ADR 0013).
The Goal 0005 N01 corpus pinned refusal strings for updatable thunks and CAFs
that Goal 0006 removes. Keeping those arms while claiming Goal 0006 acceptance
would either leave laziness uncompilable or silently desync `EXPECT`. N02
(function values, PAPs, unknown calls) still refuses at link after the thunk
arm flip.

**Revision.** On the operator's decision to finish Goals 0006–0009 (2026-09-18):

1. The four N01 programs (`N01Caf`, `N01LazyArgs`, `N01LazyField`, `N01Stream`)
   are no longer Goal 0005 negatives. They become Goal 0006 positive corpus
   members under `oracle/0006/corpus/` with category `L01` (lazy thunk/CAF).
2. The §7.3 N01 row (minimum 4) is **superseded and removed**. Goal 0005's
   negative count drops by those four programs; the §7.3 total remains at least
   30; N02 stays at minimum 4 until PAP/function-value admission.
3. AC7's reading that N01/N02 refuse thunks/CAFs/function values/PAPs is
   narrowed: updatable thunks and CAFs are admitted on Goal 0006's codegen
   path; N02 continues to refuse function values, PAPs, and unknown calls; the
   Goal 0005 audit (§7.8) still fails any **Goal 0005 positive** binding that
   is outside the current admitted set.
4. §6 is updated so updatable thunks/CAFs are named as Goal 0006 positives
   rather than Goal 0005 negatives. Other §7 rows and acceptance-criterion
   floors are unchanged except as above.

**Same commit set must include:** this freeze revision; removal of N01 from
`oracle/0005/corpus/` and `oracle/0005/expected/N01*.status`; the four programs
under `oracle/0006/` with native expected outputs; Admission arm flips already
landed for thunks/CAFs; classifier/audit controls unchanged for still-refused
forms; Loader RTS allowlist for `Thunk`/`Pap`/`CafRegistry` as needed.

**Measured effect.** Dry-run of the eight N01/N02 programs through the thunk-
admitting compiler at `-O0` (ARGS=`7` where applicable):

| Program | Outcome | Evidence |
|---|---|---|
| N01Caf | builds and runs; native/JVM print `25` | moved to `oracle/0006/` as `L01` |
| N01LazyArgs | builds and runs; print `16` | moved to `oracle/0006/` as `L01` |
| N01LazyField | builds and runs; print `12` | moved to `oracle/0006/` as `L01` |
| N01Stream | builds and runs; print `9` | moved to `oracle/0006/` as `L01` |
| N02Lambda | still refused at link (`entry_sat#0 is reentrant`) | stays Goal 0005 N02 |
| N02Partial | still refused at link (`entry_sat#0 is reentrant`) | stays Goal 0005 N02 |
| N02RecursiveApply | still refused at link (`inc#0 used as a value`) | stays Goal 0005 N02 |
| N02Stored | still refused at link (`unknown call of g#0`) | stays Goal 0005 N02 |

Native oracle capture at both `-O0` and `-O1` matches the four positive
outputs above (`scripts/goal0006_expected.py`). Goal 0005 live negatives:
33 (was 37); §7.3 minima still met without an N01 row.

### Revision 4 — PAP / function-value boundary moves under Goal 0006 (2026-09-19)

**What was learned.** Goal 0006 lands PAP/function-value admission and codegen
(ADR 0013). The Goal 0005 N02 corpus pinned refusal strings for let-bound
re-entrant closures, functions used as values, and unknown calls that Goal 0006
removes. Keeping those arms while claiming Goal 0006 PAP acceptance would
either leave higher-order code uncompilable or silently desync `EXPECT`.

**Revision.** On the operator's decision to finish Goals 0006–0009 (2026-09-18)
and measured PAP admission (2026-09-19):

1. The four N02 programs (`N02Partial`, `N02Lambda`, `N02Stored`,
   `N02RecursiveApply`) are no longer Goal 0005 negatives. They become Goal
   0006 positive corpus members under `oracle/0006/corpus/` with category
   `L02` (PAP / function value / unknown apply).
2. The §7.3 N02 row (minimum 4) is **superseded and removed**. Goal 0005's
   negative count drops by those four programs to 29; the §7.3 total floor is
   revised from 30 to **26** so the remaining N03–N11 minima stay coherent.
3. AC7's reading that N02 refuse function values/PAPs/unknown calls is
   narrowed: those forms are admitted on Goal 0006's codegen path; the Goal
   0005 audit (§7.8) still fails any **Goal 0005 positive** binding that
   carries a still-out-of-scope form (oversaturated known apply; non-constructor
   external; constructor-of-arity>0 as value).
4. §6 is updated so function values/PAPs/unknown/under-saturated applies are
   named as Goal 0006 positives rather than Goal 0005 negatives.

**Same commit set must include:** this freeze revision; removal of N02 from
`oracle/0005/corpus/` and `oracle/0005/expected/N02*.status`; the four programs
under `oracle/0006/` with native expected outputs; Admission/Codegen arm flips
already landed for PAPs; audit/e2e controls updated for still-refused forms;
Loader RTS allowlist for `Apply` as needed.

**Measured effect.** Dry-run of the four N02 programs through the PAP-admitting
compiler (ARGS=`7`):

| Program | Outcome (`-O0` / `-O1`) | Evidence |
|---|---|---|
| N02Partial | builds and runs; print `32` | moved to `oracle/0006/` as `L02` |
| N02Lambda | builds and runs; print `15` | moved to `oracle/0006/` as `L02` |
| N02Stored | builds and runs; print `8` | moved to `oracle/0006/` as `L02` |
| N02RecursiveApply | builds and runs; print `21` | moved to `oracle/0006/` as `L02` |

Native oracle capture at both levels matches (`scripts/goal0006_expected.py`).
Goal 0005 live negatives: 29 (was 33); §7.3 floor 26; remaining category
minima still met.

### Revision 5 — negative floor 26→25 after W1.10 catch/mask admission (2026-09-23)

**What was learned.** W1.10 admitted `catch#` and the masking primops on the
shipped path. Two Goal 0005 negatives (`N05Catch`, `N05Masking`) asserted
“unsupported primop refused”; keeping them as negatives while claiming W1.10
acceptance would desync `EXPECT` from behaviour. Governor commit `88714cfa`
lowered the §7.3 total floor from 26 to **25** and adjusted N05Raise’s expect
text as FULL-gate remediation; operator decision
`OPERATOR-DECISION-N05-2026-09-23` later **ACCEPTED** that amendment on the
condition that the retired cases convert to positives (landed as W1.10-N05).
Unlike Revisions 3–4, the floor cut was not yet a numbered §14 revision
(governance verification G3). Restoring 26 would contradict the accepted
operator decision.

**Revision.** On the operator decision of 2026-09-23 (N05 accept; confirmed
again in `OPERATOR-DECISION-REVIEW-IN-PARALLEL-2026-09-23`):

1. The §7.3 total negative floor is **25** (was 26 at Revision 4). Do **not**
   restore 26.
2. `N05Catch` and `N05Masking` are archived under
   `oracle/0000/evidence/2026-09-23-w1.10-n05-retired/` and converted to
   positive differential cases (W1.10-N05); they are not Goal 0005 counted
   negatives.
3. **N05Raise** primary `CATEGORY` is **N09** (link/load missing `ghc-internal`
   identity), not unsupported primop. Directory name unchanged. Counted
   programs: **N05 5→4** (N05Atomic, N05Fork, N05MutVar, N05Weak); **N09 2→3**
   (N09DropIdentity, N09OtherAbi, N05Raise). Both remain at or above §7.3
   minima (N05≥3, N09≥2).
4. Acceptance criteria are unchanged; INV-TEST-003’s operator-reserved path is
   the authority for this threshold move.

**Measured effect.** Counted Goal 0005 negatives at the Revision 5 pin: **25**
(equals the floor; zero margin). Per-category minima still met.

### Revision 6 — negative floor 25→24 after W1.11 MutVar admission (2026-09-24)

**What was learned.** W1.11 admitted `newMutVar#` / `readMutVar#` /
`writeMutVar#` / CAS / sameMutVar on the shipped path. Goal 0005 negative
`N05MutVar` asserted “unsupported primop refused” and now exits 0 at both
levels, so keeping it as a §7.3 N05 negative would desync `EXPECT` from
behaviour (INV-TEST-003).

**Revision.** On the operator decision of 2026-09-24
(`coord/verdicts/OPERATOR-DECISION-N05MUTVAR-2026-09-24.md`):

1. The §7.3 total negative floor is **24** (was 25 at Revision 5). Do **not**
   restore 25.
2. `N05MutVar` is archived under
   `oracle/0000/evidence/2026-09-24-n05mutvar-retired/` (sources byte-identical)
   and converted to a positive differential under `conformance/mutvar/N05MutVar/`;
   it is not a Goal 0005 counted negative.
3. Counted **N05** programs: **4→3** (N05Atomic, N05Fork, N05Weak). N05 minimum
   remains 3 (still met). N09 unchanged.
4. Acceptance criteria are unchanged; INV-TEST-003’s operator-reserved path is
   the authority for this threshold move.

**Measured effect.** Counted Goal 0005 negatives at the Revision 6 pin: **24**
(equals the floor; zero margin). Per-category minima still met.

### Revision 7 — N05Atomic→positive; N05Compact replaces; floor stays 24 (2026-09-26)

**What was learned.** W1.4 admits `atomically#` on the shipped path. Goal 0005
negative `N05Atomic` asserted “unsupported primop refused” and now exits 0 at
both levels, so keeping it as a §7.3 N05 negative would desync `EXPECT` from
behaviour (INV-TEST-003). Retiring it alone would drop counted N05 below its
minimum of 3.

**Revision.** On the operator decision of 2026-09-26
(`coord/verdicts/OPERATOR-DECISION-N05ATOMIC-2026-09-26.md`):

1. The §7.3 total negative floor remains **24** (unchanged from Revision 6). Do
   **not** drop below 24.
2. `N05Atomic` is archived under
   `oracle/0000/evidence/2026-09-26-w1-gov-n05atomic/` (sources byte-identical)
   and converted to a positive differential under `conformance/stm/N05Atomic/`;
   it is not a Goal 0005 counted negative.
3. NEW counted N05 negative **`N05Compact`** (`compactNew#`, long-term
   unsupported) is admitted with natively measured oracle status and `EXPECT` at
   both `-O0` and `-O1`.
4. Counted **N05** programs stay **3** (N05Compact, N05Fork, N05Weak). N05
   minimum remains 3 (still met). N09 unchanged.
5. Acceptance criteria are unchanged; INV-TEST-003’s operator-reserved path is
   the authority for this membership swap without a floor cut.

**Measured effect.** Counted Goal 0005 negatives at the Revision 7 pin: **24**
(equals the floor; zero margin). Per-category minima still met.

### Revision 8 — N06AddrPlus and N06AddrString -O0 diagnostics after H1 (2026-09-27)

**What was learned.** H1 admits an expression-level string literal, so the
earlier blocker on `N06AddrPlus` and `N06AddrString` is gone. Both cases still
refuse at link with exit 5. At `-O0` the diagnostic was `literal string is not
supported`. After H1 the same refusal names the Addr primop. `-O1` already
named that primop. The category stays N06. This is not a retirement.

**Revision.** On `coord/verdicts/OPERATOR-DECISION-EXPECT-REASON-STANDING-2026-09-27.md`,
applied by `coord/verdicts/H1-expr-write-4abcbd59.md` (HW-1). Only the `-O0`
diagnostic substrings change:

- `oracle/0005/corpus/N06AddrPlus/EXPECT`: `primop plusAddr# is not supported`
- `oracle/0005/corpus/N06AddrString/EXPECT`: `primop indexCharOffAddr# is not supported`

Status 5, phase link, tool build, argv, `CATEGORY`, and both `-O1` lines stay.
The §7.3 floor stays 24. Acceptance criteria are unchanged.

**Measured effect.** Re-measured on H1 tip `4abcbd59` at both levels. Each run
exited 5 at link:

| Program | `-O0` and `-O1` diagnostic |
|---|---|
| N06AddrPlus | `N06AddrPlus.entry is refused: primop plusAddr# is not supported` |
| N06AddrString | `N06AddrString.entry is refused: primop indexCharOffAddr# is not supported` |

### Revision 9 — N06AddrPlus diagnostic after plusAddr# admission (2026-09-30)

**What was learned.** HELLO-PLUSADDR-RECUT admits `plusAddr#`, so the
earlier blocker on `N06AddrPlus` is gone. The case still refuses at link
with exit 5. The diagnostic was `primop plusAddr# is not supported`.
After plusAddr# admission the same refusal names `minusAddr#` (the next
unimplemented primop in `entry`: `minusAddr# (plusAddr# ...)`). Both
levels name the new reason. The category stays N06. This is not a
retirement.

**Revision.** On `coord/verdicts/OPERATOR-DECISION-EXPECT-REASON-STANDING-2026-09-27.md`,
applied by `coord/verdicts/ADDR-RECUTS-2026-09-30.md` (N06, AR-2). Only the
diagnostic substrings change:

- `oracle/0005/corpus/N06AddrPlus/EXPECT`: `primop minusAddr# is not supported`

Status 5, phase link, tool build, argv, and `CATEGORY` stay.
The §7.3 floor stays 24. Acceptance criteria are unchanged.

**Measured effect.** Re-measured on tip `5f4e83f1` (PA-3 green) at both levels. Each run
exited 5 at link:

| Program | `-O0` and `-O1` diagnostic |
|---|---|
| N06AddrPlus | `N06AddrPlus.entry is refused: primop minusAddr# is not supported` |
### Revision 10 — N05Cycle admitted under XS-OD-2; Q18 replaces; 0022 standing total stays 3 (2026-09-30)

**What was learned.** Operator order XS-OD-2 admits intra-module
constructor cycles on the shipped path, so Goal 0022 negative `N05Cycle`
(`ring = Ring 1# ring`, a single-module self-loop) now links instead of
refusing with `cyclic top-level constructors`. Keeping it in
`tests/e2e/test_execution.py`'s `REFUSALS` would desync the test from
behaviour (INV-TEST-003). Retiring it alone would drop the counted 0022
negative total below its standing three.

**Revision.** On operator order XS-OD-2
(`coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md`) and the standing
negatives rule
(`coord/verdicts/OPERATOR-DECISION-NEGATIVES-STANDING-2026-09-27.md`):

1. `N05Cycle.hs` and `OPT` are archived byte-identical under
   `oracle/0000/evidence/2026-09-30-xstatics-n05cycle-retired/`, with the
   retired refusal texts, the native harness, and the capture record.
2. `N05Cycle` is admitted as a positive: native `-O0`/`-O1` captured
   through `scripts/goal0022_expected.py`'s `native_output` into
   `oracle/0022/expected/N05Cycle-O0.out` / `-O1.out` (`6` at both
   levels, ARGS `5`); `N05CycleAdmitted` reads those files. §13's
   protection of Goal 0022's expected outputs is amended exactly by
   these two added files; the corpus program itself is untouched.
3. NEW counted cyclic-constructor negative **Q18**: a genuine
   cross-module constructor cycle (D ↔ E via `E.hs-boot`), which stays
   refused per XS-OD-2 (SCC-D3). The pinned oracle builds and runs it
   (`7` at both levels); the JVM refuses it at link (rc 3, empty
   stdout) at both levels. The older tampered-manifest SCC-D3 case
   keeps running uncounted.
4. The counted 0022 negative total stays **3** (N03Foreign, N04Base,
   Q18), enforced in one check by `StandingNegativeTotal`. The §7.3
   Goal 0005 floor stays **24** (unchanged from Revision 8); no 0005
   corpus or EXPECT file is touched.
5. Acceptance criteria are unchanged.

**Measured effect.** `Refusals` (N03/N04 at their OPT levels),
`N05CycleAdmitted` (JVM output equals the captured `6` at both levels),
`GenuineCrossModuleCycle` (native `7`/`7`, JVM rc 3 + diagnostic +
empty stdout at both levels), and `StandingNegativeTotal` (2 + 1 = 3)
all pass; `goal0005-negative` still passes with the floor at 24.
