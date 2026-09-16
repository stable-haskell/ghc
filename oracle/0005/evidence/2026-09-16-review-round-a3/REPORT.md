# Goal 0005 review round A3, pin e935e362 — the reviewer's report (as returned)

Reviewer: a fresh read-only general-purpose agent with the validated task file
`task.json` in this directory and the adversarial-reviewer role, working from
the governor's round prompt at `e935e362`. Range: `aa95f0fc..e935e362`
(`2ad427f7`, `6509ac68`, `ddd1680b`, `e935e362`). Its probes were kept in a
temporary directory on the governor's host and are not part of the tree.

Verdict reported: CRITICAL 0, HIGH 0, MEDIUM 1, LOW 1, bounded by its coverage.

## Findings

### A3-1 MEDIUM — the §7.4 uncounted programs are not recorded, and AC2's row presents N10 as four cases
- Severity: MEDIUM under freeze §1 ("a defect in an instrument, a record or a diagnostic that does not make a shipped result wrong: an undeclared instrument gap"); freeze §2: "An undeclared gap found later is at least MEDIUM." No acceptance criterion is violated.
- Criterion: AC2, freeze §7.4. Location: `oracle/0005/AC-STATUS.md` AC2 row; the rule is `docs/testing/GOAL-0005-FREEZE.md` §7.4; the instrument is `tests/goal0005/test_order.py`.
- State at the pin: the order report's `uncounted` list is `['N10StaleConstructor', 'N10StaleType', 'P10LocalRefLoop']`; `counted_positive` 68 of 69 committed, `counted_negative` 31 of 33.
- Observable: AC-STATUS, "authoritative over every other document in this goal", reports N10 as four cases and does not say that two of them are uncounted. Counted N10 is therefore exactly 2, its §7.3 minimum, with no margin; counted P10 is 5 against a minimum of 4. The order test asserts only `failures == []`, `counted_positive >= 60` and `counted_negative >= 30`; it never asserts the `uncounted` list, and no other instrument reports it. The cause is structural: §7.4 makes a program uncounted when its adding commit is not an ancestor of every commit naming its id, so adding a case corpus-first into a category that already has cases — the workflow used for G2's and A2-3's repairs — always produces an uncounted program.
- Smallest check: assert the `uncounted` list in `test_order.py` (a control already exists), or record it, with per-category counted totals, in AC-STATUS.
- Reproduced: yes; `tests/goal0005/test_order.py` itself passes (7 tests).

### A3-2 LOW — the compiler's reader does not enforce V2.7's sorted imports
- Severity: LOW (robustness, no effect on any criterion). Criterion: AC2 (reader completeness).
- Location: `jvm/compiler/src/ghcjvm/compiler/Reader.java` (the interface import loop).
- Input: a document whose `interface.imports` entries are not sorted by `module`. Spec V2.7 requires them sorted and without duplicates.
- Observable: `ghcjvm.compiler.Main` accepts it. The reader refuses duplicates but never compares the order. Nothing downstream is wrong: `Main.agree` reads a map, and `python3 -m jstg2` refuses such a document (`V2.7.neg.imports-unsorted.json`), so the driver path is covered; only a direct compiler run sees it.
- Smallest check: compare the collected module names with their sorted copy, as `jstg2/header.py` does. Found by reading.

## Round A2's repairs, each against the finding it claims to close
All four dispositions hold, and each control was seen failing (freeze §4).
- A2-1 / A2-2 (`2ad427f7`): `concrete(have)` replaces `!have.isEmpty()`. The `(Closure)` cast is safe, and both null paths into `callResult` are guarded. `test_polymorphic_result.py` passes; reverting `concrete` reproduces A2-2's exact message and build exit 4. The skip is narrow: `boxed` is emitted only for `BoxedRep Nothing`; no `"boxed"` appears in any of the 16 re-captured oracle documents or the 26 P12 documents, and all 40 top-level closures in the P12 documents carry `type_reps`. `test_stale_result.py` still passes, so F2 and round A finding 9 are still refused.
- A2-3 (`6509ac68`, `ddd1680b`, `e935e362`): `test_stale_interface.py` passes; E3b and E5b are refused at both levels with no JAR, and the current pairs compile. Removing `agree(program);` makes that test fail 4 subtests and makes the negative corpus fail for exactly the two N10StaleType subtests and nothing else, which confirms that `agree`, running after admission, steals no other case's diagnostic.
- A2-4: read only; the AC-STATUS row now cites a measurement. The reviewer did not rebuild the probe.

## The interface-hash change
- Frontend: every compiled module is still written (a three-module probe wrote all three at both levels); nothing is written when compilation fails (frontend exits 1, `jstg/` empty); the hash is `mi_mod_hash` as V2.7 names; non-home imports are left out and only then (`GHC.Exts` never appears, `C6Xmod` records exactly `C1Prim` and `C2Data`).
- Determinism: interface headers and whole documents are byte-equal across a different working directory, `TMPDIR`, `LC_ALL`, `TZ`, `PYTHONHASHSEED`, reversed module order, and `-dinitial-unique=1000 -dunique-increment=7` (6 of 6 comparisons equal).
- Readers: `jstg2` accepts exactly V2.7 (64 tests, `make_fixtures --check` rc 0); a missing `interface` yields both V1.2 and V2.7, so the negative fixture keeps its meaning.
- Fixtures are the frontend's output: rebuilding the frontend and re-running the three documented runs gives all 16 `pos.*.json` byte-identical; the store path and binary sha256 match PROVENANCE; `nix build --dry-run` printed nothing and no GHC was built. The old fixtures at `aa95f0fc` differed from that frontend's output in `opt_flags` (6 against 44), so they were stale captures from an older binary: the re-capture repairs a condition that predates this range.
- `Main.agree`: no false refusal found (a three-module chain, a module imported but not given, a re-export chain, and all six committed P12 programs at both levels, output byte-equal to the frozen files). Within one frontend run the recorded import hash is by construction the imported module's own, so `agree` can only fire across runs. Running after admission is safe: no JAR is written before `compile` returns.

## Regressions in round A's coverage
- Negative corpus: 33 cases at both levels, OK, including the three N10 cases.
- AC1/AC5 spot check: all six P12 programs built and ran at both levels, byte-equal to the frozen outputs.
- §7.4 order test: 7 tests OK. `test_normative_documents_frozen.py`: 4 tests OK, so the re-pins of `JSTG-V2.md` and the freeze match the files.

## Freeze revision 2 and AC-STATUS honesty
Revision 2 states what was learned and does not touch the acceptance criteria; the three-step landing it describes is what the commits do, and `ddd1680b` changes only corpus and expected outputs, so corpus-first order was kept. The declared bounds for the three new tests match their docstrings. The only omission is A3-1.

## What the reviewer did not cover
`make check` and `make ready`. The positive differential corpus beyond the six P12 programs (69 programs, 138 frozen outputs, classifier verdicts, feature-vector distinctness, the audit, the `-Xverify:all` runs). The classifier and audit themselves, and round A's instrument tests. AC3, AC4, AC6, AC8 and §12 (round B's coverage). The runtime, Codegen, the linker and the launcher, except as exercised by the P12 runs and the negative corpus. Multi-home-unit builds, `{-# SOURCE #-}` imports, and a same-unit import written with a package qualifier (which `ms_home_imps` would drop from `interface.imports`; no corpus program uses it). Whether GHC's ABI hash records any particular semantic change. MANIFEST and SHA256SUMS regeneration. A2-4's probe. The frontend at `aa95f0fc` was not rebuilt, so `6509ac68`'s frontend-side "red before" claim is not reproduced; the two compiler-side controls are.

The reviewer removed its worktree (`git worktree remove`, rc 0), left no process running, wrote no file inside the repository, and left the main tree unchanged at `e935e362`.
