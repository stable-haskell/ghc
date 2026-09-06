<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC1–AC9 as written, not as test counts

Read-only. Worktree `.worktrees/0003-ac1-ac9-adversarial` at
`41c75ed2acd780bd1ad428d201fea61a84676062`. Mutations ran in an isolated
`git clone --local --no-hardlinks` mirror at `/tmp/ac19-adversarial-mirror`
(same SHA). No test was edited. No commit.

The evidence that marked these DEMONSTRATED (`oracle/0003/AC-STATUS.md`,
`oracle/0003/evidence/2026-09-06-ac1-ac9-evidence/EVIDENCE.md`) established
that named modules pass. It said, correctly, that this does **not** establish
the tests are adequate to the criteria. That is the question this file
answers.

## Result

**One of nine holds as written (AC8). The widest fail-OPEN holes are AC5
(1 of 8 named error classes) and AC7 (hang is not detected at all).**

| AC | as written | what is actually verified | gap | fail-OPEN? |
|---|---|---|---|---|
| 1 | spec describes every v1 **node, representation, ID, edge, safe-point, feature, and error condition** used by the corpus (7 categories) | rules cite artifacts; R4.1 forms = corpus applied forms; reserved **feature names** pinned; R5.1 is the one error | **node**: corpus dumps contain `case` 13× and `let` 20× across 7 post-unarise files; the spec has no case/let node rule (the one `case` hit is R5.1a prose). 6/7 categories have some coverage; node does not | yes for nodes |
| 2 | canonical parse→write byte-stable and idempotent | `write(parse(bundle.txt)) == bundle.txt`, 3 rounds, hash `9917dd52` | Freeze item 1 is a universal over committed artifacts; 4 observed files carry the magic; tests instantiate it on **1 of 4**. The other 3 currently roundtrip (measured); nothing pins that | yes for drift of `bundle-run{1,2,3}.txt` |
| 3 | all Goal 0002 golden bundles validate **without special cases tied to GHC object identities** | `bundle.txt` validates; `validate.py` AST denylist of 4 names: `Unique`, `getKey`, `nameUnique`, `getUnique` | A hardcoded `if mod == "GHC": continue` on R2.2 **SURVIVED** 54 `test_validate` tests; probe `export GHC.Int` then had **zero errors**. `getOccName = None` SURVIVED. `Unique = None` KILLED | yes |
| 4 | ≥1 minimal negative fixture for **every semantic validation rule** and unknown required feature | `_assert_only` on the rules `validate.py` implements; unknown required feature in `test_features` | No closed map from the 24 spec rules to fixtures. Name-matching finds 0 tests called `test_R2_4` / `test_R2_6` (those fixtures exist under other names). R4.2 has a phrase pin, not a document that applies a third unboxed shape and is refused. STG-level rules AC5 names have no fixtures because they have no rules | partial — see AC5 |
| 5 | **eight** named classes rejected before codegen: referential, arity/application, RuntimeRep, case/tag, control-flow, safe-point/live-root, trace-descriptor, FFI-profile | bundle referential checks (R2.2/R3.3/R5.2) plus **record-field counts** (`RECORD_ARITY`). Adapter `refuse.py` denies `unpackClosure#` and foreign labels | **1 of 8** as STG/semantic classes. `validate.py` contains 0 hits for RuntimeRep, tag, control-flow, safepoint, live-root, trace, FFI. Freeze item 3 says “the validator refuses”; the validator cannot see STG (it hashes it) | **yes, the widest** |
| 6 | diagnostics include **source/module/symbol** context without absolute nondeterministic paths | basename of the input; module and symbol for an undeclared export; no `/private` | If “source” means the JSTG filename, tested. If it means Haskell `file:line`, ordinary R2.2 diagnostics carry none | narrow |
| 7 | fuzzing bounded and **no crash/hang** on the committed corpus | 400 cases, `crashes == 0`, bound printed as `3/400`; planted `RuntimeError`/`IndexError`/`KeyError` counted | `cli.fuzz` has **no timeout**. A `_target` that `sleep(30)` did not return in 3 s (`TimeoutExpired`). Hang is not a crash and is not detected | **yes** |
| 8 | unknown optional fields per policy; unknown required features fail closed | `x-` accepted and named; `requires=teleportation` rejected; empty `requires=` rejected; non-prefixed header rejected | none found | no |
| 9 | no binary encoding or hidden secondary semantic model | import allowlist, dataclass/shape/parse/bytes-producer detectors (hardened through AC10 round 15) | The detector's own bound is renamed fields and split codecs. A **dict** second representation in `view.py` (`as_alt` returning `{magic, headers, records}` plus `ALT_MODEL = {...}`) **SURVIVED** all 8 `test_single_model` tests: `dict` is not in the constructor set, `ast.Dict` is not scanned | yes on the half that is not the detector |

## AC5 denominator (the one the task asked for)

Criterion, verbatim:

> Referential, arity/application, RuntimeRep, case/tag, control-flow,
> safe-point/live-root, trace-descriptor, and FFI-profile errors are
> rejected before codegen.

| class | rejected before codegen? | evidence |
|---|---|---|
| referential | yes, at bundle level | R2.2 / R3.3 / R5.2 fixtures in `test_validate.py` |
| arity/application | **no** as STG apply-arity. `RECORD_ARITY` is `stg`/`export`/`ref` **field counts** | comments in `validate.py:64–69`; no apply-arity test |
| RuntimeRep | **no** | 0 hits in spec and `validate.py` |
| case/tag | **no** | corpus has 13 `case `; spec's one `case ` is R5.1a prose |
| control-flow | **no** | R5.2 is refusal reachability, not STG control flow |
| safe-point/live-root | **no** | reserved feature `safepoints`; `requires=safepoints` is an AC8 refusal, not a live-root check |
| trace-descriptor | **no** | 0 hits |
| FFI-profile | **not in the validator**. Adapter `refuse.py` denies foreign labels; a v1 `status` citing `form=foreign:…` is invalid under R5.1 (form must be `unpackClosure#`) | `test_a_foreign_refusal_is_OUTSIDE_v1` |

Encoding limit, already admitted by R5.1a: the document carries a **digest** of STG, not the forms. A v1 reader cannot reject RuntimeRep / case / arity errors inside that blob. AC5 as written still names those classes. ADR 0009 narrowed the spec; the goal file forbids silently shrinking acceptance criteria.

## Mutations

Mirror SHA `41c75ed2`. `PYTHONDONTWRITEBYTECODE=1`. Anchors asserted unique
(`count == 1`) before substitute. Restored by rewriting the original bytes,
not `git checkout -- .`. Sentinel `build/` seeded with `cp -Rp` (unused:
mutations targeted `jstg/`).

| row | file | mutation | no-op control? | suite | verdict |
|---|---|---|---|---|---|
| 0 | `validate.py` | `# no-op-control` on `return r` | **yes — MUST survive** | `test_validate` + `test_canonical` (62) | **SURVIVED** |
| 1 | `validate.py` | `Unique = None` at start of `validate()` | no | `test_no_rule_mentions_a_ghc_object_identity` | **KILLED** (denylist works for those 4 names) |
| 2 | `validate.py` | `if mod == "GHC": continue` before R2.2 export membership | no | `test_validate` (54) | **SURVIVED**. Probe: `export GHC.Int` → `errors=[]` |
| 3 | `validate.py` | `getOccName = None` | no | same identity test as row 1 | **SURVIVED** |
| 4 | `view.py` | `as_alt(b) -> {magic, headers, records}` and `ALT_MODEL = {…}` | no | `test_single_model` (8) | **SURVIVED** |
| 5 | (no file) | `cli.fuzz(..., _target=lambda _: sleep(30), cases=2)` wall 3 s | no | subprocess | **did not return** (`TimeoutExpired`) |

## Per criterion, short

**AC1.** `test_spec_coverage` is a rule/form/feature-name machine. It does not
enumerate the seven AC1 categories. The corpus uses case/let nodes; v1
specifies applied *forms* (`+#`, `I#`, …) and join binders, not those nodes.

**AC2.** Holds for `bundle.txt`. The freeze and the test docstring both say a
pass on one artifact is not a pass. Four magic-headed observed files exist;
three are untested for roundtrip.

**AC3.** The identity half is a 4-name denylist on `validate.py` identifiers.
That is not “no special cases”. Rows 2–3 are the demonstration.

**AC4.** For the rules the validator actually implements, `_assert_only`
fixtures exist and name the rule. That is not “every semantic validation
rule” in the sense of the objective’s validator layers. There is no test
that the set of spec rules equals the set of negative fixtures.

**AC5.** See the eight-class table. 1/8.

**AC6.** Path half holds (freeze item 4). Context half holds for
module/symbol/basename on one R2.2 fixture.

**AC7.** Crash half holds, with an honest 3/N bound. Hang half: nothing in
`cli.fuzz` can classify a hang. A hang is an infinite `try:` that never
raises.

**AC8.** Holds as written. Unknown required feature observed failing;
unknown `x-` optional accepted and named; empty `requires` refused.

**AC9.** Binary-import and dataclass/shape/parse detectors are the hardened
half. The half that is not the detector is “a second representation that
does not look like those shapes”. A dict with the document’s own field
names is one, and it survived.

## Ranked fail-OPEN

1. **AC5** — 1 of 8 named classes.
2. **AC7 hang** — named in the criterion, absent from the implementation.
3. **AC3** — special cases other than four identifiers.
4. **AC9** — dict (and the detector’s stated rename/split bounds).
5. **AC1 node** — case/let used by the corpus, unspecified as nodes.
6. **AC2** — freeze universal tested on 1 of 4 magic-headed artifacts.
7. **AC4** — no closed rule↔fixture map; STG-level rules have no fixtures.
8. **AC6** — only if “source” means Haskell `file:line`.
9. **AC8** — no gap found.

## Bound

Mutated: AC3, AC7 (hang probe), AC9. Read: AC1, AC2, AC4, AC5, AC6, AC8.

Did not run `make check` or full `make adapter-tests`. Did not mutate AC5’s
missing classes: there is no check to flip. Did not rebuild native-GHC.

A null on AC8 is a result. The completion-record risk is AC5 and AC7, not
the test counts.
