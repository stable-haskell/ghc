<!-- SPDX-License-Identifier: Apache-2.0 -->
# Remainder of the 71 constants, and the class-5 population

Read-only. Isolated `git clone --local --no-hardlinks` at
`/tmp/sweep-remainder-mirror` from worktree `agent/grok/sweep-remainder`
@ `d61eea0a`. Unique anchors, 7/7 remainder no-ops SURVIVED, sentinel
`build/` via `cp -Rp`. Four-suite gate. No test edits, no commits.

Raw: `mutations.jsonl`, `class5-population.json`.

## Re-verify of the four closed holes

Same fail-open mutations as the first sweep. All four die in the
**owning** package:

| mutation | first red suite |
|---|---|
| `ALLOW_FOREIGN + "strlen"` | **adapter** |
| `ABSPATH {2,} → {99,}` | **adapter** |
| `ALLOWED_GHC_MODULES + "GHC.Stg"` | **identity** |
| `SCAN_SUFFIX` drop `.py` | **identity** |

Confirmed closed and pinned locally.

---

## 1. The rest of the 71

**Denominator.** 11 production modules, **71** module-level constants.
First sweep mutated 30 unique check-like names. This sweep mutated the
remaining **41** (33 check/regex/string + 8 Path/HERE/REPO).

**Mutated 41 of 41 remainder (71 of 71 overall). 0 new fail-OPEN holes.**

### Remainder that died (KILLED)

STATUS_RE never-match; MAGIC/KIND (bundle); UNBOXED_CON, PRIMOP_TOKEN,
BINDER_META, FOREIGN_HEAD, CORPUS_HEADER=PRE, BINDER_SIG, STRING_LIT,
SIG_END; SKIP_PARTS+backend, HS_SUFFIX drop `.hs`, GHC_MODULE never;
CORPUS_MOD never, SCHEME/UNIT (identity), TOPLEVEL_BINDER (identity);
SCHEME/REFUSAL_REASON/RECORD_RULE (validate); MAGIC (features);
ORACLE_SHA256, TOPLEVEL_BINDER/PRE/POST_UNARISED/ADAPTER_HEADER
(observe); ADAPTER Path, GHC Path, HERE, SENTINEL (identity).

### SURVIVED — none of these is fail-open

| constant | why SURVIVED is not a hole |
|---|---|
| `SIG_PREFIX` never-match | Dead. Comment in `refuse.py`: BINDER_SIG already encodes the shape; re-testing SIG_PREFIX was a no-op. |
| `ALLOW = ()` | Print-only (`--print-paths`). `check()` never reads it. |
| `DENY_OPTIONAL = ()` | Only consulted if `runtime/` exists. It does not, in this tree or in the tests' temp repos. |
| `DENY = ()` | Alias unused by `check()`; `effective_deny` reads `DENY_REQUIRED`. |
| `POST_FINAL_HEADER` change | Only referenced via `DUMP_HEADERS`. No test dump is "Final STG:"-only. Fail-closed for selftest would not apply. |
| `SELFTEST_WITNESS` change | Used by `observe` CLI selftest, not by `test_observe.py`. Gate never runs it. |
| `SCHEMA_PATH` / `REPO` (schema.py) | Tests compare against `schemas/jstg-v1.schema.json` by their own path, not `SCHEMA_PATH`. |
| `SENTINEL` in `refuse.py`, `IDENTITY` path | `sys.path` still finds the sibling via the other insert. |

Those are **SURVIVED-but-not-fail-open**.

---

## 2. Class 5 population

Sweep: every `test_*.py` under `patches/ghc/**` and `tests/foundation/**`.

| | n |
|---|---:|
| test files | 36 |
| `for` loops | **109** |
| loops that contain at least one assert | 54 |
| **candidates** (every assert in the function is inside that loop) | **25** |
| dismissed: iterator cannot be empty (literals, `ast.walk`, `range`) | **13** |
| re-read as test-owned literals (`self.MODULES`, `src` dict, `RUNNERS`) | **6** |
| **can actually be empty** (product or emptyable table) | **6** |

False-positive rate on the 25: **19/25 dismissed** (13 mechanically + 6 on
re-read). **6/25 kept.**

`test_non_corpus_qualified_name_is_not_an_edge` is one of the six; it is
already recorded and is not re-reported.

The other five, mutated to empty and run **in isolation**:

| test | producer emptied | isolated | sibling |
|---|---|---|---|
| `test_six_accepted` | `ACCEPT_MODULES = ()` | **PASS** | `test_every_membership_predicate_is_individually_asserted` KILLS (full adapter suite) |
| `test_named_oracle_sources_exist` | `contract["cases"]=[]` | **PASS** | `test_matrix_ids_match_contract` and `test_no_silent_program_exclusions` FAIL |
| `test_seeds_are_integers` | `contract["seeds"]={}` | **PASS** | whole `Goal0001ContractTests` FAIL |
| `test_no_phrase_list_is_empty_or_trivial` | `RULE_PHRASES = {}` | **PASS** | `test_the_phrase_pins_cover_every_rule_not_already_pinned` FAIL |
| `test_every_rule_still_states_what_the_code_does` | `RULE_PHRASES = {}` | **PASS** | same sibling FAIL |

**5 of 5 remaining empty-able tests pass over an empty collection in
isolation. 0 of 5 are holes in the gate** — a sibling dies. The only
recorded gate hole in this class remains the `edges.items()` test.

---

## Bound

Class 1: **mutated 71 of 71**, first sweep 4 fail-OPEN holes (now closed),
this remainder **0 fail-OPEN holes**.

Class 5: **inspected 109 loops, 25 candidates, 19 false positives, 6
real empty-able, 5 newly measured (all isolation-PASS / gate-held), 1
already recorded.**
