<!-- SPDX-License-Identifier: Apache-2.0 -->
# Class sweep: other instances of defects already repaired once

Read-only. No test edits, no commits. Isolated `git clone --local
--no-hardlinks` at `/tmp/class-sweep-mirror` from worktree
`agent/grok/class-sweep` @ `e038d7bd`. `PYTHONDONTWRITEBYTECODE=1`.
Anchors asserted unique before substitute. One SPDX-trailing-space no-op
per mutated file: **9/9 SURVIVED**. Sentinel `build/` seeded with `cp -Rp`.
Gate per row: the four `make adapter-tests` suites, fail-fast on first red.

Raw rows: `mutations.jsonl`, `mutations-redo.jsonl`.

The example instance of class 1 (`STATUS_ARITY["REFUSE"] = 5` → 99) is
**KILLED** today. The sweep is for *other* instances.

---

## Class 1 — a live check with no test

**Population:** 11 production modules under `patches/ghc/` (not `test_*`,
not rerun scripts). **71** module-level constants (AST assign of
UPPER names). Of those, Path/HERE/REPO-style locations were not mutated
(~8). Check-like constants (arity tables, allow/deny lists, regexes,
thresholds, field sets): **mutated 35 fail-open attempts** (32 valid in
the first wave + 3 redos; 1 first-wave ABSPATH row was a SyntaxError and
is discarded).

9/9 no-ops SURVIVED.

| fail-open mutation | verdict | note |
|---|---|---|
| `STATUS_ARITY["REFUSE"]=99` | **KILLED** | the example instance is now guarded |
| `STATUS_ARITY["ACCEPT"]=99` | KILLED | |
| `RECORD_ARITY` stg/export/ref each → 99 | KILLED ×3 | including `"ref": 2`, previously a known survivor |
| `VERDICTS + MAYBE` | KILLED | |
| `DENIED_FORM` → `notAForm#` | KILLED | |
| `LEAKY` never-match | KILLED | pattern-equality with `bundle.LEAK` |
| `SOURCE_LOC` / `DIGEST` / `IDENTITY` → `^.*$` | KILLED ×3 | |
| `KNOWN_HEADERS + evil` | KILLED | |
| `REQUIRE_KEYS` empty | KILLED | |
| `OPTIONAL_PREFIX=""` | KILLED | |
| `SUPPORTED_FEATURES + star-feature` | KILLED | |
| `ALLOW_FORMS + (##)` | KILLED | own-package pin (L8) |
| `DENY_FORMS` empty | KILLED | |
| `DENY_FOREIGN` empty | KILLED | reason pin |
| `ACCEPT_MODULES + C7Reject` | KILLED | |
| `ACCEPT_MODULES` empty | KILLED | by bundle membership, not by `test_six_accepted` |
| `APPLY_AFTER` never-match | KILLED | |
| `LEAK` never-match | KILLED | arm-count pin |
| `FORBIDDEN` drop `GHC.Stg` | KILLED | |
| `CMM_FORBIDDEN` drop `Cmm.Reg` | KILLED | |
| `DENY_REQUIRED` empty | KILLED | |
| `MODULES` drop `C7Reject` | KILLED | |
| `NEEDLES` empty | KILLED | |
| `DUMP_HEADERS` drop adapter header | KILLED | |
| `DIGEST_PREFIX=0` | KILLED | |
| `_KIND_LINE` never-match | KILLED | |
| **`ALLOW_FOREIGN + strlen`** | **SURVIVED** | fail-OPEN |
| **`ALLOWED_GHC_MODULES + GHC.Stg`** | **SURVIVED** | fail-OPEN |
| **`SCAN_SUFFIX` drop `.py`** | **SURVIVED** | fail-OPEN |
| **`ABSPATH {2,} → {99,}`** | **SURVIVED** | fail-OPEN |
| `ALLOW_FOREIGN + stg_unpackClosurezh` | SURVIVED | **not** fail-open: `DENY_FOREIGN` is checked first |
| dummy extra `CMM_FORBIDDEN` token | SURVIVED | **not** fail-open: list not emptied |

**Bound: 35 fail-open attempts on 71 constants (11 files). 4 real
fail-OPEN survivors.**

### Fail-open survivors (holes)

1. **`refuse.ALLOW_FOREIGN`.** Empty means unclassified foreign is
   refused. Adding `"strlen"` (a label the suite *does* observe in a
   real dump) SURVIVED the four suites. `test_real_compiler_ffi_label_is_seen`
   only checks `foreign_heads` *sees* `strlen`, not that classify
   REFUSES it. A `strlen` foreign call is therefore admit-able by
   growing the allowlist with no test death.

2. **`boundary.ALLOWED_GHC_MODULES`.** Empty is the policy ("no GHC
   internals"). Adding `"GHC.Stg"` SURVIVED. Internal-import tests
   inject `GHC.Exts.Heap` etc., not `GHC.Stg`, and they do not pin
   `ALLOWED_GHC_MODULES == frozenset()`. The allowlist can grow.

3. **`boundary.SCAN_SUFFIX` drop `.py`.** Cmm/GHC *needle* scan skips
   Python. Tests inject `.hs` / `.txt` / `.refuse`. A `.py` file
   carrying `Cmm.Reg` would not be seen. (`ghc_module_hits` uses
   `HS_SUFFIX`, so Haskell allowlist scanning is a different list.)

4. **`bundle.ABSPATH` `{2,} → {99,}`.** Absolute-path leak detector
   now requires 99 slash-groups. SURVIVED. Relative-looking and short
   absolute paths that the `{2,}` arm was meant to catch get through.

---

## Class 2 — pinned only from another package

**Population:** the constants that this sweep *did* kill (they are
pinned). For each, which suite died first (adapter → identity →
sentinel → jstg).

| constant | defined in | first red suite |
|---|---|---|
| `ALLOW_FORMS`, `DENY_FORMS`, `DENY_FOREIGN`, `ACCEPT_MODULES`, `APPLY_AFTER`, `LEAK`, `LEAKY` | adapter / jstg | **adapter** (own or co-located) |
| `FORBIDDEN`, `CMM_FORBIDDEN`, `DENY_REQUIRED` | identity | **identity** (own) |
| `NEEDLES`, `DUMP_HEADERS` | sentinel | **sentinel** (own) |
| `STATUS_ARITY`, `RECORD_ARITY`, `KNOWN_HEADERS`, `REQUIRE_KEYS`, features, validate regexes, `DIGEST_PREFIX`, `_KIND_LINE` | jstg | **jstg** (own) |

`ALLOW_FORMS` (the example) is now pinned from `adapter/test_refuse.py`
as well as `jstg/test_spec_coverage.py`. Adding `(##)` dies in the
adapter suite alone.

**Bound: 27 KILLED pins inspected. 0 sibling-only.** The example
instance is repaired. The four SURVIVED constants above are not pinned
from *any* package.

---

## Class 3 — detector matching a literal name

**Population:** 14 test modules contain identifier-string comparisons
(216 line hits if every `"ACCEPT"` counts). The *class* is a detector
that decides a language construct exists by matching an identifier,
decorator, or call *name*.

That class lives in **3 modules**:

| module | names matched | remaining evasion (stated in-tree) |
|---|---|---|
| `test_single_model.py` | `dataclass`, `dataclasses`, `__slots__`, `make_dataclass`, `namedtuple`, `NamedTuple`, `parse` | renamed fields; a second entry point not called `parse` |
| `test_schema.py` | `dataclass`, `parse` | same |
| `test_cli.py` | `_read_bundle`, `read_bytes`/`read_text`, `cmd_canonicalize`/`cmd_hash`/… | a new reader helper with a new name |

No further *undocumented* identifier detector was found. The sequence
(name → qualified → alias → assignment) has been walked for
dataclass/parse; `test_a_second_ENTRY_POINT_is_caught_however_it_is_bound`
closes binding *form* for the name `parse` only.

**Bound: 3 of 3 identifier-detectors in `patches/ghc/**/test_*.py`.**
A new `read_doc` entry point still evades, as the test's own bound
says.

---

## Class 4 — glob at a fixed directory depth

**Population:** 15 `glob(` occurrences under `patches/ghc/` tests
(one is a comment). **14 live.**

| pattern | n | class? |
|---|---:|---|
| `DUMPS.glob("*-stg.txt")` / `CORPUS.glob("*.hs")` | 12 | no — filename glob in a known leaf directory |
| `HERE.glob("*.py")` (`MODULES=`) | 1 | **yes** — depth 0 of `jstg/` |
| `HERE.parents[0].glob("*/*.py")` | 1 | **yes — still live** |
| `root.rglob("*.py")` | 1 | the repair (not this class) |

`test_a_second_ENTRY_POINT_is_caught_however_it_is_bound` still walks
`patches/ghc/*/*.py` (exactly one `*/`). A `parse` binder in
`patches/ghc/legacy_model.py` (one above) or
`patches/ghc/jstg/legacy/model.py` (one below) is invisible to **this**
test. The sibling document-shape scan was switched to `rglob`; this
one was not.

**Bound: 2 of 14 live globs are directory-depth. 1 of those 2 is still
the defect.** `MODULES = HERE.glob("*.py")` is depth 0 on purpose for
the jstg package list; a module in a jstg subdirectory would also be
missed there.

---

## Class 5 — assertion only inside a possibly-empty collection

**Population:** 67 `for` loops in `patches/ghc/**/test_*.py`. **18**
have asserts only inside the loop (no sibling assert in the function).

Of those 18, most iterate a **source literal** (`("pretty","hash")`,
`("ccall","prim")`, `ACCEPT_MODULES` is computed but emptying it is
KILLED by a sibling). The class is a *computed* collection that can be
empty.

| test | collection | empty-safe? |
|---|---|---|
| `test_non_corpus_qualified_name_is_not_an_edge` | `edges.items()` | **no control** — confirmed instance |
| `test_six_accepted` | `refuse.ACCEPT_MODULES` | vacuous if empty; **sibling** `test_every_membership_predicate_is_individually_asserted` kills empty |
| `test_no_binary_serialiser_is_imported` | `MODULES` from `glob("*.py")` | no non-emptiness assert in *this* function |
| `test_leak_detects_every_arm_it_claims_to` | literal token tuple | not empty |
| remaining 14 | literals or `ast.walk` of a parsed module | walk of a real file is non-empty in practice; literals are not the class |

**Bound: 18/67 loops inspected. 1 confirmed hole (`edges.items()`). 1
vacuous-if-empty (`test_six_accepted`) covered by a sibling. 1 glob-
derived `MODULES` without a local control.**

Mutating `module_edges` to `{}` was not re-run here; review 871 M5
already measured it SURVIVED.

---

## Ranked holes (fail-open only)

1. `ALLOW_FOREIGN + "strlen"` — unclassified foreign becomes allowed.
2. `ALLOWED_GHC_MODULES + "GHC.Stg"` — GHC-internal allowlist can grow.
3. `ABSPATH {2,} → {99,}` — short absolute paths stop counting as leaks.
4. `SCAN_SUFFIX` drop `.py` — Python files drop out of the Cmm/GHC needle scan.
5. Class 4: `glob("*/*.py")` still used for the `parse`-binder scan.
6. Class 5: `test_non_corpus_qualified_name_is_not_an_edge` still empty-safe.

No test edit is proposed. The operator decides.
