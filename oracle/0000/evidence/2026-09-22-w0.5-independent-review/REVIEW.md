# W0.5 "primop table" — independent adversarial review

- **Branch:** `agent/grok/w0.5-primop-table`
- **Tip:** `1f223213608aa1f2483659e721455afdb00684f0`
- **Base:** `5e73923e61de0ec219576479d883d4231214818e`
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.5-primop-table`
- **Shape:** one commit, 18 files, 9063 insertions, 0 deletions, all additive.
- **Reviewer prefix:** P5. Read-only; no repository tree was modified (verified
  by `git status --porcelain` after every execution step).

---

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS.**

Must precede integration:

1. **P5-1 (HIGH), at least in its minimal form** — the generator silently drops
   two macro-generated primop families and checks in two rows whose operand/result
   reps are corrupt. Minimal form = fail closed on an unrecognised top-level
   directive, repair the two rows, and record the gap in `PIN.json`/`README.md`.
   Full family generation may follow in W0.8 / W1.13 / W1.14.
2. **P5-2 (HIGH)** — the branch's only gate is reachable from no Makefile target,
   therefore not from `check`. Either W0.3 adds `check-primops` in the same
   integration wave, or the governor records the owed target in a tracked place
   before the slice lands. A gate nobody runs is the class this project has
   already been burned by twice (`tests/foundation/test_gate_covers_all_suites.py`
   docstring, finding H2).
3. **P5-9 (integration mechanics, not a defect)** — `make validate` **and**
   `make foundation-tests` are red on this branch (18 `manifest missing file` +
   `manifest file_count mismatch`; `test_manifest.test_handoff_validate_passes`
   FAIL). Both are `check` prerequisites. Expected under ADR 0014 rule 6; the
   governor must refresh hashes in the integration commit and re-run both.

May follow integration: P5-3, P5-4, P5-5, P5-6, P5-7, P5-8.

The branch is not clean, but it is honest: `primops/README.md:47-50` and the
generated skeleton header both state plainly that `Admission`/`Primops.java` are
**not** wired and that the skeletons are in no gate. No claim of wiring that does
not exist was found.

### What is genuinely good (stated so the follow-ups are read in proportion)

- **Provenance is real, not asserted.** `primops/vendor/primops.txt.pp` hashes to
  `8ef00edb…ce79a`, byte-identical to
  `.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp`; `PIN.json` `rev`
  `2c2ebfa8a18a017f023d3681efc98e6731281abd` matches `flake.nix:8` and
  `sources/manifest.json` `ghc-src`. FACT, VERIFIED-BY-EXECUTION.
- **Byte-identical regeneration holds.** Two independent runs into scratch dirs,
  then `diff -r` against the committed tree: identical, both directions.
  VERIFIED-BY-EXECUTION.
- **The 240-row mapping is correct, and I verified it independently** — not by
  rerunning the branch's own gate, but by parsing
  `docs/research/review-2026-09-21/xref-table.md` (produced by a different review
  by reflection over the compiled `Primops.SPECS`) and comparing name sets,
  implementation arities and GHC arities against both
  `primops/implemented-specs.tsv` and `primops/generated/table.jsonl`:
  **240/240 names, 0 arity disagreements, 0 result-count disagreements, 0 absent.**
  FACT, VERIFIED-BY-EXECUTION.
- **Effect classification is faithful.** Table: 361 `NoEffect`, 165
  `ReadWriteEffect`, 52 `CanFail`, 7 `ThrowsException`. Reconciled line-by-line
  against the source: the 52 and the 7 match the attribute lines exactly; 165
  matches 167 raw `effect = ReadWriteEffect` matches minus the two that sit inside
  `--` comments (`primops.txt.pp:172`, `:1595`); the remainder inherit
  `NoEffect` from the single `defaults` block at `primops.txt.pp:138-139`.
- **The CPP question is moot on this pin, and I checked rather than assumed.**
  The pinned file has no `#if`/`#ifdef`/`#else` at all — only four `#define`
  vector-type macros (`primops.txt.pp:4099,4110,4118,4123`). So no
  `WORD_SIZE_IN_BITS` assumption was needed and none was made. (The parser's
  blanket "skip any line starting with `#`" would mis-handle a future `#if`
  silently; folded into P5-1's fix.)
- **The generated Java compiles** under the project's exact flags
  (`javac --release 25 -Xlint:all -Werror`, rc=0). Internal names are unique
  across all 585 rows, so the `BY_INTERNAL` map loses nothing. My prior worry
  that a 345-entry `<clinit>` might breach the 64 KiB method limit is
  **retracted** — it compiles, `RefusingPrimopTable.class` is 37849 bytes.
- **D5 is transcribed faithfully.** `primops/target_defined.json` carries the 11
  measured edge rows of `02-admission-primops.md` PR-8 verbatim in substance,
  over 12 distinct primop names, and the generator refuses to run if the edge-row
  count is not 11 (`generate_primops.py:482-483`).

---

## Findings

### P5-1 — CHECKED-IN TABLE DROPS TWO PRIMOP FAMILIES AND CORRUPTS TWO ROWS

- **Severity:** HIGH
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `scripts/generate_primops.py:461`;
  `primops/generated/table.jsonl` rows 390 and 425;
  `primops/vendor/primops.txt.pp:2097`, `:2417`

The pinned `primops.txt.pp` contains three bare top-level directives that
`genprimopcode` acts on. Two of them expand into whole primop families:

```
primops.txt.pp:2097    bytearray_access_ops
primops.txt.pp:2098    -- This generates a whole bunch of primops;
primops.txt.pp:2099    -- see utils/genprimopcode/AccessOps.hs

primops.txt.pp:2417    addr_access_ops
primops.txt.pp:4488    thats_all_folks
```

The parser recognises `section`, `defaults`, `primtype` and `primop`, and falls
through to `i += 1` for everything else:

```python
        if re.match(r"^primop\s+\S+", stripped):
            ...
            i = j
            continue
        i += 1
    return rows
```

Two consequences, both verified:

**(a) The two rows that precede a directive are corrupt.** A directive line is
not a block terminator, so it is swallowed into the preceding `primop` body and
lands in `type_sig` and in `result_reps`:

| row | name | `result_reps` in `table.jsonl` | correct |
|---|---|---|---|
| 390 | `getSizeofMutableByteArray#` | `["(# State# s, Int# #) bytearray_access_ops"]` | `["State# s","Int#"]` |
| 425 | `leAddr#` | `["Int# addr_access_ops"]` | `["Int#"]` |

Row 390 therefore also reports **1** result where GHC has **2**.

**(b) 180 primops are absent from the table.** From
`.cache/ghc-native/src/utils/genprimopcode/AccessOps.hs`: `elementTypes` has 16
entries (8 named plus Int/Word at each of 8, 16, 32, 64);
`unalignedElementTypes` drops `Int8` and `Word8`, leaving 14. Each family is
index + unaligned-index + read + unaligned-read + write + unaligned-write, i.e.
16+14 = 30 per verb, and there are three verbs, so 30 × 3 = 90 per family;
90 + 90 = 180 across `byteArrayAccessOps` and `addrAccessOps`. The true
declaration surface of the pin is therefore 585 + 180 = 765, not 585. Absent
names include every `indexWord8ArrayAsInt32#`, `readWord64Array#`,
`writeDoubleOffAddr#`, `indexWord8OffAddrAsFloat#` and so on.

**Failure scenario.** W1.13 ("ByteArray# — all widths, endianness, copy/compare/
resize/shrink") and W1.14 ("Addr#, NativeSegment, StablePtr, StableName") are
specified in the wave plan to build on this table. They will find that *none* of
their primops have a row. The mapping gate cannot warn them, because it only
checks that the 240 names `Primops.java` implements today are present — and
`Primops.java` implements zero array or address operations (`grep 'Array#'
primops/implemented-names.txt` → 0 hits). Meanwhile the two corrupt rows deliver
wrong operand/result reps to exactly the consumer that PR-3/PR-7 want to build:
an `Admission` rule comparing lanes against `result_reps` would accept a
one-result `getSizeofMutableByteArray#`.

This is not CRITICAL only because nothing reads the table yet (P5-2's other half).

**Suggested fix.**
1. Make the parser **fail closed** on any top-level token it does not recognise,
   with `thats_all_folks` as the sole named exception. This is the structural
   fix: the same blindness would swallow a future `#if` branch.
2. Port `AccessOps.hs`'s element table and emit the 180 rows, or — if that is
   W1.13/W1.14's job — emit them as explicitly-marked placeholder rows and record
   the gap in `PIN.json` (`expected_generated_family_rows`) and `README.md`.
3. Repair rows 390 and 425.

**Tests.** (i) negative: a synthetic source containing `foo_access_ops` makes
`generate_primops.py` exit non-zero; (ii) negative: a synthetic `#if`/`#endif`
block does likewise; (iii) positive: `getSizeofMutableByteArray#` has
`result_reps == ["State# s","Int#"]` and `leAddr#` has `["Int#"]`;
(iv) positive (with the port): `indexWord8ArrayAsInt32#` and
`writeWord64OffAddr#` are rows with the arities `AccessOps.hs` gives them.

---

### P5-2 — THE BRANCH'S ONLY GATE IS REACHABLE FROM NO MAKEFILE TARGET

- **Severity:** HIGH
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `Makefile:106` (unchanged by this branch); `primops/README.md:26-32`;
  `tests/primops/test_primop_table.py`; `scripts/check_primops.py`

`git diff --stat 5e73923e..1f223213 -- Makefile` is empty. The `check`
prerequisite list at `Makefile:106` names no primops target, and a repo-wide
search finds **no** reference to `check_primops`, `generate_primops`,
`primops/generated` or `RefusingPrimop` from `Makefile`, `nix/`, `flake.nix`,
`jvm/` or any other `tests/` suite. The README offers a hand-typed command:

```bash
export TMPDIR=/tmp/jvm-ghc-primops   # must be outside the worktree
python3 scripts/check_primops.py
```

Not touching the `Makefile` is **correct** — it is a single-owner file held by
W0.3 (ADR 0014 §7). The defect is that nothing in the branch, and nothing I can
find in the tracked tree, records the target W0.3 owes. The coordination note in
`jvm-ghc-gates/coord/REVIEW-QUEUE.md:6` says `module gate: unittest tests.primops
= OK`, but that file is outside the repository and is not a gate.

**Failure scenario.** The slice integrates, W0.3 lands without a `check-primops`
unit, and `make check` stays green while the table silently drifts from
`Primops.java` — which is the one property this WP exists to hold. The existing
`test_gate_covers_all_suites.py` cannot catch it: its assertions cover only
`patches/ghc/*/` and `backend/` (verified by reading; its own docstring says the
wider claim "was narrowed to what the assertions actually hold").

**Suggested fix.** W0.3 adds, in its `gate-*` composition:
`check-primops: @$(PYTHON) -m unittest discover -s tests/primops -t . -v`, and
`check`/`CHECKS` gain it. Until then the governor records the owed target in a
tracked file (the goal record or `docs/research/OPERATOR-DECISIONS-2026-09-22.md`).

**Test.** Extend `tests/foundation/test_gate_covers_all_suites.py` with a
`tests/primops/` direction (same shape as `_backend_test_files`), so the next
suite added there cannot escape the gate either.

---

### P5-3 — A TEST ASSERTS THE OPPOSITE OF ITS NAME

- **Severity:** MEDIUM
- **Confidence:** VERIFIED-BY-EXECUTION
- **File:** `tests/primops/test_primop_table.py:47-71`

```python
    def test_fail_closed_without_pin(self) -> None:
        with tempfile.TemporaryDirectory(prefix="primops-nopin-", dir="/tmp") as td:
            ...
            bad = Path(td) / "bad.txt.pp"
            bad.write_text("-- not the pin\n", encoding="utf-8")
            env["PRIMOPS_TXT"] = str(bad)
            proc = subprocess.run(
                [sys.executable, str(CHECK), "--mapping-only"], ...)
            self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
```

The test is named for fail-closed behaviour and asserts `returncode == 0`, i.e.
that the gate **passes**. `--mapping-only` returns at `check_primops.py:137-138`
before `check_regen` ever calls `resolve_source`, so no source resolution
happens at all. Its own in-body comments admit this ("Still finds vendor — so
override by running resolve logic: expect vendor to satisfy"). Three of its five
comment lines describe an approach that was abandoned.

The property *is* covered, by `test_wrong_hash_rejected_when_only_source`, which
monkeypatches `gen.candidate_sources` and asserts `SystemExit` — I watched it
fire, printing the real fail-closed diagnostic. So nothing is hidden today; what
is wrong is a test method whose name will be read as coverage it does not give.

**Suggested fix.** Delete it, or rewrite it to stage a temp root (scripts +
`PIN.json` + `implemented-*` copies, no `vendor/`, no `.cache`) and assert the
full gate exits non-zero with `pinned primops.txt.pp not found` on stderr.

---

### P5-4 — `PIN.json` IS A SECOND, UNGATED SOURCE-PIN REGISTRY

- **Severity:** MEDIUM
- **Confidence:** CONFIRMED-BY-READING (plus a grep executed)
- **Files:** `primops/PIN.json:8-10`; `scripts/verify_sources.py`;
  `scripts/check_primops.py`

`PIN.json` restates `ref`, `rev` and the origin of `ghc-src`, which
`sources/manifest.json` already owns and `make source-verify`
(`scripts/verify_sources.py --require-hashes`) already checks. Nothing ties them:
`grep -n primops scripts/verify_sources.py scripts/validate_handoff.py` returns
nothing, and `check_primops.py` never reads `sources/manifest.json`.

**Failure scenario.** The GHC pin is bumped in `flake.nix` and
`sources/manifest.json`. `make source-verify` passes (it validates the new pin).
`check_primops.py` passes too — it resolves `primops/vendor/primops.txt.pp`,
whose hash still equals the stale `PIN.json` `sha256`. The table, the stubs and
the 240-name mapping now describe a compiler the project no longer uses, and
every gate is green. Note that `resolve_source` prefers `.cache` over `vendor`,
so on a machine with the new GHC realised the generator would produce a
*different* table and the regeneration check would go red with a confusing
"byte mismatch" — the diagnosis would point at the generator, not the pin.

**Suggested fix.** In `check_primops.py`, read `sources/manifest.json`, find
`ghc-src`, and `die` unless `pin["rev"] == source["rev"]` and the origins match.
**Test:** a temp `sources/manifest.json` with a different `rev` makes the gate
exit non-zero.

---

### P5-5 — `can_fail_warning` IS PARSED AND THEN DISCARDED

- **Severity:** MEDIUM
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `scripts/generate_primops.py:290-292`, `:451`;
  `primops/generated/table.jsonl`

`can_fail` is derived as `effect == "CanFail"` only:

```python
                    can_fail=(effect == "CanFail"),
```

That is faithful to GHC's `primOpEffect`, but GHC carries a *second* attribute
for the ops that can fail yet are classified `ReadWriteEffect` — 71
`can_fail_warning` occurrences in the pinned file. `readArray#`, `writeArray#`,
`shrinkMutableByteArray#`, `resizeMutableByteArray#` and the whole (absent, see
P5-1) access-op family carry `can_fail_warning = YesWarnCanFail`, and the table
reports `can_fail=false` for each. The regex at `generate_primops.py:290-292`
already matches the key; the value is thrown away because `PrimopRow` has no
field for it.

**Failure scenario.** A Goal 0024 family WP reads the `can_fail` column to decide
whether a primop needs a bounds check before an `aaload`, sees `false` for
`readArray#`, and emits an unchecked access — a silent out-of-bounds read where
GHC explicitly warns the op can fail. The wave plan's D3 names "operand and
result reps in `Spec`" as the thing this table feeds, so this column will be read.

**Suggested fix.** Add a `can_fail_warning` field to `PrimopRow` and both output
formats; regenerate. **Test:** assert `readArray#` and `writeArray#` carry
`can_fail_warning == "YesWarnCanFail"` while `can_fail` stays `false`, so the two
notions cannot be collapsed again.

---

### P5-6 — "FAILING TEST SKELETONS" IS ONE BLANKET `self.fail()` WITH NO PASSING STATE

- **Severity:** MEDIUM
- **Confidence:** VERIFIED-BY-EXECUTION
- **File:** `primops/generated/test-skeletons/test_unimplemented_primop_skeletons.py:358-374`

```python
class UnimplementedPrimopSkeletons(unittest.TestCase):
    def test_count(self) -> None:
        self.assertEqual(len(UNIMPLEMENTED), 342)

    def test_each_still_unimplemented(self) -> None:
        # Placeholder: replace with conformance runner cases per family.
        remaining = list(UNIMPLEMENTED)
        self.assertTrue(remaining, 'skeleton list unexpectedly empty')
        self.fail(
            f'{len(remaining)} primops still lack differential evidence; '
            'see primops/generated/doc-rows.md'
        )
```

342 names produce **two** test methods, not 342 skeletons, and the second is an
unconditional failure carrying no per-name information — it reads identically
when 341 of the 342 have landed. It also has no green state in either direction:
when the last primop is implemented the list regenerates empty and
`assertTrue(remaining, ...)` fails instead. This is the preamble's "case counts
are distinct behaviours, not loop-padded", inverted.

It hides nothing **today** — it is run by no gate, and its own header says
"Not wired into make check yet", which is the honest thing to have written. But
the wave plan's deliverable "failing test skeletons" is met in name only.

**Suggested fix.** Emit one `def test_<sanitised_name>` per primop (or a
`subTest` per name with per-name failure), and make the all-implemented state
pass. Keep it behind a non-`check` target until W0.6's conformance runner owns
the corpus; at that point the xfail bookkeeping must report a *passing* xfail
loudly, per the wave plan's evidence rule (6).

---

### P5-7 — SCOPE CLAIMS IN `README.md` OVERSTATE WHAT THE TABLE COVERS

- **Severity:** LOW
- **Confidence:** VERIFIED-BY-EXECUTION
- **File:** `primops/README.md:4`

> Single source of truth for the GHC 9.14 primop surface on GHC-JVM.

Measured against the pinned file, the table omits: the 180 access ops (P5-1); the
36 `primtype` declarations, which are skipped with no separate table and so carry
no RuntimeRep/levity record anywhere; the 6 `pseudoop` declarations
(`nullAddr#` `:2390`, `realWorld#` `:3965`, `void#` `:3971`, `proxy#` `:3986`,
`seq` `:3991`, `coerce` `:4064`); and the expansion of the 30 vector template
rows, which are stored once each with `vector = ALL_VECTOR_TYPES` rather than
expanded to their per-type names. Row counts by category in the table:
`GenPrimOp` 501, `Compare` 84.

Also mildly misleading: `table.meta.json` reports `target_defined_count: 12`
while `README.md:13` says "11 edge rows". Both are true — 11 D5 edges over 12
distinct primop names — but nothing says so.

**Suggested fix.** Replace the sentence with the exact scope ("585 `primop`
declarations of the pinned file; vector rows unexpanded; `primtype`, `pseudoop`,
`bytearray_access_ops` and `addr_access_ops` not covered"), and label the meta
counter `target_defined_names`.

---

### P5-8 — THE WP WIDENED ITS OWN FILE ALLOWLIST

- **Severity:** LOW
- **Confidence:** CONFIRMED-BY-READING

The wave plan (§7, W0.5) scopes the WP to "new `primops/`". The branch also adds
`scripts/generate_primops.py`, `scripts/check_primops.py`, `tests/primops/__init__.py`
and `tests/primops/test_primop_table.py`. W0.3 owns "`scripts/` build parts"; these
are new non-build files and edit nothing W0.3 holds, so there is no collision in
practice, and the branch correctly left `Makefile`, `Primops.java` and
`Admission.java` alone. Recorded so the governor can confirm the widening rather
than discover it at merge.

---

### P5-9 — `validate` AND `foundation-tests` ARE RED ON THE BRANCH (INTEGRATION MECHANICS)

- **Severity:** LOW (expected; not a branch defect)
- **Confidence:** VERIFIED-BY-EXECUTION
- **Files:** `MANIFEST.json` (base version, correctly untouched);
  `tests/foundation/test_manifest.py`

`python3 scripts/validate_handoff.py` exits 1 with 18 `manifest missing file`
lines (every added file) plus `manifest file_count mismatch`. The full
`tests/foundation` suite turns that into a red unit test:

```
150:test_handoff_validate_passes (test_manifest.ManifestContractTests.test_handoff_validate_passes) ... FAIL
```

This is the designed consequence of ADR 0014 rule 6 — WP branches never commit
`MANIFEST.json`/`SHA256SUMS`. Named here only so the integration commit's hash
refresh is not forgotten: `check` depends on both `validate` and
`foundation-tests`, so **two** `check` units are red until it happens.

The same suite also fails `test_supervisor.test_sigterm_handler_pattern_reaps_child`
(`tests/foundation/test_supervisor.py:152`, `AssertionError: -15 != 143` — a host
SIGTERM exit-code convention, `Popen.wait()` returning `-15` rather than `143`).
That one is **not** caused by this branch: the diff is entirely additive under
`primops/`, `scripts/generate_primops.py`, `scripts/check_primops.py` and
`tests/primops/`, none of which `test_supervisor.py` imports or reads.
CONFIRMED-BY-READING. The governor should nevertheless confirm it is red on
`master` too before attributing it anywhere.

---

## ALWAYS-CHECK results

| # | Check | Result | Evidence |
|---|---|---|---|
| a | Author **and** committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** | `git log --format` on the single commit; grep for `Co-authored-by`/`cursoragent`/`generated by` in the message: no hits |
| b | No touch of `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, `NORMATIVE_DOCS` | **PASS** | diff touches only `primops/`, `scripts/`, `tests/primops/` |
| c | SPDX on every new `.java`/`.py`/`.hs`/`.sh`; SPDX comment on new `.md` | **PASS** | all 4 new `.py`, both generated `.java`, both new `.md` carry it; `tests.foundation.test_spdx_headers` 4 tests OK |
| d | Every new test module run by a Makefile target reachable from `check`; no silent skip | **FAIL** | P5-2. `tests/primops/` and the generated skeleton are named by no target. No test skips green — they simply never run |
| e | No test hooks in production classes; case counts are distinct behaviours | **PARTIAL** | no production file touched (PASS); the 342-name skeleton collapses to two methods (P5-6) |
| f | Commits small, coherent, buildable, one concern | **PASS** | one additive commit; `make jvm` unaffected (it globs `jvm/*/src` only); `validate` and `foundation-tests` red for stale manifest hashes only (P5-9) |
| g | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **N/A (PASS)** | no `jvm/` path in the diff; rule in `tests/goal0005/test_order.py:101` does not apply |
| h | No absolute machine paths or secrets in committed evidence | **PASS** | grep for `/Users/` and `/nix/store` across all 18 added files: no hits |
| i | WP stayed inside its allowlist and did no other WP's work | **PARTIAL** | did not touch `Makefile`, `Primops.java`, `Admission.java`, `Fiber.java`; widened scope to `scripts/` + `tests/primops/` (P5-8) |

---

## Tests run

All from the branch worktree, `TMPDIR` outside the tree under test, each under a
timeout. No Nix or GHC build, no `make check`/`ready`/`clean`.

| # | Command | Result |
|---|---|---|
| 1 | `python3 -m unittest discover -s tests/primops -t . -v` | 5 tests, **OK** |
| 2 | `python3 scripts/generate_primops.py --check-only --out <scratch/g1>` then `…/g2`; `diff -r g1 g2`; `diff -r g1 primops/generated` | 585 rows both runs; **both diffs empty**; `git status --porcelain` empty afterwards |
| 3 | `javac --release 25 -Xlint:all -Werror -d <scratch> primops/generated/compiler-stubs/RefusingPrimopTable.java primops/generated/rts-stubs/RefusingPrimopRts.java` | rc=0, no warnings |
| 4 | `python3 -m unittest tests.foundation.test_spdx_headers` | 4 tests, **OK** |
| 5 | `python3 -m unittest tests.foundation.test_gate_covers_all_suites tests.foundation.test_java_test_classes_are_gated tests.foundation.test_documented_suite_counts` | 11 tests, **OK** |
| 6 | `python3 -m unittest tests.goal0005.test_ac6_count` (the tracked-Markdown arithmetic gate, which now scans the new `README.md` and `doc-rows.md`) | 7 tests, **OK** |
| 7 | `python3 scripts/validate_handoff.py` | rc=1 — 18 `manifest missing file` + `file_count mismatch` (P5-9) |
| 8 | Reviewer script: parse `docs/research/review-2026-09-21/xref-table.md`, compare against `primops/implemented-specs.tsv` and `primops/generated/table.jsonl` | 240 xref rows, 240 spec rows, **0 name differences, 0 impl-arity differences, 0 GHC-arity differences** |
| 9 | Reviewer script: scan all 585 rows for reps containing directive/attribute text, empty `type_sig`, zero operands, zero results | **2 corrupt rows** (P5-1); no empty sig, no zero-operand row, no zero-result row |
| 10 | `python3 -m unittest discover -s tests/foundation` (whole suite) | **Ran 212 tests in 761.6s — FAILED (failures=2)**: `test_manifest.test_handoff_validate_passes` (branch-caused, = P5-9) and `test_supervisor.test_sigterm_handler_pattern_reaps_child` (`-15 != 143`, host SIGTERM convention, not branch-caused). No other failure, no error, no skip. A second, verbose re-run of the same suite was killed at my 900 s cap (rc=124) and contributed no result — see the reviewer note below |
| 11 | `python3 -m unittest tests.foundation.test_run_spike_gates -v` (run alone because the whole-suite pass showed it creating and deleting a temp branch) | 10 tests, **OK**; its `SPIKE GATE FAILED …` line is its own intentional negative case. Working tree and `HEAD` unchanged afterwards |

### Reviewer note — one stray ref I caused, disclosed rather than removed

`tests/foundation` creates a throwaway branch `agent/grok/t-<hex>` from `HEAD`
and deletes it at the end (the completed run in row 10 did exactly that with
`t-924e348990`). My verbose re-run was killed at the 900 s cap before its
cleanup, so it left:

```
agent/grok/t-8d0638a8dd 1f223213   (no worktree)
```

It points at the W0.5 tip, holds no unique content, and is checked out nowhere.
I did **not** delete it: my mandate for this review is read-only on every
repository tree, and deleting a ref is a git mutation. **Please remove it**
(`git branch -D agent/grok/t-8d0638a8dd`) — it is mine, not the branch's. The
other ten `agent/grok/t-*` refs pre-date this review and are untouched. Working
tree: clean; `HEAD`: `1f223213…`, unchanged, verified after every step.

---

Source-side counts used above, each measured on `primops/vendor/primops.txt.pp`
at the tip: 585 `^primop ` lines, 36 `^primtype`, 6 `^pseudoop`, 43 `^section`,
1 `defaults`, 3 bare directives, 71 `can_fail_warning`, 0 `#if`/`#else`/`#endif`.

---

## Answers to the seven CHECK questions

1. **Provenance.** Input is the pinned GHC source, verified two ways: the
   vendored copy is byte-identical to
   `.cache/ghc-native/src/compiler/GHC/Builtin/primops.txt.pp`, and `PIN.json`'s
   `rev` matches `flake.nix` and `sources/manifest.json`. The committed table
   carries the hash (`generated/SOURCE_SHA256`), and the revision lives in
   `PIN.json`. Generator is deterministic — verified by execution. Gap: no gate
   ties `PIN.json` to `sources/manifest.json` (P5-4).
2. **Correctness.** 585 rows = exactly the `^primop ` lines; 582 distinct names,
   the 3 duplicates being `indexArray#`/`readArray#`/`writeArray#` declared once
   for `Array#`/`MutableArray#` and once as vector templates — handled correctly
   by the mapping gate's non-vector preference. But 585 is **not** the pin's
   primop surface (P5-1), and `primtype`/`pseudoop`/vector expansion are dropped
   with no separate table (P5-7). Spot-checked 25 rows by hand across Int/Word/
   Double/Float/Compare/Array/MutableArray/ByteArray/MutVar/TVar/MVar/thread/
   weak/exception/vector families: operand reps, `State# s` threading, unboxed
   tuple explosion, `Compare` category, `CanFail`, `ThrowsException`,
   `ReadWriteEffect` and `vector` all correct except rows 390 and 425. CPP: no
   conditionals exist on this pin, so no `WORD_SIZE_IN_BITS` assumption was
   required. `fusion`/`llvm_only` do not appear in this pin.
   `work_free`/`cheap`/`code_size`/`commutable`/`fixity`/`strictness` are parsed
   but not emitted — acceptable for the stated field list, worth noting for W0.8.
3. **Mapping.** 240 names map 1:1 by name, arity and result count — independently
   confirmed against the prior review's reflection-derived xref table. **No**
   implemented name is absent; **no** arity or result-count mismatch. `Admission`
   and `Primops` do **not** read the table; the README states this explicitly and
   defers it, which the wave plan's W0.8 ownership of `Primops.java`'s `Spec`
   justifies. No false wiring claim was found.
4. **Generated stubs.** All four artefact kinds present. The stubs are **not**
   compiled by `make jvm` (it globs `jvm/rts/src`, `jvm/compiler/src`,
   `jvm/rts/test` only), so they are never verified in-gate — though they do
   compile cleanly when I compile them by hand, and their packages
   (`ghcjvm.compiler.primops.generated`, `ghcjvm.rts.primops.generated`) collide
   with nothing. The skeletons are excluded from every gate by simply not being
   named — no xfail list exists, so no passing xfail can hide (P5-6 is about
   granularity, not concealment). The 12 D5 target-defined names are marked in a
   dedicated `target_defined` column.
5. **Gate.** `tests/primops` checks: the checked-in table has 585 lines; `PIN.json`
   carries the sha256; the module gate exits 0 and prints `PASS`; and the
   wrong-hash rejection. `scripts/check_primops.py` checks the 240-name mapping
   (names, arity, result count, `implemented` flag both directions) and
   byte-identical regeneration of 8 artefacts. It cannot pass vacuously: an empty
   table dies on the 585 assertion at `check_primops.py:71-72`, and a missing
   source dies fail-closed at `generate_primops.py:97-103` rather than skipping —
   I saw that diagnostic fire. It is **not** wired into `check` (P5-2), and the
   branch records no proposal for W0.3 (P5-2).
6. **Licensing.** `PIN.json` records `"license": "BSD-3-Clause"` and the origin,
   and the vendored file keeps its GHC copyright header. Vendoring GHC source as a
   fixture has precedent (`tests/provenance/fixtures/ghc-src/`). AGENTS.md rule 11
   is satisfied in substance; the entry is not in `sources/manifest.json`, which is
   the project's canonical pin registry (P5-4).
7. **Structure.** Largest new file is the vendored GHC source (4488 lines, not the
   branch's prose); the generator is 828 lines, the gate 147, the largest generated
   artefact 594 lines — all under the ~1000-line guidance. The generator reads
   well: dataclass row, explicit hand-written `->` and unboxed-tuple splitters
   rather than a regex, fail-closed `die` at every unexpected value. No absolute
   paths anywhere in the diff.
