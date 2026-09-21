# W0.6 conformance harness — independent adversarial review

Target: branch `agent/grok/w0.6-conformance`, tip `872af19e`, base `5e73923e`,
worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.6-conformance`.
One commit, nine new files, 1414 insertions, no deletions, no modified files.
Reviewer: read-only, fresh context. All findings are against the committed tip.

**Worktree caveat (FACT).** During this review the worktree acquired uncommitted
modifications to `scripts/conformance_lib.py` (+4 comment lines) and
`tests/conformance/test_harness.py` (+69 lines: three failing-first tests for the
source-only `observes` hole). Those changes are **not in the reviewed tip** and are
not reviewed here. Every quotation and line number below is from `872af19e`;
`git diff --numstat 872af19e -- scripts/run_conformance.py conformance/
scripts/conformance_import_ghc_testsuite.py` is empty, so the runner, the case
layout and the importer I executed are the tip's.

---

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS** — the tip must not be integrated as it stands.

Must precede integration (all small and additive; a delta review should suffice):

1. **C6-1 (HIGH)** — `--capture` must run the admission/`observes` refusal before it
   writes any expected file. Today it freezes expected output for a case its own
   `--validate` refuses.
2. **C6-2 (HIGH)** — the `observes` rule must consult the **output**, not only the
   source text. Today a comment mentioning `IORef` admits `observes = ["sharing"]`
   on a program whose expected output is `42`.
3. **C6-3 (HIGH)** — the importer's "admitted fraction" must be labelled and
   computed honestly, or removed from this commit. It reports **0.8248** on the
   pinned tree from regexes alone, while the recommendation that defines the metric
   says it "will start near zero, which is the point".
4. **C6-4 (MEDIUM)** — `tests/conformance/test_harness.py` runs in no gate. Add the
   target, or commit the documented request to W0.3 (the `Makefile` owner).
5. **C6-5 (MEDIUM)** — `--validate` returns 0 with zero cases. Add a floor.

Follow-ups after integration: C6-6 … C6-15.

**What is right, and worth keeping.** The adapter design is the correct one: the
0005–0007 corpora are **referenced in place**, not moved, copied or symlinked
(C6-a below); `oracle/*/expected` is refused by the capture path and nothing on the
branch writes under `oracle/`; the freeze-before-lowering history property is
intact (`tests/goal0005/test_order.py`: 7 tests, OK, 656 s, run at the tip); the
`observes` rule does block TI-8 and TI-5 as they exist today; and `--census`
reproduces TI-4's clone structure from the real corpora.

---

## Findings

### C6-1 — HIGH — `--capture` does not enforce the refusal, and freezes what `--validate` rejects

`scripts/run_conformance.py:175-217`. `cmd_capture` checks two things — a protected
expected root, and an already-existing target — and then writes. It never calls
`lib.validate_cases` / `lib.refuse_unobservable`, and it never applies the `ARGS`
and `OPTIONS`-pragma admission that `scripts/goal0005_expected.py:150-153` applies
to **every** program before it writes anything.

```python
    for case in cases:
        if protected_expected(case):
            print(
                f"REFUSED: {case.case_id} expected root is protected "
                f"({case.expected_root.relative_to(ROOT)})",
                file=sys.stderr,
            )
            return 1
        case.expected_root.mkdir(parents=True, exist_ok=True)
        for level in case.opt_levels:
            targets.append((case, level, case.expected_path(level)))
```

**Failure scenario.** A Wave 1 subagent adds `conformance/mvar/Foo/` with
`observes = ["sharing"]`, an `ARGS` that is not a 64-bit decimal, and an integer-only
program. `--validate` refuses it. `--capture` writes `Foo-O0.out` and `Foo-O1.out`
and exits 0. Those files are now frozen: every later `--capture` refuses to replace
them, and the AC cites a "sharing" case that cannot observe sharing. The refusal that
this WP exists to provide is enforced only in a mode nobody is obliged to run.

**Confidence: VERIFIED-BY-EXECUTION.** With `capture_bytes` stubbed, a case carrying
`observes=("sharing",)` and `args="not-an-int"` gave
`validate_cases -> ["harness/Bad2: observes ['sharing'] cannot appear in source or
expected output"]` and `cmd_capture -> 0`, having written `Bad2-O0.out`.

**Fix.** At the head of `cmd_capture`: `errors = lib.validate_cases(cases)`; print and
`return 1` if non-empty — before `mkdir`, before any build. **Tests:** capture of an
inadmissible case returns 1 and writes nothing (assert the expected directory is
absent afterwards); capture of an admissible case still writes.

---

### C6-2 — HIGH — `observes` is a grep over the source, not a check of the output

`scripts/conformance_lib.py:297-312`.

```python
def observation_can_appear(kind: str, source: str, output: str, oracle_mode: str, expected_exit: int | None) -> bool:
    if kind not in OBSERVATION_EVIDENCE:
        raise ConformanceError(f"unknown observation {kind!r}")
    spec = OBSERVATION_EVIDENCE[kind]
    if kind == "exception" and oracle_mode == "status" and expected_exit not in (None, 0):
        return True
    if kind == "value":
        return bool(source.strip())
    for pat in spec["source"]:
        if pat.search(source):
            return True

    for pat in spec["output"]:
        if pat.search(output):
            return True
    return False
```

The function returns on the first **source** match and never reaches the output loop.
The wave plan's rule (recommendation f.3) is "refuses a case whose declared
observation cannot appear in **its output**". Four of the eight kinds — `bottom`,
`stack`, `partial`, `lazy` (`conformance_lib.py:85-120`) — carry an empty `output`
tuple, so for them the output is never consulted under any path; `stack` matches any
source containing `stack`, `deep` or `recurs` case-insensitively, i.e. a comment or
the module's own name.

**Failure scenario.** TI-8 recurs one commit later. A case with
`-- we could have used an IORef here but did not`, a body of `entry n = n + 1`, and an
expected output of `42\n` is admitted with `observes = ["sharing"]`. An AC then counts
46 "sharing" cases again.

**Confidence: VERIFIED-BY-EXECUTION.** That exact case (comment-only `IORef`, expected
`42\n`) returned ACCEPTED at the tip. Controls, same run, same code: `laziness/L01Share01`
declaring `sharing` → REFUSED; `stack/S01Deep01`, `stack/S04Lazy05`, `stack/S05Apply01`
declaring `exception` → REFUSED. So the rule does hold against today's corpora and is
defeated only by text an author controls — which is the author the rule exists to bind.

**Fix.** When a kind declares output patterns and expected output exists, require an
output match (source evidence may admit only before capture). Strip comments and string
literals before the source grep. For `bottom`/`stack`/`partial`/`lazy`, define real
output evidence (a printed marker, a non-zero `expected_exit`, a `.status` oracle) or
refuse the kind. **Tests:** the comment-only `IORef` case is refused; a case printing
`evaluated=2` is accepted; a `stack` case named `Deep` whose output is one integer is
refused. (The working tree already carries three such failing-first tests; they are not
in the tip and the fix is not in the tip.)

---

### C6-3 — HIGH — the "admitted fraction" is a regex sketch reporting 0.8248, and nothing runs

`scripts/conformance_import_ghc_testsuite.py:82-130`. `classify` decides admission from
seven refusal regexes and four "admit hint" regexes over the file text; `report` divides.

```python
def report(cases: list[UpstreamCase]) -> dict[str, object]:
    total = len(cases)
    admitted = sum(1 for c in cases if c.admitted)
    fraction = (admitted / total) if total else 0.0
```

**FACT (executed against the pinned tree `$GHC_JVM_SRC`):**
`admitted_fraction=0.8248 admitted=193 total=234 refused=41`, being 49 of 54 for
`primops/should_run` and 144 of 180 for `codeGen/should_run`; 49 + 144 = 193.

**Why it matters.** `docs/research/review-2026-09-21/07-pipeline-test-integrity.md`
line 715 defines the metric: "Track the *admitted fraction* as the headline conformance
number; it will start near zero, which is the point — it is a number that cannot be
satisfied by cloning." This implementation inverts it. Nothing compiles, nothing runs,
nothing is compared with native GHC, and the project's real `Admission` is not consulted;
the numerator is "matched some regexes", so the number is satisfied by *text*, which is
easier to fabricate than cloning. Published as-is it reads as "82% of GHC's primop and
codeGen should_run suites are in reach", against a frontend whose corpus is the Goal 0005
strict `Int#` subset.

Secondary honesty defects in the same computation, all FACT, measured at the tip:

- Denominator is `*.hs` files (234), not tests. `all.T` declares 53 + 174 = 227. Nine
  stems in the two directories are not test names (helpers and one generator), and
  `CmmSwitchTestGen` — a *generator*, not a test — is admitted.
- The four subdirectories of `codeGen/should_run` are never scanned (`scan` globs `*.hs`
  at one level).
- 39 + 123 = 162 of the admitted cases have an upstream `.stdout`; the importer reads
  none of them, and has no answer for GHC-specific normalisation.
- Two admitted tests carry `extra_run_opts` in `all.T`; `emit_stubs` hardcodes
  `args = "0"` for every stub, so those two would run with the wrong arguments and every
  other stub would be handed an argument upstream never passes. `stdin` is ignored.
- `GHC_REV_DEFAULT` (line 36) is a hardcoded revision, overridable by the unvalidated
  environment variable `GHC_SRC_REV` (line 129), and is written into each stub's
  `imported =` provenance without being checked against the flake pin or the file's hash.
- `emit_stubs` writes stubs with no `source_dir` and no `.hs`, so `--validate` refuses
  every one of them with "no .hs sources": `--emit conformance/` produces a tree the
  runner cannot accept.

**Confidence: VERIFIED-BY-EXECUTION** (the fraction, the counts, the `.stdout` and
`extra_run_opts` tallies, the stem/all.T comparison); **CONFIRMED-BY-READING** (stubs,
rev handling).

**Fix.** Either (a) rename the field to `text_screen_fraction`, state in the docstring and
in every printed line that it is not a conformance number and that no test was executed,
and record the denominator as all.T entries; or (b) do it properly: parse `all.T`, run
admission through the project's `Admission`, and define
`admitted_fraction = (admitted AND differentially passing) / all imported tests`, with a
refused test never counted as passing. **Tests:** a fixture where a pattern-admitted test
fails differentially must lower the fraction; a fixture with a helper module and a
subdirectory must not change the denominator by counting helpers.

---

### C6-4 — MEDIUM — the new test module runs in no gate

`tests/conformance/test_harness.py` (275 lines, 16 tests) is reachable from no Makefile
target. `Makefile:106` (`check:`) lists `… jstg2-tests goal0000-tests goal0005-tests …
goal0011-tests e2e`; discovery is per directory (`-s tests/foundation`, `-s tests/goal0005`,
…), so `tests/conformance` is never discovered. The branch adds no target — correctly, since
W0.3 owns the `Makefile` — but it also commits no documented request: the nine files contain
no Markdown and the commit message does not mention a gate. Wave plan §4 evidence rule 5:
"every new test class or test module is run by a gate reachable from `check`".

**Failure scenario.** The harness rots silently; the next WP to touch
`conformance_lib.py` breaks the refusal and no gate notices.

**Confidence: CONFIRMED-BY-READING** (`grep -n conformance Makefile` → no hit).

**Fix.** Commit the W0.3 request (a short note under `docs/` or in the commit message)
naming the exact target: `conformance-tests: python3 -m unittest discover -s tests/conformance -t .`
plus `run_conformance.py --validate` over all features, and add `conformance-tests` to `CHECKS`.

---

### C6-5 — MEDIUM — `--validate` is green on zero cases

`scripts/run_conformance.py:149-157`.

```python
def cmd_validate(cases: list[lib.Case]) -> int:
    errors = lib.validate_cases(cases)
    for err in errors:
        print(err, file=sys.stderr)
    if errors:
        print(f"REFUSED: {len(errors)} case(s)", file=sys.stderr)
        return 1
    print(f"validated {len(cases)} cases")
    return 0
```

**Confidence: VERIFIED-BY-EXECUTION.** `--validate --features nosuchfeature` →
`validated 0 cases`, rc 0. `--validate --features harness --shard 4/4` → `validated 0
cases`, rc 0. `--validate` against a tree holding an empty `conformance/` and no
`adapters.toml` → `validated 0 cases`, rc 0 (a *missing corpus* does raise; a missing
`adapters.toml` is silent, `load_adapters` returns `[]` at `conformance_lib.py:343-344`).

**Failure scenario.** The gate is added with `--features` typed slightly wrong, or a
future refactor renames a feature; "tests.conformance 252 cases validated" quietly becomes
"validated 0 cases" and stays green. The tool being replaced does better:
`goal0005_expected.py:140-142` returns 1 on "no programs found", and
`tests/foundation/test_spdx_headers.py` carries an explicit
`test_scanned_list_is_nonempty_and_above_floor` control.

**Fix.** `--min-cases N` (defaulting to 1) and a non-zero exit when the discovered set is
empty; refuse an unknown `--features` name outright. **Tests:** zero cases → rc 1; an
unknown feature name → rc 1 naming it.

---

### C6-6 — MEDIUM — the census cannot see a single-module case, and is text-derived

`scripts/conformance_lib.py:328-339`.

```python
def structural_shape(case: Case) -> str:
    """Literal-stripped hash of non-Main sources (TI-4 census)."""
    chunks: list[str] = []
    for src in case.hs_sources():
        if src.name == "Main.hs":
            continue
```

Every case whose only source is `Main.hs` hashes the empty string,
`e3b0c44298fc…`. **VERIFIED-BY-EXECUTION:** two materially different single-module cases
(`print (1::Int)` vs `print (popCount (255::Int))`) produced the same shape. Every stub
the branch's own importer emits is single-module, so an imported suite would census as one
shape however many cases it holds.

The shape is also derived from **source text**, not from the JSTG document: renaming a
binder or editing a comment mints a new shape, so the metric ACs are told to cite can be
inflated by whitespace. And the numbers do not reconcile with the document that defines
them: TI-4 publishes "oracle/0006 = 12 shapes over 102 programs"; this implementation
reports 11 (`--census`: `laziness: cases=102 shapes=11`, with group sizes 9 singletons plus
one group of 46 and one of 47; 9 + 46 + 47 = 102). Nothing versions the normaliser or pins
it to the published figure.

The per-feature totals are 1 + 11 + 5 + 69 = 86 while `total_shapes` prints 85, which
correctly reflects TI-4's observation that one shape is shared between `laziness` and
`stack` — but `cmd_census` never says so, so the reader cannot tell a shared shape from an
arithmetic slip.

**Fix.** Hash the JSTG document (or at minimum include `Main.hs` and normalise identifiers
and whitespace); stamp a `shape_algorithm_version` into the census output; add a test that
pins `oracle/0006` and `oracle/0007` to the figures TI-4 publishes, so changing the
normaliser is a visible decision. Print cross-feature shape sharing explicitly.

---

### C6-7 — MEDIUM — the expected file is written before its transcript, and the transcript is thin

`scripts/run_conformance.py:211-216`:

```python
        for level, target, payload in result:
            target.write_bytes(payload)
            write_transcript(case, level, target, payload, mode="capture")
            preview = payload.decode("utf-8", "replace").strip()
            print(f"{target.relative_to(ROOT)}: {preview}")
```

**VERIFIED-BY-EXECUTION.** With `artifacts/native-ghc/manifest.json` absent,
`write_transcript` raised `FileNotFoundError` from `lib.oracle_ghc` **after**
`target.write_bytes` had run. The expected file exists, has no transcript, and every later
capture refuses to replace it (`refusing to replace …`, rc 1, content preserved — that part
works). The transcript itself (verified, captured for `harness/ValuePrint`) holds
`case, level, mode, oracle_mode, args, ghc, ghc_numeric_version, target, sha256,
captured_at, observes, owner_goal`. It does **not** hold the command line, the exit status,
stderr, or any verification that the oracle path matches the pin: `manifest.json` is read
but never checked against `SHA256SUMS`, and `version.stdout` (line 120) is used without
checking the subprocess's return code, so a failed `--numeric-version` records an empty
string. The store path does embed the Nix hash, which is the one part of the requirement
that is met.

**Fix.** Write the transcript first (or write both through a temp file and rename both, or
delete the expected file if the transcript fails). Record `argv`, `returncode`, the
`nix_output_path` from the manifest verbatim, and the manifest's own hash; fail the capture
if `--numeric-version` exits non-zero. **Tests:** a transcript failure leaves no expected
file; a transcript names the command and the exit status.

---

### C6-8 — MEDIUM — `relative_to(ROOT)` crashes on a target outside the repo, after writing

`scripts/run_conformance.py:216` (quoted above). Lines 189-193 guard the same call with
`try/except ValueError`; line 216 does not.

**VERIFIED-BY-EXECUTION.** Capturing a case tree outside the repository (reachable through
the hidden `--root`, and through `expected_root` in a `TEST.toml`) produced
`ValueError: '…/expected/ValuePrint-O0.out' is not in the subpath of
'/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.6-conformance'` — after the file had been
written and while further cases were still pending. A traceback, a partial capture, a
non-zero exit that names a path error rather than the real state.

**Fix.** Use the same helper both places (`_rel(target)` returning `str(target)` on
`ValueError`). **Test:** capture into a tree outside ROOT completes and reports.

---

### C6-9 — MEDIUM — protection is anchored to the script's root, not the discovery root

`scripts/run_conformance.py:131-138` compares against the module-level `ROOT`
(`lib.ROOT`, derived from the script's own location), while the case set comes from
`--root`; `lib.parse_test_toml:405-414` resolves `source_dir` and `expected_root` against
`lib.ROOT` regardless of `--root`.

```python
def protected_expected(case: lib.Case) -> bool:
    """Adapter-backed cases point at oracle expected trees (INV-TEST-001)."""
    try:
        expected = case.expected_root.resolve()
        oracle = (ROOT / "oracle").resolve()
        return oracle in expected.parents or expected == oracle
```

The predicate is a path-prefix test over one directory name. A `TEST.toml` may set
`expected_root` to any path that is not under `oracle/`, inside the repository or outside
it, and capture will create files there. Nothing frozen can be clobbered (the
already-exists refusal still applies, and `.resolve()` defeats a symlink into `oracle/`),
so this is a hygiene and blast-radius finding, not a demonstrated INV-TEST-001 breach.

**Fix.** Anchor protection to the discovery root, and allowlist the writable region
(`<root>/conformance/**/expected`) instead of denylisting `oracle/`. **Tests:** a
`TEST.toml` pointing `expected_root` outside `conformance/` is refused by validate and by
capture.

---

### C6-10 — MEDIUM — a quarter of Goal 0005's corpus is silently out of scope, and the exclude path is dead

`conformance/adapters.toml:12` sets `category_prefix = "P"`, so the 0005 adapter admits the
69 positive programs and silently drops the 29 negative ones; 69 + 29 = 98, the whole of
`oracle/0005/corpus`. `oracle_mode = "status"` exists in the schema and in
`Case.expected_path` but no adapter uses it, so the 54 recorded `.status` expectations are
unreachable through the harness. "252 cases" therefore covers 251 of 280 corpus programs
plus the one native case; the branch records this nowhere.

`scripts/conformance_lib.py:381-384` also contains a dead branch — `cat in
spec.category_exclude` is tested twice, once inside an `or` and once on its own, and
`category_exclude` is never set by any adapter:

```python
        if cat in spec.category_exclude or any(cat.startswith(x) for x in spec.category_exclude if x.endswith("*")):
            continue
        if cat in spec.category_exclude:
            continue
```

**Confidence: VERIFIED-BY-EXECUTION** (counts) / **CONFIRMED-BY-READING** (dead branch).

**Fix.** Add a `strict-negative` adapter with `oracle_mode = "status"` covering N03–N10
(the freeze excludes N11), or state the exclusion in `adapters.toml` with the freeze
reference. Delete the duplicated condition. **Test:** the adapter case count equals the
number of corpus programs the freeze says the oracle builds.

---

### C6-11 — MEDIUM — duplication without a retirement plan, plus dead code

`scripts/conformance_lib.py` re-implements `goal0005_expected.py`'s `native_run`,
`admission_errors`, level loop and freeze refusal; `run_conformance.py:45-96` is
`goal0005_expected.py:98-125` with a `Case` in place of a `Path`. The three
`goalNNNN_expected.py` drivers remain, and the branch carries no note of how or when they
retire — the check the WP was given ("duplication is acceptable in Wave 0 only if the plan
to retire the old drivers is written") is unmet. `conformance_lib.admission_errors`
(lines 270-278) is never called: `validate_cases` (lines 510-518) re-implements the same
two rules inline.

**Fix.** Commit a three-line retirement plan (which goal retires which driver, and the gate
that must be green first) and delete `admission_errors` or call it.

---

### C6-12 — LOW — `--check` never runs the compiler under test

`scripts/run_conformance.py:220-242`: `cmd_check` calls `capture_bytes`, which builds with
the oracle GHC and runs the oracle binary, then compares against the recorded expected
file. No JVM, no JSTG, no frontend: `grep -n "ghc_jvm\|jvm/\|java\|jar\|jstg"` over the
three new scripts returns nothing but `jvm_sandbox`. This matches `goal0005_expected.py
--check`, so it is not a regression — but under the name "conformance harness", with the
WP claiming "the existing 0005..0007 corpora run through it", a green `--check` over 252
cases attests only that native GHC still agrees with itself. Wave plan §4 evidence rule 1
requires compiled-Haskell-versus-native-GHC evidence; the real differential is still
`tests/goal0005/test_corpus_differential.py`.

**Fix.** Rename to `--check-oracle`, and state in `--help` and in the docstring that the
backend comparison is not implemented yet and which WP owns it. **Test:** none needed for
the rename; the follow-on WP adds the backend leg.

---

### C6-13 — LOW — a second, untested TOML parser that mis-parses tables

`scripts/conformance_lib.py:182-210`. Python in the Nix shell is 3.12.14 with `tomllib`
(verified), so no new dependency is introduced and the AGENTS.md pin rule is satisfied. Off
the shell (system Python 3.9) the hand-rolled `_minimal_toml` takes over. It drops
`[table]` headers and hoists their keys to the top level, does not handle multi-line arrays
or inline tables, and no test exercises it — so the same `TEST.toml` can mean two different
things depending on the interpreter, silently.

**Fix.** Delete the fallback and fail loudly on Python below 3.11, or test the fallback
against every committed TOML file for equality with `tomllib`.

---

### C6-14 — LOW — sandbox and resource details

The run path is sound: `procgroup.run` for the oracle build (process-group kill on timeout)
and `jvm_sandbox.launch` for the program (`(deny network*)`, `(deny process-fork)`,
`RLIMIT_CPU`, output cap), with `record.ended` turned into a `ConformanceError` and
`CaptureTruncatedError` propagating into `map_jobs`' failure count — truncation is loud on
both paths. `outside_tempdir` (lines 231-249) keeps the build workdir out of the tree.
Remaining nits: the tests hardcode `dir="/tmp"` in six places instead of honouring `TMPDIR`;
`outside_tempdir`'s guard tests `root == base` and `base == root` and `str(base).startswith(...)`
redundantly; `--jobs N` starts N concurrent oracle builds with no gate lease and no global
wall cap, against wave plan §3 ("heavy jobs run ONE AT A TIME machine-wide, behind a gate
lease file, with a wall-clock kill timer") — harmless while nothing calls it, a hazard once
a gate does.

---

### C6-15 — LOW — placement drifts from the WP text

The WP and recommendation f.1 put the harness in `conformance/` (`conformance/run.py`,
`conformance/capture.py`). 1073 of the 1414 lines land in `scripts/` — a directory W0.3
holds for its build parts — and `tests/conformance/`. All three script names are new, so no
collision was observed with the W0.3 branch, but the next reader looks in `conformance/`
and finds only `adapters.toml` and one case.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| a | Author and committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — one commit, `%an/%ae` and `%cn/%ce` both exact; `grep -inE "co-authored|generated by|cursor|claude|assistant|grok"` over message, author and committer → no hit |
| b | No touch of MANIFEST.json, SHA256SUMS, `goals/`, `state/`, `docs/adr/`, FREEZE docs, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — nine added files, all under `conformance/`, `scripts/`, `tests/conformance/`; no deletions, no modifications. (MANIFEST/SHA256SUMS are consequently stale for the three new scripts; the wave plan assigns that refresh to the integration commit.) |
| c | SPDX on every new `.java/.py/.hs/.sh`; `.md` convention | **PASS** — all nine files carry `SPDX-License-Identifier: Apache-2.0` in the first three lines, including the two `.toml`; no `.md` added. `tests.foundation.test_spdx_headers`: 4 tests, OK |
| d | Every new test module run by a target reachable from `check`; no silent skip | **FAIL** — C6-4. Also `ImporterTests.test_live_pinned_tree_when_available` skips on `GHC_JVM_SRC` unset; here it ran (the variable is set in the shell), so it is a genuine assertion today, but it is a green-on-skip in a bare environment |
| e | No test hooks in production classes; counts are distinct behaviours, not loop-padded | **PASS with a caveat** — no production code is touched at all. The 252 figure is 251 corpus programs plus one new case, and the branch's own census shows those 251 hold 85 distinct shapes, which is the honest number. Nothing in the branch yet states the count in those terms |
| f | Small, coherent, buildable commits, one concern each | **PASS in form, MIXED in substance** — one commit; but it carries three separable concerns (runner + adapters, the observes/census library, the GHC importer). Splitting the importer out would have let C6-3 be rejected without holding the harness |
| g | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **N/A, correctly** — `tests/goal0005/test_order.py`'s `LOWERING` tuple is `jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`, `scripts/goal0005_classify.py`, `scripts/goal0005_audit.py`; none of the nine paths match. Verified by running the test at the tip: 7 tests, OK |
| h | No absolute machine paths or secrets in committed evidence | **PASS** — no committed evidence; the only absolute path is `$GHC_JVM_SRC`-derived at runtime. Note that a future `transcripts/*.json` will commit an absolute `/nix/store/...` oracle path, which matches existing repo convention |
| i | Stayed inside the WP allowlist; did not do another WP's work | **PASS with the C6-15 nit** — nothing in `Makefile`, `flake.nix`, `primops/`, `jvm/`, `frontend/`; W0.3's and W0.5's territory untouched |

**Check-item 1 (INV-TEST-001), summarised.** Every write path was read.
`cmd_capture` (the only expected-output writer) refuses a protected root and refuses to
replace an existing file — both verified by execution; `cmd_check` opens nothing for
writing; `write_transcript` writes only under a native case's `transcripts/`, never under
`oracle/`; `emit_stubs` writes only `TEST.toml`. Capture is a separate mutually-exclusive
CLI mode and is not reachable from the compare path. The corpora are **referenced in
place**: `cases_from_adapter` builds `source_dir = oracle/<goal>/corpus/<program>` and
`expected_root = oracle/<goal>/expected`, nothing is moved, copied into the repo or
symlinked, and the only copying is `shutil.copy` of `*.hs` into a temp dir outside the tree
per run. `tests/goal0005/test_order.py` passes at the tip. The two real weaknesses are
C6-1 (admission not enforced on the capture path) and C6-7 (write-before-transcript).

---

## Tests run

All from the worktree, `timeout … nix develop --command …`, read-only.

| Command | Result |
|---|---|
| `python3 -m unittest discover -s tests/conformance -t . -v` | **16 tests, OK**, 0.887 s (the branch's own suite) |
| `python3 -m unittest tests.goal0005.test_order -v` | **7 tests, OK**, 656 s (freeze-before-lowering history at the tip) |
| `python3 -m unittest tests.foundation.test_spdx_headers -v` | **4 tests, OK**, 3.6 s |
| `run_conformance.py --census` | `total_cases=252 total_shapes=85`; `harness: cases=1 shapes=1`, `laziness: cases=102 shapes=11`, `stack: cases=80 shapes=5`, `strict: cases=69 shapes=69`; rc 0 |
| `run_conformance.py --validate` | `validated 252 cases`, rc 0 |
| `--validate --features nosuchfeature` / `--shard 4/4` / empty tree | `validated 0 cases`, rc 0 each (C6-5) |
| `--validate --root <tree with adapters.toml, no corpus>` | `ConformanceError: adapter strict: missing corpus …`, rc 1 (loud, good) |
| `conformance_import_ghc_testsuite.py` against `$GHC_JVM_SRC` | `admitted_fraction=0.8248 admitted=193 total=234 refused=41` (C6-3) |
| Ad-hoc probe: `observes` refusal over real cases | `L01Share01`+`sharing` REFUSED; three `stack/*`+`exception` REFUSED; comment-only-`IORef` case with expected `42\n` **ACCEPTED** (C6-2); `stack`/`partial`/`lazy` accepted on name evidence alone |
| Ad-hoc probe: capture path with `capture_bytes` stubbed | first capture rc 0 + transcript written; second capture rc 1, `refusing to replace`, content preserved; **inadmissible case captured rc 0** (C6-1); transcript-failure-after-write reproduced (C6-7); `relative_to(ROOT)` traceback reproduced (C6-8) |
| Ad-hoc probe: `structural_shape` on two single-module cases | identical shape `e3b0c44298fc…` (C6-6) |
| Adapter expected-file mapping, shell | 251 admitted programs, 0 missing expected files — the `<name><level>.out` mapping is correct |

Probe scripts were written to the session scratchpad, never into a repository tree. No
repository file was created, edited, moved or deleted by this review; the uncommitted
changes now present in the worktree are someone else's (see the caveat at the top).
