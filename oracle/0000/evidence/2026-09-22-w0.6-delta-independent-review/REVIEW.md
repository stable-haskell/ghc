# W0.6 conformance harness — DELTA review (872af19e..639f8cf3)

Target: branch `agent/grok/w0.6-conformance`, delta tip `639f8cf3`, prior
reviewed tip `872af19e`, worktree
`/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.6-conformance`.
Two commits, six files, 1288 insertions, 214 deletions. No file deleted, no
protected path touched. Prior review: `W0.6-REVIEW.md` (findings C6-1 … C6-15).
Reviewer: read-only, fresh context. No repository file was created, edited,
moved or deleted by this review; every probe wrote only under the session
scratchpad.

**Worktree state (FACT).** `git status --porcelain` in the worktree is empty at
the start and end of this review — unlike the previous round, every quotation
below is both the committed tip and the working tree.

---

## Verdict

**INTEGRATE-WITH-FOLLOW-UPS**, with the **W0.3 `conformance-check` co-requisite**.

All five must-precede items of the prior review are genuinely closed. I
re-verified each by execution, not by reading the branch's own evidence file.
No CRITICAL and no HIGH finding is open.

**Nothing must precede the merge itself.** Three MEDIUM items must precede
*first use*, and the boundary is sharp because nothing on the branch has used
the capture path yet — `git ls-files conformance/` lists four files and no
`expected/` and no `transcripts/` anywhere in the tree (FACT), so no frozen
expected output and no transcript exists that these defects could already have
corrupted.

| ID | Severity | Must precede |
|---|---|---|
| C6D-1 | MEDIUM | the first gate that invokes `run_conformance.py` in `--check-native` mode; or correct the branch's "C6-5 done" claim to name the modes it covers |
| C6D-2 | MEDIUM | the first `--capture` that freezes an expected file for a real corpus (Wave 1) |
| C6D-3 | MEDIUM | the first Wave-1 WP that authors its own `TEST.toml` under `conformance/` |

**Co-requisite (unchanged from the prior verdict).** `tests/conformance` runs in
no gate on this branch, and `tests/foundation/test_gate_covers_all_suites.py`
passes anyway (10 tests, OK, run at the tip) because it does not yet enumerate
`tests/*` generically. Integrate W0.6 only together with or after the W0.3
commit that adds `conformance-check` to `check`/`CHECKS`.

Follow-ups after integration: C6D-4 … C6D-7, plus the prior review's C6-6
(residuals), C6-9 (= C6D-3), C6-10, C6-11, C6-14, C6-15, which remain open in
the parts named below.

---

## Must-precede items from the prior review — verification

Each row was checked by running the tip's own code, with the branch's evidence
file read *afterwards* rather than as the source of the result.

### C6-1 — CLOSED. VERIFIED-BY-EXECUTION.

`scripts/run_conformance.py:234-244`:

```python
def cmd_capture(cases: list[lib.Case], jobs: int) -> int:
    # C6-1: full validation (observes + ARGS/OPTIONS) before any write.
    errors = lib.validate_cases(cases)
    if errors:
        for err in errors:
            print(err, file=sys.stderr)
        print(f"REFUSED: {len(errors)} case(s) failed validation before capture", file=sys.stderr)
        return 1
    if not cases:
        print("REFUSED: no cases to capture", file=sys.stderr)
        return 1
```

I rebuilt the exact refused shape the prior review used — a scratch
`conformance/mvar/Foo/` with `observes = ["sharing"]`, `args = "not-an-int"` and
an integer-only `Main.hs`, plus a sibling `Bar` with a valid `args` — and drove
the real CLI at it with `--root <scratch> --no-adapters`:

```
mvar/Bar: observes ['sharing'] cannot appear in source or expected output
mvar/Foo: observes ['sharing'] cannot appear in source or expected output
REFUSED: 2 case(s) failed validation before capture
rc_bad_capture=1
```

`find <scratch> -type f` afterwards lists only the two `TEST.toml` and two
`Main.hs` I wrote: no `expected/`, no `transcripts/`, nothing frozen. The same
run with `--features mvar` gives the same refusal. `capture_bytes` is not
reached — in the unit-test fixture it is a `mock.Mock` and
`self.assertFalse(cap.called)` holds, so no oracle build is started for a
refused case either.

**Transcript before expected, atomically — also CLOSED.** `cmd_capture:298-309`
calls `write_transcript` and *then* `_atomic_write_bytes`; both use
`tempfile.mkstemp` in the destination directory followed by `os.replace`
(lines 158-168 and 172-184), with `os.unlink` of the temp file on failure. Two
independent confirmations: the ordering test `test_capture_writes_transcript_before_expected`
records `["transcript", "expected"]`; and my own probe, which replaced
`write_transcript` with a function raising `FileNotFoundError` (the prior
review's C6-7 reproducer), printed
`raised: FileNotFoundError no manifest` / `expected file present: False`.
The write-before-transcript window is gone.

### C6-2 — CLOSED for the defect as stated. VERIFIED-BY-EXECUTION.

The rule now reads, per observation kind (`scripts/conformance_lib.py:239-264`):

```python
    spec = OBSERVATION_EVIDENCE[kind]
    if kind == "exception" and oracle_mode == "status" and expected_exit not in (None, 0):
        return True
    # C6-2: kinds without defined output evidence are refused until defined.
    if not spec["output"]:
        return False
    output_hit = any(pat.search(output) for pat in spec["output"])
    if expect_present:
        # Observes is about OUTPUT once an oracle exists (TI-8 / wave plan).
        return output_hit
    if kind == "value":
        return bool(source.strip())
    # Pre-capture: provisional admit only from non-comment source markers.
    cleaned = strip_haskell_noise(source)
    return any(pat.search(cleaned) for pat in spec["source"])
```

So, per kind:

- **`value`** — output `.` (any byte). With an expected file, any non-empty
  output admits; without one, any non-empty source admits.
- **`arith`** — output must contain `-?\d+`.
- **`sharing`** — output must match `share\s*=`, `OBSERVE_SHARE`, or
  `evaluated\s*=\s*\d+`.
- **`exception`** — output must match `Exception`, `error:` or `CallStack`;
  or, on a `status` oracle, a non-zero `expected_exit` admits directly.
- **`bottom`, `stack`, `partial`, `lazy`** — `{"source": (), "output": ()}`
  (lines 96-99). **Refused, not defined.** `refuse_unobservable:274-295` gives
  them their own message: `observes [...] have no defined output evidence
  (stdout/exit/trace); refuse until patterns are defined`. This is the honest
  disposition the prior review asked for and it holds *before* capture too, so
  the name-only `stack` admission ("matches any source containing `stack`,
  `deep` or `recurs`") is gone.

Measured, all at the tip:

| Probe | Result |
|---|---|
| comment-only `IORef`, expected `42\n`, `observes=["sharing"]` | **REFUSED** — `cannot appear in expected output` |
| the same case with no expected file | **REFUSED** — comments are stripped by `strip_haskell_noise` before the source grep, so the comment admits nothing at any stage |
| real `import Data.IORef` + `newIORef`, expected `42\n` | **REFUSED** |
| real `import Data.IORef`, no expected file | ACCEPTED provisionally — then `--capture` re-checks the captured bytes and refuses: `harness/RealRef -O0: captured output cannot evidence observes ['sharing']`, rc 1, `expected/` and `transcripts/` both absent afterwards |
| real `IORef`, captured bytes `evaluated = 2\n` | ACCEPTED, expected file and transcript written |
| `observes=["stack"]`, output `10\n` | **REFUSED** — no defined output evidence |
| `observes=["lazy"]`, no expected file | **REFUSED** — no defined output evidence |

The pre-capture "provisional" admission is the only remaining source-derived
path, and `cmd_capture`'s re-check (lines 270-289, `expect_present=True`) closes
it against the bytes that are about to be frozen. That is a correct design: a
case cannot be frozen on source evidence.

**TI-8 and TI-5 controls, on the real corpora, still refused:**

```
laziness/L01Share01 observes=['sharing']: REFUSED -> cannot appear in expected output
stack/S01Deep01    observes=['exception']: REFUSED -> cannot appear in expected output
stack/S04Lazy05    observes=['exception']: REFUSED -> cannot appear in expected output
stack/S05Apply01   observes=['exception']: REFUSED -> cannot appear in expected output
stack/S01Deep01    observes=['stack']:     REFUSED -> no defined output evidence
laziness/L01Share01 observes=['lazy']:     REFUSED -> no defined output evidence
strict/P01Char     observes=['value']:     ACCEPTED
```

`conformance/adapters.toml` is byte-unchanged in the delta and still declares
`observes = ["value"]` for all three adapters, with the comment that says why
(lines 4-5), so `--validate` over the whole set is still honest: **252 cases
validated, rc 0** at the tip.

### C6-3 — CLOSED. VERIFIED-BY-EXECUTION.

`scripts/conformance_import_ghc_testsuite.py:5-10` now states the metric, and
lines 51-55 gate it:

```python
DIFFERENTIAL_PIPELINE_READY = False
PIPELINE_BLOCK_REASON = (
    "no compile+run differential pipeline for upstream GHC should_run yet; "
    "admitted stays 0 until compile exit 0 AND differential pass are measured"
)
```

Against the live pinned tree (`$GHC_JVM_SRC`):

```
admitted_fraction=0.0000 admitted=0 total=228 refused=228 compile_fail=0 run_diff=0 pass=0
admitted_reason=no compile+run differential pipeline for upstream GHC should_run yet; ...
text_screen_candidates=193 (diagnostic only; not admission)
  testsuite/tests/primops/should_run: admitted=0/53 refused=53 pass=0
  testsuite/tests/codeGen/should_run: admitted=0/175 refused=175 pass=0
```

- **Numerator and denominator are defined in the report itself**
  (`report:194-195`): `"denominator": "all.T entries of selected directories"`,
  `"numerator": "compile admit (exit 0) AND differential pass"`.
- **The regex count is demoted, not deleted.** The old numerator 193 now appears
  as `text_screen_candidates=193`, printed with `(diagnostic only; not admission)`,
  and `UpstreamCase.text_screen` is commented "Diagnostic-only text screen (not
  admission)". The number the prior review objected to is still visible but can
  no longer be mistaken for conformance.
- **Denominator is `all.T`, not `*.hs`.** `parse_all_t` (lines 84-89) replaces the
  `*.hs` glob; the generator `CmmSwitchTestGen` and the helper stems are gone
  from the count. The fixture test asserts this directly: three `all.T` entries
  beside four `.hs` files yields `summary["total"] == 3`.
- **Separate statuses** `refused / compile_fail / run_diff / pass` are reported
  per suite and in total. Only `refused` is reachable today (every `scan` branch
  hardcodes `status="refused"`), which is correct while the pipeline is off and
  is stated in `admitted_reason`, but it does mean the three other counters are
  currently unexercised by any code path.
- **Subdirectories** are covered: `find_hs` (lines 111-117) falls back to
  `suite_dir.glob(f"**/{name}.hs")`.
- **Generators / stdin / `extra_run_opts` / `.stdout`** no longer need handling
  *because stubs are no longer emitted at all*: `emit_stubs` (lines 199-207)
  refuses unconditionally — `REFUSED: --emit disabled until stubs include .hs
  (or source_dir) that --validate would accept; regex admission must not mint
  empty TEST.toml trees`. I ran `--emit /tmp/c6d-emit-should-not-exist`: the
  directory does not exist afterwards. This is the right call — it removes the
  "`--emit conformance/` produces a tree the runner cannot accept" defect by
  removing the capability until it can be done honestly.
- `GHC_SRC_REV` is still read unvalidated (line 193) but now only reaches the
  report, never a committed stub's provenance.

### C6-4 — DEFERRED, and the obligation is recorded with exact target text.

The claim in the branch's `EVIDENCE.md` is accurate. The obligation exists in
**two** places in the coordination tree that wave-plan §5 puts outside the
repository, both with the verbatim recipe:

`/Users/angerman/Projects/zw3rk/jvm-ghc-gates/coord/W0.3-NOTE-C6-4.md` —

```make
conformance-check: ## Conformance harness unit tests (W0.6)
	python3 -m unittest discover -s tests/conformance -v
```

with `Wire into `check` / `CHECKS`. Keep `tests/*` widening.`

`…/coord/W0.3-OBLIGATION-N10-1-bench-gate.md:49-61` ("## Addendum (W0.6 verdict
C6-4)") carries the same block and adds: *"Include in `check` / `CHECKS` (and
prefer `gate-conformance` if that matches the W0.3 gate-\* schema). … Integrate
W0.6 only **together with or after** this W0.3 commit"*. `coord/REVIEW-QUEUE.md`
line 40 and `coord/STATUS.md` line 14 both repeat the co-requisite.

Residual (unchanged, hence the co-requisite): on this branch the module runs in
no gate, and the recorded recipe wires only `unittest discover` — it does not
run `run_conformance.py --validate` over all features, which the prior review's
C6-4 fix text also asked for. Worth adding to the W0.3 note, since `--validate`
is the refusal this WP exists to provide and it is currently exercised only
through three unit tests.

### C6-5 — CLOSED for `--validate` and `--capture`; OPEN for `--check-native`.

`cmd_validate:205-208` now has the floor:

```python
def cmd_validate(cases: list[lib.Case]) -> int:
    if not cases:
        print("REFUSED: no cases discovered (need at least one)", file=sys.stderr)
        return 1
```

Run against a scratch tree holding an empty `conformance/` and no
`adapters.toml` — the exact tree the prior review used — with
`--root <scratch> --no-adapters`:

```
REFUSED: no cases discovered (need at least one)
rc_empty_validate=1
REFUSED: no cases to capture
rc_empty_capture=1
```

The unknown-feature path is also fixed by consequence: `--validate --features
nosuchfeature` → rc 1. The prior review's second half of the C6-5 fix ("refuse
an unknown `--features` name outright, naming it") is met in effect, not in
form: the message says "no cases discovered", not which feature name was wrong.

The hole that remains is C6D-1 below.

---

## Findings

### C6D-1 — MEDIUM — `--check-native` is silent and green on zero cases; the C6-5 fix covers two modes of three

`scripts/run_conformance.py:319-342`. `cmd_check_native` has no case floor:

```python
    failed = 0
    for case, result, exc in lib.map_jobs(cases, one, jobs=jobs):
        if exc is not None:
            print(f"{case.case_id}: {exc}", file=sys.stderr)
            failed += 1
            continue
        assert result is not None
        for level, ok, preview in result:
            print(f"{case.case_id} {level}: {'same' if ok else 'DIFFERENT'} ({preview})")
            failed += not ok
    return 1 if failed else 0
```

**VERIFIED-BY-EXECUTION**, every mode at the tip:

| mode | zero-case rc | output |
|---|---|---|
| `--validate` | **1** | `REFUSED: no cases discovered (need at least one)` |
| `--capture` | **1** | `REFUSED: no cases to capture` |
| `--check-native` | **0** | *(nothing at all)* |
| `--check` (alias) | **0** | *(nothing at all)* |
| `--list` / `--census` / `--census-json` | 0 | `# 0 cases` / `total_cases=0 total_shapes=0` / JSON zeros |

`--check-native --features harness --shard 4/4` also returns 0 in silence.

**Failure scenario.** This is the prior review's own C6-5 scenario, relocated to
the mode a gate actually runs: W0.3 or a Wave-1 WP wires
`conformance-check-native: python3 scripts/run_conformance.py --check-native --features strict,laziness,stack`,
a later WP renames a feature in `adapters.toml`, and the gate prints nothing and
exits 0 forever. `--validate`'s floor does not help, because the gate that
regressed is the differential one. The informational modes (`--list`,
`--census`) are defensible at 0 because they print the count they measured;
`--check-native` prints no count at all.

**Also a labelling defect.** `oracle/0000/evidence/2026-09-22-w0.6-c6-repair/EVIDENCE.md`
line 17 records `| C6-5 | done | --validate returns 1 on zero cases; test_validate_zero_cases_returns_one |`.
The row is literally true and materially incomplete: the item was "`--validate`
is green on zero cases" but the class is "a mode that acts on a case set is
green on an empty set", and one such mode was left. Under INV-TEST-002 the
record should name what it covers.

**Fix.** Give `cmd_check_native` the same floor (and, cheaply, print
`checked N cases` so a zero is visible even if someone declines the floor).
Then either fix the row or narrow it to "`--validate` and `--capture`".
**Tests:** `--check-native` on zero cases → rc 1; `--check-native` with a shard
that selects nothing → rc 1; a control that a non-empty check still returns 0.

---

### C6D-2 — MEDIUM — the transcript's `command` and `exit_code` are hardcoded literals, not the command that ran

`scripts/run_conformance.py:298-308`, inside `cmd_capture`:

```python
        for level, target, payload in result:
            # Transcript first, then expected, both atomic (temp+rename).
            write_transcript(
                case,
                level,
                target,
                payload,
                mode="capture",
                command=["native-ghc", "--make", level, "Main.hs"],
                exit_code=0,
            )
```

`write_transcript:146-147` has the same shape as its default:
`"command": command or [str(ghc), "--make", level, "Main.hs"]`,
`"exit_code": 0 if exit_code is None else exit_code`.

Neither value comes from the run. `native_run:59-64` executes
`[str(ghc), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"]`
and then `jvm_sandbox.launch([str(prog)] + ([case.args] if case.args else []))`
— two commands, neither of which is what the transcript records, and
`record.status` is discarded rather than written to `exit_code`.

**VERIFIED-BY-EXECUTION.** A real transcript produced by the tip's own
`cmd_capture`:

```json
  "command": [ "native-ghc", "--make", "-O0", "Main.hs" ],
  "exit_code": 0,
  "ghc": "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
  "ghc_numeric_version": "9.14.1",
  "oracle_manifest_sha256": "7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043",
```

`native-ghc` is not an executable on this machine; `-outputdir out -o prog` is
absent; the program's own argv and status are absent. The good parts are real:
`ghc` is the Nix store path, `ghc_numeric_version` is the oracle's own output,
and `oracle_manifest_sha256` is a genuine digest of
`artifacts/native-ghc/manifest.json` (the field the prior review asked for).

**Failure scenario.** A Wave-1 WP captures expected outputs for the `mvar`
corpus. The frozen `.out` files are correct. A year later a divergence is
investigated and the transcripts say the oracle was invoked as
`native-ghc --make -O0 Main.hs` with exit 0. Reproducing that literally fails
(`native-ghc` does not exist, `-outputdir` changes where `.hi` files land), and
the recorded `exit_code: 0` is an assertion no one measured — it is written
before `write_transcript` can know anything about a status. A transcript whose
purpose is provenance is worse than no transcript when its fields are constants
that look measured. The branch's own `EVIDENCE.md` line 21 lists
`transcript fields include command, exit_code` as a landed follow-up, which is
true of the fields and false of the values; the unit test
`test_capture_writes_transcript_json` only asserts `assertIn("command", record)`
and `assertIn("exit_code", record)`, so it cannot catch this.

Two smaller defects in the same function, both carried from C6-7 and
**CONFIRMED-BY-READING**:

- `version = subprocess.run([str(ghc), "--numeric-version"], …)` (lines 133-139)
  — `version.returncode` is still unchecked, so a failed invocation records
  `"ghc_numeric_version": ""`.
- `_oracle_manifest_digest` (lines 106-110) returns `""` when
  `manifest.json` is absent, so a capture with no oracle manifest records an
  empty digest instead of refusing. (`oracle_ghc` would raise first today, so
  this is latent, not live.)

**Fix.** Return the build argv and the program's argv and status out of
`native_run`/`capture_bytes` (a small dataclass, or a dict), and record
`build_argv`, `run_argv`, `returncode` verbatim; drop the `command or …`
default rather than inventing one. Refuse the capture when
`--numeric-version` exits non-zero or the manifest is missing.
**Tests:** a transcript's `run_argv[0]` is an existing file and its
`build_argv` contains `-outputdir`; a stubbed non-zero `--numeric-version`
makes the capture return 1 and writes no expected file.

---

### C6D-3 — MEDIUM — `expected_root` escapes the protection anchor; capture can add a file to a frozen oracle tree in another checkout

This is the prior review's C6-9, unfixed and now demonstrated to be more than
hygiene. `scripts/conformance_lib.py:407-410` resolves the author-supplied path
against the module-level `ROOT`, ignoring `--root`:

```python
    expected_rel = data.get("expected_root")
    if expected_rel:
        expected_root = (ROOT / expected_rel).resolve()
```

and `run_conformance.py:187-194` tests only whether the result sits under *this*
checkout's `oracle/`:

```python
def protected_expected(case: lib.Case) -> bool:
    """Adapter-backed cases point at oracle expected trees (INV-TEST-001)."""
    try:
        expected = case.expected_root.resolve()
        oracle = (ROOT / "oracle").resolve()
        return oracle in expected.parents or expected == oracle
```

`.resolve()` collapses `..`, so a `TEST.toml` may name any directory on the
machine and the predicate returns False.

**VERIFIED-BY-EXECUTION.** I built a scratch "victim" tree shaped exactly like a
frozen oracle expected tree, containing `P01Char-O0.out` = `FROZEN\n`, and a
scratch case whose `TEST.toml` sets
`expected_root = "../../../../../private/tmp/.../victim/oracle/0005/expected"`:

```
resolved expected_root: …/c6d/victim/oracle/0005/expected
protected_expected -> False
capture rc = 0 | stderr:
NEW file created in the victim frozen tree: True b'7\n'
pre-existing frozen file intact: b'FROZEN\n'
```

Probe E of the same run showed the milder form: `expected_root =
"../oracle/0005/expected"` resolves to `/Users/angerman/Projects/zw3rk/oracle/0005/expected`
— outside the repository entirely — and is likewise unprotected.

**Failure scenario.** Wave 1 puts one subagent per primop family on its own
differential corpus under `conformance/`, each authoring `TEST.toml`. One writes
`expected_root = "../../jvm-ghc/oracle/0005/expected"` (relative to its
worktree, that is the main checkout's frozen tree), runs `--capture`, and adds
`P70NewThing-O0.out` and `P70NewThing-O1.out` to Goal 0005's frozen expected
tree. Nothing existing is overwritten — the already-exists refusal
(`cmd_capture:260-268`) still holds, which I confirmed — but INV-TEST-003 forbids
*extending* a frozen corpus as much as weakening it, and the write lands in a
tree `git status` in the other checkout reports, not this branch's diff. The
overt `..` would be visible in review; the point of an anchor is not to need
that.

**Fix.** Anchor both the resolution and the predicate to the discovery root, and
allowlist the writable region rather than denylisting one directory name:
resolve `source_dir`/`expected_root` against the `--root` the cases came from,
and refuse any `expected_root` that is not under `<root>/conformance/**/expected`.
**Tests:** a `TEST.toml` whose `expected_root` leaves `conformance/` is refused
by `--validate` and by `--capture`; a `..`-traversing path is refused; the
adapter cases are still recognised as protected.

---

### C6D-4 — LOW — the `all.T` denominator counts a commented-out test

`scripts/conformance_import_ghc_testsuite.py:48` and `84-89`:

```python
TEST_NAME_RE = re.compile(r"""test\s*\(\s*['\"]([^'\"]+)['\"]""")

def parse_all_t(all_t: Path) -> list[str]:
    """Return test names declared in all.T (denominator units)."""
    if not all_t.is_file():
        return []
    text = all_t.read_text(encoding="utf-8", errors="replace")
    return TEST_NAME_RE.findall(text)
```

The regex ignores Python `#` comments and `findall` does not deduplicate.

**VERIFIED-BY-EXECUTION** against the pinned tree:

```
primops/should_run  matches=53  unique=53  dups={}
codeGen/should_run  matches=175 unique=174 dups={'T7319': 2}
  ^test lines: 174   any-position test( lines: 175
  commented test( line: "#test('T7319', [ extra_ways(['prof']), only_ways(['prof']), exit_code(1),"
```

`T7319` is disabled upstream and counted anyway, so the importer reports
`total=228` where the active suites declare 53 + 174 = 227. The direction is
conservative — a larger denominator can only *lower* the headline fraction, so
this cannot flatter the project — which is why it is LOW rather than a
repeat of C6-3. `parse_all_t`'s docstring nonetheless says "test names declared
in all.T", and one of the 228 is declared nowhere.

A second silent-zero risk sits beside it: `scan:126-129` treats an unparseable
`all.T` as "a valid suite with zero tests" and `continue`s, so an upstream
change to the `all.T` idiom would shrink the denominator without a word.

**Fix.** Strip `#` comments to end-of-line before matching, and return
`sorted(set(names))` (or report the duplicate). Refuse a suite whose `all.T`
exists but yields no names. **Tests:** a fixture `all.T` with one live test and
one `#`-commented test has `total == 1`; a fixture with a duplicated name has
`total == 1`; a fixture whose `all.T` is non-empty but matches nothing is
refused.

---

### C6D-5 — LOW — prior findings still open, verbatim at the tip

Each verified at `639f8cf3`. None is new; they are listed so the follow-up
ledger is accurate rather than inherited by assumption.

- **C6-10, dead branch — unfixed.** `conformance_lib.py:375-377` still tests
  `cat in spec.category_exclude` twice:
  ```python
        if cat in spec.category_exclude or any(cat.startswith(x) for x in spec.category_exclude if x.endswith("*")):
            continue
        if cat in spec.category_exclude:
            continue
  ```
  and `grep -n category_exclude conformance/adapters.toml` returns nothing, so
  no adapter sets it.
- **C6-10, scope — unfixed and still unrecorded.** All three adapters remain
  `category_prefix = "P" | "L" | "S"` with `oracle_mode = "stdout"`; no adapter
  uses `oracle_mode = "status"`, so Goal 0005's 29 negative programs and the 54
  recorded `.status` expectations stay unreachable, and `adapters.toml`'s
  comment (lines 2-5) explains only the `observes` choice, not the exclusion.
- **C6-11 — unfixed.** `conformance_lib.admission_errors` (line 207) is still
  dead: the only callers of a function by that name are
  `scripts/goal0005_expected.py:149`, `goal0006_expected.py:112` and
  `goal0007_expected.py:112`, each calling its *own* copy. No retirement plan
  for the three drivers exists anywhere on the branch (`grep -rn
  "retire\|retirement"` over the changed scripts and the new evidence file
  returns nothing).
- **C6-6 residuals.** The core defect is fixed — I confirmed by execution that
  two single-module cases now hash differently
  (`print (1::Int)` → `hs:06efcfb2…`, `print (popCount (255::Int))` →
  `hs:333329f6…`), and `structural_shape:306-333` prefers a sibling `*.jstg`
  when one exists. Still open: no `shape_algorithm_version` in the census output
  (`grep -rn "shape_algorithm_version" scripts/` → nothing); the census still
  reports `laziness: shapes=11` where TI-4 publishes 12 for `oracle/0006`, with
  no test pinning either figure; and `cmd_census` still prints
  `total_shapes=85` above per-feature shapes 1 + 11 + 5 + 69 = 86 without
  saying that one shape is shared across two features, so a reader cannot
  distinguish sharing from an arithmetic slip.
- **C6-12 — addressed by rename only, as recommended.** `--check-native` is the
  name, `--check` is a documented deprecated alias, and both the module
  docstring (lines 13-15) and the `--help` strings say "does not run JVM". The
  backend leg is still unowned in the text: neither says which WP adds it.
- **C6-13 — CLOSED.** The hand-rolled `_minimal_toml` is gone;
  `conformance_lib.py:27-32` raises `SystemExit` on a Python without `tomllib`.
- **C6-14 — one nit got worse.** `grep -c 'dir="/tmp"' tests/conformance/test_harness.py`
  is now 13 (it was 6), so the suite still ignores `TMPDIR`; `outside_tempdir`'s
  redundant triple guard (line 174) and `--jobs N` without a gate lease or
  global wall cap are unchanged.
- **C6-15 — unchanged.** The harness still lives in `scripts/` and
  `tests/conformance/`, not `conformance/`.

---

### C6D-6 — LOW — `--emit`'s refusal exits 0, and the harness's own case has no frozen expected output

Two green-on-nothing edges, both **VERIFIED-BY-EXECUTION**:

`emit_stubs` prints `REFUSED: …` to stderr and `return 0`; `main` adds
`stubs_written=0` and returns 0. A caller scripting `--emit` cannot tell
refusal from success by exit status. (`importer --emit` gave rc 0 and created
no directory.)

`git ls-files conformance/` lists `adapters.toml`, `harness/ValuePrint/Main.hs`,
`harness/ValuePrint/TEST.toml`, `harness/ValuePrint/ValuePrint.hs` and no
`expected/`. Since `cmd_check_native:325-327` sets
`recorded = target.read_bytes() if target.exists() else None`, a missing expected
file compares as `DIFFERENT` rather than as an error naming the missing file, so
`--check-native` over all features is red for a reason that reads like a
divergence. This is why the W0.3 recipe wiring only `unittest discover` is safe
today, and why adding `--check-native` to a gate needs the expected file
captured (and C6D-2 fixed) first.

**Fix.** `return 1` from `emit_stubs`' refusal path and propagate it. Make a
missing expected file its own message (`no frozen expected output for …; run
--capture`) distinct from `DIFFERENT`.

---

### C6D-7 — LOW — `639f8cf3` is four hold items, four follow-ups and two documents in one commit

`72102315` is coherent: one theme (output-centric `observes`) in
`conformance_lib.py`, `run_conformance.py` and the tests, though it also brings
two new test classes (`AdapterCheckSmokeTests`, the transcript tests) that
belong to other concerns.

`639f8cf3` carries C6-1, C6-3, C6-5, the rest of C6-2, plus four follow-ups
(transcript ordering, census shapes, `tomllib`, the `--check-native` rename),
plus 568 lines of new evidence documents. Rule 2 and wave-plan §6 ask for one
architectural concern per commit; separating the importer rewrite alone would
have let C6-3 be judged without holding the runner, which is exactly the
observation the prior review made about the first tip. Both commits also carry
the same author date (`2026-09-21T20:09:19+09:00`) with different committer
dates — an amend/`--date` artifact, harmless, noted only so it is not mistaken
for a rewritten history.

---

## ALWAYS-CHECK results

| # | Check | Result |
|---|---|---|
| a | Author **and** committer exactly `Moritz Angermann <moritz@zw3rk.com>`; no tool attribution | **PASS** — both commits: `%an/%ae` and `%cn/%ce` all exact. `grep -inE "co-authored\|generated by\|cursor\|claude\|assistant\|grok\|gpt\|copilot"` over subjects, bodies, authors and committers → no hit. Note: the committed `REVIEW.md` is a reviewer document, not authorship metadata, and names no tool |
| b | No touch of MANIFEST.json, SHA256SUMS, `goals/`, `state/`, `docs/adr/`, FREEZE docs, AC-STATUS, `oracle/*/expected`, `oracle/*/corpus`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — `git diff --name-only 872af19e 639f8cf3` filtered against every one of those patterns returns nothing. `git diff --stat … -- oracle` shows **only** two added files under `oracle/0000/evidence/`; no `corpus` or `expected` path is modified, moved or copied. MANIFEST.json and SHA256SUMS remain stale for the three new scripts (`"conformance_lib" in MANIFEST.json` → False; `grep conformance SHA256SUMS` hits only two unrelated `0017-conformance-qualification` paths) — correct per wave-plan §3, the governor refreshes at integration |
| c | SPDX on every new `.py/.hs/.sh/.java`; `.md` per project convention | **PASS** — no new source file; all four changed files retain `SPDX-License-Identifier: Apache-2.0` on line 1 or 2. `tests.foundation.test_spdx_headers`: 4 tests, OK at the tip (scope is tracked `.py/.hs/.java` via `git ls-files`, not `.md`). The new `EVIDENCE.md` carries the HTML-comment SPDX; the verbatim `REVIEW.md` does not, which matches the convention for committed independent reviews (of the prior reviews under `oracle/0000/evidence/`, three of five carry no SPDX) |
| d | Every new test module run by a target reachable from `check`; no silent skip reporting green | **FAIL, unchanged — the co-requisite.** `tests/conformance` is in no Makefile target; `tests.foundation.test_gate_covers_all_suites` passes anyway (5 tests, OK) because it enumerates backend and patches suites, not `tests/*`. The obligation is recorded outside the tree with exact text (C6-4 above). Carried skip: `ImporterTests.test_live_pinned_tree_when_available` skips on `GHC_JVM_SRC` unset; it ran here (0 skips in my run), and the branch's own evidence file states "skipped=1 when GHC_JVM_SRC unset", so the skip is disclosed rather than hidden |
| e | No test hooks in production classes; case counts are distinct behaviours, not loop-padded | **PASS** — no production Java or compiler/RTS code is touched at all; the four changed files are two scripts, one importer and one test module. The suite grew from 16 named tests to 29: fourteen new `def test_*`, one replaced (`test_dry_run_reports_admitted_fraction_against_fixture` → `test_dry_run_reports_zero_admitted_until_pipeline`), which is the arithmetic. Every one of the fourteen is a distinct scenario, not a parameter sweep: source-only-vs-output `sharing` (three tests, three states: no evidence / source-only with expected / source-only without expected), honest output marker, comment-only `IORef`, `stack` with integer output, undefined-kind pre-capture, capture-refuses-unobservable, transcript JSON, transcript-before-expected, adapter check same, adapter check DIFFERENT, importer zero-admitted, `--emit` refusal, `--validate` zero cases. No test asserts only "it ran" |
| f | Small, coherent, buildable commits, one concern each | **PASS in form, MIXED in substance** — C6D-7. Both commits are buildable and the suite is green at each (29 OK at the tip) |
| g | `Goal-0005-Category:` trailer on commits touching `jvm/rts` or `jvm/compiler` | **N/A, correctly** — `tests/goal0005/test_order.py:32-34` defines `LOWERING = ("jvm/", "frontend/", "jstg2/", "scripts/ghc_jvm.py", "scripts/goal0005_classify.py", "scripts/goal0005_audit.py")`. None of the six changed paths matches, so no trailer is owed. `git diff --stat 872af19e 639f8cf3 -- tests/goal0005/` is empty: the freeze-before-lowering test is **unaffected** by the delta (it passed at `872af19e` in the prior round; I did not re-run its 656-second history walk, since neither it nor any path it inspects changed) |
| h | No absolute machine paths or secrets in committed evidence beyond the existing convention | **PASS** — the two new evidence files contain `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.6-conformance` and `/nix/store/…` paths. 830 tracked files under `oracle/` already contain `/Users/angerman`, including four prior independent reviews under `oracle/0000/evidence/`, so this is the established convention. No credential, token or key pattern in either file |
| i | Stayed inside the WP allowlist; did not do another WP's work | **PASS with one nit** — nothing in `Makefile`, `flake.nix`, `nix/`, `primops/`, `jvm/`, `frontend/`, `jstg2/`, `bench/`. C6-4 was correctly left to W0.3 rather than edited. The nit: `oracle/0000/evidence/` is outside the "new `conformance/`" allowlist and is a directory W0.1 also writes (the main tree carries untracked `oracle/0000/evidence/2026-09-22-w0.1-activation-gate/` and `…-w0.1-correcting-gate/`). The subdirectory names are disjoint and dated, so there is no collision, but the coordination protocol (§5) puts review records *outside* the tree, and `coord/reviews/W0.6-REVIEW.md` already holds a byte-identical copy |

**INV-TEST-001, re-checked on the delta.** `git diff --stat 872af19e HEAD --
oracle` shows two **added** files and zero modified: nothing under
`oracle/000N/{corpus,expected}` is modified, moved, copied or deleted. The
committed `REVIEW.md` is byte-identical to the independent review as issued
(`diff` against both `coord/reviews/W0.6-REVIEW.md` and the copy I was handed:
identical, exit 0), so no finding was softened in transcription; the sibling
`EVIDENCE.md` says so and the claim holds. `cmd_capture` remains the only
expected-output writer, still refuses adapter-backed (oracle) roots
(`test_capture_refuses_protected_oracle_expected`, and my own run of it), still
refuses to replace an existing file, and now refuses an inadmissible case before
`mkdir`. `cmd_check_native` opens nothing for writing. The corpora are still
referenced in place. The one weakness is C6D-3, which is an *addition* to a
frozen tree reachable only through an overt `..` in a committed `TEST.toml`, not
an edit of one.

---

## Tests run

All from the worktree, read-only, `timeout … nix develop --command …`
(Python 3.12 from the Nix shell; `/usr/bin/python3` was not used).

| Command | Result |
|---|---|
| `python -m unittest discover -s tests/conformance -v` | **Ran 29 tests, OK**, 4.345 s, 0 skipped (`GHC_JVM_SRC` set in the shell) |
| `python -m unittest tests.foundation.test_document_arithmetic tests.foundation.test_spdx_headers tests.foundation.test_gate_covers_all_suites -v` | **Ran 10 tests, OK**, 1.799 s — every stated sum in the two new tracked documents adds up, SPDX holds, and the gate-coverage test does not yet see `tests/conformance` |
| `run_conformance.py --census` | `total_cases=252 total_shapes=85`; `harness: 1/1`, `laziness: 102/11`, `stack: 80/5`, `strict: 69/69`; rc 0 |
| `run_conformance.py --validate` | `validated 252 cases`, rc 0 |
| Zero-case exit codes, all seven modes | `--validate` 1, `--capture` 1, `--check-native` **0 silent**, `--check` **0 silent**, `--list`/`--census`/`--census-json` 0 with a printed zero (C6D-1) |
| `--validate` / `--capture` on a scratch tree with an empty `conformance/`, no `adapters.toml` | rc 1 each, `REFUSED: no cases discovered` / `REFUSED: no cases to capture` (C6-5 closed) |
| `--validate` / `--capture` on the refused shape (`observes=["sharing"]`, bad `args`, integer program), two cases | rc 1 each, both cases named; no `expected/`, no `transcripts/`, no file created (C6-1 closed) |
| `conformance_import_ghc_testsuite.py` against `$GHC_JVM_SRC` | `admitted_fraction=0.0000 admitted=0 total=228 refused=228 compile_fail=0 run_diff=0 pass=0`; `text_screen_candidates=193 (diagnostic only; not admission)` (C6-3 closed) |
| `conformance_import_ghc_testsuite.py --emit …` | `REFUSED: --emit disabled …`, no directory created, **rc 0** (C6D-6) |
| `all.T` name extraction vs the tip's regex | primops 53 matches / 53 unique; codeGen 175 matches / 174 unique, duplicate `T7319` from a `#`-commented line (C6D-4) |
| Ad-hoc probe: `observes` over the real corpora and seven synthetic cases | `L01Share01`+`sharing` REFUSED; three `stack/*`+`exception` REFUSED; `stack`/`lazy` REFUSED as undefined; comment-only `IORef` with expected `42\n` REFUSED; real `IORef` with captured `42\n` refused **at capture** writing nothing; real `IORef` with `evaluated = 2\n` accepted (C6-2 closed) |
| Ad-hoc probe: transcript ordering and failure | transcript then expected, both via temp+rename; a raising `write_transcript` leaves no expected file (C6-7 closed); the written transcript's `command` is `["native-ghc","--make","-O0","Main.hs"]` and `exit_code` is `0` (C6D-2) |
| Ad-hoc probe: `expected_root` escape | `protected_expected -> False` for a `..`-traversing path; capture rc 0 **added** `P02New-O0.out` to a scratch tree shaped like a frozen oracle expected tree, leaving the pre-existing frozen file intact (C6D-3) |
| Ad-hoc probe: `structural_shape` on single-module cases | `print (1::Int)` → `hs:06efcfb2…`, `print (popCount (255::Int))` → `hs:333329f6…` — distinct (C6-6 core closed) |

`tests/goal0005/test_order.py` was **not** re-run: it is untouched by the delta,
no path in its `LOWERING`/`CORPUS`/`EXPECTED` tuples is touched, and it passed at
`872af19e` in the prior round. `make check`, `make ready`, `make check-report`
and every Nix/GHC build were not run, per the review rules; the oracle GHC was
invoked only by the harness's own `--numeric-version` call during one capture
probe in the scratchpad.

Probe scripts live in the session scratchpad under `c6d/`. Nothing was written
into any repository or worktree tree.
