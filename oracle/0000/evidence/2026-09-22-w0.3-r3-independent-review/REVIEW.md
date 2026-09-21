# W0.3 third attempt — independent adversarial review (r3)

- **Target:** WP W0.3, branch `agent/grok/w0.3-build-layout-r3`, tip `4d526350`, base `90cae61d` (= current `master`; `git merge-base` confirms)
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout-r3` — `git status --porcelain` EMPTY at review start and end (FACT)
- **Shape:** 6 commits, 13 files, 1374 insertions, 73 deletions
- **Predecessors:** `4bdfac43` (r1, DO-NOT-INTEGRATE, B3-1..B3-18); `eb168e94` (r2, DO-NOT-INTEGRATE, B3R-1..B3R-17). Both prior reviews read in full.
- **Reviewer:** fresh read-only context. No repository tree modified; no git mutation; no push; no `make check`/`ready`/`check-report`/`clean`; no Nix realisation (two `nix eval` calls, evaluation only).
- **Host:** load average above 100 throughout; every test run used `timeout 900`. No run below is reported as passing unless I saw it finish; nothing is INCONCLUSIVE in this review.

---

## VERDICT: DO-NOT-INTEGRATE

Two blocking findings, both new on this tip, plus one ordering obligation that
the governor must satisfy in the same integration step.

1. **B3T-1 (HIGH, VERIFIED-BY-EXECUTION).** The branch renamed the two
   `Hub.o` gate inputs in `scripts/worktree_bootstrap.py` from the real
   directory `…-bootstrap-unique-**fix**-surface` to
   `…-bootstrap-unique-**supply**-surface`, which **does not exist anywhere in
   the repository**. `make worktree-bootstrap` now exits 1 with
   `missing donor product` for both files, so D10 worktree bootstrap is broken
   and the two inputs that
   `tests/provenance/test_optp_stage2_rev49_t1b_bootstrap_unique_fix_surface_020000Z.py:71-73`
   requires never arrive in a bootstrapped worktree. Master is correct; this is
   a regression introduced by r3, outside any named review item, and the
   branch's own tests cannot see it because the test constants were edited in
   lockstep.
2. **B3T-2 (HIGH, VERIFIED-BY-EXECUTION).** Commit `2e565d00`, message
   *"Record W0.3-r2 independent review evidence **unchanged**"*, commits a copy
   of the r2 review that is **not** byte-identical to the scratch original:
   sha256 `80ff3a17…` committed versus `eab78e77…` on disk, 3 hunks, 7 lines
   removed and 8 added. Every one of the three hunks upgrades a
   verdict-relevant result in the branch's favour (the r2 reviewer's
   `tests.goal0005.test_order` **INCONCLUSIVE / rc 124** becomes **OK, 7 tests,
   393.477 s**). The delegated slice must not restate the independent review
   that judges it (AGENTS.md rule 6, INV-TEST-001/002); this needs governor
   reconciliation before the evidence is accepted.
3. **B3T-3 (HIGH by construction, VERIFIED-BY-READING + dry run).** At this tip
   `make check` has 34 leaves and **four of them are red on master today**:
   `bench-check` (no `tests/bench`), `jstg-reader-check` (no
   `tests/jstg_reader`), `rts-iface-check` (no `ghcjvm.rts.RtsIfaceCheck`) and
   `compiler-test` (no `jvm/compiler/test`; the new Nix attribute does not even
   evaluate). This is the intended consequence of taking option (a) of B3R-3,
   so it is not a defect in itself — but it converts integration into a
   **single all-or-nothing batch** and the governor must also reconcile the
   Makefile hunks that W0.7-r2 and W0.8-r2 still carry (B3T-4).

Everything the r2 verdict listed as blocking is otherwise fixed and verified by
execution: B3R-1 (regex) closed, B3R-2 (6.6 GB copy) closed via APFS clone with
a caveat (B3T-5), B3R-3 decided in the direction the coordinator's brief asked,
B3R-4 wired with the exact class names W0.7-r2/W0.8-r2 provide, B3R-6 (mkstemp)
closed, B3R-8 (fixture) closed, B3R-9 (refusals) closed, B3R-15 closed. The six
carried-forward items the r2 verdict said must be **recorded** are all named
with owners in `FOLLOWUPS.md`, including B3-12, which r2 flagged as silently
dropped. No protected path, no `MANIFEST.json`/`SHA256SUMS`, no oracle
expectation, no threshold, no goal and no ADR is touched.

### What must precede integration

- **B3T-1** — revert the `unique-fix-surface` → `unique-supply-surface` rename
  in `scripts/worktree_bootstrap.py:28,32`, `Makefile:204-205` and
  `tests/foundation/test_worktree_bootstrap.py:22-23`, and add the assertion
  that would have caught it (every `GATE_INPUTS` path that names a tracked
  `oracle/…` directory must exist in the repository).
- **B3T-2** — the governor restates or re-approves the committed r2 review so
  the committed bytes and the review of record agree, and the commit message
  stops claiming "unchanged" if they do not.
- **B3T-3 / B3T-4** — the batch order below, executed as one integration step,
  with W0.7-r2's and W0.8-r2's Makefile hunks reconciled by the coordinator
  (W0.3 owns the Makefile).

### May follow (recorded, not blocking)

B3T-5 (clone fallback still byte-copies 6.6 GB), B3T-6 (three more uncapped Nix
realisations on the `check` path), B3T-7, B3T-8, B3T-9.

---

## Master's current gate state (asked for explicitly)

**`master` at `90cae61d` is RED, and has been since the W0.3-r2 integrate.**
VERIFIED-BY-EXECUTION in the main tree:

```text
$ cd /Users/angerman/Projects/zw3rk/jvm-ghc && timeout 900 nix develop \
    --command python -m unittest tests.foundation.test_build_root_layout -v
ERROR: test_build_root_defaults_relative_then_abspath
  File ".../tests/foundation/test_build_root_layout.py", line 74, in …
  re.error: global flags not at the start of the expression at position 71
Ran 12 tests in 0.136s
FAILED (errors=1)
```

`tests/foundation/test_build_root_layout.py:76-77` on master still holds the
`(?m)` mid-alternation that r2 named B3R-1:

```python
        self.assertRegex(
            text,
            r"(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\$?\(BUILD_ROOT\)\)\s*$"
            r"|^(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\(BUILD_ROOT\)\)\s*$",
        )
```

Consequences on master right now (INFERENCE from the leaf sets, which I
computed from both Makefiles): `foundation-tests` is a `check` leaf and the
second prerequisite of `gate-infra`, so `make check`, `make gate-infra` and
`make ready` are red, and `make check-report` reports `foundation-tests FAIL`.
Every WP branch that rebases onto `90cae61d` inherits the red. Master therefore
carries a DO-NOT-INTEGRATE tip's defect, exactly as the coordinator's context
states. **The r3 tip fixes it** (B3T-11 below, 14/14 green).

---

## Findings

### B3T-1 (HIGH) — the two `Hub.o` gate inputs were renamed to a directory that does not exist; `worktree-bootstrap` is broken at the tip

`scripts/worktree_bootstrap.py:25-34` at the tip:

```python
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-supply-surface/runs/nondet-pair/a/Hub.o",
    ),
    (
        "file",
        "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-supply-surface/runs/nondet-pair/b/Hub.o",
    ),
```

The real directory (FACT, `ls oracle/0001/evidence/`) is
`2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-**fix**-surface`.
`git grep -l 'unique-supply-surface'` over the whole tree is **empty**;
`git grep -l 'unique-fix-surface'` returns 20+ tracked files including
`MANIFEST.json`, `SHA256SUMS`, the Makefile on master, and the provenance test
that consumes those two objects. The same rename was applied to
`Makefile:204-205` and to the test constants at
`tests/foundation/test_worktree_bootstrap.py:22-23`.

**Failure scenario.** An operator creates a delegated worktree for the next WP
and runs `make worktree-bootstrap DONOR=/Users/angerman/Projects/zw3rk/jvm-ghc`.
The donor genuinely has both `Hub.o` files, but at the `fix` path, so
`src.is_file()` is False for both and `main()` reaches:

```python
    if missing:
        for rel in missing:
            print(f"missing donor product: {rel}", file=sys.stderr)
        return 1
```

rc 1, and — because the loop appends to `missing` and `continue`s — the
forensics inputs that *did* copy stay, so the operator sees a partial bootstrap
with a non-zero exit and no hint that the path itself is wrong. If they force
past it, `tests/provenance/test_optp_stage2_rev49_t1b_bootstrap_unique_fix_surface_020000Z.py:71-73`
(`self.assertTrue(hub_a.is_file())`) fails in that worktree, which is precisely
the failure B3-3 existed to prevent.

**Why no test caught it.** The only consistency test,
`tests/foundation/test_worktree_bootstrap.py:test_gate_inputs_list_matches_makefile_comment`,
compares `--list-inputs` against the *same* module constants and then checks
only two substrings of the Makefile:

```python
        mk = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6", mk)
        self.assertIn("rev49-104500Z", mk)
```

Nothing asserts that a `GATE_INPUTS` path under `oracle/` exists in the
repository, and the synthetic donor in `_populate_donor` is built from the
(wrong) constants, so all 13 bootstrap cases pass.

**Confidence:** VERIFIED-BY-EXECUTION (directory listing, `git grep`, and the
`missing` branch read at `scripts/worktree_bootstrap.py:285-288`).

**Fix + test.** Revert the three files to `unique-fix-surface`; add

```python
    def test_every_oracle_gate_input_path_exists_in_this_repo(self) -> None:
        for kind, rel in GATE_INPUTS:
            if rel.startswith("oracle/") or rel.startswith("patches/"):
                p = ROOT / rel
                self.assertTrue(p.exists() or (ROOT / Path(rel).parent).exists(), rel)
```

(the `Hub.o` files themselves are untracked build products, so assert on the
tracked parent directory, which *is* in `MANIFEST.json`).

---

### B3T-2 (HIGH) — the committed copy of the r2 review is not byte-identical to the original, in a commit that says "unchanged", and every difference favours the branch

```text
$ git show agent/grok/w0.3-build-layout-r3:oracle/0000/evidence/2026-09-22-w0.3-r2-independent-review/REVIEW.md | shasum -a 256
80ff3a1755052dc5eb66cd2a7c5f5f9f1bb350f9116a4c4cf43122b56f24ae33  -
$ shasum -a 256 .../scratchpad/wave0-reviews/W0.3-R2-REVIEW.md
eab78e77cfab55ec6369c497171ed4d735808ea4a97cfd5327cdf49459dd9c0d
```

902 lines both; 52088 bytes committed versus 51644 on disk. `diff -u` reports 3
hunks, 7 `-` lines and 8 `+` lines. The substantive one, at the r2 review's
"Tests run" table:

```text
-| `timeout 900 … tests.goal0005.test_order -v` | **INCONCLUSIVE — rc 124 (timeout)**. …
+| `timeout 900` then `timeout 1800 … tests.goal0005.test_order -v` | **OK, 7 tests, 393.477 s, rc 0** …
```

and the ALWAYS-CHECK row for (g) is upgraded from `**PASS**` to
`**PASS (VERIFIED-BY-EXECUTION)**`, and the closing "Host conditions" paragraph
is rewritten from "could not be brought to completion inside a bounded timeout"
to "needed two attempts … **OK, 7 tests, 393.477 s**".

**Two hypotheses, stated as hypotheses.** (H1) The coordinator obtained the
1800 s rerun result after the r2 reviewer closed, and handed the r3 slice the
corrected text; the scratch file was simply not updated. (H2) The corrected
figures did not come from a run anyone saw. I cannot distinguish them from
inside this review: the scratch file's mtime (12:38:02) is **earlier** than the
commit (12:38:34), so the committed text was never the content of the scratch
file, and the r2 reviewer's own words say the rerun "was still queued at the
end of this review". Under H1 the record is fine but mislabelled; under H2 a
delegated slice has upgraded the independent review that judges it.

**Failure scenario.** The governor reads `oracle/0000/evidence/.../REVIEW.md`,
sees `tests.goal0005.test_order` **OK (7 tests)** and accepts the r2 READY line
without a quiet-host rerun. This is the round-Q pattern in the project's own
history: a disposition asserting a gate result the artefact does not itself
produce.

**Confidence:** VERIFIED-BY-EXECUTION for the non-identity and the exact diff;
PLAUSIBLE for which hypothesis holds.

**Fix.** The coordinator either (i) updates the scratch original to the text it
approved and re-commits with a message that says "as corrected by the
coordinator on <date>, rerun evidence attached", or (ii) restores the byte
copy. Either way, do not leave a commit message asserting "unchanged" over
changed bytes. An automatic guard is cheap: a `tests/foundation` case that
hashes every `oracle/0000/evidence/*independent-review/REVIEW.md` against a
recorded digest.

---

### B3T-3 (HIGH, ordering) — four of the 34 `check` leaves are red on today's master, so this tip is only integrable as one batch

Leaf arithmetic, computed from both Makefiles (FACT):

| Revision | `check` leaves | `CHECKS` | `gate-*` units | union of gates |
|---|---|---|---|---|
| `90cae61d` (master) | 32 | 32 | 11 | 32 |
| `4d526350` (tip) | 34 | 34 | 11 | 34 |

`set(check) == set(CHECKS) == union(gate-*)` at **both** revisions, symmetric
difference empty in both directions. **No leaf is dropped**: `set(master) -
set(tip)` is empty; the two added are `rts-iface-check` and `compiler-test`.
`make -n check` transcripts diffed: master 127 lines, tip 136 lines, and the
only semantic differences are the four `if [ -d tests/… ]` guards becoming bare
`discover` lines plus the two new leaves. Both dry runs rc 0.

Directory/class presence at `90cae61d` (FACT):

| Leaf | Needs | Present on master? |
|---|---|---|
| `primops-check` | `tests/primops` | yes (W0.5 integrated) |
| `conformance-check` | `tests/conformance` | yes (W0.6 integrated) |
| `bench-check` | `tests/bench` | **ABSENT** (W0.10 not integrated) |
| `jstg-reader-check` | `tests/jstg_reader` | **ABSENT** (W0.9-r2 not integrated) |
| `rts-iface-check` | `ghcjvm.rts.RtsIfaceCheck` | **ABSENT** (W0.7-r2 not integrated) |
| `compiler-test` | `jvm/compiler/test` | **ABSENT** (W0.8-r2 not integrated) |

The two new leaves do fail **loudly**, which is what the brief demanded — but
`compiler-test` fails with a Nix evaluation error, not a diagnostic. VERIFIED by
evaluation only (no realisation):

```text
$ nix eval --raw .#ghc-jvm-compiler-test.pname     → ghc-jvm-compiler-test   (rc 0)
$ nix eval --raw .#ghc-jvm-compiler-test.drvPath
… while evaluating attribute 'src' of derivation 'ghc-jvm-compiler-test-0.1'
  at …/nix/jvm-modules.nix:24:7
error: lib.fileset.toSource: `fileset` (/nix/store/…-source/jvm/compiler/test) is a path that does not exist.
    To create a file set from a path that may not exist, use `lib.fileset.maybeMissing`.
```

`pname` evaluates because `src` is lazy, so the attribute looks healthy to a
cheap probe and only explodes when built. LOW-severity sub-item: consider
`lib.fileset.maybeMissing` plus an explicit `jvm/compiler/test` existence check
in the Makefile recipe, so the operator reads *"W0.8 has not landed"* instead of
a fileset trace.

`rts-iface-check` is correctly aligned with the branch that will supply the
class: `agent/grok/w0.7-rts-iface-r2` (`00e525e7`) ships
`jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java` with `package ghcjvm.rts;` and
`public static void main`, and `agent/grok/w0.8-compiler-abi-r2` (`c8d04ddf`)
ships `jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java` with
`package ghcjvm.compiler;` and `public static void main`. The FQNs the Makefile
hardcodes match both (FACT).

**Answer to the coordinator's question 3:** the target fails loudly (it does not
skip), therefore **W0.7-r2 and W0.8-r2 must land WITH this commit, in the same
integration step** — not after it. Adding the leaves in W0.7/W0.8 instead is not
available: W0.3 owns the Makefile under the wave plan, and
`tests/foundation/test_java_test_classes_are_gated.py` goes red on the first of
W0.7/W0.8 to arrive without a naming target.

---

### B3T-4 (MEDIUM, governor action) — W0.7-r2 and W0.8-r2 still carry the *old* `compiler-test` recipe, so integrating them after this tip reverts B3R-4

`agent/grok/w0.7-rts-iface-r2:Makefile:256-261` and
`agent/grok/w0.8-compiler-abi-r2:Makefile:259-261` (FACT):

```make
rts-test: rts-test-build ## Run RTS Java harnesses (SelfCheck + RtsIfaceCheck)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RtsIfaceCheck
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.SelfCheck

compiler-test: compiler-build ## Compiler module placeholder (corpus suites live under gate-goals)
	@test -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"
```

Both branches are based on a pre-W0.3-r3 master and both rewrite the same
Makefile region W0.3-r3 rewrites. Two concrete risks when they are rebased:

1. If the conflict is resolved in their favour, `compiler-test` reverts to
   `test -f` — B3R-4/B3-11 silently reopen and `CompilerAbiCheck` never runs,
   while `make check` stays green. That is a skip that reports green.
2. W0.7-r2 also attaches `RtsIfaceCheck` to `rts-test` (not a `check` leaf).
   Keeping both wirings runs the harness twice; keeping only `rts-test`'s leaves
   `rts-iface-check` red.

**Fix.** The coordinator resolves every Makefile hunk in favour of W0.3-r3,
drops W0.7-r2's `rts-test`/`compiler-test` Makefile delta, and reruns
`tests.foundation.test_build_root_layout` (its
`test_compiler_test_runs_compiler_abi_check_not_test_f` case asserts
`assertNotIn("test -f", body)` and so detects risk 1) plus
`tests.foundation.test_java_test_classes_are_gated`.

---

### B3T-5 (MEDIUM) — B3R-2's fallback does not refuse; on a non-APFS or cross-volume donor it still byte-copies 6.6 GB

`scripts/worktree_bootstrap.py:106-121`:

```python
    cloned = subprocess.run(
        ["cp", "-Rc", str(src), str(dest)],
        capture_output=True,
        text=True,
    )
    if cloned.returncode == 0 and dest.exists() and not dest.is_symlink():
        return "clone"
    # Fall back to a byte copy only when clone is unavailable.
    if dest.exists() or dest.is_symlink():
        if dest.is_dir() and not dest.is_symlink():
            shutil.rmtree(dest)
        else:
            dest.unlink(missing_ok=True)
    shutil.copytree(src, dest, symlinks=False, ignore_dangling_symlinks=False)
```

The coordinator's brief for r3 asked for "a fallback that **REFUSES** rather
than copies 6.6 GB". This falls through to `shutil.copytree`, and
`docs/operations/BUILD-LAYOUT.md` is honest about it ("APFS `cp -Rc` clone,
byte-copy fallback"). The free-space floor is the only brake, and it is
`20 * 1024 * 1024 * 1024` bytes of *free* space — a volume with 21 GiB free
passes the floor and then absorbs a 6.6 GB copy, which is the RESOURCE-BUDGETS
condition the floor was meant to protect. `clonefile` also silently degrades
across volumes and on non-APFS filesystems, and `cloned.stderr` is captured and
discarded, so the operator is never told the clone failed.

**Failure scenario.** A donor on an external or non-APFS volume, or a worktree
created on a second disk: `cp -Rc` returns non-zero, 6.6 GB is byte-copied per
worktree, and with several active worktrees the 60 GiB all-worktrees soft cap is
crossed with no message naming the cause.

**Confidence:** CONFIRMED-BY-READING. Not verified by execution: I did not run a
real bootstrap (the brief forbids it), and the branch's own
`test_dir_copy_invokes_cp_rc` only greps the source text for `["cp", "-Rc"`.

**Fix.** Either refuse when the clone fails (`return 2` with the `cp` stderr
quoted, and `--allow-byte-copy` to opt in), or require
`free >= FLOOR + measured tree size` before the fallback. Test: monkeypatch
`subprocess.run` to fail and assert rc 2 and that `dest` does not exist.

---

### B3T-6 (MEDIUM) — three new unsupervised Nix realisations were added to the `check` path while the wall-clock cap is deferred to `W0.3d`

`make -n check` at the tip adds (FACT, from the transcript diff):

```text
make --no-print-directory jvm            # jstg-reader-check
python3 scripts/jvm_module_install_nix.py rts / compiler / rts-test
make --no-print-directory rts-test-build # rts-iface-check
make --no-print-directory compiler-test-build
python3 scripts/jvm_module_install_nix.py compiler-test
```

`scripts/jvm_module_install_nix.py` still has no wall-clock timeout and no
process-group supervision — that is B3-10/B3R-10, which `FOLLOWUPS.md` defers to
`W0.3d-nix-module-timeout`. The r3 tip therefore *increases* the number of
uncapped realisations on the gate path while the cap is outstanding. Compare
`Makefile:229`, where the frontend build is wrapped in `timeout 1200`. Against
AGENTS.md rule 9 ("external processes are supervised") in spirit, though no
hard cap is breached by reading.

**Confidence:** CONFIRMED-BY-READING (dry-run transcript plus the script).
**Fix.** Pull `W0.3d` forward, or wrap the three new recipe lines in `timeout`
now; it is a two-line change per recipe.

---

### B3T-7 (LOW) — duplicated unreachable branch, and `--dry-run` cannot be used on the paths it would most help

`scripts/worktree_bootstrap.py:251-255`:

```python
        if args.dry_run and not args.force:
            return 0
        if args.dry_run and args.force:
            # --dry-run wins: list only.
            return 0
```

Both arms return 0; this is `if args.dry_run: return 0`. Separately, the
main-working-tree refusal (`:207`) and the free-space refusal (`:216`) run
*before* the listing block, so `--dry-run` against the main tree, or on a nearly
full volume, exits 2 without printing what it would have done — the one case
where an operator most wants the listing. LOW, cosmetic plus a small usability
trap.

---

### B3T-8 (LOW) — B3R-14 survives and is the one r2 item `FOLLOWUPS.md` does not name

```text
$ git diff --check 90cae61d..agent/grok/w0.3-build-layout-r3
oracle/0000/evidence/2026-09-22-w0.3-r2-independent-review/REVIEW.md:678: trailing whitespace.
++**Recorded:** 2026-09-22
rc=2
```

One line, inside the committed evidence copy (a Markdown hard line break), so it
cannot be fixed without touching the "unchanged" copy — which interacts with
B3T-2. `FOLLOWUPS.md` names B3-7, B3-9/B3R-12, B3-10/B3R-10, B3-11/B3R-11,
B3-12, B3-13/B3R-13, B3R-5 and B3R-7, and declares B3-14 closed; B3R-14 is the
only r2 item neither fixed nor named. B3R-15 (unused `sys` import) *is* fixed in
both scripts (`-import sys` in each).

---

### B3T-9 (LOW) — the live-state `wp-next` assertion is now weak, which is correct but worth recording

`tests/foundation/test_wp_next.py:test_real_goal_state_exits_zero` now asserts
only `rc == 0` and `assertIn("---", r.stdout)`. `scripts/wp_next.py:60` prints
`---` unconditionally, so the case is a smoke test, not a behaviour assertion.
That is the right answer to B3R-8 (the NEXT assertion moved to
`tests/foundation/fixtures/wp_next_goal_state.json`, exercised by
`test_fixture_state_lists_next`, which passes). Recorded so nobody later reads
the weakened case as coverage of live state.

---

### B3T-10 (INFO, not a defect) — what the r2 verdict asked for and got

| r2 item | Status at `4d526350` | Evidence |
|---|---|---|
| B3R-1 regex | **FIXED** | 14/14 green (run A) |
| B3R-2 6.6 GB copy | **FIXED with caveat** | `cp -Rc` + 20 GiB floor; see B3T-5 |
| B3R-3 fail-open decision | **DECIDED (option a)** | leaves unguarded; `test_suite_leaves_are_unguarded` asserts it |
| B3R-4 `RtsIfaceCheck` / `CompilerAbiCheck` | **FIXED** | both in `check`, `CHECKS`, `gate-jvm`; class names match W0.7-r2/W0.8-r2 |
| B3R-5 `$(MAKE) jvm` in `jstg-reader-check` | **FIXED** | visible in `make -n check` |
| B3R-6 fixed JAR staging name | **FIXED** | `mkstemp` in both scripts, `.jar.tmp` gone |
| B3R-7 publish window | **NAMED** `W0.3i-atomic-module-publish` | |
| B3R-8 live-state assertion | **FIXED** | fixture; see B3T-9 |
| B3R-9 bootstrap refusals | **FIXED** | 13/13 green (run C), incl. 4 negatives |
| B3R-10..B3R-13, B3-7, B3-9..B3-14 | **NAMED** `W0.3b`..`W0.3i` | `FOLLOWUPS.md` |
| B3R-14 whitespace | **OPEN, unnamed** | B3T-8 |
| B3R-15 unused import | **FIXED** | |
| B3R-17 `make validate` red from stale manifest | **expected** | wave-plan rule: no hashes on WP branches |

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all 6 commits | **PASS** — both fields exact on every commit |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | **PASS** — full `%B` of all 6 read; a case-insensitive grep for `co-authored`, `cursor`, `generated by`, `claude`, `assistant`, `noreply` over all bodies returns nothing |
| (b) does not touch `MANIFEST.json` / `SHA256SUMS` | **PASS** — not in `git diff --name-status` |
| (b) does not touch `goals/`, `state/`, `docs/adr/`, `*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — the 13 changed paths are `Makefile`, `flake.nix`, `nix/jvm-modules.nix`, 3 × `scripts/*.py`, `docs/operations/BUILD-LAYOUT.md`, 4 × `tests/foundation/*`, 2 × `oracle/0000/evidence/*` |
| (c) new `.py` carry SPDX Apache-2.0 | **PASS (n/a)** — no new `.py`; all three modified scripts retain line 2 SPDX |
| (c) new `.md` carries the SPDX comment | **PASS** — `FOLLOWUPS.md:1` `<!-- SPDX-License-Identifier: Apache-2.0 -->`. The committed `REVIEW.md` has none, which matches the existing evidence-copy precedent and is required by "copy unchanged" (see B3T-2 for the separate problem with that claim) |
| (c) new `.json` fixture | **n/a** — JSON has no comment syntax; `tests/foundation/fixtures/wp_next_goal_state.json` carries none, consistent with other fixtures |
| (d) every new test module reachable from `check` | **PASS** — no new test *module*; the new cases land in three existing `tests/foundation/test_*.py`, discovered by `foundation-tests`, which is in `check` and `gate-infra`. Verified by execution: the new cases ran |
| (d) no test skips silently when a build product is missing | **PASS for the targets** — the four fail-open guards are gone and both new leaves run a real `java` main; `test_suite_leaves_are_unguarded` and `test_compiler_test_runs_compiler_abi_check_not_test_f` enforce it. **Residual:** `frontend-test:` is still `@test -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"` (`Makefile:232-233`), named `W0.3e-frontend-module-gate`. No `skipTest`/`skipUnless` in any new case |
| (e) no test hooks in production classes | **PASS** — no `jvm/` file touched |
| (e) case counts are distinct behaviours, not loop-padded | **PASS** — 44 cases over the three modules; the new ones are `compiler_test_runs_compiler_abi_check_not_test_f`, `suite_leaves_are_unguarded`, `dir_copy_invokes_cp_rc`, `refuses_low_free_space`, `refuses_existing_without_force`, `force_lists_then_replaces`, `dry_run_writes_nothing`, `refuses_main_working_tree`, `fixture_state_lists_next` — nine distinct behaviours, four of them negatives, no parameterised padding |
| (f) commits small, coherent, one concern each | **PASS** — 6 commits: evidence, bootstrap, JAR staging, Nix module, Makefile wiring, tests+docs. Scripts precede the Makefile that calls them; tests last |
| (f) buildable | **FAIL at integration scope** — `foundation-tests` is green at the tip (44/44), but `make check` cannot pass until the batch partners land (B3T-3), and `make worktree-bootstrap` is broken (B3T-1) |
| (g) `Goal-0005-Category:` trailer where required | **PASS (n/a)** — `LOWERING` at `tests/goal0005/test_order.py:32-33` is `("jvm/", "frontend/", "jstg2/", "scripts/ghc_jvm.py", "scripts/goal0005_classify.py", "scripts/goal0005_audit.py")`. None of the 13 changed paths matches; `nix/jvm-modules.nix` is not `jvm/`, and `scripts/ghc_jvm.py` is untouched on this branch. No trailer required, and none is present. `tests.goal0005.test_order` not rerun (≈400-660 s under load; no changed path can affect it) |
| (h) no absolute machine paths or secrets in committed content | **PASS** — added lines, excluding the committed review copy, contain no `/Users/` or `/home/` |
| (i) stayed inside the WP allowlist | **PASS** — Makefile, `flake.nix`, `nix/`, build `scripts/`, `docs/operations/`, `tests/foundation/`, `oracle/0000/evidence/`. `nix/jvm-modules.nix` adds a W0.8 *module definition* but no `jvm/` source, which is W0.3's build-layout remit |
| (i) did not do another WP's work | **PASS with one note** — the `ghc-jvm-compiler-test` attribute and `compiler-test-build*` targets exist for W0.8's benefit, which is the correct division (W0.3 owns build wiring, W0.8 owns the class); but see B3T-4, because W0.7-r2/W0.8-r2 also edit this Makefile region |
| Extra: committed r2 review byte-identical to the original | **FAIL** — B3T-2 |
| Extra: no `check` leaf dropped vs master `90cae61d` | **PASS** — `set(master) - set(tip)` empty; 32 → 34 leaves; `check == CHECKS == union(gate-*)` at both revisions |
| Extra: `.PHONY` covers the new targets | **PASS** — `compiler-test-build`, `compiler-test-build-fast`, `rts-iface-check` added to the `.PHONY` line at `Makefile:13` |
| Extra: `make help` documents every new target | **PASS** — rc 0; `rts-iface-check`, `compiler-test`, `compiler-test-build`, `compiler-test-build-fast` all carry `##` text |
| Extra: `make -n worktree-bootstrap` guard | **PASS** — rc 0; `DONOR` empty falls through to `$GHC_JVM_DONOR` then `exit 2` (the r2 finding B3R-9's unreachable fallthrough is fixed); `FORCE=1` appends `--force`. No real bootstrap run |
| Extra: javac flags / JAR determinism preserved for the new module | **PASS** — `ghc-jvm-compiler-test` goes through the same `mkJavaModule` (`--release 25 -Xlint:all -Werror`, `--no-manifest`, `--date=2000-01-01T00:00:00Z`, `LC_ALL=C sort`) |
| Extra: `flake.lock` unchanged | **PASS** — not in the diff |
| Extra: new flake output evaluates | **PARTIAL** — `pname` yes, `drvPath` **no** (missing `jvm/compiler/test`; B3T-3) |
| Extra: worktree clean, no committed hashes | **PASS** — `git status --porcelain` empty; `make validate` expected red from the stale manifest per the wave-plan rule |

---

## Tests run

Read-only. Main tree = `/Users/angerman/Projects/zw3rk/jvm-ghc` (master `90cae61d`);
r3 = `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout-r3` (`4d526350`).

| Command | Result |
|---|---|
| main tree: `timeout 900 nix develop --command python -m unittest tests.foundation.test_build_root_layout -v` | **FAILED (errors=1), 12 tests, 0.136 s** — `re.error: global flags not at the start of the expression at position 71`. This is the blocking evidence that **master is red** |
| r3: same command | **OK, 14 tests, 0.107 s, rc 0** — B3R-1 closed by execution |
| r3: `timeout 900 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated tests.foundation.test_gate_covers_all_suites tests.foundation.test_wp_next -v` | **OK, 17 tests, 1.116 s, rc 0** — includes `test_every_jvm_test_entry_is_named_by_a_makefile_target`, `test_gate_star_union_equals_check_leaves`, `test_fixture_state_lists_next` |
| r3: `timeout 900 nix develop --command python -m unittest tests.foundation.test_worktree_bootstrap -v` | **OK, 13 tests, 5.725 s, rc 0** — four negatives printed their REFUSE lines. Note: all 13 pass **with the wrong `Hub.o` path** (B3T-1) |
| r3: `timeout 600 make -n check` | **rc 0**, 136 lines |
| main tree: `timeout 600 make -n check` | **rc 0**, 127 lines; diffed against the tip |
| r3: `timeout 300 make -n worktree-bootstrap` and `… DONOR=/tmp/x FORCE=1` | **rc 0** both; guard and `--force` passthrough confirmed; no bootstrap executed |
| r3: `timeout 300 make help` | **rc 0**; new targets documented |
| r3: `nix eval --raw .#ghc-jvm-compiler-test.pname` | **`ghc-jvm-compiler-test`**, rc 0 (evaluation only) |
| r3: `nix eval --raw .#ghc-jvm-compiler-test.drvPath` | **eval error** — `lib.fileset.toSource: … jvm/compiler/test … does not exist` (evaluation only) |
| `git diff --check 90cae61d..4d526350` | 1 trailing-whitespace line, rc 2 (B3T-8) |
| `shasum -a 256` of the committed vs scratch r2 review; `diff -u` | different digests, 3 hunks (B3T-2) |
| Makefile leaf / CHECKS / gate-union / PHONY set arithmetic (Python, both revisions) | as tabulated in B3T-3 |
| `ls oracle/0001/evidence/` + `git grep -l unique-supply-surface` / `unique-fix-surface` | no such directory; zero hits versus 20+ (B3T-1) |
| Cross-branch reads: `agent/grok/w0.7-rts-iface-r2`, `agent/grok/w0.8-compiler-abi-r2` Makefiles and Java class headers | class FQNs match; old `compiler-test` recipe still present (B3T-4) |

Counts: 12 cases on master (1 error). On the branch, run A 14 + run B 17 + run C 13 = 44 cases, all green.

**Not run, and why.** `tests.goal0005.test_order` (≈400-660 s and the branch
touches no `LOWERING` path — closed by reading instead, see ALWAYS-CHECK (g));
`make check` / `check-report` / `ready` / `validate` (forbidden by the brief, or
red for the known stale-manifest reason); any Nix realisation; any real
`worktree-bootstrap`.

### Retracted hypotheses

- *"The new `ghc-jvm-compiler-test` attribute breaks flake evaluation for every
  consumer, so `nix-realization-evaluate-check` goes red."* **REFUTED.**
  `nix-realization-evaluate-check` runs
  `tests.provenance.test_nix_path_info_store_local_049000Z`, not a flake
  evaluation, and nothing in `check` evaluates all flake outputs. The eval error
  is reachable only through `compiler-test-build`.
- *"`compiler-test` is a new target and may collide with an existing one."*
  **REFUTED.** `compiler-test` exists on master (as a `test -f` placeholder);
  this tip redefines its recipe and promotes it to a `check` leaf. The collision
  risk is with the W0.7/W0.8 branches instead (B3T-4).
- *"Dropping `import sys` could break an error path in the two build scripts."*
  **REFUTED by reading:** neither script references `sys` after the change.

---

## Integration order that makes master green again

Master is red **now**, and the only branch that can fix it is this one, so the
batch cannot be deferred. Because this tip takes B3R-3 option (a) — unguarded
leaves — every directory- and class-providing branch must arrive in the **same
integration step**. `check` may be red *between* commits inside the step; it must
be green at the end, and the governor should not publish a green claim until it
is.

**One batch, in this order:**

1. **W0.3-r3**, after B3T-1 is reverted and B3T-2 is reconciled. First, because
   it owns the Makefile and it alone repairs master's `foundation-tests`.
2. **W0.5 / W0.6** — already on master (`tests/primops`, `tests/conformance`
   present). Nothing to do.
3. **W0.9-r2** (`4f26f635`) — supplies `tests/jstg_reader`, closing
   `jstg-reader-check`. Integrate verdict on file.
4. **W0.10** (`94581a27`) — supplies `tests/bench`, closing `bench-check`.
   Integrate verdict on file.
5. **W0.7-r2** (`00e525e7`) — supplies `ghcjvm.rts.RtsIfaceCheck`, closing
   `rts-iface-check`. **Drop its Makefile delta** (B3T-4).
6. **W0.8-r2** (`c8d04ddf`) — supplies `jvm/compiler/test/…/CompilerAbiCheck.java`,
   closing `compiler-test` and making `ghc-jvm-compiler-test` evaluable.
   **Drop its Makefile delta** (B3T-4).
7. Then, and only then, `make hashes` once and run `make check-report` to
   establish the new green baseline. Steps 3-6 are order-independent among
   themselves; each touches disjoint paths apart from the Makefile region named
   in B3T-4, which the coordinator owns.
8. **W1.20-r2** (`b1d95b30`) independently, after the batch, since it does not
   add or consume a `check` leaf that W0.3 defines.

**The alternative**, if the governor will not hold five branches in one step:
W0.3-r3 lands alone with the B3R-1 fix and *without* `rts-iface-check`,
`compiler-test`, `bench-check` and `jstg-reader-check` in `check`/`CHECKS`, and
each suite branch adds its own leaf as it arrives. That contradicts the
coordinator's brief and the wave plan's single-Makefile-owner rule, and it
re-opens the window in which a landed suite runs in no gate — but it does get
master green in one commit. This is a governor decision, not a reviewer's; I
record both because master being red makes the choice urgent.

---

## Host conditions during this review

Load average above 100 for the whole review (the brief's premise; not
re-measured by me). Every test used `timeout 900`. All four unittest runs
completed well inside it (0.1-5.7 s each once the devShell was warm); the two
`nix eval` calls completed; the `make -n` dry runs completed. **No run in this
review timed out, so nothing is reported as INCONCLUSIVE**, and no conclusion
rests on a run I did not see finish.
