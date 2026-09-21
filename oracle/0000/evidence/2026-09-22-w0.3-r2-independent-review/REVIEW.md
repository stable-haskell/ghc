# W0.3 second attempt — independent adversarial review (r2)

- **Target:** WP W0.3, branch `agent/grok/w0.3-build-layout-r2`, tip `eb168e94`, base `7ad62300` (master)
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout-r2` — `git status --porcelain` EMPTY at review start and at review end (FACT)
- **Shape:** 9 commits, 15 files, 2213 insertions, 32 deletions
- **First attempt:** `4bdfac43`, DO-NOT-INTEGRATE, findings B3-1..B3-18
- **Reviewer:** fresh read-only context. No repository tree was modified; no git mutation, no push, no `make check`/`ready`/`check-report`/`clean`, no Nix realisation.

---

## VERDICT: DO-NOT-INTEGRATE

Three blockers. Two are mechanically demonstrated on this tip; the third is a
missing gate-wiring obligation that breaks the integration order this WP exists
to enable. A fourth item (B3R-3) is a governor decision that has to be made
before the order can be fixed.

1. **B3R-1 (HIGH, VERIFIED-BY-EXECUTION).** The branch's own new foundation
   test does not compile its regex on the pinned interpreter.
   `tests/foundation/test_build_root_layout.py:74-78` puts `(?m)` in the middle
   of an alternation, so `re.compile` raises. `foundation-tests` — a `check`
   leaf and a `gate-infra` prerequisite — is RED at the tip for a reason
   that has nothing to do with the stale manifest. `make check`, `make
   check-report`, `make ready` and `make gate-infra` are all red. The READY
   line's "module gate: foundation layout/bootstrap/wp_next/gate-suites +
   test_order = OK (38)" is not reproducible on Python 3.12.14.
2. **B3R-2 (HIGH, VERIFIED-BY-EXECUTION).** `make worktree-bootstrap` now
   copies a **6.6 GB** directory and a **165 MiB** file into every worktree, to
   satisfy two assertions that only test `is_file()` / `is_dir()`. Against
   `docs/operations/RESOURCE-BUDGETS.md` (single worktree soft 20 GiB, all
   active worktrees soft 60 GiB) and AGENTS.md rule 10, on a volume with 254 GB
   free. The first review's fix text explicitly warned "the file is ~large —
   copy only what the assertion reads"; the branch copied the whole tree.
3. **B3R-4 (HIGH, CONFIRMED-BY-READING).** The Makefile does not gate W0.7's
   `RtsIfaceCheck` or W0.8's `CompilerAbiCheck`. Both are new Java classes with
   `public static void main` under `jvm/*/test`;
   `tests/foundation/test_java_test_classes_are_gated.py:133` globs exactly
   `jvm/*/test`. W0.3 owns the Makefile, so neither branch may add its own
   leaf. Integrating W0.7 or W0.8 after this W0.3 tip turns `foundation-tests`
   red on master. W0.8 is worse: `jvm/compiler/test` is compiled by **neither**
   build path (both use `jvm/compiler/src`), so the class cannot even be run.

Everything the coordinator listed as a blocker for the first attempt is
genuinely fixed except the parts recorded below, and the four required
suite leaves exist. The fixes are real and verified: B3-1, B3-2, B3-3, B3-4,
B3-5, B3-6 (partially), B3-7 (recorded scope split), B3-8, B3-16 all clear.
No oracle, expected result, threshold, normalizer or freeze was touched; no
`state/`, `goals/`, `docs/adr/`, `MANIFEST.json` or `SHA256SUMS` write; the
committed copy of the first review is byte-identical.

### What must precede integration

- B3R-1 (one-line regex fix + rerun `foundation-tests`).
- B3R-2 (stop copying 6.6 GB; see the fix).
- B3R-4 (`rts-iface` leaf naming `RtsIfaceCheck`; a `compiler-test` module
  that compiles and runs `jvm/compiler/test`; both in a `gate-*` and in
  `check`/`CHECKS`, which the computed-union test then enforces).
- B3R-3 must be **decided** by the governor, not by the subagent: the four new
  leaves are deliberately fail-open and the coordinator's brief asked for the
  opposite. Either accept the fail-open in writing with an expiry, or land the
  wiring together with the branches that add the directories.

### May follow (recorded, not blocking)

B3R-5..B3R-16. Note that five of the first review's follow-ups (B3-9, B3-10,
B3-11, B3-13, B3-14) are **neither fixed nor recorded anywhere** on the branch
or in `coord/` — only inside the committed copy of the review that named them.
The verdict asked for them as "r2, separate commits".

---

## Findings

### B3R-1 (HIGH) — the branch's own new test cannot compile its regex; `foundation-tests` is red at the tip

`tests/foundation/test_build_root_layout.py:71-78`:

```python
    def test_build_root_defaults_relative_then_abspath(self) -> None:
        text = _makefile()
        self.assertRegex(text, r"(?m)^BUILD_ROOT\s*\?=\s*\.build\s*$")
        self.assertRegex(
            text,
            r"(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\$?\(BUILD_ROOT\)\)\s*$"
            r"|^(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\(BUILD_ROOT\)\)\s*$",
        )
```

The two string literals concatenate into one pattern whose second alternative
begins `|^(?m)^…`. Python has rejected a non-leading global inline flag since
3.11.

Run in the worktree (VERIFIED-BY-EXECUTION):

```text
$ timeout 600 nix develop --command python -m unittest \
    tests.foundation.test_build_root_layout tests.foundation.test_worktree_bootstrap \
    tests.foundation.test_wp_next tests.foundation.test_gate_covers_all_suites -v
ERROR: test_build_root_defaults_relative_then_abspath
  re.error: global flags not at the start of the expression at position 71
Ran 31 tests in 1.077s
FAILED (errors=1)
```

Confirmed independent of the interpreter path (both the devShell `python`
and `/usr/bin/python3` are 3.12.14 here, and both refuse the pattern).

**Failure scenario.** `foundation-tests` is the 5th of `check`'s 32 leaves (`Makefile:146`) and
`gate-infra`'s second prerequisite (`Makefile:183`). After integration
`make check` stops there, `make check-report` reports `foundation-tests FAIL`,
and `make ready` is red. Every WP branch that rebases onto the new master
inherits the red. This is the same class of defect as round Q of Goal 0005: a
disposition claiming a gate result that the artefact does not produce.

**Fix.** Delete the second alternative and the duplicate flag:

```python
        self.assertRegex(
            text,
            r"(?m)^override BUILD_ROOT\s*:=\s*\$\(abspath \$\(BUILD_ROOT\)\)\s*$",
        )
```

The assertion then passes against `Makefile:8` as written. Rerun
`tests.foundation.test_build_root_layout` and state the count in the READY
line from the rerun, not from the earlier one.

**Tests.** The module already has `test_makefile_exports_absolute_build_root`,
which executes `make` and is the stronger form of the same property
(VERIFIED: it passes). Consider keeping only that one.

---

### B3R-2 (HIGH) — `worktree-bootstrap` copies 6.6 GB per worktree to satisfy an `is_dir()` assertion

`scripts/worktree_bootstrap.py:27-36`:

```python
    (
        "file",
        ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/"
        "cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc",
    ),
    (
        "dir",
        ".cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14",
    ),
```

Measured in the main tree (VERIFIED-BY-EXECUTION):

```text
$ du -sh .cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14
6.6G
$ ls -l .cache/forensics/9zx9g6p3…/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc
-r-xr-xr-x 1 angerman staff 173508272 …
$ df -h /Users/angerman | tail -1
/dev/disk3s1s1  3.7T  3.4T  254G  94% /
```

What the consumers actually assert:

- `tests/provenance/test_cabal_placeholder_residual_114500Z.py:61-62` —
  `assertTrue(copy.is_dir(), copy)`. Existence of the **directory**. Nothing
  inside it is read.
- `tests/provenance/test_stage1_codesign_repair.py:96-97` — `is_file()` **and**
  `_sha256(PRESERVED) == h["original_copy_sha256_before"]`, so that 165 MiB
  file's bytes genuinely are needed.

**Failure scenario.** D10 tells an agent to run `make worktree-bootstrap DONOR=…`
in each new worktree. `docs/operations/RESOURCE-BUDGETS.md:48-56` sets a 20 GiB
soft / 40 GiB hard cap per worktree and 60 GiB soft / 100 GiB hard across all
active worktrees. Roughly 6.8 GB per bootstrap; the nine Wave 0 worktrees
currently in play would add about 61 GB of duplicated forensics on a volume
that is already 94% full. The copy is a single `shutil.copytree` with no
timeout, no progress output and no process-group supervision (AGENTS.md rule 9,
and the "no observable output for 10 minutes" soft incident in the budgets).

**Fix.** Preferred: clone instead of copy. The volume is APFS, so
`cp -Rc <src> <dst>` (or `clonefile(2)`) makes the 6.6 GB tree effectively
free and still produces regular files, not symlinks — the property D10/IF-2
cares about. Fall back to a byte copy only when `cp -Rc` fails, and say which
happened in the record. Alternative, and better long-term: change the
assertion in `test_cabal_placeholder_residual_114500Z.py` to name one specific
small file inside the preserved copy, then copy only that file — but that test
is a provenance oracle consumer, so the change belongs to whoever owns
`tests/provenance/`, not to W0.3 (INV-TEST-001).

**Tests.** (+) bootstrap into a scratch dest and assert the forensics tree is a
directory of regular files; (−) assert the bootstrap refuses to proceed when
the projected byte count exceeds a stated cap unless `--allow-large`;
(boundary) a donor whose forensics tree is already a clone.

**Note (positive, VERIFIED-BY-EXECUTION).** The end-to-end copy works and
produces no symlinks. With a synthetic donor built from `--list-inputs`, in a
scratch destination outside any repository:

```text
copied patches/ghc/sentinel/build/Sentinel.o
copied patches/ghc/sentinel/build/Sentinel.hi
copied …/runs/nondet-pair/a/Hub.o
copied …/runs/nondet-pair/b/Hub.o
copied .cache/forensics/9zx9g6p3…/bin/ghc
copied .cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-…
worktree-bootstrap: ok      (rc 0; `find dest -type l` empty)
```

And the `GATE_INPUTS` list matches the consumers **exactly**: the recorded
value in `characterization.json` is
`.cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14`,
character for character the sixth `GATE_INPUTS` entry. B3-3 is closed on
content; B3R-2 is about cost.

---

### B3R-3 (MEDIUM, governor decision) — the four new Wave-0 leaves are deliberately FAIL-OPEN, which is the opposite of what the brief asked

`Makefile:108-115` (the first of four, same shape):

```make
# Wave 0 suite leaves. Targets always exist; when the suite directory is
# absent the recipe exits 0 (fail-open until that WP lands). When present,
# discover/check runs and fails closed. See docs/operations/BUILD-LAYOUT.md.
bench-check: ## Run measurement-only bench suite (W0.10)
	@if [ -d tests/bench ]; then $(PYTHON) -m unittest discover -s tests/bench; \
	else echo "bench-check: tests/bench absent (W0.10 not landed)"; fi
```

The coordinator's brief said the target "must fail loudly when the directory is
missing, or the wiring must land only with the branch that adds the directory."

**Correcting the premise the brief states** (VERIFIED-BY-EXECUTION, Python
3.12.14, in a scratch directory):

```text
$ python3 -m unittest discover -s nosuchdir
ImportError: Start directory is not importable: 'nosuchdir'      rc=1
$ python3 -m unittest discover -s emptysuite
Ran 0 tests … NO TESTS RAN                                        rc=5
```

So an **unguarded** target already fails loudly, both for a missing directory
(rc 1) and for a present-but-empty one (rc 5). The guard is therefore not
protecting against a silent green in `discover`; it exists solely so this
branch can integrate before W0.5/W0.6/W0.9/W0.10. That is a legitimate
trade — but it is a fail-open the brief refused, and it carries no expiry.

`make -n check` at the tip, rc 0 (VERIFIED-BY-EXECUTION):

```text
else echo "bench-check: tests/bench absent (W0.10 not landed)"; fi
else echo "primops-check: tests/primops absent (W0.5 not landed)"; fi
else echo "conformance-check: tests/conformance absent (W0.6 not landed)"; fi
else echo "jstg-reader-check: tests/jstg_reader absent (W0.9 not landed)"; fi
```

**Failure scenario.** W0.10 and W1.20 are on HOLD and W0.5/W0.6 await other
repairs. If any of them never lands, `make check` reports green forever for a
leaf that runs nothing, and nothing in the tree records that the leaf is
inert. AGENTS.md's build policy requires a "narrow, expiring waiver" for
exactly this shape. Nothing forces the guard's removal once the directory
exists, so the dead `else` branch also survives indefinitely.

**Mitigation that does exist (positive).**
`tests/foundation/test_gate_covers_all_suites.py:159-195` (and the allowlist at `:65`) now scans every
immediate child of `tests/` and requires it to be named by a Makefile gate
path, so a *renamed* suite is caught. A *deleted* suite is not.

**Fix (pick one, governor's call).** (a) Land the four targets unguarded in the
same batch as the branches that add the directories — this is the option the
brief named, and it fixes B3R-4's ordering problem at the same time. (b) Keep
the guards and add a foundation test that, for each of the four names, reads
`state/goal-state.json` and fails if the owning WP's state is in
`{integrated, done, complete, accepted}` while the guard is still present —
a real expiry rather than a comment. (c) Record an explicit dated waiver in
`coord/STATUS.md` naming who removes each guard and when.

---

### B3R-4 (HIGH) — W0.7's `RtsIfaceCheck` and W0.8's `CompilerAbiCheck` get no gate, and W0.3 owns the Makefile

`tests/foundation/test_java_test_classes_are_gated.py:128-137`:

```python
    def test_every_jvm_test_entry_is_named_by_a_makefile_target(self) -> None:
        …
        roots = sorted(p for p in (ROOT / "jvm").glob("*/test") if p.is_dir())
        self.assertTrue(roots, "jvm/*/test disappeared; this check would pass having scanned nothing")
        …
            for java in sorted(root.rglob("*.java")):
```

Facts (VERIFIED-BY-EXECUTION against the other branches):

- `jvm/rts/test/ghcjvm/rts/RtsIfaceCheck.java` is absent from master and from
  this branch, and is added by `agent/grok/w0.7-rts-iface`. It carries
  `public static void main(String[] args)` at line 41. W0.7's diff contains no
  Python test that names it.
- `jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java` is added by
  `agent/grok/w0.8-compiler-abi`. `jvm/compiler/test` does not exist on master,
  so that glob root is new.
- `grep -n "RtsIfaceCheck\|rts-iface" Makefile` at this tip → **no match**.
- Both build paths compile only `jvm/compiler/src`: `nix/jvm-modules.nix:71-72`
  (`srcFileset = ../jvm/compiler/src`) and
  `scripts/jvm_module_build_fast.py:149` (`src=ROOT / "jvm" / "compiler" / "src"`).
  Nothing compiles `jvm/compiler/test`.

**Failure scenario.** W0.7 is READY and pre-reviewed; its integration after
this W0.3 tip makes `test_every_jvm_test_entry_is_named_by_a_makefile_target`
fail, so master goes red at `foundation-tests` — and W0.7 cannot fix it,
because the wave plan makes the Makefile single-owner and W0.3 holds it.
W0.8 additionally has a module gate (`CompilerAbiCheck 15/15` per its READY
line) that no committed build path can produce.

**Fix.** In this branch, one commit:

```make
rts-iface-check: rts-test-build ## W0.7 RTS interface freeze harness
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.RtsIfaceCheck
```

with a `-d`/class-exists guard of the same shape the four suite leaves use
(or unguarded if B3R-3 resolves to option (a)), wired into `gate-jvm` and
`check`/`CHECKS`. For W0.8, add a real `compiler-test` module: extend
`nix/jvm-modules.nix` with a `ghc-jvm-compiler-test` derivation over
`jvm/compiler/test`, add `compiler-test-build`, and make `compiler-test` run
`ghcjvm.compiler.CompilerAbiCheck` instead of `test -f` (that also closes
B3-11, see B3R-11).

**Tests.** `test_every_jvm_test_entry_is_named_by_a_makefile_target` is already
the class test; it will go green on its own once the recipe names the class.
Add (−) a case asserting `compiler-test`'s recipe is not a bare `test -f`.

---

### B3R-5 (MEDIUM) — `jstg-reader-check` omits the `$(MAKE) jvm` step W0.9 asked for by name

W0.9's committed request,
`oracle/0000/evidence/2026-09-22-w0.9-jstg-fe235-r2/W0.3-GATE-WIRING.md`
(on `agent/grok/w0.9-jstg-fe235-r2`):

```make
jstg-reader-check: ## W0.9 FE-2/3/5 Java reader/admission suite
	@$(MAKE) --no-print-directory jvm
	@$(PYTHON) -m unittest discover -s tests/jstg_reader -v
```

`Makefile:127-129` at this tip has no `$(MAKE) jvm` line.

Consequence is bounded but real: W0.9's
`tests/jstg_reader/test_reader_fe235.py:48-58` self-heals by calling
`subprocess.run(["make", "--no-print-directory", "jvm"], …)` and raising
`AssertionError` if that fails — so it does **not** skip silently (good, and
it satisfies ALWAYS-CHECK (d)). But it invokes a bare `make`, not `$(MAKE)`,
from inside a `make` recipe, so it inherits `MAKEFLAGS` including the jobserver
descriptors without being a recognised sub-make; GNU make then warns
"jobserver unavailable" and drops to `-j1`. It also hardcodes
`ROOT / ".build"` (B3R-13), so it breaks under a `BUILD_ROOT` override that
the build honours.

**Fix.** Add the `@$(MAKE) --no-print-directory frontend jvm` prerequisite line
as requested, so the build is a proper sub-make and the test's fallback never
fires. Ask W0.9 to switch its two path constants to a shared `BUILD_ROOT`
helper as part of B3-13's sweep.

---

### B3R-6 (MEDIUM) — the JAR publish still uses a fixed staging name, so B3-6's `make -j` race survives on the jars

`scripts/jvm_module_install_nix.py:84-89` (identical shape at
`scripts/jvm_module_build_fast.py:121-126`):

```python
    jars_dir = root / "jvm"
    jars_dir.mkdir(parents=True, exist_ok=True)
    dest_jar = jars_dir / jar_name
    tmp = dest_jar.with_suffix(".jar.tmp")
    shutil.copy2(jar, tmp)
    os.replace(tmp, dest_jar)
```

`atomic_replace_dir` was correctly moved to `mkdtemp` (B3-6 fixed for the class
trees — `scripts/jvm_module_install_nix.py:35`). The jar path was not:
`<BUILD_ROOT>/jvm/ghc-jvm-rts.jar.tmp` is a fixed, process-independent name.

The concurrency is reachable. `make -n check` at the tip shows
`jvm_module_install_nix.py` invoked **27** times — three modules per corpus
gate, nine corpus gates — each through a recursive `$(MAKE) --no-print-directory
frontend jvm` inside a leaf recipe (VERIFIED-BY-EXECUTION; `jvm-fast` appears
0 times, so the fast path stays off the gate, which is correct).

**Failure scenario.** `make -j check`: two sub-makes reach `rts-build`
concurrently. Both `shutil.copy2` into the same `ghc-jvm-rts.jar.tmp`; the
writes interleave; the first `os.replace` publishes a truncated or spliced JAR
as `ghc-jvm-rts.jar`. Every corpus gate that runs
`java -cp …/ghc-jvm-rts.jar` then fails with a `ZipException` that looks like a
compiler bug. This is the same destructive class as the `rm -rf .build/jvm` the
WP was chartered to remove, with a smaller blast radius.

**Fix.** Stage the jar with `tempfile.mkstemp(dir=jars_dir, prefix=f".{jar_name}-")`
and `os.replace` that, exactly as the directory path now does. Same change in
both scripts.

**Tests.** (−) two concurrent `jvm_module_install_nix.py rts` processes must
leave a JAR that opens as a zip; (+) a single run publishes byte-identical
output twice.

---

### B3R-7 (MEDIUM) — residual half of B3-6: the publish window in which the module root does not exist

`scripts/jvm_module_install_nix.py:38-48`:

```python
        shutil.copytree(content_src, staging)
        if final.exists():
            backup = Path(
                tempfile.mkdtemp(prefix=f".{final.name}-old-", dir=str(final.parent))
            )
            shutil.rmtree(backup)
            final.rename(backup)
        staging.rename(final)
```

Between `final.rename(backup)` and `staging.rename(final)` the path
`$(BUILD_ROOT)/jvm/rts` is absent. `Makefile:304` runs
`java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" …` and
`tests/e2e/test_runtime.py:25-26` uses the same directories as a classpath.
A reader landing in that window gets a silently short classpath and a
`NoClassDefFoundError`.

The first review named this as problem (2) of B3-6; the verdict text only
demanded the `mkdtemp` half, which is done. Recording it so it is not lost.
The error path is a genuine improvement over the first attempt: the `except`
block restores the backup when `final` is absent
(`jvm_module_install_nix.py:49-54`).

**Fix.** Publish through a link swap: write content to
`jvm/.rts-<rand>/`, `os.symlink` it to `jvm/.rts-next`, then
`os.replace("jvm/.rts-next", "jvm/rts")`. `os.replace` on a symlink is atomic,
so the visible path never disappears. Or serialise per module behind an
`O_EXCL` lock file.

---

### B3R-8 (MEDIUM) — a `check` leaf asserts on mutable live state and will go red when Wave 0 finishes

`tests/foundation/test_wp_next.py:35-39`:

```python
    def test_real_goal_state_exits_zero(self) -> None:
        """B3-4: master's schema must exit 0 on state/goal-state.json."""
        r = _run([])
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("NEXT", r.stdout)
```

`scripts/wp_next.py:60-64`:

```python
print("---")
if unblocked:
    print("NEXT " + " ".join(unblocked))
else:
    print("No unblocked work packages.")
```

**Failure scenario.** The test passes today (VERIFIED: it is one of the 31 that
ran OK). The moment every entry in `state/goal-state.json`'s `work_packages`
reaches `integrated`/`done`, `wp_next.py` prints `No unblocked work packages.`,
the `assertIn("NEXT", …)` fails, and `foundation-tests` — a `check` leaf — goes
red for a *correct* state of the world. That is a gate that fails on success.
`state/` is also W0.1's single-owner path, so W0.3 has bound its gate to a file
it may not edit.

**Fix.** Assert only `returncode == 0` and that the output contains the `---`
separator, or assert `"NEXT" in out or "No unblocked" in out`. Keep the
`GHC_JVM_GOAL_STATE` fixtures (`test_lists_unblocked_when_graph_present`) as
the behavioural cases — they already cover the NEXT path deterministically.

**Positive, on the same file.** `GHC_JVM_GOAL_STATE` is honoured by
`scripts/wp_next.py` and by nothing else in the tree
(`git grep GHC_JVM_GOAL_STATE` → `scripts/wp_next.py` and
`tests/foundation/test_wp_next.py` only), and `wp-next` is in neither `check`
nor `CHECKS`. So the override cannot point any gate at a fake state file.
B3-4 is properly closed: the branch keeps W0.1's `work_packages.packages[]`
object schema (`scripts/wp_next.py:26-35`), exits 0 against the live file, and
refuses a non-object with rc 2.

---

### B3R-9 (MEDIUM) — B3-14 unaddressed: `worktree-bootstrap` still overwrites without asking, does not refuse the main tree, and leaves no record

`scripts/worktree_bootstrap.py:52-63`:

```python
def copy_tree(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() or dest.is_symlink():
        if dest.is_symlink():
            dest.unlink()
        elif dest.is_dir():
            shutil.rmtree(dest)
        else:
            dest.unlink()
    shutil.copytree(src, dest, symlinks=False, ignore_dangling_symlinks=False)
```

The only guard is `dest == donor` (`:125-127`). There is no main-tree refusal
and no `--force`.

**Failure scenario.** An agent in the main tree runs
`make worktree-bootstrap DONOR=/…/jvm-ghc-wt-w0.5-primop-table`. The dest
defaults to `.`, the guard does not fire (donor ≠ dest), and
`shutil.rmtree` deletes the main tree's real 6.6 GB forensics directory before
replacing it from a worktree that may hold a stale or partial copy — together
with `Sentinel.o`, `Sentinel.hi` and the two `Hub.o` files. These are the
"irreplaceable local toolchain paths" the operator's own notes flag; nothing in
the tree can regenerate them by checkout.

Also still true from B3-14: `Makefile:211` requires `DONOR`
(`test -n "$(DONOR)" || … exit 2`), so the `GHC_JVM_DONOR` fallback that the
same error message advertises can never be reached through `make`
(VERIFIED-BY-EXECUTION: `make -n worktree-bootstrap` prints the `test -n ""`
guard, then the script line with an empty `--donor`).

**Fix.** Refuse when `git rev-parse --git-common-dir` equals
`git rev-parse --git-dir` in `dest` (i.e. dest is the main working tree);
refuse to replace an existing destination without `--force`; write a small
JSON record (donor path, tip, per-input size and sha256, timestamp) next to the
copy; and let the Makefile fall through to `GHC_JVM_DONOR` before refusing.

**Tests.** (−) `--dest` pointing at a main working tree must exit non-zero and
copy nothing; (−) an existing destination without `--force` must refuse;
(+) `--force` replaces and records.

---

### B3R-10 (MEDIUM) — B3-10 unaddressed and unrecorded: the Nix module build on the `check` path still has no wall-clock cap and no process-group supervision

`scripts/jvm_module_install_nix.py:57-72`:

```python
def nix_build(attr: str, out_link: Path) -> Path:
    out_link.parent.mkdir(parents=True, exist_ok=True)
    if out_link.exists() or out_link.is_symlink():
        out_link.unlink()
    cmd = [
        "nix", "build", f".#{attr}", "--offline", "--max-jobs", "1",
        "-o", str(out_link),
    ]
    subprocess.run(cmd, cwd=str(ROOT), check=True)
    return out_link.resolve()
```

Unchanged from the first attempt. `Makefile:229` wraps the *frontend* build as
`timeout 1200 nix build …`; this one has no timeout, does not use the
repository's own `scripts/procgroup.py`, and has no `-L`. `make -n check`
reaches it 27 times. AGENTS.md rule 9 and the global long-builds rule both
require a wall-clock cap.

`git grep` for `B3-9|B3-10|B3-11|B3-13|B3-14|B3-15` outside the committed copy
of the first review finds **nothing** on the branch; `coord/` mentions them
only in the original verdict. So five recorded follow-ups were silently
carried forward, in contrast to B3-7 (properly recorded, see B3R-16).

**Fix.** Either wrap the invocation in the Makefile as `frontend` does, or
route it through `procgroup.run(cmd, timeout=…)` with the cap documented in
`docs/operations/BUILD-LAYOUT.md`.

**Still-unverified risk (HYPOTHESIS, stated as such).** `--offline` requires
`temurin-bin-25` and `stdenvNoCC`'s closure to be in the store already. The
devShell uses the same JDK attribute, so it very likely is, but confirming it
needs a realisation the review rules forbid. Evaluation does succeed
(VERIFIED-BY-EXECUTION): `nix eval --raw .#ghc-jvm-rts.pname` →
`ghc-jvm-rts`, `.#ghc-jvm-compiler.pname` → `ghc-jvm-compiler`,
`.#ghc-jvm-rts-test.pname` → `ghc-jvm-rts-test`, `.#jdk.name` →
`temurin-bin-25.0.3`.

---

### B3R-11 (MEDIUM) — B3-11 unaddressed: `compiler-test` and `frontend-test` are still file-existence assertions sold as module gates

`Makefile:233-234` and `:259-260`:

```make
frontend-test: ## Frontend smoke: binary exists under BUILD_ROOT
	@test -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"

compiler-test: compiler-build ## Compiler module placeholder (corpus suites live under gate-goals)
	@test -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"
```

`docs/operations/BUILD-LAYOUT.md:38-40` lists `check-<module>` aliases among
"module gates", and the wave plan hands each write subagent "its module gate
command". An agent told to run `make check-compiler` after changing
`jvm/compiler` gets a green from a `test -f` on a JAR it just built.

Two smaller points in the same area, both still present:

- `check-frontend: frontend-build frontend-test` (`Makefile:196`) relies on
  prerequisite ordering that `make -j` does not guarantee, because
  `frontend-test` carries no dependency on `frontend-build`. `check-rts` and
  `check-compiler` are safe (their `*-test` targets do carry it).
- `check-rts`, `check-compiler` and `check-frontend` are in no `gate-*` and are
  not reachable from `check`. That is *correct* for the computed-union
  invariant (they would break it), but it means the only Java harness these
  aliases run — `ghcjvm.rts.SelfCheck` at `Makefile:256-257` — is not on the
  gate path either. It stays covered only because `tests/e2e/` names it.

**Fix.** Make `compiler-test` run `ghcjvm.compiler.CompilerAbiCheck` once
B3R-4's compiler-test module exists; make `frontend-test` depend on
`frontend-build`; or rename both to `*-smoke` in the Makefile *and* in
`BUILD-LAYOUT.md` so nobody mistakes them for module gates.

---

### B3R-12 (LOW) — B3-9 unaddressed: the dev shell still does not provide `coreutils`, and `timeout` now has more call sites

`flake.nix:98-113` at the tip is unchanged from master:

```nix
            packages = with pkgs; [
              git
              gnumake
              python312
              python312Packages.jsonschema
              temurin-bin-25
              haskell.compiler.ghc984
              cabal-install
              …
            ];
```

No `coreutils`. `Makefile:229` still runs `timeout 1200 nix build …` for
`frontend`, and `frontend` is now additionally reachable through
`frontend-build` and `check-frontend`. macOS ships no `/usr/bin/timeout`, so it
resolves from the ambient profile — the undeclared-dependency violation of
AGENTS.md rule 1 that IN-12 named and that the WP brief listed as background.

**Fix.** Add `coreutils` to the devShell packages and assert `timeout` in
`scripts/doctor.py` beside `javac`/`java`/`jar`.

---

### B3R-13 (LOW) — B3-13 unaddressed: 30 files still hardcode `.build`, and `BUILD-LAYOUT.md` advertises an override that only three consumers honour

Measured at the tip (VERIFIED-BY-EXECUTION), excluding the three
`BUILD_ROOT`-aware scripts and the new layout test: **30 files, 56 sites**.
Every one is `ROOT`-anchored, e.g. `tests/e2e/test_runtime.py:25-26`:

```python
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
TEST_CLASSES = ROOT / ".build" / "jvm" / "rts-test"
```

**Consistency answer for the coordinator's question:** yes, they are
consistent — all 30 use `ROOT / ".build"` (the two exceptions are
`jstg2/make_fixtures.py:58`, a recorded metadata string in a fixture, and
`scripts/goal0005_negative.py:14`, a docstring). Because they are all
`ROOT`-anchored they are *absolute*, so B3-1's relative-`argv[0]` hazard does
**not** reach them. The only remaining hazard is a `BUILD_ROOT` override
splitting state, and `docs/operations/BUILD-LAYOUT.md:4-12` documents that
override without stating that it is honoured by three consumers only.

**Fix.** Add `scripts/build_root.py` with the one resolution helper (it is now
copy-pasted three times), import it everywhere, or have the Makefile refuse a
`BUILD_ROOT` that is not `$(CURDIR)/.build` until the sweep is done. Either
way, state the current limit in `BUILD-LAYOUT.md`.

---

### B3R-14 (LOW) — `git diff --check` is no longer clean

```text
$ git diff --check 7ad62300..HEAD
docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md:4: trailing whitespace.
+**Recorded:** 2026-09-22  
docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md:5: trailing whitespace.
+**Blocking review item:** B3-7 (W0.3 independent review / DNI)
```

Two Markdown hard line breaks. The first attempt was clean here. No gate
enforces it today; recording it so the integration commit can decide.

---

### B3R-15 (LOW) — `sys` is imported and never used in both new build scripts

`scripts/jvm_module_build_fast.py:17` and
`scripts/jvm_module_install_nix.py:10` both `import sys`; neither file
references `sys.` anywhere (VERIFIED-BY-EXECUTION: `grep -n "sys\." ` → no
match in either). Harmless today; it would fail a linter if one is added.

---

### B3R-16 (INFO, not a defect) — what the first review asked for and got

| First-attempt finding | Status at `eb168e94` | Evidence |
|---|---|---|
| B3-1 CRITICAL relative `BUILD_ROOT` | **FIXED** | `Makefile:7-9` (`BUILD_ROOT ?= .build`; `override BUILD_ROOT := $(abspath $(BUILD_ROOT))`; `export BUILD_ROOT`); `scripts/ghc_jvm.py:60-78` resolves a relative env value against `ROOT`; `make -n check` transcript shows only absolute `/Users/…/jvm-ghc-wt-w0.3-build-layout-r2/.build…` paths and no relative `.build/`; the three ghc_jvm path tests pass |
| B3-2 HIGH missing `Goal-0005-Category` | **FIXED** | `6c01c21c` carries `Goal-0005-Category: none`; it is the only commit touching `scripts/ghc_jvm.py` |
| B3-3 HIGH bootstrap omits forensics | **FIXED** | `GATE_INPUTS` now has both, byte-identical to the consumers' recorded paths; four negative cases fail closed (three omit a different input, one refuses `--also-cache`) |
| B3-4 HIGH `wp_next.py` schema | **FIXED** | keeps W0.1's `packages[]` object schema; rc 0 on the live state file |
| B3-5 MEDIUM gate union not check's leaves | **FIXED** | two independent computed-union tests; measured union = 32, `check` leaves = 32, symmetric difference empty in both directions; `backend-tests` is now in `gate-infra` |
| B3-6 MEDIUM fixed staging names | **PARTLY** | class trees use `mkdtemp`; jars do not (B3R-6); reader window remains (B3R-7) |
| B3-7 MEDIUM per-module manifests missing | **RECORDED** | `docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md` names `W0.3b-module-manifests`; `coord/STATUS.md:31` records "B3-7 → W0.3b-module-manifests". Not a silent drop. Gap: `W0.3b-module-manifests` is in no `state/goal-state.json` `work_packages` entry, so `make wp-next` will never surface it |
| B3-8 MEDIUM writes into `state/` | **FIXED** | `git diff --name-only 7ad62300 HEAD \| grep ^state` → empty; `test_worktree_bootstrap_and_wp_next_targets_exist` asserts no `gate-lease-*` target remains |
| B3-9, B3-10, B3-11, B3-13, B3-14 | **OPEN, UNRECORDED** | see B3R-12, B3R-10, B3R-11, B3R-13, B3R-9 |
| B3-12 heavy-gate lease | **DROPPED, partly recorded** | `scripts/gate_lease.py` and `tests/foundation/test_gate_lease.py` are gone from the branch; `docs/operations/BUILD-LAYOUT.md:55-57` says leasing is "out of tree for r2 … Follow-up WP owns machine-wide lease acquisition". Unlike B3-7 there is **no named WP** and no `coord/STATUS.md` row for it, so the mechanism the wave plan's section 3 relies on ("run ONE AT A TIME machine-wide") is now nobody's |
| B3-15 LOW `rts-test` help overclaims | **FIXED** | `Makefile:256` help now reads "SelfCheck when present"; `LitmusCheck` is no longer promised |
| B3-16 LOW one commit, six concerns | **FIXED** | 9 commits, each one file or one concern: review evidence / docs / flake+nix / install scripts / bootstrap / Makefile / ghc_jvm / wp_next / tests |
| B3-17 governor hash decision | **HONOURED** | branch commits no `MANIFEST.json`/`SHA256SUMS`; READY line states "gate run with local uncommitted hash refresh"; worktree clean now |
| B3-18 `make validate` red from stale manifest | **AS EXPECTED** | see below |

---

### B3R-17 (INFO) — `make validate` is red at the tip, and only from the stale manifest

`timeout 300 make validate`, rc non-zero (VERIFIED-BY-EXECUTION). All 21
reported errors correspond one-for-one to the 15 files this branch changes:

```text
handoff validation FAILED
- manifest size mismatch Makefile
- manifest hash mismatch Makefile
- manifest missing file docs/operations/BUILD-LAYOUT.md
- manifest missing file docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md
- manifest size mismatch flake.nix
…
- manifest missing file tests/foundation/test_wp_next.py
- manifest file_count mismatch
make: *** [Makefile:25: validate] Error 1
```

This is the expected consequence of wave-plan section 4 and the B3-17 decision.
Not a finding. **This is not the reason `foundation-tests` is red** — B3R-1 is.

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all 9 commits | **PASS** — both fields exact on every commit |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | **PASS** — full `%B` of all 9 read; the only trailer anywhere is `Goal-0005-Category: none` on `6c01c21c` |
| (b) does not touch `MANIFEST.json` / `SHA256SUMS` | **PASS** — the only match is the *filename* `docs/operations/W0.3-MODULE-MANIFEST-FOLLOWUP.md` |
| (b) does not touch `goals/`, `state/`, `docs/adr/`, `*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — `git diff --name-only` grep for all of these → empty |
| (c) new `.py` carry SPDX Apache-2.0 | **PASS** — 6/6 (`worktree_bootstrap`, `jvm_module_build_fast`, `jvm_module_install_nix`, 3 new tests) |
| (c) new `.nix` carries SPDX | **PASS** — `nix/jvm-modules.nix:1` |
| (c) new `.md` carry the SPDX comment | **PASS with note** — both `docs/operations/*.md` do; the committed `oracle/0000/evidence/…/REVIEW.md` does not, which matches existing evidence precedent (3 of 5 sampled `oracle/*/evidence/*REVIEW.md` lack it) and is required by "copy unchanged" |
| (d) every new test module reachable from `check` | **PASS** — all three new `tests/foundation/test_*.py` are picked up by `foundation-tests` (`discover -s tests/foundation`), which is in `check` and in `gate-infra`; confirmed by execution (they ran) |
| (d) no test skips silently when a build product is missing | **PASS for the new tests** (no `skipTest`/`skipUnless`); **FAIL for the new *targets*** — four `check` leaves exit 0 having run nothing when their directory is absent (B3R-3), and two targets still pass on `test -f`/`test -x` (B3R-11) |
| (e) no test hooks in production classes | **PASS** — no `jvm/` file touched |
| (e) case counts are distinct behaviours, not loop-padded | **PASS** — 31 cases across the four modules (12 layout, 7 bootstrap, 5 wp-next, 7 gate-coverage), no parameterised padding; the three omission negatives each omit a different input |
| (f) commits small, coherent, one concern each | **PASS** — B3-16 fixed; 9 commits, scripts before the Makefile that calls them, tests last |
| (f) buildable | **FAIL** — `foundation-tests` errors at the tip (B3R-1), so `check`/`ready` are red |
| (g) `Goal-0005-Category:` trailer where required | **PASS** — `scripts/ghc_jvm.py` is the only LOWERING path touched and its commit carries `Goal-0005-Category: none` (pending the `test_order` result below) |
| (h) no absolute machine paths or secrets in committed content | **PASS** — `git diff` of added lines, excluding the committed review evidence, has no `/Users/` or `/home/` |
| (i) stayed inside the WP allowlist | **PASS** — `Makefile`, `flake.nix`, `nix/`, `scripts/` build parts, `docs/operations/`, `tests/foundation/`, `oracle/0000/evidence/`. `scripts/wp_next.py` is now an *extension* of W0.1's file (+GHC_JVM_GOAL_STATE) rather than a competing copy, which is what the verdict asked for. No `state/` write |
| (i) did not do another WP's work | **PASS** |
| Extra: committed review byte-identical to the original | **PASS** — sha256 `11e05724df13a2392bb0fe85d7086a734f958f3309aea5bc411adce3681836aa` on both |
| Extra: no `rm -rf .build/jvm` anywhere | **PASS** — no `rm -rf` naming `.build` or `BUILD_ROOT` in `Makefile`, `scripts/*.py` or `nix/*.nix` |
| Extra: no symlink creation in the new scripts or Makefile | **PASS** — no `ln -s`, `os.symlink`, `symlink_to` or `os.link`; `--also-cache` fails closed rc 2; a pre-existing `.cache` symlink in dest is refused rc 2 |
| Extra: no `check` leaf dropped vs master | **PASS** — master 28 leaves, tip 32; set difference in the dropping direction is EMPTY; the four added are `bench-check`, `conformance-check`, `jstg-reader-check`, `primops-check`. `CHECKS` moves identically and `set(check) == set(CHECKS)` |
| Extra: `gate-*` union == `check` leaves | **PASS** — 11 gates, union of 32 names, symmetric difference empty in both directions; enforced by two computed tests |
| Extra: `.PHONY` covers the new targets | **PASS** — master: 61 targets / 60 phony; tip: 97 targets / 96 phony; the one omission is `backend-tests`, already missing on master |
| Extra: `make help` self-documents every target | **PASS** — 0 targets without a `##` comment; `make help` rc 0. Cosmetic: help text prints `$(BUILD_ROOT)` literally because `help` awks the file |
| Extra: JDK pinned by flake input and hash | **PASS** — `nixpkgs` locked to rev `07e1d92cdc0ed416cfa11ff3ca40d17e61cfba7a` + narHash; `flake.lock` **unchanged** by this branch; `jdk = pkgs.temurin-bin-25` in both the devShell and `nix/jvm-modules.nix`, and `nix eval .#jdk.name` → `temurin-bin-25.0.3` |
| Extra: javac flags preserved | **PASS** — `nix/jvm-modules.nix:12` `--release 25 -Xlint:all -Werror`; the same three in `scripts/jvm_module_build_fast.py:95-103` |
| Extra: JAR determinism inputs preserved | **PASS** — `--no-manifest`, `--date=2000-01-01T00:00:00Z`, `LC_ALL=C sort`ed entries, in both paths |
| Extra: the `*-fast` path is a developer shortcut no gate uses | **PASS** — `make -n check` names `jvm_module_build_fast.py` 0 times and `jvm_module_install_nix.py` 27 times |
| Extra: `ready` no longer fail-fast | **PASS** — `ready: spikes-build-check check-report review-status resources`; `check` is not a prerequisite; asserted by `test_ready_depends_on_check_report_not_fail_fast_check` |
| Extra: dev shell provides `timeout` (IN-12) | **FAIL** — still no `coreutils` (B3R-12) |
| Extra: `tests/*` widening landed | **PASS with a caveat** — `test_every_tests_star_suite_is_named_in_makefile` scans every immediate child of `tests/` holding a `test_*.py`. Caveat: `_suite_named_in_makefile` is a substring match over the whole Makefile, so a name appearing only in a comment would satisfy it; and the new `TESTS_SUITE_ALLOWLIST_UNGATED_DISCOVER = {"provenance", "docs"}` is an added exception. Both existing entries are justified (`tests/provenance` is fragmented across many leaf recipes; `tests/docs` is named by `progress-report-check`), so this is not an INV-TEST-003 weakening — but the allowlist is now a place a future gap can hide, and nothing bounds its growth |
| Extra: `GHC_JVM_GOAL_STATE` cannot redirect a gate | **PASS** — read by `scripts/wp_next.py` only; `wp-next` is in neither `check` nor `CHECKS` |
| Extra: new flake outputs evaluate | **PASS** — three `pname` evaluations succeed; no realisation attempted |
| Extra: worktree clean, no committed hashes | **PASS** — `git status --porcelain` empty; B3-17 honoured |

---

## Tests run

All read-only, from `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout-r2`
unless noted.

| Command | Result |
|---|---|
| `timeout 600 nix develop --command python -m unittest tests.foundation.test_build_root_layout tests.foundation.test_worktree_bootstrap tests.foundation.test_wp_next tests.foundation.test_gate_covers_all_suites -v` | **FAILED (errors=1), 31 tests, 1.077 s** — `test_build_root_defaults_relative_then_abspath` `re.error` (B3R-1); the other 30 pass |
| `timeout 900 nix develop --command python -m unittest tests.goal0005.test_order -v` | **INCONCLUSIVE — rc 124 (timeout)**. Six control cases passed; the run was killed inside `test_this_repository_meets_the_order_rule` (the repository walk, 658 s on a quiet host per the first review). A rerun at `timeout 1800` was still queued at the end of this review: the host load average was **204** with a FULL gate and several agents running. **Conclusion reached by reading instead (CONFIRMED-BY-READING):** exactly one of the nine commits touches a LOWERING path (`6c01c21c`, `scripts/ghc_jvm.py`) and it carries `Goal-0005-Category: none`; no other commit touches `jvm/`, `frontend/`, `jstg2/`, `scripts/ghc_jvm.py`, `scripts/goal0005_classify.py` or `scripts/goal0005_audit.py` (per-commit `git diff-tree` × the `LOWERING` tuple at `tests/goal0005/test_order.py:32-33`). `scripts/ghc_jvm.py` is not in `TOOLS_ONLY`, so the rule at `:99-106` requires a trailer that names an id **or** starts with `none`; `none` is present. B3-2 is therefore closed on the branch's own evidence, but the governor should record the executed count from a quiet-host rerun before accepting the READY line's "= OK (38)" |
| `timeout 900 nix develop --command python -m unittest tests.foundation.test_java_test_classes_are_gated tests.foundation.test_gate_covers_all_suites -v` | **OK, 11 tests, 1.666 s, rc 0** (4 Java-gating cases + 7 gate-coverage cases). A first attempt at `timeout 300` was killed before the devShell started; this is the completed rerun. It confirms B3R-4's mechanism from the other side: the gating guard is GREEN at this tip precisely because `RtsIfaceCheck` and `CompilerAbiCheck` are not here yet — `test_every_jvm_test_entry_is_named_by_a_makefile_target` passes now and goes red on the first of W0.7/W0.8 to integrate |
| `timeout 300 make validate` | **FAILED**, 21 manifest errors, all stale-manifest, expected (B3R-17) |
| `timeout 120 make help` | **rc 0** — every new target documented; 0 undocumented targets |
| `timeout 300 make -n check` | **rc 0**, 127 lines; absolute `BUILD_ROOT` throughout; 0 `jvm-fast`; 27 `jvm_module_install_nix.py`; the four fail-open `else echo` branches visible |
| `timeout 300 make -n ready` | **rc 0**; drives `check-report`, not `check` |
| `make -n worktree-bootstrap` / `… DONOR=/tmp/x` | **rc 0**; confirms the `DONOR`-required guard and the unreachable `GHC_JVM_DONOR` fallthrough (B3R-9) |
| `python3 scripts/worktree_bootstrap.py --donor <synthetic> --dest <scratch>` | **rc 0**, all 6 inputs copied, `find -type l` empty (VERIFIED) |
| `python3 scripts/worktree_bootstrap.py --list-inputs` vs `characterization.json` | **exact match** on the forensics directory path |
| `nix eval --raw .#ghc-jvm-rts.pname` / `.#ghc-jvm-compiler.pname` / `.#ghc-jvm-rts-test.pname` / `.#jdk.name` | **`ghc-jvm-rts` / `ghc-jvm-compiler` / `ghc-jvm-rts-test` / `temurin-bin-25.0.3`** — evaluation only |
| `python3 -m unittest discover -s nosuchdir` (scratch) | **rc 1**, `ImportError: Start directory is not importable` — corrects the brief's premise (B3R-3) |
| `python3 -m unittest discover -s <empty dir>` (scratch) | **rc 5**, `NO TESTS RAN` |
| `python3 -m unittest discover -s <package dir with __init__.py>` (scratch) | **rc 0, 1 test** — retracts a concern that W0.5/W0.6's `tests/*/__init__.py` would break the guarded `discover` invocations |
| `git diff --check 7ad62300..HEAD` | **2 trailing-whitespace lines** (B3R-14) |
| Makefile leaf/union/PHONY/help set arithmetic (Python, both revisions) | as tabulated above |
| `du -sh` on the two forensics inputs; `df -h` | **6.6G** + **165 MiB**; volume 94% full (B3R-2) |

### Retracted hypotheses

- *"`discover -s tests/primops` without `-t .` will fail because the suite is a
  package."* **REFUTED** by execution: a start directory containing
  `__init__.py` discovers fine when `top_level_dir` defaults to it.
- *"The `check-report` comment at `Makefile:150` is stale now that `ready` uses
  `check-report`."* **REFUTED** by reading the surrounding recipe: the comment
  explains why `check-report` exists and is still accurate.
- *"Exporting `BUILD_ROOT` could collide with the GHC build system."*
  **REFUTED**: the only other `BUILD_ROOT` in the tree is the unrelated local
  constant `BUILD_ROOT_REL` in
  `tests/provenance/test_optp_stage2_rev46_build_root_configure_header_characterization_120000Z.py`;
  `git grep BUILD_ROOT -- nix/ '*.sh' patches/` is empty.
- *(carried from the first review)* "`-o $(BUILD_ROOT)/nix-results/<attr>`
  registers indirect GC roots inside the tree that `scripts/cache_gcroots.py`
  does not know about." **REFUTED by reading**:
  `scripts/cache_gcroots.py:33` enumerates `/nix/var/nix/gcroots/auto`
  authoritatively (IF-1), which is exactly where Nix registers an indirect
  root for `-o`, and `:112-131` already tolerates entries the daemon has
  rotated away. The new out-links are therefore discovered and protected, not
  orphaned. `.build/` is gitignored (`.gitignore:56`), so the out-link
  symlinks cannot reach the index and `no-tracked-build-artifacts-check`
  stays green.

---

## Integration order for the Wave 0 batch

W0.3 is correctly first — but not this tip, and not alone.

1. **W0.3-r3** with B3R-1, B3R-2 and B3R-4 fixed. B3R-1 is a one-line change;
   B3R-2 is a `cp -Rc` clone path; B3R-4 adds an `rts-iface` leaf and a real
   `compiler-test` module. Rerun `tests.foundation.test_build_root_layout`,
   `tests.foundation.test_java_test_classes_are_gated` and
   `tests.foundation.test_gate_covers_all_suites`, and state the counts from
   that rerun. Integration commit runs `make hashes`.
2. **Then, in the same session and each with its own hash refresh:**
   W0.5 (`bb08f9a5`, adds `tests/primops` + `scripts/check_primops.py`),
   W0.6 (`639f8cf3`, adds `tests/conformance`),
   W0.9-r2 (`30755b50`, adds `tests/jstg_reader`).
   Each of these directory-adding branches turns its fail-open leaf into a real
   one on arrival, so the window in which the leaf is inert closes. Order among
   the three does not matter — they touch disjoint paths.
3. **W0.7** (`87d415b9`) and **W0.8** (`e082e0b5`) only after the W0.3 tip that
   gates `RtsIfaceCheck` and `CompilerAbiCheck`. Integrating either before that
   makes `foundation-tests` red on master. If the governor prefers to integrate
   W0.7 sooner, the W0.3 commit that adds `rts-iface-check` must land in the
   same batch, which argues for doing it in W0.3-r3 rather than a follow-up.
4. **W0.10** (`94581a27`) last of the suite branches, after N10-1/N10-2, since
   `bench-check` is the only one of the four leaves whose owning branch is on
   HOLD for its own reasons.
5. **W1.20** (`9cc7ae93`) independently, after its L20 repairs.

If the governor instead takes option (a) of B3R-3 (unguarded leaves), then
W0.3-r3 must be integrated **in one batch with W0.5, W0.6, W0.9-r2 and W0.10**,
because an unguarded `bench-check` on a tree without `tests/bench` exits 1.
That is the variant the coordinator's brief described, and it keeps master
green at every commit only if the batch is a single integration step. The
guarded variant keeps master green at every individual commit but leaves four
inert leaves until each suite lands — which is why B3R-3 needs an explicit,
dated decision rather than a Makefile comment.

### What must precede integration, restated

- B3R-1 — blocking, one line.
- B3R-2 — blocking, resource hard-cap risk.
- B3R-4 — blocking for the *batch*: without it, integrating W0.7 or W0.8 after
  W0.3 breaks master, and W0.3 is the only WP allowed to fix it.
- B3R-3 — governor decision, blocking the choice of integration order.
- B3R-5 and B3R-6 should ride along: both are small, and B3R-6 is a
  data-corrupting race on the gate path.
- B3R-7..B3R-16 may follow, but B3-9, B3-10, B3-11, B3-13, B3-14 and B3-12
  should be **recorded** as named follow-ups before W0.3 is marked complete —
  the way B3-7 was — so that six carried-forward items do not disappear with
  this review.

---

## Host conditions during this review (relevant to the test evidence)

`uptime` at the end of the review: **load average 204.27**, with
`coord/STATUS.md:4` recording a FULL gate running on `7ad62300` and several
agents active. Two consequences, stated so nobody over-reads the test table:

- `tests.goal0005.test_order` could not be brought to completion inside a
  bounded timeout (rc 124 at 900 s; a 1800 s rerun was still inside the
  repository walk when this review closed). It is marked INCONCLUSIVE and the
  `Goal-0005-Category` conclusion is reached by reading instead.
- The `test_java_test_classes_are_gated` + `test_gate_covers_all_suites` pair
  needed a second attempt (the 300 s cap killed the first before the devShell
  started) but then completed: **11 tests, OK**.
- The four-module foundation run **did** complete (1.077 s) and is the
  blocking evidence for B3R-1. That one does not depend on the host.

No result above is reported as OK on the strength of a run I did not see
finish.
