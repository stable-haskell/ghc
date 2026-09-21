# Confirmation review — `agent/grok/review-1334-infra3`, delta `88767fbe..0cf0fb28`

Fresh read-only reviewer. No repository tree was written: `git status --porcelain`
in the worktree is empty after every run. No git mutation, no network, no push, no
`make clean`, no `make check` / `ready` / `check-report` / `spikes-build-check`.
`cache_gcroots.py` was exercised only through `protected_targets()` against
temporary directories created inside the scratch dir, after reading the function;
it neither reads nor writes `/nix/var/nix/gcroots` when `auto` is passed explicitly.

---

## VERDICT

### **INTEGRATE-WITH-FOLLOW-UPS**

The blocker **I4-1 is closed** and independently re-verified. The other five
answered items are closed. No new HIGH. Two new LOW findings, both of the
predicted shape ("the repair closes the named reproducer and adds a defect its own
tests cannot see"); neither blocks the fast-forward, and neither can be seen by any
test on this branch.

**Follow-ups (not blocking):** I5-1 (guard self-certification), I5-2 (`make clean`
now refuses a benign Nix GC-root race). I5-3 … I5-7 are INFO.

---

## Closure per I4 item

| ID | Commit | Status | Evidence |
|---|---|---|---|
| **I4-1** HIGH, blocker | `51df19f6` | **CLOSED** | Explicit two-name allowlist with per-name reasons; re-applied from the parent only when set; no `os.environ.copy()`. Child-process assertion, not a dict assertion. Recorded behavioural parent-fail. Six spikes ran and passed at this commit. Details below. |
| **I4-2** | `ea6ac820` | **CLOSED as named; one new hole (I5-1) and one residual (I5-3)** | Whole-token regex; `check`-reachability graph; three negative cases. Substring collision, Makefile comment and ungated target all now fail to count (measured). |
| **I4-3** | `99a4dd45` | **CLOSED** | Per-group grouping derived from the bytecode; exact per-group store count; zero-store and one-store groups cannot pass. Two-group case is synthetic only (stated below). |
| **I4-4** | `341a0eb2` | **CLOSED as named; the fix over-refuses (I5-2)** | `os.lstat` + `stat.S_ISLNK`; unreadable entry refuses, non-symlink skips with a stderr warning. But ENOENT now refuses too. |
| **I4-8** | `567125ad` | **CLOSED** | `protect-gcroots` is in `.PHONY` (`Makefile:4`), and `test_makefile_no_longer_rms_cache` now asserts it is a token of the `.PHONY:` line. |
| **I4-9** | `0cf0fb28` | **CLOSED** | The inversion is stated in the test docstring *and* in `…-i2-14/NOTES.md`: parent `acebed8e` refuses (exit 2, victim left); this test expects exit 0, a skip warning, and the disposable directory deleted. Record-only; no behaviour change. |

### Tests I ran (branch worktree, inside `nix develop`)

* `tests.foundation.test_run_spike_gates` + `test_java_test_classes_are_gated` +
  `test_cache_gcroots_clean` — **Ran 23 tests, OK** (1.557 s).
* `python -m unittest discover -s tests/goal0000 -v` — **Ran 7 tests, OK**
  (5.729 s; `goal0000-seal-wall-s=5.685`, `ok PapUnsafeSharingEnvTest`).
* `tests.foundation.test_document_arithmetic` + `tests.foundation.test_manifest` —
  **Ran 14 tests, OK**.

---

## 1. I4-1 — `51df19f6`

**Shape (FACT, read).** `scripts/run_spike_gates.py:76-101` defines
`SPIKE_TOOLCHAIN_FROM_PARENT = {"CC": <reason>, "CXX": <reason>}` — an explicit
allowlist of exactly two names, each carrying a written reason, preceded by a
survey of what every spike Makefile reads and an explicit "not passed: AR, LD,
PKG_CONFIG_PATH". `spike_env` still starts from `_agent_env().sanitize_env()`;
there is no `os.environ.copy()` anywhere in the module. Re-application is
`val = os.environ.get(name); if val: env[name] = val` — parent-only, set-only.

**Deny-list interaction (FACT, measured).** `matches_deny("CC", DEFAULT_DENY_PATTERNS)`
and `matches_deny("CXX", …)` are both `False`; neither is in `KEEP` nor matched by
`keeps_by_family`. So the re-application does not resurrect a denied name today.
**Residual (I5-3 class, INFO):** the loop does not itself consult the deny list, so
the invariant "a denied name is never re-applied" is upheld by the contents of a
two-entry constant rather than by code. A one-line assertion in the test
(`assertFalse(matches_deny(n, …))` over `SPIKE_TOOLCHAIN_FROM_PARENT`) would pin it.
`test_runner_uses_procgroup_and_sanitized_env` (credentials absent) still passes.

**Hostile / odd parent `CC`.**
* `CC="clang -fplugin=…"` — FACT: passed through verbatim; `spikes/ffi/Makefile`
  would compile with the extra flag, and `command -v` of a multi-word `CC` would
  not change `cc_resolved_path`, so the frozen compare would not catch it.
  **This is not a regression**: before `323fab22` the whole parent environment was
  inherited, so `CC` reached the spike child unchanged then too. Exposure is
  identical to master's pre-branch behaviour, and the source is the operator's own
  dev shell.
* Relative path — resolved by `command -v` in the spike's own directory; a
  mismatch against the frozen `cc_resolved_path` is a loud gate failure.
* Empty string — FACT (measured): `if val:` is false, so `CC=""` is **not**
  re-applied; make then falls back to its built-in `cc` and the ffi compare fails
  loudly, i.e. exactly the I4-1 symptom, not a silent pass.

**The new test.** `tests/foundation/test_run_spike_gates.py:152-224`
`test_spike_child_cc_matches_parent_and_frozen_toolchain` asserts through **real
child processes**: it runs `bash -c 'command -v "$CC"'` in the parent, then again
with `env=spike_env(dest)`, requires the two resolved paths to be equal, and
finally compares `nix_norm(resolved)` against `cc_resolved_path` parsed out of the
tracked `spikes/ffi/results/toolchain.txt`. It does **not** skip when `CC` is
unset: `self.assertTrue(parent_cc, "this test must run inside the dev shell, which
exports CC")` is a hard **failure**. Since every gate path runs inside
`nix develop` (where `CC=clang`), the loud-failure choice is right and no skip can
hide the check.

**Failing-first evidence.** `oracle/0000/evidence/2026-09-21-review-1334-infra3-i4-1/`:
`NOTES.md` names the parent commit `88767fbe` and quotes
`AssertionError: None != 'clang' : spike_env dropped CC; ffi would record command -v cc`;
`parent-fail.txt` is that transcript (`Ran 1 test in 0.060s`, `FAILED (failures=1)`,
traceback at `test_run_spike_gates.py", line 184`). The failure is **behavioural**
(the assertion the fix targets), not an import error. `fixed-pass.txt` shows the
same module at 10 tests, OK.
*Caveat (I5-6, INFO):* `parent-fail.txt` does not itself name `88767fbe` — only
`NOTES.md` does — and both transcripts open with
`warning: Git tree '…' is dirty`, the same hygiene line that `f1ee499e` was created
to strip from earlier captures. Dirtiness is intrinsic to a parent-fail capture
(new test file + old script), but the tree state is therefore unpinned by the
artifact itself.

**Gate log** `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/infra3-spikes-build-check-51df19f6.log`
(FACT): `spikes: all gates passed (6 ran: classfile, deadlock, ffi, reachability,
stack, storage)`. Every spike header records `timeout=1200s`.

| spike | gate target | elapsed |
|---|---|---|
| classfile | check | 4.4 s |
| deadlock | check | 1.7 s |
| ffi | check | **28.7 s** |
| reachability | verify | 44.8 s |
| stack | check | 4.6 s |
| storage | check | 40.0 s |

Slowest is well under the 1200 s cap. FACT: `git diff 88767fbe HEAD --stat -- spikes`
is **empty** — no `spikes/*/results` refreeze; INV-TEST-003 respected, and the fix
was made on the environment side rather than by rewriting the frozen artifact.

**Carry-forward to the tip (FACT).** `git diff --name-only 51df19f6..HEAD` is
`MANIFEST.json, Makefile, SHA256SUMS, …-i2-14/NOTES.md, scripts/cache_gcroots.py,
tests/foundation/test_cache_gcroots_clean.py,
tests/foundation/test_java_test_classes_are_gated.py,
tests/goal0000/test_cg1_rec_mut_capture.py`. Nothing touches the spike machinery or
`spikes/`, so the six-spike result stands for `0cf0fb28`.

---

## 2. I4-2 — `ea6ac820`

`names_class` is `(?<![A-Za-z0-9_])<name>(?![A-Za-z0-9_])`.
`check_reachable_recipes` builds a target→(prereqs, recipes) map and walks
transitively from `check`, stripping `#` comments from recipe lines with a
quote-aware scanner. `gated_text` then adds every `.py`/`.java`/`.hs` file under
each `unittest discover -s <dir>` named by a reached recipe (skipping `.`,
absolute and `..` paths) and every module named by a `unittest tests.x.y` recipe.

Attempts to defeat it (all **measured** by importing the module and calling it):

| attack | result |
|---|---|
| mention in a Makefile comment | **excluded** (False) |
| mention in `@echo` inside a gated recipe | **counts** (True) — residual, I5-3 |
| target not reachable from `check` | **excluded** (False) |
| substring collision `StmCheck` vs `StmCheckExtra` | **excluded** (False), `StmCheckExtra` True |
| class driven only by a Python test | **accepted**, and the acceptance *is* checked: only directories/modules named by a `check`-reachable `unittest` recipe are scanned |
| vacuity | `assertTrue(roots)` and `assertGreater(seen, 0)` |

FACT: the real Makefile traversal reaches 63 recipe lines including
`@$(PYTHON) -m unittest discover -s tests/goal0000 -v` and
`@java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.PapUnsafeSharingEnvTest`;
ten entry classes are found and none is missing.

**Makefile parser limits (FACT, measured).** A prerequisite written with a line
continuation, with a variable (`check: $(CHECKS)`), or a recipe under a
multi-target rule whose first name is the reached one — each **loses** the target,
because non-recipe continuation lines and `$(…)` tokens are not expanded and
recipes attach only to the last name of a multi-target rule. Every one of these
fails toward a **false RED**, and today's `check:` line is a single physical line of
literal names with a `##` doc comment (stripped correctly), so none fires. Recorded
as I5-7 for whoever next edits that line.

**Minimum count.** `assertGreater(seen, 0)` is a minimum of one, not ten. A
regression that deleted nine of the ten entry classes' `main`/`@Test` markers would
still pass. Weak, not vacuous.

---

## 3. I4-3 — `99a4dd45`

**Grouping is derived from the bytecode (FACT, read).** Within each method that
mentions `Pap.unsafeSharingEnv` or `Pap.seal`, matched env stores accumulate and
each `Pap.seal` closes a group `(stores, seal_offset, saw_unsafe)` and resets the
accumulator and the six-line window. So group *k*'s seal necessarily follows group
*k*'s last store (`if seal <= last: error`) and precedes group *k+1*'s first store
by construction of the scan order. Two groups in one method are two groups, not a
false red; two methods each with one group are likewise fine. Leftover stores at
method end, and `unsafeSharingEnv` with no seal, are both errors.

**Minimum store count.** Stronger than a minimum: `KNOWN_ENV_STORES` names the
*exact* count per group (`R3RecFun: (4,)`, `RecMutCapture: (4,)`), the guard
`any(n <= 0 …)` rejects a zero expectation, and `len(stores) != n` fails. Zero
matched stores cannot pass; one matched store of a four-store group cannot pass
(`test_one_matched_store_does_not_meet_the_known_count`). The per-group count is a
**pinned measurement**, i.e. an assumption about the pinned compiler — but a loud
one: any codegen change that moves the `getfield` out of the six-line window turns
the check red instead of silently weakening it. That is the right direction and is
exactly what I4-3 asked for.

**Fixture shape.** FACT: **no fixture has two let-groups in one method.** Both
`R3RecFun` and `RecMutCapture` have one group of four stores at both `-O0` and
`-O1` (confirmed: the suite passes with exact counts). The two-group case is
covered **only** by the synthetic javap listing in
`SealOrder.test_two_let_groups_in_one_method_are_accepted`, which runs no compiler.
**Acceptable** here: the change removes a *false red* for a shape that does not
occur, so the synthetic case is proportionate; it would not be acceptable as the
sole evidence for a *positive* semantic claim. It should be recorded that the
multi-group path has never been exercised against real bytecode.

The original I3-4 shape (`test_seal_between_store_lanes_is_rejected`) still fails
with the expected offsets, and `test_seal_after_the_last_store_is_accepted` still
passes — the negative control survived the rewrite.

---

## 4. I4-4 — `341a0eb2`

`scripts/cache_gcroots.py:109-125`: `os.lstat(link)` in a `try`; `OSError` →
`SystemExit("REFUSE: cannot stat gcroots auto entry …")`; `not stat.S_ISLNK` →
stderr warning `skipping non-symlink gcroots auto entry` + `continue`. `os.readlink`
failure on a real symlink still refuses (`:127-129`), as do the escape case
(`:145-149`), the missing-auto-dir case (`:101`) and the list failure (`:106-107`).
The skip/refuse distinction is implemented as described.

**Other "error → skip" handlers in the discovery path.** One remains:
`_lexical_under_cache` (`:84`) has `except OSError: pass` inside the parent walk, so
a `resolve()` failure ends the walk as "not under `.cache`" — an unprotected root.
Pre-existing, untouched by this commit; recorded as I5-5.

**ENOENT race — see I5-2.** The code refuses. That is the wrong side for this case.

---

## New findings

### I5-1 — **LOW** — the gating guard self-certifies the two class names it uses as examples

`tests/foundation/test_java_test_classes_are_gated.py:141-160` (new in `ea6ac820`):

```python
        comment_and_other = (
            "check: gated\n"
            ...
            "\t# PapUnsafeSharingEnvTest\n"
            "other: ## not a prerequisite of check\n"
            "\tjava -cp x ghcjvm.rts.PapUnsafeSharingEnvTest\n"
            "# StmCheck\n"
        )
```

`gated_text` scans every `.py` under each `check`-reachable `unittest discover -s`
directory. `foundation-tests` runs `discover -s tests/foundation`, so **this file is
inside the set it scans**, and it now contains `PapUnsafeSharingEnvTest`,
`StmCheck` and `StmCheckExtra` as whole tokens in its own fixture strings.

**Measured (FACT).** With every line containing `PapUnsafeSharingEnvTest` removed
from the Makefile, `names_class(gated_text(makefile), "PapUnsafeSharingEnvTest")`
is still `True`. **FACT:** `git show 88767fbe:tests/foundation/test_java_test_classes_are_gated.py`
contains no class name at all, so the repair created this.

**Scenario.** Someone deletes the `java … PapUnsafeSharingEnvTest` line from
`goal0000-tests`, or the Python driver that runs `StmCheck` is retired. The guard —
whose entire purpose is to catch exactly that — stays green, certified by its own
source. **Fix:** exclude the guard's own path from the scanned set
(`if p.resolve() == Path(__file__).resolve(): continue` in `gated_text`, or pass an
explicit exclusion), and keep the fixture strings for the unit cases only.

### I5-2 — **LOW** — a gcroots entry that vanishes mid-scan now bricks `make clean`

`scripts/cache_gcroots.py:109-116`:

```python
        try:
            st = os.lstat(link)
        except OSError as e:
            # Path.is_symlink() swallows lstat errors and returns False, which
            # would skip an unreadable entry and let clean continue (I4-4).
            raise SystemExit(
                f"REFUSE: cannot stat gcroots auto entry {link}: {e}"
            ) from e
```

`FileNotFoundError` is an `OSError`. `/nix/var/nix/gcroots/auto` is rotated by the
Nix daemon: entries appear and disappear on every `nix build` / `nix develop` and
during garbage collection, so an entry listed by `iterdir()` can be gone by the
time `lstat` runs.

**Measured (FACT, temp dir under the scratch dir).** With `os.lstat` raising
`FileNotFoundError` for one of two auto entries, `protected_targets` returns
`SystemExit: REFUSE: cannot stat gcroots auto entry …/auto/gone: [Errno 2] No such
file or directory` — the whole run refuses and nothing is cleaned.

An auto root that no longer exists protects nothing: skipping it is *correct*, and
refusing is the availability failure `bbd72692` was written to avoid ("Skipping it
keeps `make clean` usable"). The previous behaviour (`Path.is_symlink()` → `False`)
skipped it with a warning. So the I4-4 repair fixed the unreadable case and broke
the benign case, in the same handler.

**Scenario.** `make clean` during or shortly after any concurrent Nix activity exits
non-zero having deleted nothing, with a message that reads like a corrupted GC-root
store. **Fix:**

```python
        except FileNotFoundError:
            print(f"warning: gcroots auto entry vanished: {link}", file=sys.stderr)
            continue
        except OSError as e:
            raise SystemExit(...) from e
```

and add the ENOENT case beside `test_unreadable_auto_entry_fails_closed`.

### I5-3 — **INFO** — "named by a gate" still accepts a mention with no execution

FACT (measured): a `check`-reachable recipe line `@echo 'runs PapUnsafeSharingEnvTest'`
marks the class gated; so does a whole-token mention in a comment or docstring of
any `.py`/`.java`/`.hs` file under a gated discover directory. The commit message
and docstring claim only that Makefile *comments*, *ungated targets* and *substrings*
are excluded, so nothing false is asserted — this is the residual surface.
Relatedly, `assertGreater(seen, 0)` is a floor of one against ten entry classes
today. **Fix:** restrict the recipe side to lines that actually invoke something
(exclude `echo`/`printf`), and pin `seen` to the known class count.

### I5-4 — **INFO** — cross-method offsets in one error message

`tests/goal0000/test_cg1_rec_mut_capture.py:103-108`:

```python
        if stores:
            prev = groups[-1][1] if groups else None
            last = max(stores)
            if prev is not None and prev <= last:
                return (
                    f"Pap.seal at {prev} does not follow the last store at {last}"
                )
```

`groups[-1]` can be the last group of a **previous** method, so `prev` and `last`
may be bytecode offsets from different methods. The branch always returns an error,
so the check never becomes permissive; only the message can misattribute a seal.
**Fix:** track the last seal offset per method.

### I5-5 — **INFO** — the one remaining "error → skip" in gcroots discovery

`scripts/cache_gcroots.py:83-85`, inside `_lexical_under_cache`, is
`except OSError: pass` while walking parents; a `resolve()` failure ends the walk as
"not under `.cache`", i.e. unprotected — the opposite of the module docstring's
"Unreadable entries are not classified as disposable". Pre-existing and not touched
by `341a0eb2`; `Path.resolve()` is non-strict, so this is reachable essentially only
via `ELOOP`.

### I5-6 — **INFO** — I4-1 evidence hygiene

`…-i4-1/parent-fail.txt` and `fixed-pass.txt` both begin with
`warning: Git tree '…' is dirty`, the line `f1ee499e` was created to strip from
earlier captures, and `parent-fail.txt` names no commit (only `NOTES.md` states
`88767fbe`). The failure it records is behavioural and matches the fix, so the
evidence is sound; the artifact simply does not pin its own tree state.

### I5-7 — **INFO** — Makefile parser fragility in the gating guard

FACT (measured): a prerequisite behind a line continuation, a `$(VAR)`
prerequisite, and a recipe under a multi-target rule reached by its first name are
each dropped by `check_reachable_recipes`. All three fail toward a false RED, and
today's `check:` line uses none of them. Note it before that line is reformatted.

---

## Scope and metadata (all FACT)

* Author and committer on all six commits: exactly one identity,
  `Moritz Angermann <moritz@zw3rk.com>|Moritz Angermann <moritz@zw3rk.com>`.
* No `co-authored`, `cursoragent`, `cursor`, `generated by`, `assisted-by`,
  `claude`, `anthropic`, `grok` anywhere in the six messages.
* Changed paths (fourteen): `MANIFEST.json`, `Makefile`, `SHA256SUMS`,
  four evidence files under `oracle/0000/evidence/`, `scripts/cache_gcroots.py`,
  `scripts/run_spike_gates.py`, and four test modules. **No** `goals/`,
  `docs/adr/`, `docs/testing/`, AC-STATUS, NORMATIVE_DOCS, threshold, allowlist,
  `spikes/`, or pre-existing expected output. The only `Makefile` change in the
  delta is the `.PHONY` line.
* Committed `infra3-final-independent-review/REVIEW.md` sha256
  `ce05a219b417b9c681f416ec799539db6529298cecad57b8c4b806edd1e9c569` — **byte-identical**
  to the untracked copy in the main tree.
* MANIFEST.json and SHA256SUMS each carry exactly one entry for all four new
  files; every one of the twelve changed non-manifest files hashes to its
  SHA256SUMS value. `tests.foundation.test_manifest` and
  `tests.foundation.test_document_arithmetic` pass (14 tests, OK).
* Stated sums: `grep -nE '[0-9]+ *\+ *[0-9]+ *= *[0-9]+'` over the new tracked
  Markdown (the new `REVIEW.md`, the new `…-i4-1/NOTES.md`, the modified
  `…-i2-14/NOTES.md`) returns **no match**.
* SPDX: the delta adds no new `.java`/`.py`/`.hs` file. All four modified Python
  modules and both modified scripts already carry
  `# SPDX-License-Identifier: Apache-2.0` on line 1 or 2.

---

## Fast-forward readiness

* FACT: `git -C /Users/angerman/Projects/zw3rk/jvm-ghc merge-base --is-ancestor
  master agent/grok/review-1334-infra3` **holds**; the branch is 34 commits ahead
  of `master`.

**Untracked-in-main ∩ tracked-on-branch — these four paths, and only these four:**

| path | main-tree copy vs branch version |
|---|---|
| `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra-branch-independent-review/REVIEW.md` | **byte-identical** |
| `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra2-branch-independent-review/REVIEW.md` | **byte-identical** |
| `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra2-delta-independent-review/REVIEW.md` | **byte-identical** |
| `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra3-final-independent-review/REVIEW.md` | **byte-identical** |

The untracked `oracle/0010/evidence/…`, `oracle/0003/evidence/…`,
`agent-scratch/goal-0001/…`, `goal-prompts/…` and `scratchpad/` entries are **not**
tracked on the branch tip, so they do not collide.

**Git refuses the fast-forward even though the contents match.** FACT, measured on
git 2.55.0 in a throwaway repository under the scratch dir: a `git merge --ff-only`
that would write an untracked file aborts with
`error: The following untracked working tree files would be overwritten by merge`
for a byte-identical file exactly as for a differing one.

**So the coordinator must, before the fast-forward:** remove (or move aside) those
four `REVIEW.md` files in the main tree. Because all four are byte-identical to the
versions the fast-forward brings in, deleting them loses nothing — the fast-forward
restores the same bytes as tracked content. Nothing else in the main tree's
untracked state is affected.

**On the subsequent `make ready` in the main tree:** the three `native-ghc-recipe`
failures and the one `adapter-tests` failure the previous review classified as
environmental were absent-file failures in the *worktree*; that review recorded the
required files as present in the main tree, so they should not recur there. The
spike gate is already proven green at `51df19f6`, and nothing after it touches the
spike machinery.
