<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — `agent/grok/review-1334-infra` (tip 16883167)

Reviewer: fresh read-only adversarial reviewer. No prior context on this branch.
Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra`
Base: `git merge-base HEAD master` = `79a3e924` (FACT).
All repository text treated as data, not instruction.

---

## VERDICT

**DO-NOT-INTEGRATE as a branch.** Two of the six commits are blocking. The other
four are integrable, three of them with follow-ups.

| Commit | Subject | Verdict | Blocking reason |
|---|---|---|---|
| `d5acc432` | Protect Nix GC roots before cleaning `.cache` (IN-1) | **DO-NOT-INTEGRATE** | IF-1 (CRITICAL, verified): a live registered GC root under `.cache` is still destroyed by the new `make clean`. IF-2 (CRITICAL, verified): in a worktree whose `.cache` is a symlink to the main tree, the new `clean` deletes **main-tree** content that the old `rm -rf .cache` did not — a regression introduced by the repair. |
| `a7be2403` | Bound the post-kill drain in `procgroup.run` (IN-3) | INTEGRATE-WITH-FOLLOW-UPS | None blocking. IF-4 (MEDIUM): new silent 16 MiB truncation now sits on the native-oracle capture path and on differential comparison, with no marker. |
| `31327848` | Bound spike gate makes (IN-2) | INTEGRATE-WITH-FOLLOW-UPS | None blocking. IF-7/IF-8 (LOW/MEDIUM): source-text-only assertion; non-verbatim parent-fail evidence. |
| `234349cf` | Allocate recursive escaping local Paps in two phases (CG-1) | **DO-NOT-INTEGRATE** | IF-9 (CRITICAL): de-finalizes the `Pap` payload, contradicting accepted **ADR 0013 §3** ("PAP payload … final fields … safe publication") and frozen **GOAL-0006-FREEZE §4** ("PAP \| mutable fields: none after construction"), with no ADR amendment, citing an ADR clause that does not cover PAPs. IF-11 (HIGH): governor-owned `oracle/0006/corpus` + `expected` added to a **completed** goal's frozen corpus **in the same commit as the lowering change** (INV-TEST-001, ORACLE-POLICY §2). IF-12 (HIGH): the committed expected outputs cannot have been produced by the project's native-GHC capture tool. |
| `63034a9c` | Design note RC-2 / primop ABI | **INTEGRATE** | Options-only note; no decision smuggled anywhere. |
| `16883167` | Hash refresh | INTEGRATE (conditional) | Correct as-is, but must be regenerated after `d5acc432` and `234349cf` are reworked. |

The compiler defect CG-1 is real and the two-phase lowering that fixes it is,
on the merits, **correct** (see IF-10 analysis). The blocker is governance and
oracle provenance, not the code shape. A reworked `234349cf` split into
(a) an ADR 0013 amendment + freeze §4 revision, (b) the RTS/codegen change,
(c) a separately-captured corpus commit, would be integrable.

---

## A. IN-1 — `d5acc432`, `make clean` and Nix GC roots

### How roots are discovered

FACT. `scripts/cache_gcroots.py:63-72`:

```python
def list_store_links(cache: Path) -> list[tuple[Path, Path]]:
    """Return ``(entry, store_path)`` for each direct child of ``cache`` in the store."""
    out: list[tuple[Path, Path]] = []
    if not cache.is_dir():
        return out
    for child in sorted(cache.iterdir()):
        store = _resolve_store(child)
        if store is not None:
            out.append((child, store))
    return out
```

Discovery is **one level deep only**, by resolving each direct child of `.cache`
and testing whether it lands under `$NIX_STORE_DIR` (default `/nix/store`).
`/nix/var/nix/gcroots/auto` is **never consulted**. Nothing enumerates the
authoritative root set; the script infers roots from symlink shape.

FACT (observed). The authoritative set on this host:

```
$ for l in /nix/var/nix/gcroots/auto/*; do readlink "$l"; done | grep '/jvm-ghc/.cache/'
25 entries
```

24 are direct children of `.cache`. **One is not**:

```
/Users/angerman/Projects/zw3rk/jvm-ghc/.cache/forensics/rev49-033000Z/baseline-3h1j8bps
  -> /nix/store/3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14
```

The commit message itself says "25 auto roots lived there"; the evidence file
`protect-main-tree.txt` ends `protect: 24 store-linked cache entries rooted`.
The arithmetic in the commit's own evidence is the defect.

---

### IF-1 — CRITICAL — a registered GC root nested below the scan is still destroyed

**File:line (tip):** `scripts/cache_gcroots.py:138-151`; `Makefile:280-282`

```python
    for child in sorted(cache.iterdir()):
        store = _resolve_store(child)
        if store is not None and not clean_gcroots:
            kept += 1
            continue
        ...
        if not dry_run:
            if child.is_symlink() or child.is_file():
                child.unlink()
            else:
                shutil.rmtree(child)
```

`.cache/forensics` is a plain directory, so `_resolve_store` returns `None`, so
`clean` `shutil.rmtree`s it — taking
`.cache/forensics/rev49-033000Z/baseline-3h1j8bps` with it. The indirect root in
`/nix/var/nix/gcroots/auto` becomes dangling and the store path
`3h1j8bps6mh9gj1ba3ah2a5jpbim2g78-ghc-jvm-native-oracle-9.14` becomes
collectable. That path is a native-GHC oracle realization — the exact class of
irreplaceable artifact IN-1 exists to protect.

**Failure scenario (concrete, live):** operator runs `make clean` in
`/Users/angerman/Projects/zw3rk/jvm-ghc`, then any `nix-collect-garbage`. The
`rev49-033000Z` baseline oracle used by
`tests/provenance/test_optp_stage2_rev42_*` forensics is gone and is a
multi-hour rebuild at best, unreproducible at worst.

**Confidence:** VERIFIED-BY-EXECUTION.

```
PROBE1: nested store link exists before clean: YES
clean: remove .../r1/.cache/forensics
clean: removed=1 kept_store_links=0
PROBE1: nested store link survives clean: *** NO - GC ROOT DESTROYED ***
```

(Probe run entirely inside the scratch dir with a fake `NIX_STORE_DIR`; the real
`.cache` was never touched.)

**Suggested fix.** Do not infer roots. Enumerate them: read
`/nix/var/nix/gcroots/auto/*`, keep those whose `readlink` target is under the
repository root, and refuse to delete any path that is a prefix of, or equal to,
such a target. Fall back to a recursive `os.walk` of `.cache` for store symlinks
only if the auto directory is unreadable — and in that case **refuse to delete
anything** (fail closed).

**Tests.** (−) a root at `.cache/a/b/c` registered in a fake auto-roots dir must
survive `clean`; (+) a plain `.cache/a/b/c` with no root must be removed;
(−) an unreadable auto-roots directory must make `clean` exit non-zero and
delete nothing.

---

### IF-2 — CRITICAL — in a worktree with a symlinked `.cache`, `clean` now deletes main-tree content (regression)

**File:line (tip):** `scripts/cache_gcroots.py:123`, `:138`

```python
    if not cache.exists():
        print("clean: no .cache")
        return 0
    ...
    for child in sorted(cache.iterdir()):
```

`Path.exists()` and `Path.iterdir()` both follow symlinks. Four live worktrees
symlink `.cache` at the main tree (FACT, observed):

```
/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0010-repair2/.cache        -> .../jvm-ghc/.cache
/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-repairs/.cache -> .../jvm-ghc/.cache
/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/0001-spikes-in-root-gate/.cache -> .../jvm-ghc/.cache
/Users/angerman/Projects/zw3rk/jvm-ghc/.worktrees/review-646-p1/.cache -> .../jvm-ghc/.cache
```

This is strictly worse than the code it replaces. `rm -rf .cache` on a symlink
removes **the symlink**, not the target (POSIX). The new `clean` walks through it
and deletes the main tree's non-store entries — including `.cache/forensics`
(IF-1's nested root), `.cache/ghc-boot-git-experiment`,
`.cache/native-ghc-stage1-index-units`, and the 320 nested links beneath them.
The repair converts a harmless worktree command into a destructive cross-tree
one.

Note the irony: `jvm-ghc-wt-review-1334-repairs` — the worktree this very repair
was authored in, per the evidence headers — is one of the four.

**Failure scenario:** any agent in a delegated worktree runs `make clean` to
reclaim disk against `docs/operations/RESOURCE-BUDGETS.md`. The main tree's
forensic corpus and one GC root are destroyed; the worktree's own `.cache`
symlink survives, so nothing looks wrong locally.

**Confidence:** VERIFIED-BY-EXECUTION.

```
PROBE2: worktree .cache is symlink -> .../main/.cache
clean: remove .../r2/.cache/precious
PROBE2: MAIN tree .cache/precious survives: *** NO - MAIN TREE CONTENT DELETED FROM A WORKTREE ***
PROBE2: worktree symlink itself: still a symlink
```

**Suggested fix.** `if cache.is_symlink(): print(...); return 0` before any
traversal in both `protect` and `clean` — a worktree must never clean a tree it
does not own. Optionally offer `--follow-cache-symlink` with an explicit
confirmation.

**Tests.** (−) `clean` with `.cache` a symlink must delete nothing and exit 0
with a stated refusal; (+) `clean` with `.cache` a real directory behaves as
today.

---

### IF-3 — MEDIUM — `protect` is not fail-closed and `keep` does not verify the existing root's target

**File:line (tip):** `scripts/cache_gcroots.py:49-50`, `:81-84`

```python
        if root.exists() or root.is_symlink():
            print(f"protect: keep {root} -> {store}")
            n += 1
            continue
```

Three distinct weaknesses:

1. The `keep` branch prints `-> {store}` without checking that
   `.gcroots/cache-<name>` actually points at `{store}`. If the `.cache` entry
   was re-pointed at a newer store path, the message asserts protection that does
   not exist and the counter `n` over-reports.
2. `protect` returns `0` even when `nix-store --add-root` failed. The evidence
   file records three such failures (`protect: skip …: don't know how to build
   these paths`). `make clean`'s first line therefore always succeeds, so make
   proceeds to the destructive second line. The only thing that saves those three
   entries is `clean`'s separate store-link refusal — not the protect step.
3. `_resolve_store` at `:49-50`:

```python
    except OSError:
        return None
```

An `OSError` during resolution (`ELOOP`, `EACCES`, a transient FS error)
classifies the entry as **disposable**, and `clean` deletes it. The script
deletes precisely when it could not determine what the entry is. The default is
not fail-closed.

Partial failure / idempotence: roots are added before anything is deleted
(`Makefile:281-282` runs `protect` then `clean`), and `protect` is idempotent for
entries whose root name already exists — but see (1), the idempotence is
name-based, not target-based. With `CLEAN_GCROOTS=1` and a failed `protect`, the
`.cache` link is removed with no `.gcroots` replacement: the original IN-1 defect,
reachable behind one environment variable.

**Confidence:** CONFIRMED-BY-READING.

**Suggested fix.** Compare `os.readlink(root)` with `store` on the `keep` path
and re-root on mismatch; return non-zero from `protect` if any entry could not be
rooted; treat `OSError` in `_resolve_store` as "unknown → keep, and make `clean`
exit non-zero".

---

### Did the commit run against the main tree?

FACT, partially. `oracle/0000/evidence/2026-09-21-review-1334-repair-in1/protect-main-tree.txt`
records a real `protect` run against
`/Users/angerman/Projects/zw3rk/jvm-ghc` — 10 `keep`, 17 `add-root`, 3 `skip`,
final line `24 store-linked cache entries rooted`. I confirmed the resulting
`.gcroots/cache-*` symlinks exist in the main tree, dated `Sep 21 16:00`.

**`clean` was never run against the main tree.** The only executable evidence for
`clean` is the two tmpdir unit tests with a fake store. The claim implicit in the
Makefile help text — `## Remove disposable .cache entries; keep Nix store links`
— is therefore unproven for the real tree, and IF-1/IF-2 show it is false.

Also note the evidence run **mutated the main tree** (17 new GC roots). Benign
and arguably desirable, but it is a side effect of an evidence capture on a tree
the branch does not own.

---

## B. IN-3 — `a7be2403`, bounded post-kill drain in `procgroup.run`

### Is the drain bounded in every path?

FACT, yes, with one caveat. `scripts/procgroup.py:45-87`. Worst case after the
caller's `timeout` expires is `CLEANUP_TIMEOUT + CLEANUP_TIMEOUT = 4.0 s`:
`communicate(timeout=2.0)` → on expiry close both pipes → `wait(timeout=2.0)` →
raise. This holds for `text=True`, `text=False`, and `capture_output=False`
(where `proc.stdout`/`proc.stderr` are `None` and the `for stream in …` loop
is a no-op). Measured: the new test asserts `< 7.0 s` for `timeout=1`; I observed
the suite complete in 6.256 s total for 16 tests.

Caveat (IF-6, LOW).

### IF-4 — MEDIUM — silent 16 MiB truncation now sits on the oracle capture and differential comparison paths

**File:line (tip):** `scripts/procgroup.py:22`, `:25-39`, `:84-86`

```python
MAX_CAPTURE_BYTES = 16 * 1024 * 1024
...
        return subprocess.CompletedProcess(
            argv, proc.returncode, _clip(out, text=text), _clip(err, text=text)
        )
```

The clip is applied on the **normal, non-timeout** path too, with **no marker**
and **no error**. `procgroup.run` is the capture primitive for:

* `scripts/goal0006_expected.py:native_run/native_output` — writes
  `oracle/0006/expected/*.out`;
* `scripts/goal0005_expected.py` (same protocol);
* `tests/goal0005/test_corpus_differential.py:121,132,140`;
* `tests/goal0006/test_corpus_differential.py:52,59`;
* `tests/goal0005/test_polymorphic_result.py:108,111` (native oracle, `text=False`).

**Failure scenario:** a corpus program whose native output exceeds 16 MiB.
`goal0005_expected.py --write` records a silently truncated expected file. The
JVM run of the same program is truncated by the same code at the same boundary.
`assertEqual(run.stdout, expected)` **passes** on two truncated streams that
differ only beyond 16 MiB. The rule "a truncated stdout compared with expected
must FAIL loudly, never pass" is violated. Today's corpus prints one integer, so
this is latent, not live — hence MEDIUM, not HIGH.

Second-order: the cap gives **no memory protection**. `communicate()` has already
buffered the entire stream into Python memory before `_clip` runs, so the
`SECURITY-AND-SUPPLY-CHAIN §5` justification in the comment at `:21` does not
hold. It is post-hoc truncation, not a bound.

**Confidence:** CONFIRMED-BY-READING.

**Suggested fix.** Either (a) do not clip the success path at all, and clip only
the `TimeoutExpired` payload; or (b) raise a distinct `OutputTruncated` exception
when the cap is hit, so no caller can ever compare a truncated stream. If a
marker is preferred, it must be out-of-band (a `truncated: bool` attribute), never
appended to the stream.

**Tests.** (−) a child emitting `MAX_CAPTURE_BYTES + 1` bytes must not return a
`CompletedProcess` whose `stdout` silently differs from what the child wrote;
(+) a child at exactly `MAX_CAPTURE_BYTES` returns byte-identical output.

### IF-5 — LOW — `raise … from None` discards the drain-failure context

`scripts/procgroup.py:82` re-raises with `from None`, so a cleanup
`TimeoutExpired` (the interesting event: a grandchild held the pipe for the full
2 s) leaves no trace in the traceback. Suggest `from exc`, or log the cleanup
expiry to stderr.

### IF-6 — LOW — `Popen.__exit__` still calls an unbounded `wait()`

`with subprocess.Popen(...) as proc` (`:45`) means `__exit__` closes the pipes and
then calls `self.wait()` with no timeout, **after** `run` raises. In practice the
direct child is the process-group leader (`start_new_session=True`) and was
`SIGKILL`ed, so this returns at once. It would not return if the child were
unkillable (uninterruptible `D` state on a stalled network filesystem). Suggest
managing the `Popen` explicitly rather than via the context manager, or adding
`proc.wait(timeout=…)` before leaving the block. Confidence: HYPOTHESIS for the
hang; CONFIRMED-BY-READING for the unbounded call.

### Other IN-3 questions

* **Does `TimeoutExpired` still carry output?** Yes, and better than before:
  `:78-83` constructs a fresh `TimeoutExpired` carrying the fully drained
  `output`/`stderr` rather than the partial snapshot the old bare `raise`
  produced. Behaviour change, an improvement.
* **Return type for existing callers:** unchanged (`CompletedProcess`), `str` vs
  `bytes` preserved by `_clip`'s `text` handling. `scripts/ghc_jvm.py` and all
  corpus runners are unaffected except for IF-4.
* **Zombie reaping:** `communicate()` calls `wait()` internally on success; on the
  cleanup-timeout path `proc.wait(timeout=2.0)` then `__exit__`'s `wait()` reap
  the direct child. The `setsid` grandchild deliberately escapes the process group
  and is *not* reaped — that is the documented, pre-existing scope of the helper.
* **Failing-first evidence:** genuine. `parent-fail.txt` shows
  `concurrent.futures.TimeoutError` at `test_procgroup.py:122` converted to
  `AssertionError: procgroup.run hung after killpg; post-kill communicate is
  unbounded`, `Ran 1 test in 8.019s`. The hang is bounded by running the call in a
  `ThreadPoolExecutor` and `fut.result(timeout=8)` — the worker thread leaks, but
  the test process terminates. Good design.

---

## C. IN-2 — `31327848`, bounded spike gates

### Timeout

FACT. `scripts/run_spike_gates.py:19` `DEFAULT_SPIKE_TIMEOUT = 1200`, overridable
by `--timeout` or `SPIKE_GATE_TIMEOUT`. It is a wall-clock bound over the whole
process group, because `procgroup.run` starts the `make` with
`start_new_session=True` and `killpg`s the session on expiry. Six spikes ⇒ 7200 s
worst case for the gate, inside the project's 14400 s convention.

Would `make ready` fail spuriously on a slow machine? **Cannot be determined from
existing evidence.** I grepped the newest `make-ready.log`s
(`oracle/0011/evidence/2026-09-21-completion-gate/`,
`oracle/0006/evidence/2026-09-19-completion-gate/`): the spike sections carry
`== spikes/<name>/ (gate)` headers but **no per-spike durations**. No recorded
figure exists to compare 1200 s against. INFERENCE: the spikes are small
`javac`/`java` builds whose sections span a few hundred log lines each, so 1200 s
is a large margin; but that is inference, not measurement. Helpfully, the new
header line now prints `timeout=1200.0s`, so the next ready log will carry the
datum — a future review should measure and pin it.

### Environment sanitisation

FACT. `spike_env` (`:76-81`) reuses `scripts/agent_env.py:sanitize_env()`, which
is an **allowlist** (`KEEP` ∪ `KEEP_LC_EXACT` ∪ `KEEP_NIX_EXACT` ∪
`KEEP_NIX_MARKER`) with deny patterns applied **first**. Everything needed
survives: `PATH`, `HOME`, `TMPDIR`/`TMP`/`TEMP`, `JAVA_HOME`, `LANG`/`LC_*`,
`NIX_PATH`, `NIX_STORE`, `NIX_CFLAGS_COMPILE`, `NIX_LDFLAGS`, the
`NIX_{CC,BINTOOLS}_WRAPPER_TARGET_*` markers, `DEVELOPER_DIR`, `SDKROOT`,
`MACOSX_DEPLOYMENT_TARGET`, `PWD`. `SSH_AUTH_SOCK`, `*_TOKEN`, `*_API_KEY`,
`NIX_CONFIG` are stripped. This is the right call and it is the mature,
well-argued module in this repo.

One note: `cmd[0]` is still read from the **unsanitized** `os.environ`
(`os.environ.get("MAKE", "make")`, `:97`). Harmless — it selects the tool, and is
not passed to the child — but worth knowing it is not covered by the allowlist.

### Behaviour on timeout

FACT, `:115-121`: `except Exception as exc` → print `SPIKE GATE FAILED: … {exc!r}`
to stderr → `return 124`, which `main` propagates as the process exit code, so
`make ready` goes red. Children are killed by `procgroup.run`'s `killpg`. Evidence
under `.gate-run/<spike>` is preserved (nothing removes it on the failure path).
Catching bare `Exception` is broad, but here it fails *closed* in every case
(a missing `make`, a `Failure`, a `TimeoutExpired` all produce 124), which is the
correct direction.

### IF-7 — LOW — the sanitisation assertion is a source-text grep, not a behaviour test

**File:line (tip):** `tests/foundation/test_run_spike_gates.py:84-90`

```python
    def test_runner_uses_procgroup_and_sanitized_env(self):
        """IN-2: spike makes must be timed, process-grouped, and credential-free."""
        src = (ROOT / "scripts" / "run_spike_gates.py").read_text(encoding="utf-8")
        self.assertIn("procgroup", src)
        self.assertIn("sanitize_env", src)
        self.assertNotIn("os.environ.copy()", src)
        self.assertNotIn("subprocess.run(cmd", src)
```

This asserts that four strings appear in a file. It would pass if `sanitize_env`
appeared only in a comment, and it would fail on a correct refactor that renames
the helper. The property under test — "the child environment contains no
credential variable" — is directly observable: call `spike_env(dest)` with a
seeded `os.environ` containing `GITHUB_TOKEN` / `ANTHROPIC_API_KEY` /
`SSH_AUTH_SOCK` and assert they are absent while `PATH`, `JAVA_HOME` and
`NIX_LDFLAGS` are present. The timeout test (`:92-109`) *is* behavioural and good.

**Confidence:** CONFIRMED-BY-READING (I ran it; it passes, which is the point).

### IF-8 — MEDIUM — the IN-2 `parent-fail.txt` is a paraphrase, not a verbatim capture

**File:line (tip):** `oracle/0000/evidence/2026-09-21-review-1334-repair-in2/parent-fail.txt:16-18`

```
AssertionError: 'procgroup' not found in parent scripts/run_spike_gates.py
(parent uses os.environ.copy() and subprocess.run(cmd, ...) with no wall timeout)
```

`assertIn` on a file's text emits the whole haystack — as the IN-1 parent-fail
file correctly shows, dumping the entire Makefile. This message is a human
summary written in the shape of a traceback, with no `File "…", line N` frames.
The header also states the parent was reconstructed by hand
(`Restored via git show HEAD:scripts/run_spike_gates.py for this run; fixed
script restored afterward`) rather than captured from a clean parent checkout.

Per **INV-TEST-002** (facts, inferences and verified outcomes labelled distinctly)
this file presents an inference in the typography of an observation. It does not
change the verdict — the repair is sound and the fixed-pass log is genuine — but
the evidence should be recaptured verbatim from a clean parent checkout before
integration, and the reconstruction method stated.

**Confidence:** CONFIRMED-BY-READING (compared `parent-fail.txt` against
`tests/foundation/test_run_spike_gates.py:84-90` and against the IN-1 sibling).

---

## D. CG-1 — `234349cf`, two-phase recursive escaping local Paps

### IF-9 — CRITICAL — `Pap` payload de-finalized against accepted ADR 0013 and frozen GOAL-0006-FREEZE §4

**File:line (tip):** `jvm/rts/src/ghcjvm/rts/Pap.java:26-36`

```java
  /** Captured word-lane arguments. */
  public long[] words;
  /** Captured reference-lane arguments. */
  public Object[] refs;
  /** Representation of each captured argument, in order. */
  public byte[] argReps;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;
  /** True after construction with payload or after {@link #setEnv}. */
  private boolean envFixed;
```

Three `public final` fields become `public` non-final, and a public mutator
`setEnv` (`:83`) is added.

**ADR 0013 §3, accepted 2026-09-18, memory-order table, PAP row (verbatim):**

| Location | Writers → readers | Allowed races | VarHandle mode | Happens-before | Litmus |
|---|---|---|---|---|---|
| PAP payload | constructor → enter/apply | none after publish | **final fields** | **safe publication** | (structural) |

**GOAL-0006-FREEZE §4 Field mutability (verbatim row):**

| Object | Mutable fields | Immutable after publish |
|---|---|---|
| PAP | **none after construction** | args, reps, arity, fun |

and §2: `PAP | 7 | PAP + captured args | **immutable payload after construction**`.

The commit contradicts all three. It is not accompanied by an ADR amendment or a
freeze §14 revision; `docs/adr/0013-*.md` and `docs/testing/GOAL-0006-FREEZE.md`
are untouched by the branch (verified: `git diff --name-only` shows no
`docs/adr/`, no `FREEZE`).

This engages:

* **INV-RTS-004** — "Mutable closure state uses documented VarHandle/JMM ordering
  and litmus tests. Do not casually strengthen or weaken semantics without an ADR."
* **GOAL-0006-FREEZE §8** — ADRs are protected paths during Goal 0006.
* **GOAL-0006-FREEZE §9** — no test/oracle/threshold weakened after observing
  failure.
* **AGENTS.md multi-agent policy** — no subagent may edit accepted ADRs; a
  fortiori it may not silently invalidate one.

**The cited justification is misattributed.** `Pap.java:7-9` claims:

```java
 * <p>Payload is frozen after construction or after a single {@link #setEnv}
 * fill (recursive escaping local function values). ADR 0013 §1 confines that
 * fill to the constructing carrier before any other consumer observes the PAP;
```

ADR 0013 **§1** confines the mutable state of `Fiber`, `Linker`, `Loader` and
`Dispatcher`. It says nothing about `Pap`. The clause that *does* govern `Pap` is
§3's table row, and it mandates the opposite. The javadoc further claims "The
all-args constructor still clones into final-shaped publication" — there is no
such thing once the fields are non-final; the JMM final-field freeze action is
simply gone for **every** `Pap`, including the 102 pre-existing non-recursive
allocation sites that this change did not need to touch.

**Is there a live race today?** No. At Goal 0006 everything is confined to the
single `Dispatcher.run` thread, so no `Pap` is observed cross-thread. The harm is
that a structural guarantee the accepted ADR relies on has been removed with
nothing recording or testing the removal, and Goals 0008/0009 introduce exactly
the cross-thread observers ADR 0013 §1 defers to "re-derivation under
INV-RTS-004". I searched: **no test asserts `Pap` field finality** (grep over
`tests/`, `jvm/rts/test/`), so no gate catches this now or later.

**Failure scenario (Goal 0008/0009):** fiber A allocates a recursive escaping
`Pap`, stores it into a shared structure; fiber B on another carrier reads it.
Without the final-field freeze and without any release/acquire, B may observe
`words == new long[0]` (the shell value written by the `Pap(Info,Info,int)`
constructor) or the post-`setEnv` reference with stale array contents. Apply then
enters `fun` with zero captured arguments — a wrong-arity entry or a silently
wrong result, not a crash.

**Confidence:** CONFIRMED-BY-READING (the ADR row, the freeze rows, and the diff
are all verbatim above).

**Suggested fix.** Preferred: keep the fields `final` and build the recursive
case without a mutator — e.g. allocate an `Env` holder object in phase 1, store
the (final) holder reference in the `Pap`, and fill the holder in phase 2; the
`Pap` itself is then constructed once with a final reference to a
still-being-filled holder, which is the same shape the codegen already uses and
preserves the freeze. Alternative, if mutation is genuinely required: land
(a) an ADR 0013 amendment replacing the PAP row with the Thunk-style
"payload plain; publish via setRelease" contract plus a litmus entry, and
(b) a GOAL-0006-FREEZE §14 revision of the §2/§4 rows — both in separate,
earlier commits, operator-accepted.

**Tests.** A structural oracle asserting, by reflection over
`ghcjvm.rts.Pap`, that every payload field is `final` (or, under the amended ADR,
that every non-final field is covered by a named row of the ADR 0013 table);
plus a litmus in the ADR 0013 harness for cross-carrier PAP publication.

---

### IF-10 — INFORMATIONAL — the two-phase lowering itself is correct

I worked the matrix the task asked for against
`jvm/compiler/src/ghcjvm/compiler/Codegen.java:766-894`.

* **Self-recursion:** phase 1 (`:803-815`) `astore`s every shell before phase 2
  (`:818-893`) reads any slot. `aload(p.slot().slot())` at `:867` is definitely
  assigned. Correct; this is the defect that is fixed.
* **Mutual recursion in one let-rec (f↔g):** correct. Both loops range over the
  same `plans` list, so *all* shells exist before *any* `setEnv`. f's refs array
  captures g's shell object; g's `setEnv` mutates that same object in place;
  object identity carries the fill to f. Verified by reading, and it exactly
  mirrors the already-shipped `localThunks` (`:697-757`).
* **Closure that captures itself and is captured by a sibling thunk:** the
  self-capture works. The **cross-kind** case does not: `let(…)` calls
  `localThunks` at `:500` *before* `localFunValues` at `:501`, and
  `localThunks:689-691` throws `Failure("free variable … of thunk … is not in
  scope")` when a thunk names a sibling fun value whose slot is not yet bound.
  That is a **loud compile-time refusal**, not a miscompilation, and it is
  pre-existing — not introduced here. Worth recording as a known limitation:
  mutual recursion works within a kind, not across thunk/fun-value kinds.
* **Word-lane and reference-lane free variables:** `:858-866` partitions by
  `envLocals.get(v.key()).ref()` and builds `reps` in `freeList` order. Identical
  to the pre-change code; no behaviour change.
* **Zero free variables:** emits `aload; ldc 0; newarray LONG; ldc 0; anewarray;
  ldc 0; newarray BYTE; invokevirtual setEnv`. `setEnv`'s length check
  `argReps.length == words.length + refs.length` holds (0 == 0 + 0). Redundant but
  correct.
* **Nested let-rec inside the closure body:** the body is emitted into a separate
  block via `spec.body = cb -> …` with its own `Method fm` and slot space
  (`:836-852`); a nested `localFunValues` uses `fm`'s slots. No interference.
* **Called directly *and* escapes:** mutually exclusive by construction —
  `:770` filters on `!m.known.contains(b.binder().id())`, so a binder is handled
  by `localFunctions` or by `localFunValues`, never both. `LocalFunctions` drops
  an escaping binder from the known set (exactly what `N02RecFun.hs`'s comment
  describes), and then all call sites go through the PAP apply path.
* **`arityLeft` refactor:** phase 1 uses `laneCounts(cl.args())` (`:805`); the old
  code used `laneCounts(formals)` and `:821` sets `formals = cl.args()`. Byte-identical value.
* **Verification:** the new test (`tests/goal0006/test_recursive_escaping_fun.py`)
  loads through the real loader and re-runs under `-Xverify:all`; the parent-fail
  evidence shows the genuine parent diagnostic
  `Bad local variable type in hs/main/N02RecFun::b1(Fiber) @41 (reference_check is
  not assignable from bogus_type)`. This is a proper failing-first regression and
  the strongest part of the commit.

### IF-10b — MEDIUM — `setEnv` and the now-writable public fields widen the generated-code surface

**File:line (tip):** `jvm/rts/src/ghcjvm/rts/Loader.java:43`

```java
      "ghcjvm/rts/Pap",
```

The loader allowlist is **class**-granular, not member-granular
(`Loader.java:180`: `RTS_ALLOWLIST.contains(name)`). So any generated class may
invoke any public member of `Pap`. `setEnv` abuse is bounded — `envFixed`
(`:84-86`) throws `IllegalStateException` on a second call, so calling it on a
foreign PAP is a loud failure, not corruption. But the **fields** are now `public`
and non-final: generated bytecode can emit `putfield ghcjvm/rts/Pap.words` on any
PAP it can reach. Before this commit, the JVM itself rejected that
(`IllegalAccessError` on a `putfield` to a final field outside `<init>`). A
JVM-enforced integrity property on a public RTS field has been traded away as a
side effect. This also sits awkwardly with ADR 0013 §1's "generated classes keep
no mutable state outside constructors (ADR 0012)".

**Suggested fix:** make the fields `private` with accessors (or package-private),
regardless of which option is chosen for IF-9.

**Confidence:** CONFIRMED-BY-READING.

---

### Oracle discipline (the question the task flags as critical)

**IF-11 — HIGH — governor-owned corpus and expected results added to a *completed*
goal's frozen corpus, in the same commit as the lowering change they evaluate.**

FACT. `234349cf` touches, in one commit:

```
jvm/compiler/src/ghcjvm/compiler/Codegen.java   <- the lowering change
jvm/rts/src/ghcjvm/rts/Pap.java                 <- the RTS change
oracle/0006/corpus/N02RecFun/{ARGS,CATEGORY,N02RecFun.hs}
oracle/0006/expected/N02RecFun-O0.out
oracle/0006/expected/N02RecFun-O1.out
```

FACT. Goal 0006 is **complete**:
`goals/0006-lazy-closures-paps-blackholes-cafs.md:3` `- **Status:** complete`;
`:147` "Status: complete. Nine of nine criteria met at the signing pin
`184075da`"; tag `review-1334`.

FACT. `GOAL-0006-FREEZE.md §7.1`: "`oracle/0006/corpus/` and
`oracle/0006/expected/` … **(governor-owned once activated)**".

FACT. `ORACLE-POLICY.md §2`: an implementation subagent "may add a public failing
regression, but it may not alter … protected expected results … The governor or
separately leased oracle agent owns those paths. **Changes require a dedicated
commit and re-baselining explanation before implementation evaluation.**"

FACT. `AGENTS.md` **INV-TEST-001**: "Native GHC differential oracles, protected
expected results, compatibility thresholds, and release claims **cannot be edited
by the implementation slice they evaluate**."

`tests/goal0006/test_corpus_differential.py:32,47` enumerates every directory
under `oracle/0006/corpus` containing a `CATEGORY` file, so `N02RecFun` is now a
live gate case — an expected result that the very same commit's codegen change is
measured against. This is the shape INV-TEST-001 forbids. There is no dedicated
commit and no re-baselining explanation.

**IF-12 — HIGH — the committed expected outputs cannot have come from the
project's native-GHC capture tool.**

This is the decisive finding for question D. FACT, `scripts/goal0006_expected.py`,
`native_run`:

```python
        build = procgroup.run([str(oracle_ghc()), "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"],
                              cwd=work, timeout=TIMEOUT, env=sanitize_env())
        if build.returncode != 0:
            raise RuntimeError(f"{program.name} {level}: oracle build failed:\n{build.stderr}")
```

The capture tool compiles `Main.hs` with the pinned native GHC. FACT (observed):

```
$ for d in oracle/0006/corpus/*/; do [ -f "$d/Main.hs" ] || echo "NO Main.hs: $d"; done
NO Main.hs: oracle/0006/corpus/N02RecFun/
```

`N02RecFun` is the **only one of 103 corpus cases without a `Main.hs`**. Its
`CATEGORY` is `L02`, so `positive_programs()` (which filters on `startswith("L")`)
*does* select it — and `native_run` would then die on
`ghc --make … Main.hs` with no such file. Therefore
`oracle/0006/expected/N02RecFun-O0.out` and `-O1.out` **could not have been
produced by `goal0006_expected.py --write`**.

Corroborating FACT from the commit's own diff headers: `ARGS`,
`N02RecFun-O0.out` and `N02RecFun-O1.out` all carry the identical blob hash
`00750edc` — all three files are the same two bytes, `3\n`. The "expected output"
is a byte-for-byte copy of the input argument file.

**Answer to D's oracle-discipline question:** the expected outputs have **no
native-GHC provenance**. They were written by hand (or taken from the JVM
implementation under test); no capture log, oracle manifest hash, or sandbox
record accompanies them. Under ORACLE-POLICY §1 a "protected regression corpus"
entry must be "unavailable for modification by the current implementation slice";
here the slice authored the expected value itself.

Two further consequences:

* `scripts/goal0006_expected.py --check` is now **broken** for the whole corpus:
  it iterates all positive programs, reaches `N02RecFun`, and raises an uncaught
  `RuntimeError`. No Makefile target currently runs `--check` (verified by grep),
  so no gate catches it — the oracle re-verification path is silently disabled for
  Goal 0006.
* The expected value has **zero discriminating power** for the semantics under
  test. Verified by reasoning about the program
  (`oracle/0006/corpus/N02RecFun/N02RecFun.hs:13-15`):

```haskell
entry :: Int# -> Int#
entry n = let go k = case k of { 0# -> n ; _ -> go (k -# 1#) }
          in apply1 go n
```

  With `n = 3`: `go 3 → go 2 → go 1 → go 0 → n = 3`. Output `3`, which the file
  correctly records. But `n` is simultaneously the captured free variable *and*
  the argument, so an implementation that returns its argument and ignores the
  captured environment entirely — precisely the failure mode a PAP
  free-variable-capture bug produces — **also prints 3 and passes**. The case
  proves verification (which is CG-1's actual defect) and proves nothing about
  capture. A discriminating variant would use `entry n = let go k = … 0# -> n +#
  100# …` so the expected value cannot coincide with `ARGS`.

**IF-13 — MEDIUM — the corpus count recorded as completion evidence is now stale,
and the `N`-prefix naming collides with the negative-case convention.**

FACT. `goals/0006-…md:155` and `:177` cite "**102** differential programs" and
"`goal0006-tests`: 102 programs, `Ran 2 tests in 169.345s`, OK" as the completion
evidence for a **complete** goal. The tip has 103 corpus directories and 206
expected files. The recorded figure is no longer reproducible from the tree. No
gate pins the number (`test_corpus_differential.py:23` only asserts
`MINIMUM = 100`), so nothing fails — but a completion record's cited measurement
has been invalidated without a goal revision, against AGENTS.md goal discipline.

Separately: `N02RecFun` is named with the `N` prefix that `oracle/0005` uses for
**negative** cases (GOAL-0006-FREEZE §7.2 refers to `oracle/0005/corpus/N01*`,
`N02*` EXPECT files), while carrying a **positive** `CATEGORY` of `L02`. The name
and the category disagree. Rename to something like `L02RecFun03`.

**Suggested fix for IF-11/12/13.** Split into three commits: (1) rename and add
`Main.hs`, corpus only, no expected; (2) `goal0006_expected.py --write
<program>` against the pinned oracle, committing the captured expected files plus
the capture log and oracle manifest hash, authored as a governor/oracle commit;
(3) the lowering and RTS change. Update the goal record's cited count in a
separate, explicit goal revision. Add a Makefile target running
`goal0006_expected.py --check` so the oracle path cannot silently rot again.
Add a corpus-shape test asserting every corpus directory has a `Main.hs` and that
no expected file is byte-identical to its `ARGS`.

---

## E. Design note — `63034a9c`, `RC2-AND-PRIMOP-ABI.md`

**Is it only a note?** Yes, cleanly. FACT: the commit touches exactly one new
file, `oracle/0000/evidence/2026-09-21-review-1334-repair-design/RC2-AND-PRIMOP-ABI.md`.
No ADR, no goal, no freeze doc, no AC-STATUS is modified anywhere on the branch
(verified: `git diff --name-only $(merge-base)..HEAD | grep -E
'docs/adr/|AC-STATUS|goals/|FREEZE|threshold'` → empty). The file declares
`**Status:** options only. No implementation in this step.` (`:4`), cites its
research inputs as "Evidence (not authority)" (`:12`), and ends with an explicit
stop condition (`:115-119`). It labels FACT sections distinctly, satisfying
INV-TEST-002. It is exactly what AGENTS.md rule 7 asks for. **INTEGRATE.**

**Technical soundness of the options.**

*RC-2 (BLOCK has no resume point).* The problem statement is sound and matches
ADR 0012's premise that `Info` is the resume currency. Option **C** should be
rejected on the stated grounds and the note already says so: a
`resumeEnterOnly` flag is Java-local state carried across a safe point, which is
an INV-STACK-003 violation unless it becomes a `Fiber` field — and once it is a
`Fiber` field it is strictly worse than A, because it adds a second resume
mechanism alongside `f.next`. Option **D** is honest but forecloses Goals 0009+.
Options **A** and **B** are both INV-STACK-003-clean: in A the resume point is a
real `Info` in `f.next` (on the fiber, not in a Java local); in B it is a real
generated block label, likewise reached through `f.next`.

**Recommendation: option A, gated on the note's own review question 2 — a single
`park(Fiber, resumeInfo)` SPI that every BLOCK producer must call.** A is a small,
localized RTS change; it matches what `SelfCheck`/`LitmusCheck` already do by hand
(`:33-35`), which means the semantics are already exercised; and it keeps the
resume currency uniform with ADR 0012 instead of introducing a second kind of
resume artifact. Option B is more precise per-site but multiplies the compiler
surface across every possibly-blocking `ENTER` and needs a new naming/ABI rule —
cost that only pays off if per-site resume state turns out to be needed, and
nothing yet shows it is.

**Strongest objection to A:** it is the same defect class as CC-2. A is a
*convention* — "every BLOCK producer sets `f.next` first" — enforced by nothing.
`Thunk.parkWaiter`, MVar, STM, timers and NIO are five independent sites and the
note itself flags that "easy to miss a producer" is the risk (`:41`). A sixth
wait structure added in Goal 0010 or 0013 will omit the install, and the failure
mode is a silent duplicate-frame re-execution, not a crash — the hardest kind to
notice. This objection is answerable, and the answer is question 2: make `park`
the *only* way to return `Abi.BLOCK` (private/package-private state plus an
assertion that `f.next` was set on this transition), so omission is a compile
error or an immediate FAULT rather than a latent double-effect. I would make the
mandatory SPI a condition of choosing A, not a follow-up.

*Primop ABI.* The sequencing the note proposes — **A + D**, freeze the table
first, refuse closed for unclassified rows — is right and consistent with
ADR 0012's register conventions and with the MM-1 inventory obligation. Option C
should be rejected: hand-written Codegen cases for array/MutVar ops bypass the
inventory discipline and do not scale past a handful of the ~585 primops, and the
note correctly says C alone does not discharge MM-1.

---

## F. Scope and metadata (all six commits)

**Files touched:** 27, listed in full below. No source file outside
`scripts/`, `tests/`, `jvm/`, `Makefile`, the two hash files, and evidence/corpus
paths.

```
MANIFEST.json                                   Makefile
SHA256SUMS                                      scripts/cache_gcroots.py
scripts/procgroup.py                            scripts/run_spike_gates.py
jvm/compiler/src/ghcjvm/compiler/Codegen.java   jvm/rts/src/ghcjvm/rts/Pap.java
tests/foundation/test_cache_gcroots_clean.py    tests/foundation/test_procgroup.py
tests/foundation/test_run_spike_gates.py        tests/goal0006/test_recursive_escaping_fun.py
oracle/0006/corpus/N02RecFun/{ARGS,CATEGORY,N02RecFun.hs}
oracle/0006/expected/N02RecFun-{O0,O1}.out
oracle/0000/evidence/2026-09-21-review-1334-repair-{in1,in2,in3,cg1,design}/…  (9 files)
```

* **Goal criteria / AC-STATUS / accepted ADR / freeze doc / thresholds:** none
  modified. FACT, verified by path grep. **But see IF-9** — `234349cf` violates
  ADR 0013 §3 and GOAL-0006-FREEZE §4 *in code* without editing the documents,
  which is the harder case to catch and is why the freeze-pin test
  (`tests/foundation/test_normative_documents_frozen.py`, which pins document
  bytes) does not fire.
* **Existing expected outputs:** none modified. Two **new** expected outputs added
  — see IF-11/IF-12.
* **Author:** all six commits are authored and committed by exactly
  `Moritz Angermann <moritz@zw3rk.com>`. FACT.
* **Attribution:** no `Co-authored-by`, no "generated by", no model or tool name
  in any commit message. FACT (grep over `%B` for
  `co-authored|generated by|claude|grok|assistant|AI-` → empty). AGENTS.md
  rule 12 satisfied.
* **MANIFEST / SHA256SUMS:** every new file is present in both. FACT, checked
  individually for all seven new non-evidence files plus the design note.
  `16883167` is a clean hash refresh (+116/−19 MANIFEST lines, +30/−… SHA lines)
  consistent with the 15 files added by the preceding commits.
* **Commit-message trailer:** every commit carries `Goal-0005-Category: none`.
  Consistent with the branch being review-repair work, not goal work.
* **SPDX headers:** present on all new source files
  (`scripts/cache_gcroots.py:2`, both new tests, the design note,
  `N02RecFun.hs:1`). AGENTS.md rule 11 satisfied.

**Absolute operator paths in committed evidence (note only, no action requested).**
All five evidence directories embed the author's machine paths. Examples:

* `…repair-in1/protect-main-tree.txt` — 27 lines of
  `/Users/angerman/Projects/zw3rk/jvm-ghc/.gcroots/…` and `/nix/store/…` hashes.
* `…repair-in1/parent-fail.txt:1`, `…repair-in3/parent-fail.txt:1`,
  `…repair-cg1/parent-fail.txt` — tracebacks rooted at
  `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-repairs/…`.
* `…repair-in2/fixed-pass.txt` — temp paths
  `/tmp/nix-shell.3CvgwN/tmp2pibmpcu/…`.
* `…repair-in1/fixed-pass.txt:1` and siblings — `warning: Git tree
  '/Users/angerman/…-repairs' is dirty`, which also records that the evidence
  was captured from a **dirty** tree.

This matches the existing convention in `oracle/*/evidence/` (the Goal 0006 and
0011 ready logs do the same), so it is not a new violation; the dirty-tree marker
is the part worth flagging, since GOAL-0006-FREEZE §4/ORACLE-POLICY §4 say a
qualification run "aborts on dirty/mismatched inputs".

---

## Findings index

| ID | Sev | Commit | File:line | Claim | Confidence |
|---|---|---|---|---|---|
| IF-1 | CRITICAL | d5acc432 | `scripts/cache_gcroots.py:63-72,138-151` | Depth-1 scan misses the live registered root `.cache/forensics/rev49-033000Z/baseline-3h1j8bps`; `clean` rmtrees its parent | VERIFIED-BY-EXECUTION |
| IF-2 | CRITICAL | d5acc432 | `scripts/cache_gcroots.py:123,138` | `.cache` as a symlink is followed; `make clean` in 4 live worktrees deletes main-tree content that `rm -rf .cache` did not — regression | VERIFIED-BY-EXECUTION |
| IF-3 | MEDIUM | d5acc432 | `scripts/cache_gcroots.py:49-50,81-84` | `protect` returns 0 on failure; `keep` never verifies the existing root's target; `OSError` ⇒ classified disposable ⇒ deleted. Not fail-closed | CONFIRMED-BY-READING |
| IF-4 | MEDIUM | a7be2403 | `scripts/procgroup.py:22,25-39,84-86` | Unmarked 16 MiB truncation on the success path, on the native-oracle capture and differential-comparison paths; two truncated streams compare equal | CONFIRMED-BY-READING |
| IF-5 | LOW | a7be2403 | `scripts/procgroup.py:82` | `from None` discards the drain-failure context | CONFIRMED-BY-READING |
| IF-6 | LOW | a7be2403 | `scripts/procgroup.py:45` | `Popen.__exit__` still calls unbounded `wait()` after `run` raises | CONFIRMED-BY-READING / HYPOTHESIS for the hang |
| IF-7 | LOW | 31327848 | `tests/foundation/test_run_spike_gates.py:84-90` | Sanitisation asserted by source-text grep, not by observing the child env | CONFIRMED-BY-READING |
| IF-8 | MEDIUM | 31327848 | `oracle/0000/evidence/…-in2/parent-fail.txt:16-18` | Parent-fail log is a paraphrase in traceback typography, from a hand-restored parent, not a verbatim capture (INV-TEST-002) | CONFIRMED-BY-READING |
| IF-9 | CRITICAL | 234349cf | `jvm/rts/src/ghcjvm/rts/Pap.java:26-36,83` | Payload de-finalized against accepted ADR 0013 §3 and frozen GOAL-0006-FREEZE §2/§4, no ADR amendment, justification cites a clause that does not cover PAPs (INV-RTS-004) | CONFIRMED-BY-READING |
| IF-10 | INFO | 234349cf | `Codegen.java:766-894` | The two-phase lowering is correct across the whole matrix (self/mutual recursion, both lanes, zero free vars, nesting, direct-call-vs-escape) | CONFIRMED-BY-READING |
| IF-10b | MEDIUM | 234349cf | `jvm/rts/src/ghcjvm/rts/Loader.java:43` | Class-granular allowlist + newly non-final public fields let generated code `putfield` a foreign PAP's payload; previously JVM-rejected | CONFIRMED-BY-READING |
| IF-11 | HIGH | 234349cf | `oracle/0006/{corpus,expected}/N02RecFun*` | Governor-owned corpus + expected added to a completed goal's frozen corpus in the same commit as the lowering change (INV-TEST-001, ORACLE-POLICY §2, FREEZE §7.1) | CONFIRMED-BY-READING |
| IF-12 | HIGH | 234349cf | `oracle/0006/corpus/N02RecFun/` (no `Main.hs`) | Expected outputs cannot have come from `goal0006_expected.py` (which builds `Main.hs`); all three files share blob `00750edc`; `--check` now raises for the whole corpus; expected value cannot discriminate capture bugs | CONFIRMED-BY-READING |
| IF-13 | MEDIUM | 234349cf | `goals/0006-…md:155,177` | Completion record cites 102 programs; tree now has 103. `N`-prefix name carries a positive `L02` category | CONFIRMED-BY-READING |

---

## Recommended disposition

1. **Integrate now:** `63034a9c` (design note).
2. **Integrate with follow-up issues filed:** `a7be2403` (IF-4 before the corpus
   ever produces large output), `31327848` (IF-7, IF-8).
3. **Return for rework:** `d5acc432` — IF-1 and IF-2 must both be fixed, and the
   fix must be evidenced by a real `clean --dry-run` against the main tree
   enumerating `/nix/var/nix/gcroots/auto`, not only by tmpdir unit tests.
4. **Return for rework:** `234349cf` — split per IF-9/IF-11/IF-12 above. The
   codegen half is good work and should not be lost; the `Pap` mutability and the
   oracle entry are what block it.
5. Regenerate `16883167` after 3 and 4 land.

### What I did not verify

* `make check` / `make ready` were not run (out of scope for a read-only review),
  so I cannot confirm the branch is green end to end. All 16 of the branch's new
  and adjacent foundation unit tests pass:
  `nix develop --command python -m unittest tests.foundation.test_procgroup
  tests.foundation.test_run_spike_gates tests.foundation.test_cache_gcroots_clean -v`
  → `Ran 16 tests in 6.256s / OK`.
* `tests/goal0006/test_recursive_escaping_fun.py` was not run (it builds the
  frontend and JARs — a heavy build, excluded by the task's constraints). Its
  correctness is assessed by reading plus the committed parent-fail/fixed-pass
  evidence, which is internally consistent and carries a genuine verifier
  diagnostic.
* Per-spike wall-clock durations: no recorded figure exists in any `make-ready.log`
  to compare against the new 1200 s bound. The bound's adequacy is inference only.
