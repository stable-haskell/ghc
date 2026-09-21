<!-- SPDX-License-Identifier: Apache-2.0 -->
# Read-only adversarial review — `agent/grok/review-1334-infra2` (tip `5f45716e`)

Worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2`.
Base `git merge-base HEAD master` = `4230ecb0ef3a59bfd97f095d4a5f20f1c6dae581` (FACT).
Nine commits reviewed. **Nothing in any repository tree was modified.** All
experiments ran in temp directories under the scratch dir, with
`cache_gcroots.py --auto-dir` pointed at a scratch fake; `/nix/var/nix/gcroots`
was only *read*. `make clean` was never run.

Claims are labelled FACT (quoted code / observed output), INFERENCE, HYPOTHESIS.

---

## Verdict

**DO-NOT-INTEGRATE as a unit.** One commit blocks: `1f63b199` (the CG-1
lowering). The other eight are integrable, seven of them with follow-ups.

The eight infra commits are a real improvement and I could not break the
repaired primitives: all 21 new hermetic tests pass (VERIFIED-BY-EXECUTION,
`nix develop --command python -m unittest tests.foundation.test_procgroup
tests.foundation.test_cache_gcroots_clean tests.foundation.test_run_spike_gates
-v` → `Ran 21 tests in 6.615s / OK`). IF-1, IF-2, IF-3, IF-4, IF-7, IF-8 and
IF-9 are genuinely closed, and I confirmed against the live host that the IN-1
redo protects all 25 real auto roots under the main tree's `.cache`, including
the depth-3 nested one that the predecessor would have destroyed.

**The pattern repeats on the compiler slice.** The CG-1 reproducer is closed and
its regression test *cannot run in any gate* (no Makefile target discovers
`tests/goal0000`), the branch carries no `make check`/`make ready` evidence for
a change that alters code generation for **every** let-bound function value, and
the fix's mechanism contradicts the accepted ADR 0013 §3 row it cites, with no
ADR amendment. On the infra slice the repeat is smaller but present: the IN-1
redo introduces a *new* silent way to orphan a GC root (I2-3), and the
evidence-hygiene commit `5f45716e` left one of the markers it claims to have
removed (I2-8).

### Per-commit table

| # | Commit | Subject | Verdict | Blocking / follow-up |
|---|---|---|---|---|
| 1 | `912bb5c9` | Bound the post-kill drain in `procgroup.run` | INTEGRATE-WITH-FOLLOW-UPS | I2-10, I2-8 |
| 2 | `9c397b4a` | Bound spike gate makes | INTEGRATE-WITH-FOLLOW-UPS | I2-9, I2-13 |
| 3 | `5aa28474` | Design note (RC-2 / primop ABI) | INTEGRATE | — |
| 4 | `99bef206` | IF-4 truncation refusal; commits prior REVIEW.md | INTEGRATE | I2-11 (LOW) |
| 5 | `d34b12e9` | IF-7/IF-8 spike env child test + re-capture | INTEGRATE-WITH-FOLLOW-UPS | I2-9 |
| 6 | `fdc0bd70` | IN-1 redo: `gcroots/auto` discovery | INTEGRATE-WITH-FOLLOW-UPS | I2-3, I2-12, I2-14 |
| 7 | `b5520418` | CG-1 fixture + native expected outputs | INTEGRATE-WITH-FOLLOW-UPS | I2-5, I2-6 |
| 8 | `1f63b199` | CG-1 lowering (`Pap.sharingEnv`) | **DO-NOT-INTEGRATE** | **I2-1, I2-2, I2-4, I2-7** |
| 9 | `5f45716e` | Re-capture IN-2/IN-3 fixed-pass evidence | INTEGRATE-WITH-FOLLOW-UPS | I2-8 |

---

## A. IN-1 redo (`fdc0bd70`) — `Makefile clean`, `scripts/cache_gcroots.py`

### A1. Root discovery

FACT (`scripts/cache_gcroots.py:64-94`): `protected_targets` enumerates
`$NIX_GCROOTS_AUTO` (default `/nix/var/nix/gcroots/auto`), `os.readlink`s every
entry, normalizes with `_norm_cache_path` (resolve the *parent*, keep the final
component unresolved), and keeps every target for which
`normalized.relative_to(cache_real)` succeeds — i.e. **at any depth**. IF-1 is
closed.

FACT (observed on this host, read-only): 373 entries under
`/nix/var/nix/gcroots/auto`; 25 of them target paths under
`/Users/angerman/Projects/zw3rk/jvm-ghc/.cache`, all 25 are symlinks into
`/nix/store`, and one is at depth 3
(`.cache/forensics/rev49-033000Z/baseline-3h1j8bps`). `_is_protected`
(`:97-107`) keeps a path that *is* a protected target **or is an ancestor of
one**, so the depth-3 root and both intermediate directories survive. The
oracle GHC root `.cache/native-ghc` is registered and therefore protected.
The three unregistered `/nix/store` symlinks in `.cache`
(`…-c3-bootstrap-j1-nix-build-check`, `…-c3-simple-include-nix-build-check`,
`…-t1-tool-paths-discovery-check-alternate`) are not GC roots at all and are
deleted — correct, and unchanged from `rm -rf .cache`.

Other indirections: `gcroots/per-user` and direct roots living inside
`/nix/var/nix/gcroots` are **not** enumerated. INFERENCE: this is adequate,
because a *direct* root is the link in `gcroots` itself (deleting nothing in
`.cache` can orphan it) and `nix build -o <path>` / `nix-store --add-root
--indirect` always register through `auto`. `result` links inside `.cache` that
*are* the auto-root targets are exactly the covered case (observed: all 25).

Permission / malformed entries: `auto.is_dir()` false → `SystemExit REFUSE`;
`iterdir` `OSError` → REFUSE; `readlink` `OSError` → REFUSE. Fail-closed
(VERIFIED-BY-EXECUTION: `test_unreadable_auto_entry_fails_closed`,
`test_missing_auto_dir_fails_closed`). See I2-12 for the cost of that strictness.

### A2. Symlinked `.cache`

FACT (`:33-56`, `:114-119`): if `.cache` is a symlink, `clean` prints and
`cache.unlink()`s the link only — never traverses it. If the real path resolves
outside the tree, `SystemExit REFUSE`, delete nothing.

Every delete call checked: `path.unlink()` for symlinks and files (`:153-158`),
`shutil.rmtree(path)` only on a path already proven not to be a symlink,
`path.rmdir()` only on a directory proven empty. `os.walk(..., followlinks=False)`
does not descend into directory symlinks, and `:140-144` reclassifies
directory-symlinks into the file list so they are unlinked rather than walked.
`_norm_cache_path` never resolves the final component before a delete.

VERIFIED-BY-EXECUTION (scratch probe P1): a symlink *inside* `.cache` pointing
at an outside tree → `rc 0`, link removed, outside tree and its file intact.

### A3. Fail-closed, ordering, idempotence — **and whether the GC root survives**

**The GC root survives. Nothing is moved.** FACT: `protect` (`:188-208`) only
*prints* the protected targets — "Does not mutate the main tree's nix-store
roots". `clean` preserves root targets **in place** and deletes around them
(`_is_protected` → `continue`). The auto root's link text still names the same
path, and that path still exists, so the indirect root and its store path stay
alive. The failure mode the question anticipated (moving the inner symlink and
orphaning the `gcroots/auto` link that points at the *old* path) **does not
occur** — there is no move anywhere in the script.

Ordering is protect-all-then-delete: discovery completes (or refuses) before
the first deletion (`:129` precedes the walk at `:137`). Idempotent:
re-running repeats discovery and re-protects the same set
(VERIFIED-BY-EXECUTION, `test_idempotent_second_clean`; and probe P3's second
half). On a *removal* error the walk aborts with `SystemExit` and a non-zero
exit — nothing *further* is deleted (see I2-12 for the docstring's stronger
claim).

`.cache` itself is never removed (it is the walk root), so `clean` now leaves an
empty `.cache` where `rm -rf .cache` removed it. Harmless.

### A4. TOCTOU

Two windows, both narrow, neither guarded (CONFIRMED-BY-READING):
(a) an auto root registered by a concurrent `nix build` after `protected_targets`
returns is not protected and its target can be deleted;
(b) between `os.walk` listing a name and the delete, a file replaced by a real
directory would take the `shutil.rmtree` branch (`:156`) on a subtree that was
never consulted against `protected`.
`make clean` is operator-driven and serial; I do not consider either blocking.

### A5. Makefile

FACT (`Makefile:277-282`):

```make
protect-gcroots: ## List auto-root targets under .cache (IN-1)
	@$(PYTHON) scripts/cache_gcroots.py protect

clean: ## Remove disposable .cache entries; never destroy Nix GC roots (IN-1)
	@$(PYTHON) scripts/cache_gcroots.py protect
	@$(PYTHON) scripts/cache_gcroots.py clean
```

`rm -rf .cache` is gone (asserted by `test_makefile_no_longer_rms_cache`). No
other target touches `.cache`. The only other `rm -rf` on a build tree is
`make jvm`'s `rm -rf .build/jvm` (`Makefile:156`), which does **not** touch
`.build/frontend` — and `.build/frontend` *is* a registered auto root on this
host (observed). Safe. `.cache` deletion is now per-file rather than `rm -rf`;
slower on the ~56-entry live tree, no correctness effect.

### A6. Tests

Hermetic: temp dirs only, `--auto-dir` fake, no reference to the real tree
except a Makefile text assertion. Covered: nested root, symlinked `.cache`,
non-symlink `auto` entry (fail-closed, nothing deleted), missing `auto` dir,
idempotence. **Not covered**: a symlink *inside* `.cache` (I verified it by
probe, the code is right, but nothing guards it), a partial-delete failure, and
a root under a symlinked subdirectory (which is the new defect, I2-3). Five of
the six would fail on the predecessor only because `scripts/cache_gcroots.py`
did not exist — a file-not-found failure, not a behavioural demonstration
(I2-14).

---

## B. IF-4 (`99bef206`) and IN-3 (`912bb5c9`) — `scripts/procgroup.py`

**Truncation is impossible to miss.** FACT (`scripts/procgroup.py:44-63`):
`_accept` raises `CaptureTruncatedError` (never clips) and is applied on the
success path (`:114-115`) *and* on the timeout path before `TimeoutExpired` is
re-raised (`:103-104`), in both text and bytes modes (`_size` encodes a `str`
to measure; `_accept` converts in either direction). VERIFIED-BY-EXECUTION:
`test_success_path_raises_when_stdout_exceeds_cap`,
`test_truncated_streams_cannot_false_pass_a_compare`.

**Callers.** 114 `procgroup.run` call sites across 56 files (FACT, grep over
`scripts/ tests/ backend/ jstg2/ patches/`). Exactly **two** places could
intercept a `CaptureTruncatedError`, and both fail the run:

- `scripts/run_spike_gates.py:115` `except Exception as exc:` → prints
  `SPIKE GATE FAILED` and returns **124**. Fail-closed. (It also passes
  `capture_output=False`, so truncation cannot arise there at all.)
- `scripts/goal0005_determinism.py:276`
  `except (RuntimeError, subprocess.CalledProcessError, subprocess.TimeoutExpired)`
  — `CaptureTruncatedError` *is* a `RuntimeError`, so it is caught, but the
  handler prints the message and returns **2**. Loud, non-zero.

No other file that imports `procgroup` contains `except Exception`,
`except BaseException`, `except RuntimeError` or a bare `except:` (FACT, grep).
**No differential comparison path can compare two possibly-truncated streams**:
truncation raises before any `CompletedProcess` exists. This closes IF-4.

**Post-kill drain.** Bounded on the timeout path: `killpg` → `communicate
(CLEANUP_TIMEOUT=2.0)` → on expiry close both pipes → `wait(2.0)` → tolerate.
VERIFIED-BY-EXECUTION against a real `setsid` grandchild that holds the pipe
(`test_timeout_returns_despite_setsid_grandchild`, asserts return within 7 s).
Residual: the `with Popen(...)` block's `__exit__` ends in CPython's unbounded
`self.wait()` (I2-10).

**Memory.** `communicate()` still buffers the whole stream; the byte cap is an
integrity check, not a memory bound. The docstring now says exactly that
(`:16-17`) — **the claim is accurate**, and the IF-4 NOTES record the retraction.

---

## C. IN-2 (`9c397b4a`, `d34b12e9`) — `scripts/run_spike_gates.py`

FACT: all six spike gates now go through `_procgroup().run(cmd, timeout=wall,
cwd=repo, env=spike_env(dest), capture_output=False)`; expiry or any exception
→ exit 124. `DEFAULT_SPIKE_TIMEOUT = 1200` s per spike, overridable by
`--timeout` or `SPIKE_GATE_TIMEOUT`.

**Timeout realism: unestablished.** I could not find a single recorded per-spike
duration in the committed gate logs — `oracle/*/evidence/*/make-ready.log`
records `spikes: all gates passed (6 ran: …)` with no timing (FACT). 1200 s is
a guess (I2-13). It is a guess in the safe direction (previously unbounded), so
it does not block.

**Env sanitisation: allowlist, reusing `scripts/agent_env.py`.** FACT:
`spike_env` calls `_agent_env().sanitize_env()`, which keeps only names in
`KEEP`, `KEEP_LC_EXACT`, `KEEP_NIX_EXACT` or matching `KEEP_NIX_MARKER`, with
deny patterns evaluated first. `PATH`, `HOME`, `JAVA_HOME`, `NIX_PATH`,
`NIX_STORE`, the cc/bintools wrapper markers and `NIX_LDFLAGS` survive, so
`make`, `nix` and `java` still work — and the timeout test actually executes
`make -C <tmp>/spikes/classfile check` under that env and reaches the recipe
(observed: `make: Entering directory …` then `sleep 30`, then
`SPIKE GATE FAILED … TimeoutExpired`). `MAKEFLAGS`/`MAKELEVEL` are dropped;
each spike make is a fresh top-level make, so this is neutral-to-better.

**The new test is a real child-process observation.** FACT
(`tests/foundation/test_run_spike_gates.py:110-126`): it poisons the *parent*
`os.environ` with `GITHUB_TOKEN` and `SSH_AUTH_SOCK`, builds `spike_env`, then
runs a real `subprocess.run([sys.executable, "-c", probe], env=env, …)` whose
probe exits 1 if either name is in `os.environ`. IF-7 (source-grep only) is
closed; two source greps remain alongside, which is fine.

**`parent-fail.txt` is a real capture with the parent recorded.** FACT
(`oracle/0000/evidence/2026-09-21-review-1334-infra2-if78/`): NOTES names parent
`912bb5c900049146fb0a48d739c79d637a36f67e`; the capture is a verbatim unittest
traceback (`AttributeError: module 'rsg' has no attribute 'spike_env'`). IF-8 is
closed *for this artifact*. The older, paraphrased
`2026-09-21-review-1334-repair-in2/parent-fail.txt` is still in the tree,
unmarked (I2-9).

---

## D. CG-1 (`b5520418`, `1f63b199`)

### D1. `Pap` fields

FACT: `jvm/rts/src/ghcjvm/rts/Pap.java:19-31` — `info`, `fun`, `words`, `refs`,
`argReps`, `arityLeft` are all `public final`, unchanged from `master`. **There
is no setter and no `setEnv`.** IF-9 (de-finalized fields + public `setEnv`) and
IF-10b's *write* vector via `putfield` are closed: generated code never
`putfield`s a `Pap` (it `getfield`s the array and `aastore`s into it, which the
JVM permits on a final array field).

The diff against `master` is **not** zero. The public 6-arg constructor now
delegates to a private 7-arg one with `cloneArrays`, and a new public static
factory skips the defensive copy:

```java
  public static Pap sharingEnv(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new Pap(info, fun, words, refs, argReps, arityLeft, false);
  }
```

The class javadoc still opens "Payload is immutable after construction (final
fields, safe publication)" (`Pap.java:7`) — false for every `sharingEnv` PAP
(I2-7). `applyWord`/`applyRef` route through the *cloning* 6-arg constructor
and `Saturated` clones, so the shared arrays never alias into a derived PAP
(FACT, `:104-137`).

### D2. The `sharingEnv` scheme and the JMM — **the answer**

Emission order, FACT (`Codegen.java:806-832` phase 1, `:866-905` phase 2):

1. **Phase 1**, one pass over the whole group *before* anything else: for each
   plan, push `descriptor`, the function `Info`, a fresh `long[nw]`, `Object[nr]`,
   `byte[nw+nr]` and `arityLeft`, call `Pap.sharingEnv`, `astore` into the
   binder's slot. No sibling is read.
2. **Phase 2**, per plan, after its body block is *emitted* (bodies are separate
   `b<label>(Fiber)` methods, not inline code): `aload slot; getfield words;
   ldc i; lload …; lastore` and the same for `refs`/`argReps`.

So the outer method's instruction stream is: allocate *every* PAP, then fill
*every* array. It is straight-line: nothing between the allocations and the
last store can call, enter or escape. A sibling `Thunk` cannot hold a PAP of
this group either — `let()` runs `localThunks` **before** `localFunValues`
(`Codegen.java:503-505`), so a thunk naming a sibling function value fails the
scope check at `:684-687` and the binding is refused loudly. That is the
pre-existing CG-12 behaviour and it is unchanged: **still refused, not
miscompiled** (CONFIRMED-BY-READING).

No code path copies a partially-filled array: `Pap.applyWord/applyRef/Saturated`
all copy, but they can only run after the knot is tied because no execution is
possible in between. After tying, the arrays are never written again
(CONFIRMED-BY-READING: `getfield … lastore/aastore/bastore` appear only in this
one emitter).

**The memory-model answer.** JLS 17.5 freezes a final field at the end of the
constructor and guarantees only the values *reachable through it at that
moment*. Here the array *references* are frozen (correct, as the commit message
says) but every *element* is written **after** the constructor returns, so the
final-field freeze covers none of the payload. The guarantee ADR 0013 §3 states
for the PAP row — "PAP payload | constructor → enter/apply | none after publish
| **final fields** | **safe publication**" — and GOAL-0006-FREEZE §4's "PAP |
**none after construction** | args, reps, arity, fun" are both, as written, no
longer true of this lowering.

Is there a live bug today? No. The happens-before edges that actually carry a
PAP to another thread are (a) ADR 0013 §1 confinement — all RTS mutable state is
confined to the thread running `Dispatcher.run` — and (b) the only real Java
thread the RTS starts, `BoundThread.call` (`BoundThread.java:41,68`), which
uses `Thread.start()`/`join()`, and `Thread.start()` is itself a happens-before
edge covering everything the launcher wrote first. So the payload is visible
correctly *by accident of the current threading model*, not by the mechanism the
ADR names. That is exactly the "casual change of semantics without an ADR" that
INV-RTS-004 forbids, and the accepted ADR is a protected path. **I2-2, HIGH,
blocking.** The cheap repair is a `VarHandle.releaseFence()` (or a `Pap.seal()`
returning `this` after a release fence) emitted once after the last store of the
group, plus an ADR 0013 amendment naming the new edge.

### D3. Shape coverage

- Zero free variables: `nw = nr = 0`, zero-length arrays, phase 2 stores
  nothing. Correct (CONFIRMED-BY-READING). Not tested.
- Word-lane free variables: covered by the fixture (`n :: Int#` is word-lane,
  siblings `f`/`g` are ref-lane), so the mixed case is exercised once.
- Mutual recursion: the fixture's whole point. Self-recursion (the *original*
  CG-1 reproducer) is not committed (I2-6) though the same code path fixes it.
- Nested groups, 3+ members, a function both called directly and escaping: not
  tested. `LocalFunctions` decides known-vs-escaping before this emitter runs,
  so a both-uses function takes the `Pap` path and is covered structurally, not
  by a test.
- Cross-kind thunk↔function recursion: still refused loudly (see D2).
- `Pap.argReps` is filled in free-variable order while `words`/`refs` are
  lane-separated, so `argReps[i]` does not index either array. This is
  **pre-existing** (identical in the parent) and inert: grep finds no reader of
  `Pap.argReps` anywhere in `jvm/`, `scripts/`, `tests/`, `backend/` (I2-15).

### D4. Verification test

FACT (`tests/goal0000/test_cg1_rec_mut_capture.py:44-90`): the test builds
through `scripts/ghc_jvm.py build` at `-O0` and `-O1` and then *runs* the JAR
through `ghcjvm.rts.Main`, which loads classes through `Loader.check` — the real
`ClassFile.of(...).verify(model)` plus the allowlist — with `--jvm -Xverify:all`
on top. It would fail on the parent: `parent-fail.txt` is a verbatim capture
against `fdc0bd70` showing both levels failing with
`fails verification: Bad local variable type in hs/main/RecMutCapture::b1(Fiber)
@41 (reference_check is not assignable from bogus_type)` — the same signature as
the original CG-1 finding in `docs/research/review-2026-09-21/01-compiler-codegen.md`.

**But the test is orphaned.** No Makefile target discovers `tests/goal0000`
(FACT: `grep -rn goal0000 Makefile scripts/ .github` → no hits; `make check`
lists `goal0005-tests … goal0011-tests e2e` and no `goal0000`). `tests/goal0000/`
is a brand-new directory created by `1f63b199`. `make check` and `make ready`
cannot see a CG-1 regression. **I2-1, HIGH, blocking.**

### D5. Oracle discipline — **the answer**

- **Location:** the fixture is at
  `oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/{corpus,expected}/`,
  i.e. **outside** `oracle/0006/{corpus,expected}` (FACT). `oracle/0006/corpus`
  still contains exactly **102** directories (FACT, `ls | wc -l`), matching the
  completion record's claim in `goals/0006-…md:155,177`.
  `scripts/goal0006_expected.py` globs only `oracle/0006/corpus` and compares
  against `oracle/0006/expected` (FACT, `:32-33,50-55`), both untouched by this
  branch, so `--check` is unaffected. The `git diff --name-only 4230ecb0..HEAD`
  list contains no `docs/adr/**`, `goals/**`, `profiles/**`, `schemas/**`,
  `oracle/0005..0011/**` or `state/**` path. INV-TEST-001 and FREEZE §7.1/§8 are
  respected — this is a clean fix of the prior IF-11 defect.
- **Ordering:** `b5520418` (expected outputs) is the direct parent of
  `1f63b199` (lowering). Strictly before. ✓
- **Provenance:** `NOTES.md` records the oracle binary
  `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
  which matches `artifacts/native-ghc/manifest.json`'s `binary_path` **exactly**
  (FACT), the command
  `ghc --make { -O0 | -O1 } -outputdir out -o prog Main.hs && ./prog 3`, and the
  working-tree commit at capture (`fdc0bd70`, before the lowering). The fixture
  ships `Main.hs` (the native harness the command needs) and
  `RecMutCapture.hs` (what the JVM path compiles). **What is missing is a
  machine-checkable transcript**: no capture log, no exit status, no hash of the
  produced binary — the provenance is an assertion in prose (I2-5).
- **Do ARGS and expected differ?** **No, and this is the prior review's
  signature.** FACT, `git ls-tree -r HEAD`:
  `corpus/RecMutCapture/ARGS`, `expected/RecMutCapture-O0.out` and
  `expected/RecMutCapture-O1.out` are all blob `00750edc07d6415dcc07ae0351e9397b0222b7ba`.
- **Does the program discriminate?** **Yes** — unlike the blocked IF-11/12 case.
  Hand-evaluation of `RecMutCapture.hs` with `n = 3`:
  `entry 3 = apply1 f 5#`; `apply1` is `NOINLINE`, so `f 5 → g 4 → f 3 → g 2 →
  f 1 → g 0 → n = 3`. Output `3`. A compilation that returned the apply argument
  would print `5`; one that read the wrong env slot would print `0` (the final
  `x`/`y`) or garbage. At `-O1` GHC may inline/worker-wrapper the pair but the
  result is semantics-preserving, so `3` at both levels is correct. The
  discriminating value is nevertheless numerically equal to `ARGS`, which is
  precisely the artefact that made the previous fixture unreviewable: **you
  cannot tell a real capture from a copied ARGS by inspection**. Make the
  program return, say, `n + 100`, and the coincidence disappears.

---

## E. Evidence hygiene

- `oracle/0000/evidence/2026-09-21-review-1334-repair-in3/parent-fail.txt` still
  contains `warning: Git tree '…-wt-review-1334-repairs' is dirty` at the tip
  (FACT, grep). `5f45716e`'s message says it drops those warnings per
  ORACLE-POLICY §4; it only re-captured the two `fixed-pass.txt` files. I2-8.
- No secrets, tokens, keys, `SSH_AUTH_SOCK` values or environment dumps in any
  committed capture. The IN-2 child-env test never writes an environment to
  evidence; the only hits for credential names are the *variable names* in
  `infra2-if78/NOTES.md:7-8` describing the test. Clean.
- Usernames: paths under `/Users/angerman/…` and `/var/folders/pr/d_p9k5mj…`
  appear in captures, consistent with existing convention.

## F. Scope and metadata

- No goal file, AC-STATUS, accepted ADR, freeze document, threshold, normalizer
  or existing expected output is modified (FACT, path filter above). The only
  documentation added is a new evidence design note.
- Author and committer are `Moritz Angermann <moritz@zw3rk.com>` on all nine
  commits (FACT). No `Co-authored-by`, "generated by", or model/tool attribution
  in any message (FACT, grep over `%B`).
- `MANIFEST.json` and `SHA256SUMS` contain every new file I spot-checked, and
  the recorded SHA-256 matches the working-tree content for
  `scripts/cache_gcroots.py`, `scripts/procgroup.py`,
  `jvm/rts/src/ghcjvm/rts/Pap.java`,
  `tests/goal0000/test_cg1_rec_mut_capture.py` and
  `…/expected/RecMutCapture-O0.out` (FACT).
- The prior review is committed **byte-identical**:
  `sha256(oracle/0000/evidence/2026-09-21-periodic-review-1334/infra-branch-independent-review/REVIEW.md)`
  = `fc92478bd8d4ab40af3a7f3bbe7eefd082e8f9d5f367e642df8b13e0e9067860` =
  `sha256(…/scratchpad/infra-review/INFRA-REVIEW.md)` (FACT).

---

## Findings

### I2-1 — HIGH — the CG-1 regression test runs in no gate

`tests/goal0000/test_cg1_rec_mut_capture.py:1` (new directory);
`Makefile:106` (`check:` prerequisite list).

```make
check: validate source-verify adapter-tests backend-tests foundation-tests \
  corpus-phase-check … jstg2-tests goal0005-tests goal0006-tests goal0007-tests \
  goal0008-tests goal0009-tests goal0010-tests goal0011-tests e2e
```

FACT: `grep -rn goal0000 Makefile scripts/ .github` returns nothing, and
`git log --oneline -- tests/goal0000` shows a single commit, `1f63b199`. The
only suites `make check` / `make ready` discover under `tests/` are `foundation`,
`goal0005`–`goal0011`, `e2e`, `docs`, `provenance`.

**Failure scenario.** A later change to `localFunValues` (for example the
release-fence repair I2-2 asks for, or a refactor that reorders phase 1 and
phase 2) reintroduces the unverifiable class. `make check` and `make ready` both
pass green. The defect is found only by the next human review — the exact
history this branch exists to break.

Confidence: **VERIFIED-BY-EXECUTION** (grep + Makefile read).

Fix: add a `goal0000-tests` target (`$(PYTHON) -m unittest discover -s
tests/goal0000 -v`, with the same frontend/JAR prerequisites as
`goal0006-tests`), add it to `CHECKS` and to `check:`; or move the test into
`tests/e2e/`. Then prove the wiring with a deliberately broken emitter.

### I2-2 — HIGH — PAP payload is now written after construction; ADR 0013 §3 and GOAL-0006-FREEZE §4 say it is not, and neither was amended

`jvm/rts/src/ghcjvm/rts/Pap.java:33-46`;
`jvm/compiler/src/ghcjvm/compiler/Codegen.java:882-905`.

```java
      for (int i = 0; i < refs.size(); i++) {
        cb.aload(p.slot().slot());
        cb.getfield(CD_PAP, "refs", CD_OBJECT_ARR);
        cb.ldc(i);
        cb.aload(envLocals.get(refs.get(i).key()).slot());
        cb.aastore();
      }
```

ADR 0013 §3 (accepted, protected): `| PAP payload | constructor → enter/apply |
none after publish | final fields | safe publication |`.
GOAL-0006-FREEZE §4: `| PAP | none after construction | args, reps, arity, fun |`.
JLS 17.5 freezes a final field at constructor exit and covers only what is
reachable through it *then*; the `aastore`/`lastore`/`bastore` above all happen
after. The commit message's "Keep Pap fields final (ADR 0013 §3)" is true of the
*fields* and not of the *payload*, which is what the ADR row is about.

**Failure scenario.** Today the payload is saved by ADR 0013 §1 confinement plus
the `Thread.start()` edge in `BoundThread.call` — so no observable bug. At Goal
0008/0009, the first carrier thread that receives a PAP through anything weaker
than a release/acquire pair (a plain field, a non-volatile queue slot) may read
`refs[i] == null` for a sibling and NPE inside `Apply`, non-deterministically and
only under load. The ADR that is supposed to prevent exactly this now documents a
mechanism the code does not use.

Confidence: **CONFIRMED-BY-READING** (JLS 17.5 + quoted ADR rows + emitted order).

Fix: emit one `VarHandle.releaseFence()` (wrapped as e.g. `Pap.seal()`) after the
last store of the group, and land an ADR 0013 amendment adding a "PAP payload,
recursive group" row naming the release edge — in a separate, reviewed commit,
since ADRs are protected. Add a litmus in the L1 family with a failing plant.

### I2-3 — MEDIUM — a GC root under a symlinked subdirectory of `.cache` is silently dropped, and the symlink is then deleted

`scripts/cache_gcroots.py:59-61` and `:89-92`.

```python
def _norm_cache_path(path: Path) -> Path:
    """Absolute path under the real tree without following a final symlink."""
    return path.parent.resolve() / path.name
…
        try:
            normalized.relative_to(cache_real)
        except ValueError:
            continue
```

`_norm_cache_path` resolves the **parent**, so a root recorded as
`<repo>/.cache/sub/oracle` where `.cache/sub` is a symlink normalizes to a path
outside `cache_real`; `relative_to` fails and the root is skipped by a silent
`continue`. The walk then finds `.cache/sub`, sees it is not protected, and
unlinks it.

**Failure scenario, VERIFIED-BY-EXECUTION** (scratch probe P2, fake `auto` dir,
temp repo): root registered at `repo/.cache/sub/oracle`, `.cache/sub -> realdir`.
Output: `clean: 0 auto-root target(s) under .cache protected / clean: removed 1
disposable path(s)`, exit 0, `.cache/sub` gone. The `gcroots/auto` link now
dangles and its store path is collectable on the next `nix-collect-garbage`.
No live occurrence on this host today (all 25 real roots sit under real
directories), which is the same "not live until it is" posture the predecessor's
IF-1 had.

Fix: protect if **either** the lexical path (with `..` normalized, no symlink
resolution) **or** the resolved path lies under `.cache`; and when a root's
recorded path is lexically under `.cache` but resolves elsewhere, `REFUSE`
loudly rather than `continue`. Tests: root behind a symlinked subdir survives;
root whose parent symlink escapes the tree → non-zero exit, nothing deleted.

### I2-4 — MEDIUM — no gate evidence for a change that rewrites codegen for every local function value

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:806-832`.

Phase 1 is unconditional: every `localFunValues` plan — recursive or not, in the
102-program Goal 0006 corpus, the Goal 0005/0007–0011 corpora and the e2e suite
— now allocates through `Pap.sharingEnv` and fills the arrays afterwards. The
branch commits one `fixed-pass.txt` for one new test and **no** `make check` or
`make ready` log (FACT: the only evidence files added are `NOTES.md`,
`fixed-pass.txt`, `parent-fail.txt`).

**Failure scenario.** Any regression this lowering causes in the non-recursive
majority of function values is invisible in the branch's evidence. AGENTS
"Definition of done" requires `make check` and `make ready` to pass.

Confidence: **CONFIRMED-BY-READING**.

Fix: run `make check` and `make ready` on the branch tip in a clean worktree and
commit the logs before integration. (I did not run them: out of scope for a
read-only review and explicitly excluded by my brief.)

### I2-5 — MEDIUM — expected outputs are byte-identical to `ARGS`, with no capture transcript

`oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/expected/RecMutCapture-O{0,1}.out`
and `…/corpus/RecMutCapture/ARGS`, all blob `00750edc07d6415dcc07ae0351e9397b0222b7ba`
(FACT, `git ls-tree -r HEAD`).

The previous review blocked IF-11/12 for exactly this signature. The program
here *does* discriminate (D5), so the substance differs — but the artefact is
still indistinguishable from `cp ARGS expected/…`, and the only provenance is
prose in `NOTES.md`.

**Failure scenario.** A future fixture in this style is copied rather than
captured and nothing in the repository can tell.

Confidence: **VERIFIED-BY-EXECUTION** (blob hashes) for the identity;
**CONFIRMED-BY-READING** for the discrimination argument.

Fix: change the program so the expected value cannot equal the argument
(`entry n = … in apply1 f 5# +# 100#`, expected `103`), and commit the capture
transcript (command, exit status, stdout, `sha256` of the oracle binary) beside
the outputs.

### I2-6 — MEDIUM — the original CG-1 reproducer is not preserved

AGENTS rule 4: "Bugs require failing-first regression tests plus adjacent
positive and negative/boundary coverage. **Preserve the original reproducer.**"

The original is in `docs/research/review-2026-09-21/01-compiler-codegen.md`:
`entry n = let go k = case k of { 0# -> n ; _ -> go (k -# 1#) } in apply1 go n`
(self-recursive, single binder, `R3RecFun`). The committed fixture is a
different program (mutual `f`/`g`). Both exercise the same emitter, but the
self-recursive single-binder shape — where the PAP's own slot is read into its
own `refs` array — is not committed anywhere.

Confidence: **CONFIRMED-BY-READING**.

Fix: add `R3RecFun` beside `RecMutCapture` with its own native expected outputs;
add the zero-free-variable and three-member-group boundary cases.

### I2-7 — MEDIUM — `Pap.sharingEnv` is public API that disables the defensive copy, and the class javadoc still promises immutability

`jvm/rts/src/ghcjvm/rts/Pap.java:7` and `:39-46`.

```java
 * <p>Payload is immutable after construction (final fields, safe publication).
…
  public static Pap sharingEnv(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new Pap(info, fun, words, refs, argReps, arityLeft, false);
  }
```

`ghcjvm/rts/Pap` is in `Loader.RTS_ALLOWLIST` (`Loader.java:43`) and the
allowlist is **class-level only** — `allowed()` checks class names, never member
names — so any generated class may call `sharingEnv` and retain the arrays. The
contract that the payload cannot change after construction is now a codegen
convention, enforced nowhere.

**Failure scenario.** A later emitter (or a hand-written RTS caller) keeps the
array and mutates it after the PAP has been applied; `applyWord` snapshots a
different payload than `enter` installs, and the divergence is silent.

Confidence: **CONFIRMED-BY-READING**.

Fix: make `sharingEnv` package-private if generated code can still reach it
(it cannot — generated classes are in `hs/…`), or keep it public but rename to
`unsafeSharingEnv`, correct the class javadoc, and add an RTS unit test
asserting that a `sharingEnv` PAP whose source array is mutated after
construction is a documented, tested behaviour rather than an accident.

### I2-8 — LOW-MEDIUM — `5f45716e` leaves one of the dirty-tree markers it claims to remove

`oracle/0000/evidence/2026-09-21-review-1334-repair-in3/parent-fail.txt:1`

```
warning: Git tree '/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-repairs' is dirty
```

The commit message reads "Drop the Git-tree-dirty warnings that the
cherry-picked captures carried (ORACLE-POLICY §4)"; the diff touches only the two
`fixed-pass.txt` files. FACT: `grep -rln "is dirty"` over the four evidence
directories this branch adds returns exactly this one file.

Confidence: **VERIFIED-BY-EXECUTION**.

Fix: re-capture that parent-fail from a clean worktree, or state in `NOTES.md`
that the parent-fail was necessarily taken with the fix applied to the working
tree and is therefore expected to be dirty.

### I2-9 — LOW-MEDIUM — a paraphrased parent-fail (the IF-8 class) remains committed, unmarked

`oracle/0000/evidence/2026-09-21-review-1334-repair-in2/parent-fail.txt`

```
# Parent at 1cc7c7ea: scripts/run_spike_gates.py uses subprocess.run + os.environ.copy,
…
AssertionError: 'procgroup' not found in parent scripts/run_spike_gates.py
(parent uses os.environ.copy() and subprocess.run(cmd, ...) with no wall timeout)
```

This is hand-annotated: the header is a comment, the failure bodies carry no
`File …, line …` frames (compare `repair-in3/parent-fail.txt`, which does).
`d34b12e9` added a genuine verbatim capture at
`infra2-if78/parent-fail.txt` but did not supersede or annotate this one.

Separately, the new capture's failure is
`AttributeError: module 'rsg' has no attribute 'spike_env'` — it demonstrates
that the *test* is new, not that the old code leaked credentials. A stronger
parent-fail would run the same child probe against a parent-shaped
`os.environ.copy()` env and observe the token arriving.

Confidence: **CONFIRMED-BY-READING**.

### I2-10 — LOW — `procgroup.run`'s `with Popen` exit is an unbounded `wait()`, contradicting the docstring

`scripts/procgroup.py:10-11` and `:69-97`.

```
Post-kill drain is bounded (IN-3): a ``setsid`` grandchild that still holds the
pipe cannot hang the caller forever.
```

After the cleanup branch tolerates `proc.wait(timeout=CLEANUP_TIMEOUT)`
expiring (`:95-97`), control leaves the `with` block and CPython's
`Popen.__exit__` closes the pipes and calls `self.wait()` **with no timeout**.

**Failure scenario.** The direct child survives `SIGKILL` to its process group
(uninterruptible I/O, a `killpg` that raised `ProcessLookupError` because the
group was already gone while the child was reparented, a ptrace stop): the
caller blocks forever with no diagnostic, which is the very condition IN-3
repaired. Low likelihood — the direct child *is* the session leader and is
normally killed.

Confidence: **CONFIRMED-BY-READING** (CPython `subprocess.Popen.__exit__`).

Fix: replace the context manager with explicit `try/finally` that ends in
`proc.wait(timeout=CLEANUP_TIMEOUT)` inside a `try/except TimeoutExpired`, and
raise a distinct `ProcessGroupNotReapedError` when it expires. Test: a child
that installs `SIGKILL`-resistant behaviour is not constructible, so test the
branch by monkey-patching `proc.wait` to raise `TimeoutExpired`.

### I2-11 — LOW — on the timeout path a capture overflow replaces `TimeoutExpired`, losing the timeout signal; `_size` doubles memory in text mode

`scripts/procgroup.py:102-110` and `:44-49`. `_accept` is called *before*
constructing the replacement `TimeoutExpired`, so an oversize drain surfaces as
`CaptureTruncatedError` and the caller cannot tell the command also timed out.
`_size` calls `data.encode(...)` on the whole string purely to measure it,
transiently doubling peak memory for a large capture.

Confidence: **CONFIRMED-BY-READING**. Fix: attach the timeout to the
`CaptureTruncatedError` (or raise `TimeoutExpired` with a truncation flag), and
measure text size with `len(data)` against a character budget.

### I2-12 — LOW — `cache_gcroots` docstring overstates "deletes nothing"; a non-symlink entry under `gcroots/auto` bricks `make clean`

`scripts/cache_gcroots.py:13-14`, `:77-81`.

"any enumeration, resolution, or move error exits non-zero and **deletes
nothing**" is true for discovery errors (protect-all-then-delete) but not for a
removal error — deletions before the failure stand. VERIFIED-BY-EXECUTION
(probe P3): an unwritable subdirectory yields `rc 2` with `REFUSE: cannot remove
…/locked/f`; in that run nothing else had been removed yet only because the
bottom-up walk reached `locked/` first, which is ordering luck, not a property.

`os.readlink` on a non-symlink entry raises and `REFUSE`s the whole run
(`:79-81`). That is the fail-closed behaviour the tests assert, but it means a
single stray regular file under `/nix/var/nix/gcroots/auto` (root-owned, so
unlikely) makes `make clean` permanently unusable with no override.

Fix: say "deletes nothing further"; skip non-symlink `auto` entries with a
printed warning *only* when they cannot name a path under `.cache`, or provide
`--force-unknown-auto-entries`.

### I2-13 — LOW — the 1200 s per-spike timeout is unvalidated

`scripts/run_spike_gates.py:19`. No committed gate log records a per-spike
duration (FACT: `oracle/*/evidence/*/make-ready.log` contains
`spikes: all gates passed (6 ran: …)` and no timing). Fix: have
`run_one` print elapsed seconds per spike so the next `make ready` log sets the
bound empirically, then justify the constant from that measurement.

### I2-14 — LOW — the cache-gcroots suite lacks the symlink-inside, partial-failure and symlinked-subdir cases, and its predecessor-failure is trivial

`tests/foundation/test_cache_gcroots_clean.py`. Five of six tests would fail on
the predecessor only because `scripts/cache_gcroots.py` did not exist. Add the
three cases above (I verified the first passes today by probe; the third is
I2-3 and currently *fails*).

### I2-15 — INFO — `Pap.argReps` ordering is inconsistent with `words`/`refs`, pre-existing and inert

`Codegen.java:872-880`: `reps` is appended in free-variable order while `words`
and `refs` are lane-separated, so `argReps[i]` indexes neither. Identical in the
parent commit, and grep finds **no reader** of `Pap.argReps` anywhere. Not
introduced here; worth a separate ticket before anything starts reading it.

---

## What I checked and did not find

- No `putfield` on a `Pap` from generated code; no `setEnv` on `Pap`; IF-9 and
  IF-10b's write vector are closed.
- No differential or oracle comparison path can see a clipped stream.
- No protected path, ADR, goal, threshold, normalizer or existing expected
  output modified.
- No secrets or environment dumps in evidence; authorship and trailers clean;
  MANIFEST/SHA256SUMS consistent; the prior REVIEW.md byte-identical.
- Cross-kind thunk↔function recursive groups are still refused loudly, not
  miscompiled.
