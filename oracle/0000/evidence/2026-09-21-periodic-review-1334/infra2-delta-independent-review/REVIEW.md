# Independent adversarial review — `agent/grok/review-1334-infra2` delta `5f45716e..092f4299`

> **Amendment by the review's author, 2026-09-21:** one quoted test message in the gate table (the document-arithmetic row) was reworded, because the verbatim quote itself matched the project's stated-sum checker and failed `foundation-tests`. No finding, verdict, or figure changed.

Reviewer context: fresh, read-only. No repository tree was modified (verified
`git status --porcelain` clean in the worktree after every command). No git
mutation, no network, no push, no `make clean`, no `cache_gcroots.py` against a
real tree.

- Worktree: `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-review-1334-infra2`
- HEAD: `092f42999b572ce9d103db0e6a59c18019273cd3` (FACT, `git rev-parse`)
- `5f45716e` is an ancestor of HEAD (FACT, `git merge-base --is-ancestor`) —
  **history was not rewritten**.
- Delta: 7 commits, 25 paths (2 of them `MANIFEST.json` / `SHA256SUMS`).

---

## VERDICT

### Branch: **DO-NOT-INTEGRATE**

Three blocking defects, all of which the project's own gates already flag and
two of which the coordinator's stated gate causes did not name.

| # | Blocking reason |
|---|---|
| B1 | **All seven delta commits carry `Co-authored-by: Cursor <cursoragent@cursor.com>`** — AGENTS.md rule 12 ("No LLM authorship attribution"). Two independent gates fail on it (`foundation-tests`, `native-ghc-recipe`). (I3-1) |
| B2 | The new `docs/adr/0013-amendment-proposal-…md` is an unregistered normative document → `foundation-tests::test_the_frozen_set_IS_the_derived_set` FAIL. (I3-2) |
| B3 | `39d06916` changes `jvm/compiler/.../Codegen.java` with no `Goal-0005-Category:` trailer (as does pre-delta `1f63b199`) → `goal0005-tests::test_order` FAIL. (I3-3) |

### Per commit

| Commit | Subject | Verdict |
|---|---|---|
| `70861fbb` | Record infra2 review; refresh CG-1 fixtures (I2-5/I2-6) | **INTEGRATE-WITH-FOLLOW-UPS** — substance is correct and independently re-derived; blocked only by B1. Follow-ups I3-6. |
| `39d06916` | CG-1: seal recursive Pap groups; rename `unsafeSharingEnv` (I2-2/I2-7) | **DO-NOT-INTEGRATE** — B1, B2, B3. Follow-ups I3-4, I3-5, I3-9, I3-10. |
| `d259a4c2` | Wire `goal0000-tests` into `check` and `CHECKS` (I2-1) | **INTEGRATE-WITH-FOLLOW-UPS** — correct and gate-proven; blocked only by B1. |
| `2a5d28ce` | IN-1: refuse escaping symlinked `.cache` subdirs (I2-3) | **INTEGRATE-WITH-FOLLOW-UPS** — correct, fail-closed, tests pass locally; blocked only by B1. Follow-up I3-12. |
| `9a7ecb6c` | Bound procgroup reap; truncation-on-timeout; spike elapsed (I2-10/11/13) | **INTEGRATE-WITH-FOLLOW-UPS** — blocked by B1. Follow-ups I3-7 (real, silent weakening of IF-4), I3-11, I3-13. |
| `9222ca2d` | Re-capture IN-2/IN-3 parent-fail evidence (I2-8/I2-9) | **INTEGRATE-WITH-FOLLOW-UPS** — closed; blocked only by B1. |
| `092f4299` | Regenerate `MANIFEST.json` / `SHA256SUMS` | **INTEGRATE-WITH-FOLLOW-UPS** — `validate` and `source-verify` both PASS; blocked only by B1. |

**The repeat pattern the caller asked me to hunt for is present.** This round
existed largely to fix I2-1 ("a regression test that runs in no gate"). It
added `jvm/rts/test/ghcjvm/rts/PapUnsafeSharingEnvTest.java`, which `make jvm`
**compiles but no gate ever executes** (I3-5) — the same defect class, in the
commit that closed the original. Separately, the round's own repair to the
capture-integrity cap silently converted a byte budget into a character budget
while leaving the constant, docstring and error message saying "bytes" (I3-7).

### Legitimate repair route for B1/B3

Do **not** rewrite `master`. Recreate the branch on a **new** name (e.g.
`agent/grok/review-1334-infra3`) by cherry-picking the nine branch commits with
corrected messages: strip every `Co-authored-by: Cursor …` trailer, and add
`Goal-0005-Category: none` to `1f63b199` and `39d06916` (see I3-3 for the exact
rule and legal values). Register the amendment-proposal ADR in `NORMATIVE_DOCS`
with its digest (B2) in the commit that adds it. Retain the current branch ref
as an attempt record.

---

## I2 closure table

| ID | Prior finding | Status | Evidence |
|---|---|---|---|
| I2-1 | CG-1 test in no gate | **CLOSED** | `Makefile:4,98-106` — `goal0000-tests` in `.PHONY`, in `CHECKS`, and a prerequisite of `check`. Gate log: `goal0000-tests PASS`. No `skip*` in the suite; it asserts `hs.is_file()`, `build.returncode == 0`, jar existence and stdout equality, so a missing frontend/JVM ERRORs rather than reporting green. Depends only on `.build/` products that its own recipe builds. |
| I2-2 | Post-ctor element stores outside JLS 17.5 freeze; docs unamended | **PARTIALLY CLOSED** | `Pap.seal()` = `VarHandle.releaseFence()`, emitted once after the **last** store of the whole group (see Q1 below). Accepted `docs/adr/0013-inv-rts-004-…md` and `docs/testing/GOAL-0006-FREEZE.md` are **byte-identical to master** (FACT: `git diff master -- docs/adr docs/testing` reports only the new proposal file). The PROPOSAL was written as asked. **Open**: the accepted ADR §3 / FREEZE §4 text remains untrue as written (operator decision), and there is no acquire counterpart (I3-9). Test is unsound (I3-4). |
| I2-3 | GC root behind a symlinked `.cache` subdir silently dropped, link deleted, exit 0 | **CLOSED** | `scripts/cache_gcroots.py:127-132` raises `SystemExit("REFUSE: …")` **before** any deletion (`clean` calls `protected_targets` at line 177, the walk starts at 185). `main()` returns 2 for a string exit code. Internal (non-escaping) symlink subdirs keep their roots via the lexical+resolved dual protection. I ran the suite: 8/8 pass (temp dirs only, `--auto-dir` override; the script never touches `/nix/var/nix/gcroots`). No new symlink-following delete: the walk uses `followlinks=False` and re-classifies dir-symlinks as leaf links (lines 185-192). |
| I2-4 | No gate evidence | **CLOSED** | `make check-report` at this tip ran the suite: `goal0000-tests PASS`. |
| I2-5 | Expected outputs byte-identical to ARGS, no transcript | **CLOSED** | `git ls-tree -r HEAD`: `ARGS` = `00750edc` for both fixtures; expected = `2bd5a0a9` ("22") and `8f92bfdd` ("35"). Distinct blobs. `CAPTURE-TRANSCRIPT.md` records command, `make_exit: 0`, `run_exit: 0`, stdout, and `oracle_binary` + `oracle_binary_sha256` = `4239868a…cb483`, which **matches `artifacts/native-ghc/manifest.json` `binary_path` and `binary_sha256` exactly** (FACT). The test now asserts `exp.strip() != args`. |
| I2-6 | Original R3RecFun reproducer not preserved | **CLOSED** | `docs/research/review-2026-09-21/repro/R3RecFun.hs` is present and unchanged; the corpus copy is a cited, scaled derivative (`apply1 go n *# 11# +# 2#`) now exercised at `-O0` and `-O1` by the gated suite. |
| I2-7 | `Pap.sharingEnv` public, no clone, Javadoc wrong | **PARTIALLY CLOSED** | Renamed to `unsafeSharingEnv`; class Javadoc (`Pap.java:9-18`) is now accurate and explicitly says that path does *not* get JLS 17.5 freeze. Still public and still reachable (see I3-10 for the honest threat comparison — the marginal exposure is aliasing, not a new capability). New `PapUnsafeSharingEnvTest.java` documents the behaviour but **is never run** (I3-5). |
| I2-8 | `5f45716e` leaves a dirty-tree marker | **CLOSED** | `9222ca2d` removes `warning: Git tree '…-wt-review-1334-repairs' is dirty` from `repair-in3/parent-fail.txt`. `grep -rn -i dirty` over the 2026-09-21 evidence trees now hits only the committed `REVIEW.md` bodies quoting the finding. |
| I2-9 | Paraphrased parent-fail committed unmarked | **CLOSED** | `repair-in2/parent-fail.txt` replaced with a verbatim capture (`AttributeError: module 'rsg' has no attribute 'spike_env'`, `TypeError: run_one() got an unexpected keyword argument 'timeout'`). The explanatory header was dropped, which matches the house convention — the other four `parent-fail.txt` files are headerless too. |
| I2-10 | Unbounded `wait()` in `Popen.__exit__` | **CLOSED** | `with subprocess.Popen(` replaced by explicit `try/finally` with `_bounded_wait` (`CLEANUP_TIMEOUT`) and `ProcessGroupNotReapedError`. Test coverage is weak (I3-11). |
| I2-11 | Timeout signal lost on capture overflow; `_size` doubles memory | **CLOSED (overflow) / REGRESSED (`_size`)** | `CaptureTruncatedError.timed_out` added and set on the timeout path. `_size` no longer encodes — but it now returns **characters** while everything around it still says bytes: **I3-7**. |
| I2-12 | Docstring overstates "deletes nothing"; non-symlink auto entry bricks clean | **PARTIALLY CLOSED** | Docstring softened to "deletes nothing further" (`cache_gcroots.py:19-20`). The behaviour is unchanged: `os.readlink` on a non-symlink still raises → `REFUSE` → `make clean` still bricks. Documentation was moved to match the defect rather than the defect fixed; acceptable at LOW, still open. |
| I2-13 | 1200 s per-spike timeout unvalidated | **PARTIALLY CLOSED** | `run_spike_gates.py` now prints `elapsed=…s` on pass, on non-zero exit and on exception, so the budget becomes measurable. The timeout value itself is still unvalidated (that was the finding); a follow-up must actually record the observed elapsed distribution before the number is defensible. |
| I2-14 | Cache-gcroots suite lacks symlink-inside / partial-failure / symlinked-subdir cases | **MOSTLY CLOSED** | Two new cases added: `test_root_behind_escaping_symlinked_subdir_refuses` (also asserts nothing was deleted — the partial-failure arm) and `test_root_behind_internal_symlinked_subdir_survives`. The "predecessor-failure is trivial" sub-point is not addressed. |
| I2-15 | `Pap.argReps` ordering inconsistent (INFO) | **NOT ADDRESSED** | Pre-existing and inert; `Pap.java:92-97` unchanged in ordering. Correctly left alone. |

---

## Q1 — the seal: what it is, where it lands, and the honest threat comparison

**FACT.** `jvm/rts/src/ghcjvm/rts/Pap.java:68-70`:

```java
  public static void seal() {
    VarHandle.releaseFence();
  }
```

It is `releaseFence()`, not `fullFence()`.

**FACT — placement.** `jvm/compiler/src/ghcjvm/compiler/Codegen.java:905-908`, in
`localFunValues(LetE, Method)`:

```java
    // I2-2: JLS 17.5 does not freeze post-ctor element stores; one release
    // fence after the last store of the group (ADR 0013 amendment proposal).
    m.cb.invokestatic(CD_PAP, "seal", MT_PAP_SEAL);
  }
```

It sits **after** the `for (FunPlan p : plans)` loop that emits Phase-2 element
stores — i.e. exactly once, after the last store of the **whole group**, not
per Pap and not before a later sibling store. `localFunValues` returns early at
line 780 when `funs.isEmpty()`, so no fence is emitted for an empty group.

**FACT — escape before seal is not reachable.** Phase 1 (lines 808-833)
constructs every `Pap` and `astore`s it into a local slot. Phase 2 (lines
871-904) is straight-line `aload / getfield / ldc / lload|aload / lastore |
aastore | bastore` with **no call instruction between the first store and the
seal**. The block bodies are `spec.body = cb -> …` lambdas emitted into
separate methods, not inline, so no call-out occurs in the store window. A
runtime exception between stores is not realistically reachable either: the
slot was just `astore`d (non-null), the index is a compile-time constant below
the array length, and `refs` is `Object[]` so `ArrayStoreException` cannot
arise. The group escapes only through the subsequent body code, which is
emitted after the seal.

**INFERENCE — the fence alone is not safe publication.** A release fence
orders prior stores against subsequent stores; it becomes a
*synchronizes-with* edge only when the reader performs a matching acquire (or
the reference is published through a volatile/final-freeze edge). There is no
`acquireFence` anywhere in the RTS. What actually publishes the group today is
ADR 0013 §1 confinement plus the `Thread.start`/`join` edge in
`BoundThread.call` — exactly as the proposal document states. The proposal's
wording is appropriately hedged ("Does not restore JLS 17.5 freeze of
elements; names the release edge codegen must emit") and the `seal` Javadoc
says "visible to a carrier that subsequently synchronizes-with this fence",
which is technically correct. See I3-9.

**FACT — ADR/freeze hygiene.** `git diff master -- docs/adr docs/testing`
returns exactly one added file, the PROPOSAL. The accepted ADR 0013 body and
`GOAL-0006-FREEZE.md` are byte-identical to master. The reviewer's instruction
was honoured.

**Javadoc accuracy.** Accurate. `Pap.java:9-18` no longer claims blanket
immutability, distinguishes the cloning constructor from the sharing path, and
names the obligation. `Pap.java:48-57` states the caller contract and notes the
Loader allowlist is class-granular.

**Reachability / threat comparison (honest version, not a reflexive finding).**
`Loader.RTS_ALLOWLIST` (`Loader.java:36-56`) contains `"ghcjvm/rts/Pap"` — a
**whole class**, so the rename changes reachability by zero: generated code in
its own package can call `unsafeSharingEnv` and `seal` exactly as before. But
the marginal exposure is small, because `Pap.words`, `Pap.refs` and
`Pap.argReps` are **`public final` array fields** (`Pap.java:36-40`). Any
generated or RTS code holding a `Pap` could already do `getfield words; lastore`
on a live PAP at any time, cloning constructor or not. `unsafeSharingEnv`
therefore adds *aliasing* (the constructor's caller retains a second reference)
but not a new capability class. Buggy codegen is the realistic threat, not a
hostile classfile — the Loader is fed only this compiler's own output. The
correct structural fix is encapsulation (private arrays + accessors), which is
out of scope for this branch. I record this as LOW (I3-10), not as a blocker.

**Is there a bytecode test, and would it catch a regression? No — see I3-4.**

---

## Q3 — fixture ordering and INV-TEST-001/003

**FACT.** The expected outputs were changed in `70861fbb`, which is **after**
the lowering commit `1f63b199` in branch history. `CAPTURE-TRANSCRIPT.md`
records `tip_at_capture_start: 5f45716e…`, also after the lowering.

**Assessment: not a violation.** Reasons, in order of strength:

1. The implementation played no part. The capture ran the **native oracle GHC
   only** (`ghc --make -O0|-O1 … Main.hs && ./prog $(cat ARGS)`); the JVM
   backend was never invoked.
2. I re-derived both values by hand, independent of the transcript:
   - `RecMutCapture`: `apply1 f 5#` → `f 5 → g 4 → f 3 → g 2 → f 1 → g 0 → n`
     = 3 (ARGS). Then `3 *# 7# +# 1#` = **22**. ✔
   - `R3RecFun`: `apply1 go n` with n=3 → `go 3 → go 2 → go 1 → go 0 → n` = 3.
     Then `3 *# 11# +# 2#` = **35**. ✔
3. The `.hs` sources changed in the same commit (deliberate scaling), so the
   expected values *had* to change; this is a new fixture, not a re-fit of an
   old one.
4. INV-TEST-003 forbids weakening **after observing a failure**. This change
   strengthens the test (expected no longer equals ARGS, and the suite now
   asserts that inequality). INV-TEST-001 protects `oracle/0006` and frozen
   expected results; `NOTES.md` and the prior review both record that this
   fixture lives outside `oracle/0006` precisely to avoid that.
5. Provenance honesty improved: the old `NOTES.md` heading "Provenance (native
   capture precedes lowering)" was **removed** rather than left standing as a
   now-false claim.

**What a capture bug would have printed.** For `RecMutCapture` the
discriminating wrong answer is the apply argument instead of the capture:
`5 *# 7# +# 1#` = **36**. A null/stale env slot would instead surface as the
original CG-1 failure mode — a `VerifyError` (`Bad local variable type … @41
(reference_check is not assignable from bogus_type)`, verbatim in
`parent-fail.txt`), not a wrong number.

**One weakness worth recording (LOW, folded into I3-6).** In `R3RecFun` the
apply argument *is* `n` (`apply1 go n`), so `35` does not discriminate
"captured `n`" from "apply argument" — it only discriminates output from ARGS
text. Only `RecMutCapture` carries the capture-vs-argument discrimination.
That is acceptable because `R3RecFun`'s job is the original crash reproducer,
but it should be stated in `NOTES.md` rather than implied.

**Original reproducer preserved and exercised?** Preserved: yes
(`docs/research/review-2026-09-21/repro/R3RecFun.hs`, unchanged). Exercised:
the *scaled* derivative is, at `-O0` and `-O1`, in a gated suite. The exact
original expression `in apply1 go n` is exercised by nothing. Acceptable.

---

## New findings

### I3-1 — **BLOCKING / HIGH** — every delta commit carries a forbidden LLM attribution trailer

**File:** all seven commits `70861fbb`, `39d06916`, `d259a4c2`, `2a5d28ce`,
`9a7ecb6c`, `9222ca2d`, `092f4299`.

```
Author: Moritz Angermann <moritz@zw3rk.com>
    CG-1: seal recursive Pap groups; rename unsafeSharingEnv (I2-2/I2-7).
    …
    Co-authored-by: Cursor <cursoragent@cursor.com>
```

**FACT.** `git log --format='%H %an <%ae> | %(trailers:only,unfold)' 5f45716e..HEAD`
shows the trailer on all seven. The nine **pre-delta** branch commits do not
have it. The author line is correct everywhere (`Moritz Angermann
<moritz@zw3rk.com>`); the trailer is the sole metadata defect.

**Rule violated.** AGENTS.md §"Non-negotiable project rules" 12: "Do not add
`Co-authored-by`, 'generated by,' or similar metadata. The author is exactly
`Moritz Angermann <moritz@zw3rk.com>`."

**Failure scenario.** Integrating this branch puts a forbidden trailer into
`master`'s canonical history, at which point rule 12's standing local-history
correction authorization is the only remedy and it must be applied to `master`
— the outcome the rule exists to prevent.

**Two independent gates already fail on it** (both missing from the
coordinator's stated causes):
- `foundation-tests::test_manifest.ManifestContractTests.test_canonical_history_since_review_146_has_no_forbidden_attribution`
  — `"Co-authored-by: Cursor <cursoragent@cursor.com>" unexpectedly found … forbidden trailer in 092f4299…`
- `native-ghc-recipe::tests.provenance.test_review_346_window_reassessment_050000Z.Review346WindowReassessmentTests.test_independent_git_attribution_scan_clean`
  — `'co-authored' unexpectedly found in …` (the scan lists all seven bodies).

**Confidence:** certain.

**Fix.** Recreate the branch under a new name by cherry-pick with the trailer
stripped from all seven messages (fold in the I3-3 trailer addition at the same
time). Never rewrite `master`. Do not push.

**Tests.** Both gates above already cover it; re-run `foundation-tests` and
`native-ghc-recipe` on the new branch.

---

### I3-2 — **BLOCKING / HIGH** — the new ADR amendment proposal is an unregistered normative document

**File:** `docs/adr/0013-amendment-proposal-pap-recursive-group-release-fence.md`
(added by `39d06916`), against
`tests/foundation/test_normative_documents_frozen.py:387`.

```
AssertionError: Items in the first set but not the second:
'docs/adr/0013-amendment-proposal-pap-recursive-group-release-fence.md' :
a normative document is not frozen; add it to NORMATIVE_DOCS with its digest,
or it can be rewritten with the gate green
```

**FACT.** This test **passes on `master`** — I ran
`python3 -m unittest tests.foundation.test_normative_documents_frozen` in
`/Users/angerman/Projects/zw3rk/jvm-ghc` at `4230ecb0`: it is not among the
failures. The failure is therefore branch-caused, i.e. it is **REAL** and would
also fail after integration.

**Failure scenario.** The document that records the *only* written rationale
for a JMM-relevant lowering change can be silently rewritten with the gate
green — precisely the class of hole the derived/frozen-set test exists to
close.

**Confidence:** certain.

**Fix.** Add the path and its digest to `NORMATIVE_DOCS`, in the same commit
that adds the document.

**Tests.** `foundation-tests::test_the_frozen_set_IS_the_derived_set` covers it.

---

### I3-3 — **BLOCKING / HIGH** — Codegen.java changed without the required `Goal-0005-Category:` trailer

**File:** commits `39d06916` (delta) and `1f63b199` (pre-delta), against
`tests/goal0005/test_order.py:101`.

**The exact rule** (`tests/goal0005/test_order.py:31-37, 76-107`, freeze §7.4).
For every commit after the one that added `docs/testing/GOAL-0005-FREEZE.md`:

```python
LOWERING = ("jvm/", "frontend/", "jstg2/", "scripts/ghc_jvm.py",
            "scripts/goal0005_classify.py", "scripts/goal0005_audit.py")
TRAILER  = re.compile(r"^Goal-0005-Category:\s*(.+)$", re.M)
ID       = re.compile(r"\b[PN]\d{2}\b")
```

If a commit touches any path with a `LOWERING` prefix it **must** carry at
least one `Goal-0005-Category:` trailer. Legal values: one or more `P\d\d` /
`N\d\d` ids **that already exist at that commit** (a program's adding commit
must be an ancestor), or the literal `none` (freeze §7.4 declares a `none`
trailer on a lowering change "visible only to review").

**Violating branch commits — exactly two** (FACT, I enumerated every branch
commit's `LOWERING`-prefixed paths):

```
1f63b199: changes jvm/compiler/src/ghcjvm/compiler/Codegen.java without a Goal-0005-Category trailer
39d06916: changes jvm/compiler/src/ghcjvm/compiler/Codegen.java without a Goal-0005-Category trailer
```

`39d06916` touches three lowering paths (`Codegen.java`, `Pap.java`,
`PapUnsafeSharingEnvTest.java`); `1f63b199` touches two. No other branch commit
touches a lowering path. Older branch commits (`5aa28474`, `9c397b4a`,
`912bb5c9`) do carry `Goal-0005-Category: none`, so the convention was known
and dropped.

**REAL, not environmental** — this is computed from git history alone and will
fail identically after integration.

**Confidence:** certain.

**Fix.** On the new branch, give both commits `Goal-0005-Category: none` (these
are a codegen change with no oracle-0005 program id, and `none` is the legal
value for exactly that case). Cherry-pick onto a new branch name; never rewrite
`master`.

---

### I3-4 — **MEDIUM** — the bytecode order assertion cannot detect a mis-placed fence

**File:** `tests/goal0000/test_cg1_rec_mut_capture.py:118-136`.

```python
                        seal_at = disasm.find("Pap.seal")
                        store_idxs = [
                            i
                            for i in (
                                disasm.find("aastore"),
                                disasm.find("lastore"),
                                disasm.find("bastore"),
                            )
                            if i >= 0
                        ]
                        self.assertTrue(store_idxs, "expected env element stores")
                        self.assertGreater(
                            seal_at,
                            min(store_idxs),
                            "Pap.seal must follow env element stores",
                        )
```

**Why it is unsound.** `str.find` returns the **first** occurrence, and
`min(store_idxs)` is therefore the **earliest** array store anywhere in the
concatenated `javap -c -p` listing of the whole jar. The assertion only
establishes "some store precedes the first seal". The JMM requirement is that
the fence follow the **last** store of the group.

**Empirical demonstration** (I built `R3RecFun` at `-O0` from this tip inside
`nix develop` and measured the real offsets; `program.jar` contains exactly one
class, `hs.main.R3RecFun`):

```
first aastore 2440   first lastore 2214   first bastore 2679
first Pap.seal 2993   (occurrences of Pap.seal: 1)
```

The correct code gives `2993 > 2214`. Now suppose a regression emitted the
fence per-Pap, or between the word-lane and ref-lane store loops — the exact
mistake the prior review warned about ("not per Pap, not before a later sibling
store"). `Pap.seal` would land at roughly offset 2300, between `lastore`
(2214) and `aastore` (2440). `min(store_idxs)` is still 2214, so
`assertGreater(2300, 2214)` **passes** and the defect ships. The check also
spans every method of the class, so a seal in any later method satisfies a
store in any earlier one.

Dropping the seal entirely *is* caught, by the preceding
`assertIn("Method ghcjvm/rts/Pap.seal", disasm)`. Moving it is not.

**Confidence:** high (offsets measured; the `find`/`min` semantics are
unambiguous).

**Fix.** Parse the `javap` output per method: locate the method containing
`invokestatic … Pap.unsafeSharingEnv`, extract its instruction list, and assert
(a) exactly one `Pap.seal` in that method, (b) its bytecode offset is **greater
than the maximum** offset of any `aastore`/`lastore`/`bastore` in that method,
and (c) no `Pap.seal` precedes any such store. A negative test that mutates the
listing (fence moved before the last store) and asserts the checker rejects it
would make the checker itself falsifiable.

---

### I3-5 — **MEDIUM** — the new Java test is compiled but no gate runs it (a repeat of I2-1)

**File:** `jvm/rts/test/ghcjvm/rts/PapUnsafeSharingEnvTest.java` (added by
`39d06916`).

```java
  public static void main(String[] args) {
    …
    Pap p = Pap.unsafeSharingEnv(Pap.descriptor("t/pap"), fun, words, refs, reps, 1);
    …
    words[0] = 42L;
    if (p.words[0] != 42L) {
      throw new AssertionError("unsafeSharingEnv must share the array (no clone)");
    }
```

**FACT.** `Makefile:159` compiles it:

```make
	@javac --release 25 -Xlint:all -Werror -cp .build/jvm/rts -d .build/jvm/rts-test $$(find jvm/rts/test -name '*.java' | LC_ALL=C sort)
```

and nothing else mentions it. `grep -rn PapUnsafeSharingEnv .` outside its own
file hits only `MANIFEST.json` and `SHA256SUMS`. For contrast, the sibling
`jvm/rts/test` class `LiveExtentScan` **is** driven from a gate —
`tests/goal0005/test_live_extent_scan.py:57` runs
`java … ghcjvm.rts.LiveExtentScan`. No equivalent runner exists here.

I ran it manually inside `nix develop`
(`java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.PapUnsafeSharingEnvTest`)
→ `ok PapUnsafeSharingEnvTest`. So it is *correct*, just *dead*.

**Failure scenario.** If a later change restores the defensive clone on the
sharing path (or removes the path), the assertions that exist to detect that
never execute; the gate stays green. This is the identical defect class to
I2-1, introduced by the commit that closed I2-1's sibling findings.

**Confidence:** certain.

**Fix.** Add a `tests/goal0006/` (or `tests/goal0000/`) Python case that
subprocesses `java -cp .build/jvm/rts:.build/jvm/rts-test
ghcjvm.rts.PapUnsafeSharingEnvTest`, asserts exit 0 and the `ok …` line,
modelled on `tests/goal0005/test_live_extent_scan.py`.

**Tests.** The new runner is the test. Prove it by temporarily inverting an
assertion in the Java file and confirming the gate goes red.

---

### I3-6 — **MEDIUM** — the CG-1 failing-first evidence is stale: it describes a test and a fixture that no longer exist

**Files:** `oracle/0000/evidence/2026-09-21-review-1334-infra2-cg1/parent-fail.txt`
and `…/fixed-pass.txt`. Both were last written by `1f63b199` (FACT,
`git log -1 --`) and were not refreshed by `70861fbb` or `39d06916`.

```
test_builds_verifies_and_matches_native (__main__.RecursiveEscapingFun) ...
FAIL: test_builds_verifies_and_matches_native (__main__.RecursiveEscapingFun) (level='-O0')
  File ".../tests/goal0000/test_cg1_rec_mut_capture.py", line 66, in test_builds_verifies_and_matches_native
```

**FACT.** That test name no longer exists — `39d06916` renamed it to
`test_builds_verifies_matches_native_and_emits_seal`. The captures were taken
with `python <file>` (`__main__`), not through the gate. The fixture they
exercised expected `3`; the committed expectation is now `22`. There is **no**
parent-fail/fixed-pass evidence anywhere for the seal emission, for the
`R3RecFun` fixture, or for the new expected values.

**Rule.** AGENTS.md non-negotiable 4: "Bugs require failing-first regression
tests plus adjacent positive and negative/boundary coverage. Preserve the
original reproducer." The preserved reproducer is fine (I2-6 closed); the
*evidence pair* now certifies a different artifact than the one in the tree.

**Mitigating FACT.** The stale `parent-fail.txt` does contain a genuine capture
of the original CG-1 defect (`fails verification: Bad local variable type in
hs/main/RecMutCapture::b1(Fiber) @41 (reference_check is not assignable from
bogus_type)`), so the historical claim is not fabricated — only outdated.

**Confidence:** certain (the facts), high (the severity call).

**Fix.** Re-capture both files at the current tip through
`make goal0000-tests`, with the parent (`1f63b199^` for the lowering,
`39d06916^` for the seal) restored for the parent-fail arm. State in
`NOTES.md` which parent sha each capture came from, and note the `R3RecFun`
discrimination limitation identified in Q3.

---

### I3-7 — **MEDIUM** — `procgroup` silently changed the IF-4 capture cap from bytes to characters

**File:** `scripts/procgroup.py:68-73` (changed by `9a7ecb6c`).

```python
def _size(data) -> int:
    if data is None:
        return 0
    if isinstance(data, bytes):
        return len(data)
    # Character budget for text mode (I2-11): avoid encoding the whole string.
    return len(data)
```

Everything around it still says bytes — the constant
(`MAX_CAPTURE_BYTES = 16 * 1024 * 1024`, line 34), the module docstring
("output larger than `MAX_CAPTURE_BYTES`", "the **byte** cap is an integrity
check"), and the error message itself (`procgroup.py:57-59`):

```python
        super().__init__(
            f"procgroup capture truncated: {stream} has {size} bytes "
            f"(limit {limit}){extra}; refusing silent clip"
```

**Failure scenario.** In text mode a stream of, say, 40 MB of multi-byte UTF-8
that decodes to 14 Mi characters now passes the cap silently; before this
commit it raised `CaptureTruncatedError`. IF-4 exists so that truncated streams
cannot compare equal in a differential — the cap was weakened by roughly the
average bytes-per-character factor, for non-ASCII output, with no statement
that this was intended. When it *does* fire, the message reports a character
count labelled "bytes", which INV-TEST-002 (facts labelled distinctly) argues
against in a diagnostic that ends up in evidence files.

The prior finding (I2-11) was about **memory** (`.encode()` doubling the
buffer), not about the unit. That concern is real; the chosen remedy changed
the semantics as a side effect.

**No test covers it.** `tests/foundation/test_procgroup.py::CaptureMustNotSilentlyTruncate`
monkeypatches `MAX_CAPTURE_BYTES` and uses ASCII only, so byte-vs-character is
invisible to the suite.

**Confidence:** high.

**Fix.** Either (a) keep byte semantics without a full encode — e.g. cap on
`len(data)` first as a cheap lower bound and only encode when
`len(data) * 4 > limit` — or (b) rename to `MAX_CAPTURE_UNITS`, say
"characters in text mode, bytes in binary mode" in the docstring, and fix the
message to name the unit it actually measured.

**Tests.** Add a case that feeds a multi-byte string whose character count is
under the cap but whose UTF-8 byte length is over it, and assert the intended
behaviour explicitly.

---

### I3-8 — **MEDIUM** — the committed `goal0000-tests` gate duration is not reproducible

**File:** `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/infra2-check-report-092f4299-logs/goal0000-tests.log`.

```
test_makefile_discovers_goal0000 … ok
test_builds_verifies_matches_native_and_emits_seal … ok
Ran 2 tests in 3.501s
OK
```

**Measurements I took on this machine, at this tip, inside `nix develop`:**

| Run | Wall | User CPU |
|---|---|---|
| `python -m unittest discover -s tests/goal0000 -v` (cold) | **43.803 s** | 11.6 s |
| same, immediately repeated (warm) | **24.481 s** | 10.8 s |

Per-phase, for one fixture at one level (instrumented in the scratch dir, not
in the repo): `build 11.1 s`, `javap 1.65 s`, `run 1.64 s`. The suite performs
**four** such cycles.

The `run` step alone therefore costs ≥ 4 × 1.64 s = 6.6 s — already about twice
the 3.501 s the log reports for the entire suite. The reported figure is also
below the ~10.8 s of **user CPU** the work consumes, which a serial suite
cannot fit into 3.5 s of wall time.

**FACT:** the test itself is sound — it passes when I run it (`OK`, both cases)
and it really does build, disassemble and execute all four fixture×level
combinations. **HYPOTHESIS (cause, unresolved):** I cannot account for the
discrepancy. I considered and could not confirm warm-cache effects (my warm
rerun was still 7× the logged figure), a build cache in `ghc_jvm.py`, or a
stale log (the file's mtime, 18:44, falls inside the 18:39–19:01 report
window, and it names the post-`39d06916` test name). I state the contradiction
and retract nothing, but I do not assert an explanation.

**Why it matters.** `goal0000-tests PASS` in this report is the *sole* gate
evidence closing I2-4. An evidence figure that cannot be reproduced on the same
machine undermines the artifact even though the underlying claim is true.

**Confidence:** high on the measurements, none on the cause.

**Fix.** Re-run `make goal0000-tests` under `time`, capture wall clock
alongside unittest's own figure, and record both in the gate log. If the gap
persists, investigate before treating any check-report duration as evidence.

---

### I3-9 — **LOW** — a release fence with no acquire counterpart; the accepted ADR text is still untrue

`Pap.seal()` is `VarHandle.releaseFence()` and nothing in the RTS performs a
matching `acquireFence` or reads the PAP through a volatile/final-freeze edge.
Per the JMM a release fence plus an ordinary reference publication is not by
itself a *synchronizes-with* edge; the group is safely published today only
because of ADR 0013 §1 confinement plus the `Thread.start`/`join` edge, exactly
as the proposal states. Meanwhile accepted ADR 0013 §3 (PAP payload row) and
`GOAL-0006-FREEZE` §4 still read "none after construction" / "final fields,
safe publication", which is false for this path.

This is **correctly escalated, not closed**: the prior review explicitly asked
for a PROPOSAL rather than an edit of the accepted ADR, and that is what was
delivered. It requires an operator decision (INV-RTS-004: do not casually
strengthen or weaken semantics without an ADR).

**Fix.** Operator decision on the proposal. If accepted, the amendment should
also name the **reader-side** obligation (acquire fence, or a documented
publication edge) rather than only the writer-side release, and add a JMM
litmus test under the existing concurrency-litmus category.

---

### I3-10 — **LOW** — `unsafeSharingEnv` remains fully reachable; the rename is documentation, not containment

See the threat comparison under Q1. `Loader.RTS_ALLOWLIST` is class-granular
(`"ghcjvm/rts/Pap"`), so nothing about reachability changed. The honest
mitigation is that `Pap.words` / `refs` / `argReps` are already `public final`
arrays, so element mutation of a live PAP was reachable before this commit too
— the new method adds aliasing, not a new capability. I record this so the
project does not later mistake the rename for containment.

**Fix (optional, out of scope here).** Make the three arrays private with
accessors, or split the sharing path into a package-private factory plus an
allowlist entry at method granularity, if the Loader ever gains that.

---

### I3-11 — **LOW** — the I2-10 repair is covered by a source-text grep, not by behaviour

`tests/foundation/test_procgroup.py`:

```python
    def test_run_does_not_use_unbounded_context_manager_exit(self) -> None:
        src = (ROOT / "scripts" / "procgroup.py").read_text(encoding="utf-8")
        self.assertNotIn("with subprocess.Popen(", src)
        self.assertIn("ProcessGroupNotReapedError", src)
```

This asserts the shape of the source, not the behaviour. The companion case
drives `_bounded_wait` against a hand-rolled `FakeProc`. Nothing exercises the
new `finally` block against a real child that cannot be reaped — the scenario
the finding was about. (The pre-existing
`test_timeout_returns_despite_setsid_grandchild` covers the *drain*, not the
final wait.) **Fix:** add a case that stops the child (`SIGSTOP`) so `wait`
cannot complete, and assert `run` returns within roughly `CLEANUP_TIMEOUT`
rather than hanging.

---

### I3-12 — **LOW** — `_lexical_under_cache` cost, and a root pointing at `.cache` itself protects nothing

`scripts/cache_gcroots.py:77-88` calls `Path.resolve()` once per path component,
for every entry in `gcroots/auto`. On a real `/nix/var/nix/gcroots/auto` with
thousands of entries that is O(entries × depth) resolution syscalls per `make
clean`. Separately, if an auto root's target *is* `.cache`, the ancestor loop
(`while cur != cache_real`) never executes and only `cache_real` is added to
`protected`; since `_is_protected` asks whether a protected path lies **under**
the candidate, no child of `.cache` is protected and the whole cache would
still be cleaned under a live root. Both are edge cases; neither is exercised
by the suite. **Fix:** short-circuit `_lexical_under_cache` with a cheap
`os.path.commonpath` pre-filter, and treat `lexical == cache_real` as a
refusal (a GC root on the cache directory itself is not something `clean`
should reason about).

---

### I3-13 — **INFO** — function-local import

`scripts/run_spike_gates.py:113`: `import time as _time` inside `run_one`, re-executed
per spike. Move it to module scope.

---

## Q6 — gate classification

Report: `/Users/angerman/Projects/zw3rk/jvm-ghc-gates/infra2-check-report-092f4299.log`,
24/28 pass, tip `092f4299`. Per-target logs found at
`/Users/angerman/Projects/zw3rk/jvm-ghc-gates/infra2-check-report-092f4299-logs/`
(the summary names the temp dir `/tmp/nix-shell.qTyCfI/tmp.6O0jgTC89v`, which
still exists and is identical).

**The coordinator's stated causes are incomplete.** They named four causes for
four failing targets; the logs contain **nine** individual test failures across
those four targets, including two gates that independently catch the forbidden
`Co-authored-by` trailer and one that catches the unregistered normative
document — none of which appear in the stated summary.

| Target | First/each failing test | Message (abridged) | Class | Proof |
|---|---|---|---|---|
| `adapter-tests` | `test_observe.DisabledEvidenceTests.test_real_evidence_passes` | `AssertionError: 2 != 0` — `check_disabled` rejects `['Sentinel.o(postdates recorded exit)']` | **ENVIRONMENTAL** | `patches/ghc/sentinel/build/` is gitignored (`patches/ghc/sentinel/.gitignore:2 /build/`). In the worktree its products are mtime **Sep 21 18:36** while the *tracked* `observed/disabled.exit` was checked out at **16:58** → products postdate the recorded exit. In the main tree both are **Sep 5 19:09** and the test **passes** (I ran it: `Ran 1 test … OK`). In `jvm-ghc-wt-0010-repair3` the same gitignored files kept their Sep 5 mtimes and `adapter-tests PASS`. |
| `foundation-tests` (1 of 4) | `test_document_arithmetic…test_every_stated_sum_in_a_tracked_document_is_correct` | `docs/research/review-2026-09-21/07-pipeline-test-integrity.md:205`: the checker read the wrapped line as the sum of 4 and 6 stated as 150 (the real sum of the full line is correct) | **PRE-EXISTING ON MASTER** | I ran this test in `/Users/angerman/Projects/zw3rk/jvm-ghc` at `4230ecb0`: it **fails identically**. The document was added by `c108784b` ("Record the 2026-09-21 source review…"), the **7th-newest commit on master**. The checker naively parses the tail of a prose sum (`45 + 40 + 30 + 25 + 4 + 6 = 150`). Not this branch's. |
| `foundation-tests` (2 of 4) | `test_manifest…test_canonical_history_since_review_146_has_no_forbidden_attribution` | `'Co-authored-by: Cursor <cursoragent@cursor.com>' unexpectedly found … in 092f4299` | **REAL — branch-caused** | Not in the coordinator's stated causes. See I3-1. |
| `foundation-tests` (3 of 4) | `test_normative_documents_frozen…test_the_frozen_set_IS_the_derived_set` | `'docs/adr/0013-amendment-proposal-pap-recursive-group-release-fence.md' … a normative document is not frozen` | **REAL — branch-caused** | Not in the coordinator's stated causes. This test **passes on master** (I ran it). See I3-2. |
| `foundation-tests` (4 of 4) | `test_spdx_headers…test_every_tracked_source_has_spdx_or_is_allowlisted` | `docs/research/review-2026-09-21/repro/R3RecFun.hs`, `…/Repro.java` lack SPDX | **PRE-EXISTING ON MASTER** | Same direct run at `4230ecb0` **fails identically**. Both files come from `c108784b`, on master. Not in the coordinator's stated causes. |
| `native-ghc-recipe` (1 of 3) | `tests.provenance.test_stage1_codesign_repair…test_original_copy_tree_preserved` | `AssertionError: False is not true` at `self.assertTrue(PRESERVED.is_file())` | **ENVIRONMENTAL** | `PRESERVED = ROOT / ".cache/forensics/9zx9g6p3…-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"`. `.cache` is ignored (`/Users/angerman/Projects/zw3rk/jvm-ghc/.git/info/exclude:18`), absent in the worktree, **present in the main tree at exactly that path** (verified `ls -d`). |
| `native-ghc-recipe` (2 of 3) | `tests.provenance.test_review_346_window_reassessment_050000Z…test_independent_git_attribution_scan_clean` | `'co-authored' unexpectedly found in …` (all seven delta bodies) | **REAL — branch-caused** | Not in the coordinator's stated causes. Second independent gate for I3-1. |
| `native-ghc-recipe` (3 of 3) | `tests.provenance.test_cabal_placeholder_residual_114500Z…test_boundary_check_candidate_preservation_recorded` | `False is not true : .cache/forensics/rev49-104500Z/0jjr0d6j…-ghc-jvm-native-oracle-9.14` | **ENVIRONMENTAL** | Same `.cache` argument; the directory exists in the main tree (verified `ls -d`), is gitignored, and is absent from any fresh worktree. |
| `goal0005-tests` | `test_order.OrderTest.test_this_repository_meets_the_order_rule` | `1f63b199: changes jvm/compiler/.../Codegen.java without a Goal-0005-Category trailer` (+ `39d06916`) | **REAL — branch-caused** | Computed from git history alone; fails identically after integration. See I3-3. |

### Answers to the two specific sub-questions

**(a) The Goal 0005 commit-trailer check.** Located at
`tests/goal0005/test_order.py`. Rule, legal values and the two violating
commits are given verbatim in **I3-3**. The legitimate repair for an
unintegrated delegated branch is to cherry-pick onto a **new** branch name with
corrected messages, folding in the I3-1 trailer removal. A local unintegrated
agent branch is not shared history, but the project retains attempts, so a new
branch is the conservative route; `master` is never rewritten and nothing is
pushed.

**(b) The "pre-existing document-arithmetic claim".** Confirmed pre-existing —
**and it is not alone**. I verified by direct execution in the main tree at
`4230ecb0` (not by running the heavy suite): `test_document_arithmetic` **and**
`test_spdx_headers` both fail on `master` today. Both were introduced by
**`c108784b` "Record the 2026-09-21 source review and hidden completion
evidence."**, the 7th-newest commit on `master`. That means `master`'s own
`make check` is red right now for two reasons that have nothing to do with this
branch, and the coordinator's summary accounted for only one of them.

### Cross-check against the repair3 report

`/Users/angerman/Projects/zw3rk/jvm-ghc-gates/repair3-check-report-27fe23bf.log`
(failing: `validate`, `foundation-tests`, `goal0005-tests`, `e2e`). Its
`foundation-tests` failed on **one** test only —
`test_manifest…test_handoff_validate_passes` — and ran 188 tests versus this
branch's 203. It shows **neither** the document-arithmetic nor the SPDX
failure, consistent with that branch predating `c108784b`. Its `adapter-tests`
and `native-ghc-recipe` both **PASS**, which is what let me distinguish the
sentinel-freshness and `.cache`-forensics failures as worktree-state artifacts
rather than universal fresh-worktree behaviour. No failure is common to both
reports.

---

## Q7 — scope and metadata

| Check | Result |
|---|---|
| Goal criteria / `goals/` touched | **No** (FACT: no delta path matches `goals/`) |
| `AC-STATUS` touched | **No** |
| Accepted ADR edited | **No** — `git diff master -- docs/adr docs/testing` shows only the added PROPOSAL file; the accepted ADR 0013 and `GOAL-0006-FREEZE.md` are byte-identical to master |
| Freeze documents touched | **No** |
| Thresholds touched | **No** |
| Pre-existing / frozen expected outputs modified | **No** — `oracle/0005`, `oracle/0006` and `oracle/expected` are untouched. The only expected outputs changed are the branch's own `oracle/0000/evidence/…-infra2-cg1/expected/*`, whose provenance is analysed in Q3 |
| Author | **Correct** on all seven: `Moritz Angermann <moritz@zw3rk.com>` |
| Forbidden trailers | **VIOLATION** — `Co-authored-by: Cursor <cursoragent@cursor.com>` on all seven (I3-1) |
| History rewritten | **No** — `5f45716e` is an ancestor of HEAD |
| `REVIEW.md` committed byte-identical | **YES** — `diff` against the untracked original in the main tree returns no differences |
| Manifest consistency | `validate` and `source-verify` both PASS at this tip |
| SPDX on new files | Present on all four new source/doc files added by the delta |

---

## What I checked and did not find

- No escape of a `Pap` before `seal` on any emitted path (Q1); the store window
  is call-free straight-line bytecode.
- No new symlink-following deletion in `cache_gcroots.py`; the walk uses
  `followlinks=False` and reclassifies directory symlinks as leaf links.
- No partial deletion before the I2-3 refusal: `protected_targets` raises
  before `clean` enters its walk; `main()` returns 2 for a string exit code.
- I initially hypothesised that the internal-symlink case would leave
  `.cache/other` unprotected and destroy the real root target. **Retracted:**
  `_is_protected` (`cache_gcroots.py:145-155`) treats any ancestor of a
  protected path as protected, so `.cache/other` is covered. The suite's
  `test_root_behind_internal_symlinked_subdir_survives` would have caught it
  regardless.
- I also hypothesised that the I3-4 order check might be satisfied by array
  stores in *other* classes bundled in the jar. **Retracted:** `program.jar`
  contains exactly one class (`hs.main.R3RecFun`, measured). The unsoundness is
  the `min`/first-occurrence semantics within that one class, not bundling —
  which is what I demonstrate with real offsets instead.
- `goal0000-tests` does not skip silently and does not read untracked build
  products beyond those its own recipe builds.
- The fixture expected values 22 and 35 are semantically correct; I re-derived
  both by hand rather than trusting the transcript.
- The transcript's oracle binary path and SHA-256 match
  `artifacts/native-ghc/manifest.json` exactly.
