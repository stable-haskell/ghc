# W1.10 independent review — State# and reference-lane emission with the exception family

Branch `agent/grok/w1.10-state-ref`.
Reviewed tip: **`7cd49207`** (worktree HEAD at the end of the review),
base **`e3915a2e`**.
Worktree `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w1.10-state-ref`.
Reviewer: fresh, read-only. No repository tree was modified.

**The branch moved twice during this review.** Briefed tip `1a9ace57` on base
`6982a542`; then rebased to `1cbeae73` on `7a012aa4` with one repair commit;
then rebased again to `7cd49207` on `e3915a2e`. FACT, verified by execution: the
second rebase changed no branch content — each of the three commits' diffs is
byte-identical across the move:

```
IDENTICAL: 7a012aa4..8afdb579 == e3915a2e..1cb5ab1e
IDENTICAL: 8afdb579..10b6b8f1 == 1cb5ab1e..1133ecb9
IDENTICAL: 10b6b8f1..1cbeae73 == 1133ecb9..7cd49207
```

Every finding, quotation and line number below was taken at `1cbeae73` and
**re-confirmed at `7cd49207`**; the two red gates were re-run there. Master has
since advanced one further commit (`70e78f5f`) that the branch is not yet on.

---

## Verdict

**DO-NOT-INTEGRATE.**

Two gates reachable from `make check` are RED at the tip, and three of the seven
newly frozen Spec rows do not match the pinned GHC's primop shape — the digest
was re-pinned over them, so integrating freezes a wrong ABI that a later slice
must un-freeze.

Blocking reasons:

1. **X10-1 (CRITICAL)** — `maskAsyncExceptions#`, `maskUninterruptible#`,
   `unmaskAsyncExceptions#` are registered with arity 1 / 1 result. The pinned
   oracle GHC emits them with **2 STG arguments and a 2-position result**.
   Admission at the tip refuses the real shape. Verified by execution on both
   sides.
2. **X10-2 (HIGH)** — `tests/goal0005/test_order.py` FAILS at the tip: two
   commits touch `jvm/compiler` with no `Goal-0005-Category:` trailer.
   `goal0005-tests` is in `check`.
3. **X10-3 (HIGH)** — `tests/foundation/test_normative_documents_frozen.py`
   FAILS at the tip: `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` is a
   pinned NORMATIVE document and its digest was not re-pinned. `foundation-tests`
   is in `check`.
4. **X10-4 (HIGH)** — `getMaskingState#` returns `Fiber.mask` raw. The RTS
   encoding (`Abi.MASKED_INTERRUPTIBLE = 1`, `MASKED_UNINTERRUPTIBLE = 2`) is
   the **inverse** of GHC's (`1 == masked non-interruptible`,
   `2 == masked interruptible`). Any Haskell `getMaskingState` differs from
   native GHC on every masked state.

Not blocking on their own, but they mean the slice does **not** yet discharge
what the wave plan asks of it: the 266 new lines of `Codegen` emission and the
three conformance programs have **no** compiled-Haskell-versus-native-GHC
evidence anywhere (X10-5, X10-6), so Goal 0007's evidence debt is **not** paid.

### What W1.11..W1.19 may rely on today

- **May rely on:** `Primops.Spec` carrying reference lanes and `Rep.VOID`
  `State#` positions in one table; `Spec.argSlots()` / `resultSlots()` omitting
  void positions; Admission's PR-3/PR-7 lane checking now scoped to
  `case "primop"`; the `catch#` row's own shape (arity 3, results 2), which I
  admitted and emitted to a class that the JVM verifier accepts.
- **Must NOT rely on:** the mask-family row shapes (X10-1); `SPEC_ABI` /
  `SPEC_INVENTORY_DIGEST` as a settled pin (it will move again);
  `ClassLimits` as a working size guard (X10-8 — two of its three entry points
  cannot fire); the presence of any end-to-end differential path for
  `conformance/` (there is none — X10-5).

### Follow-ups that must precede integration

F1 (X10-1) fix the three mask rows to arity 2 / 2 results with
`[LIFTED, VOID] -> [VOID, <a>]`, re-pin the digest, and add a test that admits
the real GHC-emitted shape.
F2 (X10-2) add `Goal-0005-Category:` trailers to both `jvm/`-touching commits.
F3 (X10-3) resolve the NORMATIVE pin (governor-owned file; see the note in
X10-3 — a WP branch is told both to re-pin and not to touch allowlists).
F4 (X10-4) map `Fiber.mask` to GHC's encoding in the `getMaskingState#`
emitter, with a test at all three states.
F5 (X10-6) declare `-O1` for `CatchMask` and capture it, or record the omission.

### Follow-ups that may follow integration

X10-5 (a JVM execution mode for `conformance/`), X10-7 (mask primops are
identity no-ops), X10-9 (handler is not masked — RTS side, W1.6),
X10-10 (fabricated transcript `command`/`exit_code` — C6D-2),
X10-11 (`enterNullary` PAP path), X10-12 (A8T-2 proof is a source grep),
X10-13 (no negative case for a wrong `catch#` lane).

---

## Branch state and the mid-review move

FACT. `git log e3915a2e..7cd49207` (the final tip; the same three commits
appeared as `371c36a7`/`1a9ace57` when briefed and as
`8afdb579`/`10b6b8f1`/`1cbeae73` after the first rebase):

| commit | subject |
|---|---|
| `1cb5ab1e` | W1.10: State#/ref-lane exception Spec, A8T-2 guard, D6 size pre-check. |
| `1133ecb9` | W1.10: native catch differential corpus under conformance/exception. |
| `7cd49207` | W1.10: remove Features.testSupportedOverride; prove A8T-2 structurally. |

FACT, verified by execution: both rebases are faithful.
`diff <(git diff 6982a542 371c36a7) <(git diff 7a012aa4 8afdb579)` is empty,
`diff <(git diff 371c36a7 1a9ace57) <(git diff 8afdb579 10b6b8f1)` is empty, and
the three-way check above shows the second rebase is content-neutral too.

FACT: the branch itself still touches **no** `MANIFEST.json` or `SHA256SUMS`.
`git diff --stat e3915a2e 7cd49207` lists 22 files, all of them compiler,
conformance, or the 0024 freeze document. The MANIFEST/SHA256SUMS movement seen
against the older base is master's own `e3915a2e`, not the branch's.

FACT. The pre-review repair (`7cd49207`, formerly `1cbeae73`) does exactly two
things:
`jvm/compiler/src/ghcjvm/compiler/Features.java` is restored byte-for-byte to
master (`git diff <base> <tip> -- .../Features.java` is empty), removing
the mutable `testSupportedOverride` production hook; and the A8T-2 test is
replaced by a source-text structural assertion plus an admit-path assertion.
The production test hook is genuinely gone — that ALWAYS-CHECK (e) violation,
which was present at `1a9ace57`, is **closed**. See X10-12 for what replaced it.

FACT. The corpus commit still comes **after** the lowering commit
(`1133ecb9` after `1cb5ab1e`), inverting the wave-plan section 4 rule. The
ordering question, and whether the expected outputs could have been influenced
by the implementation, is treated in full in X10-10.

---

## Findings

### X10-1 — CRITICAL — the three mask rows are frozen with the wrong arity; Admission refuses the shape real GHC emits

`jvm/compiler/src/ghcjvm/compiler/Primops.java:781-786` (tip `7cd49207`):

```java
    SPECS.put("maskAsyncExceptions#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.LIFTED), idRef));
    SPECS.put("maskUninterruptible#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.LIFTED), idRef));
    SPECS.put("unmaskAsyncExceptions#", new Spec(1, 1,
        List.of(Rep.LIFTED), List.of(Rep.LIFTED), idRef));
```

FACT (pinned oracle GHC 9.14, `-ddump-stg-final -O0`, module using
`maskAsyncExceptions# io` under `GHC.IO`):

```
f1_rKb =
    \r [ds_sKi void_48_E]
        let {
          f1_sat_sKj = \r [void_48_E] maskAsyncExceptions# [ds_sKi void#];
        } in  f1_sat_sKj void#;
```

Two STG arguments (`ds_sKi`, `void#`). `primops.txt.pp:2829` types it
`(State# RealWorld -> (# State# RealWorld, a #)) -> (State# RealWorld -> (# State# RealWorld, a #))`,
and the declared demand signature `mkClosedDmdSig [strictOnceApply1Dmd,topDmd]`
carries two demands; the haddock says `maskAsyncExceptions# k s`. The saturated
shape is therefore two arguments (`k`, `s`) with a two-position
`(# State#, a #)` result, which under this project's own W0.8/W1.10 convention
is `argReps [LIFTED, VOID]`, `resultReps [VOID, <a>]` — exactly the shape the
branch gives `catch#` and `raiseIO#`.

VERIFIED-BY-EXECUTION. Driving the tip's own `Admission` from a scratch probe
(compiled against `.build/jvm/compiler`, nothing written into a repository tree):

```
maskAsyncExceptions# (GHC shape) refusal = primop maskAsyncExceptions# with 2 arguments, arity 1
catch# (GHC shape) refusal = null
```

Failure scenario: the first module that reaches the compiler with a real
`mask_`, `uninterruptibleMask_`, `unsafeUnmask`, `bracket`, `finally`, or any
`base` function built on them is refused outright — which is nearly every
`Control.Exception` user, and therefore the HELLO path once `base` is in play.
Because `SPEC_ABI` was moved to `ghc-jvm-spec-w1.10` and
`SPEC_INVENTORY_DIGEST` re-pinned to
`07871a8bfdd1d297985f5ad69ee709663daae1631beee1d5bacd7730c242a173` over these
rows, correcting them costs a second freeze revision.

The branch's own test asserts the wrong shape, so it cannot catch this:
`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:394-396`

```java
    Primops.Spec mask = Primops.spec("maskAsyncExceptions#");
    check("spec: maskAsyncExceptions# ref in/out",
        mask.argIsRef(0) && mask.resultIsRef(0), "");
```

Fix: `new Spec(2, 2, List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED), ...)`
for all three, re-derive the digest, and add an Admission case that admits the
GHC-emitted shape (the probe above is a ready-made test body). The same review
should re-derive every new row from `-ddump-stg-final`, not from the surface
type: `catch#` (3/2), `raise#` (1/1), `raiseIO#` (2/2) and `getMaskingState#`
(1/2) were checked against the dump and are correct.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-2 — HIGH — no `Goal-0005-Category:` trailer on two commits that touch `jvm/compiler`; `check` is red

FACT. `git log --format='%(trailers)'` over `e3915a2e..7cd49207` returns empty
for all three commits (and did over `7a012aa4..1cbeae73` before the rebase).

VERIFIED-BY-EXECUTION, at the tip, `python3 -m unittest tests.goal0005.test_order`
(7 tests, 1 failure, 151 s):

```
"failures": [
 "1cb5ab1e: changes jvm/compiler/src/ghcjvm/compiler/Admission.java without a Goal-0005-Category trailer",
 "7cd49207: changes jvm/compiler/src/ghcjvm/compiler/Features.java without a Goal-0005-Category trailer"
]
```

`tests/goal0005/test_order.py:32-34` puts `jvm/` in `LOWERING`;
`Makefile:304-307` runs `unittest discover -s tests/goal0005` under
`goal0005-tests`, which `Makefile:146` lists in `check`. The same failure was
present at `1a9ace57` (one entry, `371c36a7`); the first rebase turned it into
two, and the second rebase carried both forward unchanged.

Note that the third commit only reverts `Features.java` to master, so
`Goal-0005-Category: none` is the honest value there.

Fix: `git rebase --exec` or `--amend` to add `Goal-0005-Category: none` to both.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-3 — HIGH — a pinned NORMATIVE document was edited without re-pinning; `foundation-tests` is red

FACT. `tests/foundation/test_normative_documents_frozen.py:196` pins
`"docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md": "316386546d2dd72d"`.
The first branch commit edits that file (19 lines changed) and does not update
the pin.

VERIFIED-BY-EXECUTION, at the tip:

```
FAIL: test_every_normative_document_is_frozen
docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md: frozen 316386546d2dd72d, now 71b911484ebb72e8
```

(4 tests, 1 failure.) `foundation-tests` is in `check` (`Makefile:146`).

The **edit itself is authorised**: the document's own amendment rule, A8-7 at
`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md:132-137` before this change,
reads

> When W1.10 adds the first reference-lane production row it **must** revise this
> freeze document and update `SPEC_INVENTORY_DIGEST` in the same commit; that is
> the authorised removal of the old word-only-today pin (replaced by the digest).

The branch does revise the document and move the digest in the same commit, so
the freeze's amendment rule is **satisfied**. What is missing is the *separate*
NORMATIVE pin in the foundation test.

Governor-level conflict to resolve, not something the WP can settle alone: the
wave-plan / ALWAYS-CHECK rule forbids a WP branch from touching allowlists and
`NORMATIVE_DOCS`, while the failing test's own message says "If intended, update
NORMATIVE_DOCS here". Either the governor re-pins in the integration commit (and
the READY line says so), or the WP is granted the one-line exception explicitly.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-4 — HIGH — `getMaskingState#` returns the RTS mask code unmapped; 1 and 2 are swapped relative to GHC

`jvm/compiler/src/ghcjvm/compiler/Primops.java:788-795`:

```java
    SPECS.put("getMaskingState#", new Spec(1, 2,
        List.of(Rep.VOID), List.of(Rep.VOID, Rep.INT), (cb, a, r) -> {
          cb.aload(1);
          cb.getfield(CD_FIBER, "mask", CD_int);
          cb.i2l();
          cb.lstore(r[0]);
        }));
```

FACT, `jvm/rts/src/ghcjvm/rts/Abi.java:85-87`:

```java
  public static final int UNMASKED = 0;
  public static final int MASKED_INTERRUPTIBLE = 1;
  public static final int MASKED_UNINTERRUPTIBLE = 2;
```

FACT, pinned GHC `rts/Exception.cmm:301-308`:

```
stg_getMaskingStatezh ()
{
    /*
       returns: 0 == unmasked,
                1 == masked, non-interruptible,
                2 == masked, interruptible
    */
```

and `libraries/ghc-internal/src/GHC/Internal/IO.hs:358-362` decodes
`1# -> MaskedUninterruptible`, `_ -> MaskedInterruptible`.

Failure scenario: a program printing `getMaskingState` inside `mask_` prints
`MaskedInterruptible` under native GHC and `MaskedUninterruptible` under this
compiler (and the mirror image inside `uninterruptibleMask_`). Library code in
`base` branches on this value — `GHC.Internal.IO.unsafeUnmask`,
`interruptible`, `allowInterrupt`, `bracket`'s restore — so the divergence is
not only cosmetic.

Fix: translate in the emitter (a two-entry `tableswitch`, or renumber `Abi`'s
constants to GHC's encoding and audit every `mask` comparison in the RTS — the
second is cleaner but is W1.6's file). Test at all three states.

Confidence: CONFIRMED-BY-READING (both encodings read from source; the emitter
performs no mapping).

---

### X10-5 — HIGH — the corpus is not executed by any gate, and the harness has no JVM execution mode at all; there is no differential evidence

FACT. `scripts/run_conformance.py` at the tip offers `--list`, `--validate`,
`--census`, `--census-json`, `--capture`, `--check-native`, and `--check` as a
"deprecated alias for --check-native (native oracle only; no JVM)". Its only
`jvm_sandbox` use is to launch the **native** binary under a sandbox
(`native_run:73-77`). There is no path that compiles a `conformance/` case
through the frontend and this compiler.

FACT. `conformance-check` (`Makefile:123-124`) runs only
`tests/conformance` harness unit tests. The one test that validates the real
tree filters the feature list:
`tests/conformance/test_harness.py:589`

```python
            ["--validate", "--features", "strict,laziness,stack,harness", "--root", str(ROOT)]
```

VERIFIED-BY-EXECUTION: `make conformance-check` at the tip prints
`validated 252 cases` (29 tests, OK), while
`python3 scripts/run_conformance.py --list` reports `# 255 cases`. The three
exception cases are the difference; no gate reachable from `check` validates,
captures, checks, or runs them.

Consequence for the brief's question 2: **the slice has no differential evidence
yet.** What exists is a native-GHC-against-itself comparison. The wave plan's
evidence rule (1) — "a Haskell-semantics criterion is met only by compiled
Haskell compared with native GHC" — is not met, so Goal 0007's debt
("real Haskell `catch`") is **not** discharged by this branch, contrary to
the corpus commit's message.

Fix: this is a real work package (a `--check-jvm` mode plus a gate), not a
one-line repair. It should be named and owned before any W1.1x family claims its
corpus as evidence.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-6 — MEDIUM — `CatchMask` declares only `-O0`; `-O1` is a silent gap

`conformance/exception/CatchMask/TEST.toml:3`:

```toml
opt_levels = ["-O0"]
```

The other two cases declare `["-O0", "-O1"]`. Nothing in the branch records why.

VERIFIED-BY-EXECUTION. I compiled `CatchMask/Main.hs` at `-O1` with the oracle
GHC (`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc --make -O1 -outputdir out -o prog Main.hs`)
and ran it: stdout `masked-caught`, sha256
`4d62307fd23dd0453487174ba531c0cca2cb592a2ee8491b5981186d62deb579` — identical
to the `-O0` expected file. So this is a **coverage gap, not a wrong value**;
`-O1` is where GHC would inline `mask_` and change the STG shape, which is
precisely the level a mask case wants.

Fix: add `-O1` to `opt_levels`, capture, commit; or record the exclusion with a
reason in the case directory.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-7 — MEDIUM — the mask primops are emitted as identity; masking is not implemented

`jvm/compiler/src/ghcjvm/compiler/Primops.java:777-780`:

```java
    Emitter idRef = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.astore(r[0]);
    };
```

The Javadoc above it is candid — "reference-lane identity for W1.10 ABI proof;
MaskFrame install on application is the W1.6/RC-8 consumer of the same Spec" —
but the effect is that `Fiber.mask` is never written by compiled code, no
`MaskFrame` is pushed (`jvm/rts/src/ghcjvm/rts/MaskFrame.java` exists and is
untouched), and the `State#` token is dropped rather than threaded, because the
row does not have a `State#` position at all (X10-1).

Failure scenario: `mask_ $ ...` compiles and runs with asynchronous exceptions
fully unmasked. With X10-1 fixed the row would at least refuse loudly instead;
as written, once the arity is corrected the identity emitter would silently do
nothing. Either way the family named in the WP title ("mask primops") is not
implemented, only reserved.

Fix: when X10-1 is fixed, make the emitter push a `MaskFrame` with the previous
mask, set `Fiber.mask`, and enter the action — or refuse the row loudly until
W1.6 lands and say so in the freeze document.

Confidence: CONFIRMED-BY-READING.

---

### X10-8 — MEDIUM — the D6 size pre-check cannot fire on two of its three paths

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:323-327`:

```java
      String ownerPretty = owner == null ? null : owner.pretty();
      ClassLimits.requireMethodCount(ownerPretty, blocks.size() + 3); // b* + <init> + run + info
      byte[] bytes = ClassFile.of().build(thisClass, this::buildClass);
      ClassLimits.requirePool(ownerPretty, estimatePoolEntries(bytes));
      return bytes;
```

and `Codegen.java:343-348`:

```java
  private static int estimatePoolEntries(byte[] classFile) {
    if (classFile.length < 10) {
      return 0;
    }
    return ((classFile[8] & 0xff) << 8) | (classFile[9] & 0xff);
  }
```

FACT: `estimatePoolEntries` reads the `u2` `constant_pool_count`. Its maximum
representable value is 65535, and `ClassLimits.POOL_MAX` is 65535, so
`poolEntries > POOL_MAX` is unsatisfiable. The call is also placed **after**
`ClassFile.build`, so it is a post-check, not a pre-check; a genuine pool
overflow throws inside `build` and is caught two lines below into
`className + ": class emission failed: …"` — with no owner attribution, which is
the thing Brief C asked for.

FACT: the method-code path is always called with a small constant.
`Codegen.java:1454-1456` passes literal `64`; `Codegen.java:1471-1473` passes
`32 + argSlots.length * 8 + resultSlots.length * 8` (bounded by primop arity);
`Codegen.java:1493` passes literal `256`. None can exceed 65535, so
`requireMethodCode` can never refuse a real program either.

`requireMethodCount(owner, blocks.size() + 3)` is the only live check.

The branch's tests confirm the arithmetic rather than the behaviour
(`CompilerAbiCheck.sizeLimitPreCheck`, `…:411-439`): each calls `ClassLimits`
directly with `MAX + 1`. There is **no** test that an oversized synthetic module
is refused through `Codegen` with the owning binding named, which is what the
brief asks for.

Sharding: recorded as deferred in the freeze document,
`docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` (new D6 paragraph):
"class sharding remains with `ClassEmit` / W0.8b" — so the deferral is recorded,
in an authorised location.

Fix: estimate the pool before `build` (count distinct `ClassDesc`/
`MethodTypeDesc`/string constants the emitter will request), derive the method
code length from the real emitted `Code` attribute rather than a constant, and
add one Codegen-level test that plants an oversized module and asserts the
owner's pretty name in the diagnostic.

Confidence: CONFIRMED-BY-READING (the u2 bound and the constant arguments are
both inspectable at the tip).

---

### X10-9 — MEDIUM — the `catch#` handler does not run masked (RC-8 / CC-9); the RTS restores the saved mask instead

`jvm/rts/src/ghcjvm/rts/CatchFrame.java:39-50` — unchanged by this branch:

```java
  public int unwind(Fiber f) {
    f.popR();
    Info handler = (Info) f.popR();
    f.mask = (int) f.popW();
    f.r[0] = f.raised;
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    f.next = handler;
    return Abi.CONTINUE;
  }
```

FACT, pinned GHC `rts/Exception.cmm:596-615`:

```
      W_ flags;
      flags = TO_W_(StgTSO_flags(CurrentTSO));
      if ((flags & TSO_BLOCKEX) == 0) {
          Sp_adj(-1);
          Sp(0) = stg_unmaskAsyncExceptionszh_ret_info;
      }
      /* Ensure that async exceptions are masked when running the handler. */
      if ((flags & (TSO_BLOCKEX | TSO_INTERRUPTIBLE)) != TSO_BLOCKEX) {
        StgTSO_flags(CurrentTSO) = %lobits32(flags | TSO_BLOCKEX | TSO_INTERRUPTIBLE);
      }
```

GHC **raises** the mask to masked-interruptible for the handler and pushes an
`unmaskAsyncExceptions` return frame so the pre-catch state is restored
afterwards. The project restores the saved mask and sets `skipAsyncPoll = true`,
which suppresses exactly one poll — not the same property.

Answering the brief directly: the "handler runs MASKED per RC-8/CC-9" property
is **claimed, not implemented**. `emitCatch` correctly saves `f.mask` into the
frame, so the compiler half is fine; the gap is in `CatchFrame.unwind`.

Ownership: `CatchFrame.java` is master's, last touched by `589299c6` /
`e5f7d05e`, and the wave plan assigns "handler runs masked CC-9/RC-8" to
**W1.6**. W1.10 does not introduce the defect, but it is the slice that makes it
reachable from compiled Haskell, and its `CatchMask` case cannot detect it
(X10-13). Record it against W1.6 before W1.6 starts.

Confidence: CONFIRMED-BY-READING.

---

### X10-10 — MEDIUM — the corpus commit follows the lowering commit, and the transcripts still record a fabricated command and exit code (C6D-2)

FACT: `1133ecb9` (corpus) follows `1cb5ab1e` (lowering), inverting the wave-plan
section 4 rule "Expected outputs come from native GHC through the capture tool,
with a transcript, in a commit that precedes the lowering commit".

FACT: C6D-2 was **not** fixed on master before this capture.
`scripts/run_conformance.py:298-308` at base `7a012aa4`:

```python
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

Neither value comes from the run: `native_run:58-64` actually executes
`[ghc, "--make", level, "-outputdir", "out", "-o", "prog", "Main.hs"]` and then
launches `prog` in a sandbox. Every one of the five committed transcripts
carries the literal `["native-ghc","--make","-O0","Main.hs"]` and `"exit_code": 0`.
The W0.6 delta review scheduled C6D-2 for exactly this moment — "the first
`--capture` that freezes an expected file for a real corpus (Wave 1)" — and it
was not done.

**However, the values themselves are genuine, and I checked rather than assumed.**
I re-ran the pinned oracle GHC on all three sources at both levels in a scratch
directory and compared byte-for-byte:

| case / level | my stdout sha256 | committed expected sha256 | match |
|---|---|---|---|
| CatchRecover -O0 | `d1a3882a…` | `d1a3882a…` | yes |
| CatchRecover -O1 | `d1a3882a…` | `d1a3882a…` | yes |
| CatchPure -O0 | `1876c712…` | `1876c712…` | yes |
| CatchPure -O1 | `1876c712…` | `1876c712…` | yes |
| CatchMask -O0 | `4d62307f…` | `4d62307f…` | yes |

and, through the branch's own tool,
`python3 scripts/run_conformance.py --check-native --features exception --jobs 3`:

```
exception/CatchMask -O0: same (masked-caught)
exception/CatchPure -O0: same (caught-ok)
exception/CatchPure -O1: same (caught-ok)
exception/CatchRecover -O0: same (Exception: w1.10-boom)
exception/CatchRecover -O1: same (Exception: w1.10-boom)
rc=0
```

The `oracle_manifest_sha256` field in all five transcripts,
`7a5ff5a61ab6d5123c4a0e8bfcc3511b61695e9fdd311eef54c918ee2c2c3043`, equals
`shasum -a 256 artifacts/native-ghc/manifest.json`, and the recorded `ghc` path
equals that manifest's `binary_path`. The transcripts' `sha256` fields equal the
expected files' hashes.

So: the ordering rule was broken, and the provenance record is weaker than the
rule requires, but the expected outputs were **not** influenced by the
implementation — they reproduce from native GHC alone. I checked
`CatchRecover` particularly closely because `displayException` on an `ErrorCall`
raised by `error` prints a `CallStack` block in older GHCs; at this pinned 9.14 it
does not, and the single-line expected file is correct.

Fix: fix C6D-2 in the capture tool (record the real argv and returncode from
`native_run`), re-capture, and land corpus before lowering in future family
slices.

Confidence: VERIFIED-BY-EXECUTION.

---

### X10-11 — MEDIUM — `enterNullary`'s PAP branch enters `pap.fun` without installing the PAP's captured arguments, and the RTS never produces the PAP it tests for

`jvm/compiler/src/ghcjvm/compiler/Codegen.java:1616-1628`:

```java
    cb.labelBinding(pap);
    cb.checkcast(CD_PAP);
    cb.dup();
    cb.getfield(CD_PAP, "arityLeft", CD_int);
    Label papOk = cb.newLabel();
    cb.ifeq(papOk);
    cb.pop();
    cb.aload(1);
    cb.ldc("catch# io PAP is not saturated");
    cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
    cb.ireturn();
    cb.labelBinding(papOk);
    cb.getfield(CD_PAP, "fun", CD_INFO);
```

FACT: the RTS's saturation protocol never yields a live `Pap` with
`arityLeft == 0`. `jvm/rts/src/ghcjvm/rts/Pap.java:127-141` and `:148-162`
return a `Pap.Saturated` record at that point, and `Pap.enter(Fiber, Saturated)`
(`:166-182`) copies `sat.words()`/`sat.refs()` into `f.w`/`f.r`, clears the rest
of the register file, and only then sets `f.next`. `applyWord`/`applyRef` throw
`IllegalStateException("PAP is already saturated")` if `arityLeft <= 0`.

So the branch taken on `arityLeft == 0` bypasses the register install and the
register clear that every other saturated entry performs, and the branch taken
otherwise faults on the only kind of `Pap` the RTS actually builds. Neither
branch is exercised by any test.

Failure scenario: a `catch#` whose `io` is a `Pap` faults with
"catch# io PAP is not saturated" for a perfectly good action; if some future
codegen path does construct a zero-`arityLeft` `Pap`, the handler trampoline's
later read of `f.r[0]` sees a register the RTS would have cleared.

Fix: reuse `Pap.enter` / the existing generic-apply entry rather than reaching
into `Pap.fun` from generated code, and add a Codegen test that emits and runs
`catch#` over each of the three `enterNullary` shapes.

Confidence: CONFIRMED-BY-READING.

---

### X10-12 — MEDIUM — the replacement A8T-2 proof is a source-text grep plus a test that also passes on the unfixed parent

`jvm/compiler/test/ghcjvm/compiler/CompilerAbiCheck.java:296-325` reads
`Admission.java` as text and asserts string offsets:

```java
      String region = text.substring(ope, caseE);
      int primopCase = region.indexOf("case \"primop\"");
      int firstSpec = region.indexOf("Primops.spec(");
      check("A8T-2: case primop present in OpE arm", primopCase >= 0, "");
      check("A8T-2: Primops.spec only after case primop",
          firstSpec > primopCase,
          "primopCase=" + primopCase + " firstSpec=" + firstSpec);
```

Removing the production hook was the right call, and this does discriminate a
structural regression. Two weaknesses:

1. It is textual. A refactor that renames the arm, extracts the block into a
   helper, or reorders the switch flips it red or green for reasons unrelated to
   the property. `admissionSourcePath()` probes two relative paths and reports a
   loud failure when neither exists, so at least it cannot silently skip — but it
   binds the gate to the working directory (`Makefile:compiler-test` runs `java`
   from the tree root, so it resolves today).
2. The companion behavioural test does not discriminate.
   `a8t2ForeignAdmitRefusesWithoutSpecThrow` (`…:337-355`) admits a `foreign`
   `OpE` with production `Features.SUPPORTED = Set.of()`. FACT,
   `Admission.java:248-258`: `needFeature` calls `refuse` — which throws
   `Refusal` (`Admission.java:238-240`) — whenever the feature is unsupported.
   The post-switch `Primops.spec` call on the parent commit was therefore never
   reached for `foreign` either, so this assertion passes identically before and
   after the fix.

A8T-2 is genuinely latent (it cannot fire until `ffi` or `prim-call` enters
`SUPPORTED`), so this is not urgent. Record it: the behavioural proof arrives
with the first `ffi` slice.

Fix: when `ffi` becomes supported, add the real admit case. Until then, prefer a
test seam that does not read source text — for instance an injectable feature
set passed to the `Admission` constructor rather than a static.

Confidence: CONFIRMED-BY-READING (the `refuse`-throws path was read at the tip).

---

### X10-13 — MEDIUM — the three corpus cases are three distinct shapes by the census, but two of the three observations are not actually observed

Answering the brief's question 3 directly.

FACT, `python3 scripts/run_conformance.py --census --features exception`:
`exception: cases=3 shapes=3`. But `conformance_lib.structural_shape:306-333`
hashes literal-stripped `Main.hs` text, so "3 shapes" means "3 different source
texts" — it does not certify three structural kinds.

Per case:

- **CatchRecover** — `observes = ["exception", "value"]`. Honest: the handler's
  value reaches stdout as `Exception: w1.10-boom`, and the `Exception` token
  satisfies `OBSERVATION_EVIDENCE["exception"]["output"]`
  (`conformance_lib.py:89-93`). The handler's value *is* visible.
- **CatchPure** — `observes = ["value"]`. **Its name is misleading.** It does
  **not** catch a pure exception; the doc comment says so —
  "`Control.Exception.catch` over a pure-success IO action (handler not taken)".
  The action is `putStrLn "caught-ok"` and the handler never runs. It is a
  handler-not-taken control, which is a legitimate shape, but the brief's
  expectation ("does CatchPure observe a pure exception (error/evaluate)
  caught") is **not** met, and the case name asserts something the program does
  not do. `CatchRecover` is the one that catches an `error`.
- **CatchMask** — `observes = ["value"]`, output `masked-caught`. It does
  **not** print `getMaskingState`, and its output is bit-identical whether or
  not `mask_` has any effect. Given X10-7 (mask primops are identity) and X10-9
  (the handler is not masked), this case would stay green under both defects.
  Under the W0.6 rule that the observation must be visible in the output, it
  observes nothing about masking.

Census reality, therefore: **one** shape that exercises the raise/handler path
(CatchRecover), **one** control (CatchPure), and **one** that names a property
it cannot see (CatchMask).

There is also no planted negative anywhere: the only Admission negative added is
`catch#` with the wrong **arity** (`CompilerAbiCheck…:399-406`). The brief asks
for a wrong-**lane** refusal (`catch#` with a word-lane `io` or handler); there
is none, even though `primopArgLane` is the code that would catch it.

Fix: rename `CatchPure` to what it is (e.g. `CatchNotTaken`) and add a real pure
case (`evaluate (1 `div` 0)` or a caught `error` forced inside the action);
make `CatchMask` print `getMaskingState` inside the handler so masking is
observable — which will then be a failing-first case for X10-4, X10-7 and X10-9;
add the wrong-lane `catch#` negative.

Confidence: VERIFIED-BY-EXECUTION (census run, expected files read, both
programs compiled and run).

---

### X10-14 — LOW — 266 lines of new `Codegen` emission have no emit-or-run test

FACT. `emitCatch`, `enterNullary`, `catchPopFrame` and `catchHandlerTrampoline`
(`Codegen.java:1487-1703`) are reached by no test in the branch.
`CompilerAbiCheck` asserts `Spec` metadata and `ClassLimits` arithmetic; its one
emit-and-run test, `referenceLaneEmitRun`, uses a pre-existing `__test_*` stub.
`make compiler-test` at the tip prints 57 `ok` lines and 0 failures — none of
them emits a `catch#`.

I closed part of this gap myself rather than assert it. Driving the tip's own
`Admission` + `Codegen` from a scratch probe over a tail-position
`catch# [io h s]` binding:

```
admit refusal = null
emitted hs/u/M (1969 bytes)
```

and loading the emitted class with `java -Xverify:all`:

```
LOADED+VERIFIED hs.u.M super=class ghcjvm.rts.Code
  public int hs.u.M.run(int,ghcjvm.rts.Fiber)
  private int hs.u.M.b2(ghcjvm.rts.Fiber)
  private int hs.u.M.b1(ghcjvm.rts.Fiber)
  public ghcjvm.rts.Info hs.u.M.info(int)
  private int hs.u.M.b0(ghcjvm.rts.Fiber)
```

So the **tail** `catch#` path emits verifiable bytecode. INFERENCE, not fact:
the **non-tail** path (`Codegen.java:1499-1535`, the `!(k instanceof Tail)`
branch that reserves, spills saved locals, and pushes a return block) is
untested by me and by the branch.

I also read the frame protocol for consistency and found it sound.
`catchPopFrame` pops its own return `Info` first, matching the existing
`returnBlock` convention at `Codegen.java:2068-2070` ("the return Info itself"),
then `CatchFrame`, trampoline `Info`, the mask word and the handler closure —
which is the exact inverse of the push order (`pushR(handler)`, then
`CatchFrame.push` = `pushW(mask)`/`pushR(trampoline)`/`pushInfo(FRAME)`, then
`pushInfo(popCatch)`), given `Fiber.pushInfo` writes to the ref stack
(`Fiber.java:278-283`). The reserve counts match too. No defect found there.

FACT on INV-STACK-001/002: `ghcjvm.rts.HsException` is a plain `final class`,
not a `Throwable` (`HsException.java:10`), and `Fiber.raise`
(`Fiber.java:409-413`) sets `raised` and returns `Abi.RAISE` for the dispatcher
to unwind explicit frames. No Java exception carries Haskell control flow across
frames. **This invariant is respected.**

On the brief's `ResumePoint`/`ReEnter` question: no BLOCK-capable primop exists
in the Spec table yet, so a `catch` around a blocking primop is not reachable —
such a program is refused at Admission with "primop … is not supported". It
fails loudly. Nothing to fix now; W1.17/W1.19 must revisit it when they add
blocking rows.

Fix: add a Codegen emit-and-verify test for both the tail and non-tail `catch#`
shapes (the probe above is the skeleton), and a run test once a JVM execution
mode exists.

Confidence: VERIFIED-BY-EXECUTION for what I ran; the non-tail gap is stated as
untested, not as a defect.

---

### X10-15 — LOW — `raise#` hardcodes the exception tag instead of using the RTS constant

`jvm/compiler/src/ghcjvm/compiler/Primops.java:754-762`:

```java
    Emitter raiseEmit = (cb, a, r) -> {
      cb.aload(1);
      cb.new_(CD_HS_EXCEPTION);
      cb.dup();
      cb.ldc("user");
      cb.aload(a[0]);
      cb.invokespecial(CD_HS_EXCEPTION, "<init>", MT_HS_EXCEPTION);
      cb.invokevirtual(CD_FIBER, "raise", MT_RAISE);
      cb.ireturn();
    };
```

`jvm/rts/src/ghcjvm/rts/HsException.java:12` already defines
`public static final String USER = "user";`. The literal will drift. Cosmetic.

Fix: `cb.constantInstruction` over `HsException.USER`, or a `getstatic`.

Confidence: CONFIRMED-BY-READING.

---

## ALWAYS-CHECK results (at tip `7cd49207`; identical at `1cbeae73`)

| # | Check | Result |
|---|---|---|
| (a) | Author AND committer exactly `Moritz Angermann <moritz@zw3rk.com>` on all three commits; no `Co-authored-by`, `cursoragent`, "generated by", or tool attribution in any message | **PASS** |
| (b) | No touch of `MANIFEST.json`, `SHA256SUMS`, `goals/`, `state/`, `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists | **PASS on the letter.** `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` IS a pinned NORMATIVE document; its own A8-7 amendment rule authorises this revision, but the pin was not updated → **X10-3** |
| (c) | SPDX on every new tracked `.java/.py/.hs/.sh`; SPDX comment on new `.md` | **PASS.** `ClassLimits.java`, all three `Main.hs`, all three `TEST.toml` carry it; `.out`/`.json` follow the existing no-SPDX convention for captured data. `tests.foundation.test_spdx_headers` green |
| (d) | Every new test module / Java test class runs from a `check`-reachable gate; no silent skip | **FAIL.** `CompilerAbiCheck` additions run under `compiler-test` (in `check`) — good. The three new conformance cases run under **no** gate → **X10-5** |
| (e) | No test hooks in production classes; case counts are distinct behaviours | **PASS at this tip** (was FAIL at `1a9ace57`: `Features.testSupportedOverride`; removed by `1cbeae73`). Case-count caveat in **X10-13** |
| (f) | Small, coherent, buildable commits, one concern each | **PASS with a note.** Three coherent commits; the third is a repair of the first that a future rebase should squash, and the corpus/lowering order is inverted (**X10-10**) |
| (g) | `Goal-0005-Category:` trailer on every commit touching `jvm/rts` or `jvm/compiler` | **FAIL** → **X10-2** |
| (h) | No absolute machine paths or secrets in committed evidence beyond existing convention | **PASS.** The transcripts embed the `/nix/store/…-ghc-jvm-native-oracle-9.14/bin/ghc` path, which matches `artifacts/native-ghc/manifest.json`'s own `binary_path` convention |
| (i) | Stayed inside the WP's scope; did not do another WP's work | **PASS.** Compiler + primops + its own `conformance/exception/` corpus + the 0024 freeze doc. It did not touch `jvm/rts`, and correctly left the RTS-side mask/handler gap to W1.6 (**X10-9**) |

Two extra notes against the brief's obligation list:

- **A8T-2** — closed structurally (`Primops.spec` now lives inside
  `case "primop"`, `Admission.java:404-437`); proof quality is **X10-12**.
- **F7D-2** — the brief lists it for W1.10, but the tracked ledger
  `oracle/0000/evidence/2026-09-22-w0.3-r3-followups/FOLLOWUPS.md:27` assigns it
  to **W1.6** (`W1.6-F7D-2-mask1-deferred-delivery`). This branch does not
  address it and, in my reading, should not: it is an RTS delivery-path
  decision. The ledger row for W1.10 is
  `W1.10-A8T-2-primop-spec-guard` ("`Primops.spec` throw inside `case "primop"`;
  size-limit pre-check") — both halves attempted, the second weakly (**X10-8**).

---

## Tests I ran (all read-only; nothing written into any repository tree)

"tip" below means the final tip `7cd49207` unless a row names another commit.

| Command | Where | Result |
|---|---|---|
| `python3 -m unittest tests.goal0005.test_order` | tip `7cd49207` | **7 tests, 1 FAIL** (X10-2), 101 s |
| `python3 -m unittest tests.goal0005.test_order` | `1cbeae73` | **7 tests, 1 FAIL**, 151 s |
| `python3 -m unittest tests.goal0005.test_order` | `1a9ace57` | **7 tests, 1 FAIL** (one trailer entry), 149 s |
| `python3 -m unittest tests.foundation.test_normative_documents_frozen` | tip `7cd49207` and `1cbeae73` | **4 tests, 1 FAIL** (X10-3) on both |
| `python3 -m unittest tests.foundation.test_java_test_classes_are_gated test_spdx_headers test_no_test_hides_after_main test_document_arithmetic test_gate_covers_all_suites` | `1cbeae73` | **17 tests, OK** |
| `make compiler-test` | tip `7cd49207` and `1cbeae73` | **57 `ok`, 0 FAIL** on both |
| `make conformance-check` | `1cbeae73` (corpus and harness byte-identical at `7cd49207`) | **29 tests, OK**; prints `validated 252 cases` against 255 discovered (X10-5) |
| `python3 scripts/run_conformance.py --validate --features exception` | `1cbeae73` | `validated 3 cases`, rc 0 |
| `python3 scripts/run_conformance.py --list / --census --features exception` | `1cbeae73` | `3 cases`, `cases=3 shapes=3` |
| `python3 scripts/run_conformance.py --check-native --features exception --jobs 3` | `1cbeae73` | **5/5 `same`, rc 0** |
| oracle GHC `--make {-O0,-O1}` on all three `Main.hs`, then run with arg `0` | scratch | 6 builds rc 0; 5 stdout hashes match the committed expected files; `CatchMask -O1` matches the `-O0` expected (X10-6) |
| oracle GHC `-ddump-stg-final -O0` on a module using `maskAsyncExceptions#`, `getMaskingState#`, `catch#` | scratch | `maskAsyncExceptions# [ds void#]`, `catch# [ds h void#]`, `getMaskingState# [void#]` (X10-1) |
| scratch Java probe: `Primops.spec` shapes for all 7 new rows | tip classes | printed; mask rows `arity=1 results=1` (X10-1) |
| scratch Java probe: `Admission.admitBind` on the GHC-shaped `maskAsyncExceptions#` and `catch#` | tip classes | `primop maskAsyncExceptions# with 2 arguments, arity 1` / `null` (X10-1) |
| scratch Java probe: `Codegen.compile` on a tail `catch#` binding, then `java -Xverify:all` load | tip classes | emitted 1969 bytes, **LOADED+VERIFIED** (X10-14) |

Per the preamble I did not run `make check`, `make ready`, `make check-report`,
`make clean`, or any Nix or GHC *build*. Compiling five short `Main.hs` files
and one scratch module with the already-realised pinned oracle binary was done
on the parent's explicit instruction to verify each expected file, and happened
entirely under the session scratchpad.

---

## Retracted hypotheses

Stated plainly, as the preamble requires.

1. **"`catch#`'s handler trampoline under-applies the handler."** I suspected
   `Apply.applyRef(f, h, ex)` passes one argument to a handler GHC types as
   `b -> State# -> (# State#, a #)` (two parameters). REFUTED: `Codegen.Method.bind`
   (`Codegen.java:251-254`) drops zero-width binders entirely, so the handler
   has exactly one non-void parameter in this compiler's convention. The same
   reasoning refutes my parallel worry that `enterNullary` treats a 1-parameter
   `io` closure as nullary — after void-dropping it is nullary.
2. **"`catchPopFrame` double-pops the return `Info`."** REFUTED: the existing
   `returnBlock` convention is that the block pops its own `Info`
   (`Codegen.java:2068-2070`).
3. **"The expected outputs may have been fitted to the implementation because
   the corpus commit came second."** REFUTED by re-running native GHC: all five
   reproduce byte-for-byte. `CatchRecover`'s single-line `displayException`
   output, which I expected to carry a `CallStack` block, is correct at this
   pinned 9.14.
4. **"`CatchMask` has no `-O1` expected because `-O1` output differs."**
   REFUTED: `-O1` produces the identical bytes. It is an undocumented coverage
   gap (X10-6).
