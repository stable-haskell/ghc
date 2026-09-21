# Area 06 — Haskell frontend, JSTG v2 tooling, GHC-side adapter, Java consumer

Read-only adversarial review, 2026-09-21. Repository `/Users/angerman/Projects/zw3rk/jvm-ghc`,
branch `master`, HEAD `4b33af2d`. No file in the repository was created, modified or deleted.
Claims are labelled FACT (quoted code or observed output), INFERENCE, HYPOTHESIS, and each
finding carries VERIFIED-BY-EXECUTION / CONFIRMED-BY-READING / PLAUSIBLE.

---

## (a) Summary and maturity verdict

1. The producer/validator/consumer triple is unusually well built: the spec (`docs/spec/JSTG-V2.md`)
   is genuinely normative, every rule has positive and negative fixtures, and the canonical-JSON
   layer is implemented three times independently (Haskell `Json.hs`, Python `canonical.py`,
   Java `ghcjvm.rts.Json`) with all three enforcing sorted keys, no duplicates, no null, no floats.
2. `Export.hs` is total over the pinned STG syntax. Every `GenStgExpr`, `GenStgRhs`, `AltType`,
   `AltCon`, `StgOp` and `Literal` constructor is handled; nothing falls through to a wildcard.
3. Identity is sound. No GHC unique reaches a document, top-level identities are fixed before any
   body is read, ordinals are deterministic, and free-variable order comes from `dVarSetElems`
   (deterministic `UniqDSet`), not `nonDetEltsUFM`. I found no determinism defect.
4. **No GHC source patch exists** (`patches/ghc/series` is deliberately empty). ADR 0010's route —
   a GHC-API driver installing `stgToCmmHook` — is the whole adapter. INV-COMP-002 is met: the
   GHC-version coupling is confined to one 625-line module plus ~40 import lines.
5. The highest-value defect found is **FE-1**: `--jstg-no-hook` is ignored whenever `--jstg-out` is
   also given, so a transparency control run with both flags would silently compare hooked output
   against hooked output. No current caller combines them, so the existing ADR 0010 evidence stands.
6. The second theme is **consumer lossiness** (FE-2, FE-3, FE-5): `Reader.java` discards vec element
   width, foreign convention/safety/target, primcall unit, label name, and rubbish reps, and reads
   `requires` into a field nothing ever consults. Today this is safe only because `Admission.java`
   independently refuses each of those constructs. The safety is a coincidence of two files agreeing,
   not a property of the reader.
7. The third theme is an **ADR/implementation divergence** (FE-4): ADR 0010 §5 says the independent
   validator checks "arguments against arity, representations at calls". It does not. Those checks
   exist only inside the consumer (`Admission.java`), which is precisely the component ADR 0010
   wanted them to be independent of.
8. Fixture coverage is thin on exactly the constructs Goals 0012–0016 will need: `single-entry`,
   `unboxed: "sum"`, recursive `let`, `lf: thunk/unknown/unlifted`, `details: con-wrapper/
   record-selector/primop/foreign`, all of `int16/int32/int64/word16/word32/boxed`, and every
   foreign convention except `ccall`. Section (d) has the measured list.
9. The JSTG v1 stack under `patches/ghc/` (~12k lines, 347 tests) is **not load-bearing for the
   product pipeline** but is deliberately retained as Goal 0002/0003 completion evidence and is
   gated by `make check`. It is retained evidence, not dead weight — with one live coupling (FE-14).
10. **Maturity verdict: production-grade for the corpus it covers; contract-immature for what comes
    next.** The v2 contract is solid but was specified bottom-up from an 16-module corpus. Extending
    it to weak pointers, full primops, FFI and separate compilation is feasible **and should be
    specified up front** — section (e) argues the case and names the exact surfaces.

---

## (b) Producer / validator / consumer field-agreement table

Producer = `frontend/src/GhcJvm/Frontend/Export.hs` (+ `app/Main.hs` for the header).
Validator = `jstg2/validate.py` + `jstg2/header.py` + `schemas/jstg-v2.schema.json`.
Consumer = `jvm/compiler/src/ghcjvm/compiler/Reader.java` (+ `Admission.java` for use).

Legend: ✅ carried faithfully · ⚠ present but lossy · ✖ absent / not enforced.

| Field | Spec rule | Producer | Validator | Consumer | Agreement |
|---|---|---|---|---|---|
| canonical bytes (sorted, unique keys, no null/float/negative, <2^31) | V1.1 | ✅ `Json.hs:36-60` | ✅ `canonical.py` (parse + round-trip) | ✅ `ghcjvm.rts.Json` (`:359` dup/sort refusal) | **agree, three independent impls** |
| `format`/`version` | V1.2 | ✅ | ✅ `header.py:92-95` | ✅ `Reader.java:68-73` | agree |
| top-level key set | V1.2 | ✅ `Export.hs:168-182` + `Main.hs:184-185` | ✅ `header.py:29-45` | ✅ `Reader.java:60-61,67` | agree (3 lists, must move in lockstep) |
| `producer` | V2.1 | ✅ | ✅ schema | ✖ never read | benign |
| `module` {unit,name} | V2.2 | ✅ | ✅ | ✅ | agree |
| `opt` | V2.3 | ⚠ command line only, never `OPTIONS_GHC` (`Main.hs:128`) | shape only | ✖ never read | FE-11 |
| `opt_flags` | V2.3 | ✅ every `GeneralFlag` on, from `ms_hspp_opts` (`Main.hs:174-175,210`) | ✅ sorted/unique `header.py:165` | ✖ never read | FE-10 (stale haddock) |
| `profile` | V2.6 | ✅ `Export.hs:144-152` | ✅ `header.py:99-116` | ✅ refuses mismatch `Reader.java:74-80` | agree |
| `requires` | V2.4/V2.5 | ✅ exact set computed | ✅ **exactness checked** `validate.py:497-504` | ⚠ **read then dropped** | **FE-3** |
| `interface` {hash,imports} | V2.7 | ⚠ drops an import absent from the HUG (`Main.hs:150`) | ✅ `header.py:128-150` | ✅ sorted/dup checked `Reader.java:82-98` | FE-12 |
| binding identity (global/internal/local) | §3 | ✅ | ✅ V3.1–V3.4 incl. ordinals + single-binding | ⚠ shape only; **no V3.4 uniqueness** | FE-2 note |
| top binder `{exported,id,reps}` | V5.2 | ✅ | ✅ | ✅ | agree |
| local binder `{id,reps}` | V5.2 | ✅ | ✅ | ✅ | agree |
| `string` item `bytes` | V5.1 | ✅ hex lowercase | ✅ `hex` pattern | ⚠ `HexFormat.parseHex` accepts uppercase | validator stricter (safe) |
| closure `update` | V5.3 | ✅ 4 values | ✅ enum | ✅ raw string | agree |
| closure `ccs` | V5.3 | ✅ 4 values | ✅ enum + `profiling` feature | ✅ raw string; `Admission:233` refuses `singleton` | agree |
| closure `free` | V5.3/V4.2 | ✅ `dVarSetElems` | ✅ locals only, in scope, no dup, empty at top | ✅ list of `Ident` | agree |
| closure `type_reps` | V5.3 | ✅ optional | ✅ | ✅ nullable | agree |
| `con` rhs `ticks` | V5.4 | ✅ kinds array | ✅ feature `ticks` | ⚠ **boolean only** (`Reader.java:243`) | FE-2 |
| `app` / `lit` / `case` / `let` / `let-no-escape` / `tick` | §6 | ✅ | ✅ exact keys | ✅ | agree |
| `con` expr `arg_reps` | V6.2 (*"a reader refuses a non-empty arg_reps"*) | ✅ copied from GHC | ✅ **refuses non-empty** `validate.py:675-676` | ✖ **read and ignored** | **FE-5** |
| `op` primop `name` | V6.3 | ✅ | ✅ | ✅ | agree |
| `op` primcall `label`,`unit` | V6.3 | ✅ both | ✅ both required | ⚠ **`unit` dropped** `Reader.java:294` | FE-2 |
| `op` foreign `conv`,`safety`,`target`,`is_function`,`label` | V6.3 | ✅ all five | ✅ all five, 2 shapes | ⚠ **only `label`; all four others dropped** | **FE-2 (worst instance)** |
| `alt_type` poly/multi/alg/prim | V6.4 | ✅ | ✅ | ✅ | agree |
| alt ordering (default first, ≤1 default) | V6.4 | GHC invariant | ✅ `validate.py:710-714` | ✖ not checked; `Codegen` sorts default out | validator sufficient |
| alt **exhaustiveness / duplicates** | *(no rule)* | — | ✖ | ✖ → runtime `fault` | **FE-6** |
| `lit` number `type`/`value` | V7.2 | ✅ decimal string, arbitrary precision | ⚠ **`bignat` unrange-checked incl. negative** | ✅ string; `Admission:304-307` refuses bignat | **FE-7** |
| `lit` char | V7.2 | ✅ `show (fromEnum c)` | ⚠ surrogates pass | ✅ | LOW |
| `lit` float/double `bits` | V7.2 | ✅ IEEE bit patterns via `castFloatToWord32`/`castDoubleToWord64` | ✅ 8/16 lowercase hex | ✅ | **agree — exact, no Rational rounding hazard** |
| `lit` string `bytes` | V7.2 | ✅ hex, no UTF-8 assumption | ✅ | ✅ | agree |
| `lit` `null-addr` | V7.2 | ✅ | ✅ | ✅ | agree |
| `lit` `rubbish` `reps` | V7.2 | ✅ | ✅ + feature | ⚠ **`reps` dropped** `Reader.java:269` | FE-2 |
| `lit` `label` `name`,`what` | V7.2 | ✅ | ✅ + feature `ffi` | ⚠ **both dropped** `Reader.java:269` | **FE-2** |
| `REP` incl. `vec:<n>:<elem>` | V8.1 | ✅ | ✅ full pattern | ⚠ **all vecs collapse to `Rep.VEC`** `Reader.java:179-181` | **FE-2** |
| `constructors` entry (tag, rep_arity, field_reps/unboxed) | V9.1/V9.3 | ✅ | ✅ sorted, used, tag agreement | ✅ + cross-module `agree()` | agree |
| `tycons` entry (tags 1..n) | V9.2 | ✅ | ✅ | ✅ | agree |
| `externals` entry (arity, lf, details, reps) | V9.4 | ✅ | ✅ sorted, used, in-module refused | ✅ read; `lf` never consulted | agree |
| cross-call **arity / representation agreement** | *(no rule; ADR 0010 §5 claims it)* | — | ✖ | partial, in `Admission` | **FE-4** |

---

## (c) Findings

| ID | Sev | File:line | One line | Confidence |
|---|---|---|---|---|
| FE-1 | MEDIUM | `frontend/app/Main.hs:111-113,129-131` | `--jstg-no-hook` is ignored when `--jstg-out` is present; the hook is installed anyway | CONFIRMED-BY-READING |
| FE-2 | MEDIUM | `jvm/.../Reader.java:179-181,243,269,294` | The reader silently discards six spec-carried fields; safety rests entirely on `Admission` refusing those constructs | CONFIRMED-BY-READING |
| FE-3 | MEDIUM | `Reader.java:99-102`, `Jstg.java:119` | `requires` is parsed into a field no code ever reads — feature negotiation is not wired | CONFIRMED-BY-READING |
| FE-4 | MEDIUM | `docs/adr/0010…md:174-178` vs `jstg2/validate.py` | The accepted ADR attributes arity/representation checking to the independent validator; only the consumer does it | CONFIRMED-BY-READING |
| FE-5 | LOW | `Reader.java:283-288` vs spec V6.2 | Spec says "a reader refuses a non-empty `arg_reps`"; `Reader` reads and ignores it | CONFIRMED-BY-READING |
| FE-6 | LOW | `jstg2/validate.py:695-738`, `Codegen.java:1682-1691` | Non-exhaustive and duplicate case alternatives validate clean; the backend faults at run time | VERIFIED-BY-EXECUTION |
| FE-7 | LOW | `jstg2/validate.py:608-611` | A negative `bignat` literal validates clean | VERIFIED-BY-EXECUTION |
| FE-8 | LOW | `Export.hs:247-258` | `nsFields` falls back to `ns: "?"` instead of `failWith`, contradicting the module's stated fail-loud contract | CONFIRMED-BY-READING |
| FE-9 | LOW | `nix/ghc-jvm-frontend.nix:37`, `Main.hs:23,217-219` | Frontend compiled `-Wall` with no `-Werror` (AGENTS.md build policy); a dead import kept alive by a dummy binding | CONFIRMED-BY-READING |
| FE-10 | LOW | `Export.hs:90-93` | Haddock for `eiOptFlags` describes `optLevelFlags`; the producer passes every `GeneralFlag` that is on | CONFIRMED-BY-READING |
| FE-11 | LOW | `Main.hs:79-80,128` | `--jstg-out`/`--ghc-libdir` swallow the next argv element unconditionally; `opt` and `opt_flags` describe different flag universes | CONFIRMED-BY-READING |
| FE-12 | LOW | `Main.hs:150` | An import whose interface is not in the home-unit graph is silently dropped from `interface.imports` | CONFIRMED-BY-READING |
| FE-13 | MEDIUM | `Export.hs:621-625`, `Main.hs:192` | The whole document is built as a `J` tree of Haskell `String`s; a top-level string literal costs ~48 bytes per source byte | CONFIRMED-BY-READING (scaling: INFERENCE) |
| FE-14 | LOW | `patches/ghc/identity/boundary.py:32-34,144` | `make check`'s `corpus-phase-check` fails closed if `backend/` is ever removed — a v1-era gate coupled to an open retirement decision | CONFIRMED-BY-READING |

### FE-1 — MEDIUM — `--jstg-no-hook` is ignored when `--jstg-out` is given

`frontend/app/Main.hs:111-113` and `:129-131`:

```haskell
  outDir <- case (optHook opts, optOut opts) of
    (True, Nothing) -> usage "--jstg-out is required"
    (_, d) -> pure d
...
    forM_ outDir $ \dir -> do
      liftIO (createDirectoryIfMissing True dir)
      installHook optArg pending failures
```

FACT: hook installation is gated **only** on `outDir` being `Just`. `optHook` is consulted nowhere
else except the "no document was written" check and the summary line (`:160-163`). The module's own
haddock (`:13-14`) states: "`--jstg-no-hook` runs the same driver without the hook, as the control
for the transparency check."

**Failure scenario.** Someone re-runs the ADR 0010 transparency evidence as
`ghc-jvm-frontend --jstg-no-hook --jstg-out D -O1 -no-link -outputdir same C1Prim.hs …`,
believing `--jstg-no-hook` disables the hook. The hook is installed, `.hi`/`.o` are compared
hooked-against-hooked, the products are of course byte-identical, and the transparency claim —
the load-bearing evidence for "interfaces and objects stay exactly those of the oracle" — is
established vacuously. The failure is silent: exit 0, documents written, no diagnostic.

FACT (mitigation): every present caller passes `--jstg-no-hook` alone —
`tests/e2e/test_frontend.py:134,151,187,207` and
`oracle/0022/evidence/2026-09-14-unique-perturbation/perturb.sh:44`. The existing evidence is sound.

**Fix.** Gate hook installation on `optHook`, not on `outDir`; reject `--jstg-no-hook --jstg-out`
as a usage error, or document that the control mode writes no documents by construction:

```haskell
  when (optHook opts) $ forM_ outDir $ \dir -> ...
```
plus, in `parseOpts`/`main`, `(False, Just _) -> usage "--jstg-no-hook takes no --jstg-out"`.

**Regression tests.**
- *Failing case (−)*: `test_no_hook_with_out_dir_is_a_usage_error` — run with both flags, assert
  exit 2 (or, if the writes-nothing variant is chosen, assert the output directory is empty).
- *Adjacent positive (+)*: `test_no_hook_alone_still_compiles_and_writes_nothing` — the existing
  control path, asserting exit 0 and no `*.jstg.json` anywhere.
- *Control for the control*: in `HookTransparency`, assert that the "plain" run produced **no**
  JSTG documents, so a future regression cannot make the comparison vacuous again.

### FE-2 — MEDIUM — `Reader.java` silently discards six spec-carried fields

`jvm/compiler/src/ghcjvm/compiler/Reader.java:178-181`:

```java
  private static Rep rep(String s) throws Refused {
    if (s.startsWith("vec:")) {
      return Rep.VEC;
    }
```

`:269` and `:294`:

```java
      case "null-addr", "rubbish", "label" -> new Lit(l, null, null, null, null);
...
          case "primcall", "foreign" -> op.containsKey("label") ? str(op.get("label"), "label") : "<dynamic>";
```

`:243`:

```java
      case "con" -> new ConRhs(ccs, ident(get(m, "con", "con rhs")), args(get(m, "args", "con rhs")), m.containsKey("ticks"));
```

FACT — the discarded data, each of which the spec requires the producer to carry:
`vec` count and element type (V8.1); `rubbish` `reps` (V7.2); `label` `name` and `what` (V7.2);
foreign `conv`, `safety`, `target`, `is_function` (V6.3); `primcall` `unit` (V6.3); the `ticks`
kind array (V5.4). Two different `primcall`s with the same label in different units become the
identical `Op("primcall", label)`.

FACT (why nothing is broken today): `Admission.java:239-247` refuses any rep outside the
LIFTED/UNLIFTED/BOXED/INT*/WORD*/FLOAT/DOUBLE set, so `Rep.VEC` reaches no codegen path;
`:301-312` refuses every literal except `number` (int/word families), `char`, `float`, `double`;
`:373-376` refuses any operation whose `k` is not `primop`; `:167,455` refuse `ticks`.

**Failure scenario (latent, fires at Goal 0013/0014).** The day `Admission` admits a
`{"k":"foreign","conv":"ccall","safety":"safe","target":"static","label":"malloc","is_function":true}`
call, `Codegen` receives `Op("foreign","malloc")` and has no way to tell a `safe` call (which must
suspend, release the capability and re-enter through the scheduler) from an `unsafe` one. It will
generate whichever it was written to generate, for both. INV-FFI-002 requires exactly this
classification to be carried. The compiler does not crash and the JAR verifies — it is a silent
miscompile of the concurrency semantics of every safe foreign call.

**Fix.** Make `Reader` total over the spec: model `Rep.Vec(int count, Elem elem)` (or keep the
enum and add `count`/`elem` fields), extend `Lit` with `reps`, `name`, `what`, replace
`Op(String,String)` with a sealed `Op` hierarchy `PrimOp(name) | PrimCall(label, unit) |
Foreign(conv, safety, Target)`, and carry the tick kinds. Where a field is genuinely unusable,
refuse in the reader rather than drop in the reader — the reader's own javadoc (`:53-55`) already
claims "This reader still refuses every shape it does not understand, so the compiler never
proceeds on a guess", which is currently false for these six fields.

**Regression tests.**
- *Failing case (−)*: a reader unit test feeding a document with `"vec:4:int32"`, a `label`
  literal and a `safe` static foreign call, asserting either that the parsed model carries the
  count/element/name/safety, or that `Reader` throws `Refused` naming the field. Today it does
  neither.
- *Adjacent positive (+)*: the same document with `"vec:2:double"` (which `pos.F4Vec-O1.json`
  already contains) round-tripping through `Reader` with count 2 and element `double`.
- *Guard*: a test asserting that every `Admission` refusal string that names a construct has a
  corresponding `Reader` field actually being read, so the two files cannot drift apart silently.

### FE-3 — MEDIUM — `requires` is read and then dropped

`Reader.java:99-102` and `Jstg.java:119`:

```java
    List<String> requires = new ArrayList<>();
    for (Object o : arr(get(top, "requires", "document"), "requires")) {
      requires.add(str(o, "requires"));
    }
```

FACT: `grep -rn "requires" jvm/compiler/src/` returns only the parse above, the `TOP_KEYS` entry,
and the `Doc` record component. `Doc.requires()` has no caller anywhere in `jvm/`.

FACT: spec V2.4/V2.5 and ADR 0010 §5 make `requires` the frontend's declaration of which optional
features a module uses ("It lists the features a module uses in `requires`", ADR 0010:173). The
validator checks it is *exact* (`validate.py:497-504`). The consumer never consults it.

**Failure scenario.** Goal 0014 implements `ffi` for `unsafe ccall` only. A module declaring
`requires: ["ffi"]` because it contains a `label` literal in a *refused* binding is fine; but a
module declaring `requires: ["vec"]` compiles with every vec rep collapsed (FE-2) and no
capability check ever fires. The designed guard — "refuse a document requiring a feature this
compiler does not implement" — is absent, so every future feature ships with per-construct
refusals as its only defence and no document-level gate.

**Fix.** Add `static final Set<String> SUPPORTED_FEATURES` to the compiler and refuse in
`Reader.read` any `requires` element not in it, with the feature named. This is one `if` and it
turns FE-2's whole latent class into a loud refusal.

**Regression tests.**
- *Failing case (−)*: `Reader.read` on `jstg2/fixtures/pos.F4Vec-O1.json` (`requires: ["vec"]`)
  must throw `Refused` mentioning `vec` while vec is unsupported. Today it returns a `Doc`.
- *Adjacent positive (+)*: `pos.C1Prim-O1.json` (`requires: []`) reads successfully.
- *Boundary*: a document requiring an unknown feature name (`"quantum"`) is refused by the reader
  as well as the validator.

### FE-4 — MEDIUM — the validator does not do what the accepted ADR says it does

`docs/adr/0010-jstg-v2-from-oracle-stg-hook.md:174-178` (accepted 2026-09-14):

```
- A v2 validator, independent of the frontend and the compiler (ADR 0011),
  checks the schema and the semantic rules: scoping, identity uniqueness,
  arguments against arity, representations at calls, constructor tag and arity
  agreement, feature declarations. The driver runs it before compilation. The
  compiler reads only documents that pass.
```

FACT: `jstg2/validate.py` implements scoping (V4.1/V4.2), identity uniqueness (V3.2/V3.4),
constructor tag agreement (V9.3) and feature declarations (V2.5). It implements **no** check of
arguments against arity and **no** check of representations at calls. `docs/spec/JSTG-V2.md`
contains no such rule, so the validator is spec-conformant; the ADR is not.

FACT: those checks exist, partially, in the consumer: `Admission.java:639-648` compares a
saturated known call's argument reps against the callee's binder reps and throws `Inconsistent`;
`:579-592` compares a callee's `type_reps` against the continuation's. Both are confined to
in-program, same-unit, `TopKind.FUNCTION` callees with `n >= arity`.

**Failure scenario.** A document in which `f` is bound with `args: [{reps:["int"]}]` and called
with a `lifted` argument, under-saturated, or through an `externals` entry, passes the validator
and reaches the compiler. `Admission.argReps` returns `List.of(Rep.LIFTED)` for any non-local var
(`:522`) regardless of the callee's real reps, so the mismatch is invisible; the call is admitted
and `Codegen` stores a reference into a word lane or vice versa. This is the F2 class the Goal
0022 completion record already names; the 2026-09-15 review carries it as **M-frontend-2**,
still open.

**Fix (two parts, both cheap).**
1. Add spec rules — e.g. `V4.4 (arity)`: "an `app` whose `fun` is a top-level binder of this
   document with a `closure` rhs carries at most/at least … arguments" is *not* an STG invariant
   (under- and over-saturation are legal), so the honest rule is `V4.4 (representations at calls)`:
   "when an `app`'s `fun` resolves to a binder of this document, the representations of its first
   `k` arguments equal the representations of the callee's first `k` `args` binders". Implement it
   in `jstg2` where the scope walk already knows every binder's reps.
2. Either correct ADR 0010 §5 in a separately committed amendment, or implement the check. Leaving
   an accepted ADR describing a check that does not exist is the INV-TEST-002 labelling failure
   this project polices elsewhere.

**Regression tests.**
- *Failing case (−)*: a fixture `V4.4.neg.call-representation-mismatch.json` — `pos.C1Prim-O1.json`
  with one `app` argument swapped from an `int` local to a `lifted` local — must be refused for
  exactly `V4.4`.
- *Adjacent positive (+)*: the unmodified fixture still validates clean.
- *Boundary*: under-saturated and over-saturated calls with matching reps still validate (they are
  legal STG); only the representation mismatch is refused.

### FE-5 — LOW — `Reader` does not implement V6.2's normative refusal

Spec V6.2: "In `con`, `arg_reps` is copied from GHC's `StgConApp`. In codegen-input STG it is always
empty … **A reader refuses a non-empty `arg_reps`.**" The validator does
(`validate.py:675-676`). `Reader.java:283-288` does not:

```java
      case "con": {
        List<List<Rep>> argReps = new ArrayList<>();
        for (Object r : arr(get(m, "arg_reps", "con"), "arg_reps")) {
          argReps.add(reps(r));
        }
        return new ConE(ident(get(m, "con", "con")), args(get(m, "args", "con")), List.copyOf(argReps));
      }
```

`ConE.argReps` is then never consulted by `Admission` or `Codegen`.

**Failure scenario.** The `jvm/compiler` CLI documents standalone use (`Main.java:29-31`) and
`Main.java` never invokes the validator — `scripts/ghc_jvm.py:151-155` runs it as a separate step.
A hand-written or future-GHC document with non-empty `arg_reps` (i.e. the unariser's guarantee
broken by a GHC rebase) is refused by the driver but accepted and silently ignored by the
standalone compiler. The spec's stated invariant is enforced in one reader of two.

**Fix.** `if (!argReps.isEmpty()) throw new Refused("V6.2: arg_reps is always empty");`

**Regression tests.** (−) `Reader.read` on `jstg2/fixtures/V6.2.neg.arg-reps-single.json` throws
`Refused` naming V6.2. (+) `pos.C2Data-O1.json` still reads. Both fixtures already exist.

### FE-6 — LOW — case exhaustiveness and duplicate alternatives are not validated

VERIFIED-BY-EXECUTION. Removing every non-default alternative but one from an `alg` case in
`jstg2/fixtures/pos.C2Data-O1.json`, leaving no `default`, and re-rendering canonically:

```
3. non-exhaustive alg case, no default: VALID
7. control, empty alts: [('V6.4', '[] should be non-empty')]
```

(The control shows the harness detects a real V6.4 breach, so "VALID" is not an artefact.)
Duplicate alternatives are caught only indirectly and only when they carry binders:

```
4. duplicate data alternative: [('V3.4', 'local identity unbx#0 is bound again; …')]
```

A duplicate nullary-constructor or duplicate literal alternative has no binders and therefore no
V3.4 trigger; `validate.py:695-738` has no duplicate-`ALTCON` rule.

FACT (consumer behaviour, `Codegen.java:1682-1691`): a case with no matching alternative and no
default emits a runtime fault, not undefined behaviour:

```java
  private void otherwise(Alt deflt, Cont outer, Method m) throws Failure {
    if (deflt != null) {
      expr(deflt.rhs(), outer, m);
      return;
    }
    m.cb.aload(1);
    m.cb.ldc("no case alternative matched");
    m.cb.invokevirtual(CD_FIBER, "fault", MethodTypeDesc.of(CD_int, CD_String));
```

So the failure mode is fail-closed at run time, which is why this is LOW and not HIGH. It is
nevertheless a compile-time check that costs three lines and a 2026-09-15 open LOW
(`L-frontend-2`) that is still open.

**Fix.** Add spec rule `V6.6`: "under `alg`, the `data` alternatives of a case name distinct
constructors; under `prim`, the `lit` alternatives are distinct; a case whose alternatives do not
cover every constructor of its `alg` type constructor has a `default`." Implement in
`validate.py:case()` where `tycon_constructors` is already computed.

**Regression tests.** (−) `V6.6.neg.alg-case-not-exhaustive.json` and
`V6.6.neg.duplicate-lit-alternative.json` refused for exactly V6.6. (+) every existing `pos.*`
fixture still validates.

### FE-7 — LOW — a negative `bignat` literal validates clean

`jstg2/validate.py:606-615`:

```python
    def lit(self, lit, path):
        kind = lit["l"]
        if kind == "number":
            if lit["type"] == "bignat":
                self.feature("bignat", path)
                return
            low, high = RANGES[lit["type"]]
```

The schema's number pattern is `^(0|-?[1-9][0-9]*)$` — a leading `-` is syntactically legal for
every numeric type, and `bignat` returns before any range check.

VERIFIED-BY-EXECUTION — setting the `bignat` literal of
`V2.5.pos.synthetic-ticks-profiling-rubbish-bignat.json` to `-12345`:

```
1. bignat value -12345: VALID
1b. control, int out of range: [('V7.2', 'value -99999999999999999999999 does not fit type int')]
```

A `BigNat#` is unsigned by construction, so the pinned producer cannot emit this (INFERENCE:
`LitNumber LitNumBigNat n` with `n < 0` is not constructible from GHC's own lowering). The
exposure is fail-open on non-producer input only. Also measured: a 10 000-digit bignat validates
clean and costs no `int()` conversion, so there is no parser-DoS in this path.

**Fix.** `if lit["type"] == "bignat": if lit["value"].startswith("-"): self.add("V7.2", …)`.
Add "`bignat` is non-negative" to V7.2's sentence about fitting a type.

**Regression tests.** (−) `V7.2.neg.bignat-negative.json` refused for V7.2. (+) the existing
synthetic positive still validates.

### FE-8 — LOW — `nsFields` fails open where the module promises to fail loud

`frontend/src/GhcJvm/Frontend/Export.hs:247-258`:

```haskell
nsFields :: OccName -> [(String, J)]
nsFields occ = case fieldOcc_maybe occ of
  Just parent -> [("ns", JStr "f"), ("parent", JStr (unpackFS parent))]
  Nothing -> [("ns", JStr ns)]
  where
    sp = occNameSpace occ
    ns
      | isDataConNameSpace sp = "d"
      | isTcClsNameSpace sp = "t"
      | isTvNameSpace sp = "tv"
      | isVarNameSpace sp = "v"
      | otherwise = "?"
```

The module's own doctrine, `Export.hs:7-8`: "It decides no support: every construct is serialized,
or the module fails with a message." `nsFields` has a silent `otherwise`. `"?"` is not in the
schema's `ns` enum (`["v","d","t","tv","f"]`), so the document would be refused by the validator
with a V3.1 structure error pointing at an identity, and the frontend would exit 0 having written
it.

INFERENCE: unreachable on the pin — GHC 9.14's `NameSpace` is `VarName | FldName | DataName |
TvName | TcClsName`, all five covered. PLAUSIBLE that a future GHC adds one (9.10 added `FldName`,
which is precisely why `fieldOcc_maybe` is special-cased here). That is the INV-COMP-002 drift
scenario this fallback would make silent instead of loud.

**Fix.** `| otherwise = failWith ("unknown namespace for " ++ occNameString occ)` — requires
`nsFields` to live in `Ex`, which also affects `nsKey`; a smaller change is to keep `"?"` and add
one `feature`/error check at the single call site chain.

**Regression tests.** Not directly testable without a GHC change. The adjacent testable guard:
a unit test over the committed fixtures asserting no identity anywhere carries `ns: "?"`, plus a
note in the GHC-rebase checklist. (Alternatively: a synthetic negative fixture
`V3.1.neg.unknown-namespace.json` already exists — `Export.hs` should be the thing that cannot
produce it, and that is what the change buys.)

### FE-9 — LOW — warnings are not failures in the frontend build; dead import kept alive

`nix/ghc-jvm-frontend.nix:37`:

```nix
    ${oracle}/bin/ghc -O1 -Wall -package ghc -isrc -outputdir build \
      -o ghc-jvm-frontend app/Main.hs
```

AGENTS.md, Build and dependency policy: "Treat warnings as failures unless a narrow, expiring
waiver is recorded." No `-Werror`, and no waiver is recorded in `nix/` or `docs/`.

Related, `frontend/app/Main.hs:23` and `:217-219`:

```haskell
import Control.Exception (throwIO)
...
-- Silence an unused-import warning on platforms where throwIO is not needed.
_unused :: IO ()
_unused = throwIO (userError "unused")
```

FACT: `throwIO` has no other use in the file. The comment asserts a platform-conditional need that
no `#ifdef` or platform code expresses. The construct works only because GHC suppresses unused
warnings for identifiers beginning with `_`; i.e. a warning is being silenced by adding dead code
rather than by deleting the import. (This is the 2026-09-15 `L-frontend-7`, still open.)

**Fix.** Delete the import and `_unused`; add `-Werror` to the derivation. If any warning then
appears, fix it or record an expiring waiver as policy requires.

**Regression tests.** The build itself is the test: `make frontend` must stay green with `-Werror`.
Add `tests/foundation/test_frontend_build_treats_warnings_as_errors.py` asserting `-Werror` is
present in `nix/ghc-jvm-frontend.nix`, so the flag cannot be dropped quietly.

### FE-10 — LOW — stale haddock on `eiOptFlags`

`frontend/src/GhcJvm/Frontend/Export.hs:90-93`:

```haskell
  , eiOptFlags :: [String]
  -- ^ The optimisation switches from 'optLevelFlags' that are on, sorted.
  -- The pinned GHC keeps no level in DynFlags; these switches are what
  -- change STG.
```

The producer is `Main.hs:174-175`, `generalFlagsOn df = nubSort [show f | f <- [toEnum 0 ..], gopt f df]`
— *every* `GeneralFlag` that is on, which is also what spec V2.3 requires
("the names … of every general flag (`GeneralFlag`) that is on"). The field's documentation
describes a narrower set than the field carries. Harmless, but it is the one place a reader
looks to learn what `opt_flags` means. **Fix:** replace with V2.3's wording.

### FE-11 — LOW — argv handling and the two flag universes

`frontend/app/Main.hs:79-80`:

```haskell
      "--ghc-libdir" : d : xs -> go o {optLibdir = Just d} xs
      "--jstg-out" : d : xs -> go o {optOut = Just d} xs
```

`--jstg-out -O1 Foo.hs` sets the output directory to `-O1`. The guard at `:82` only fires when the
flag is the *last* argument. (2026-09-15 `L-frontend-7`, still open.)

Separately, `Main.hs:128`: `let optArg = last ("-O0" : filter isOptArg (optRest opts))` — `opt`
comes from the command line only, while `opt_flags` comes from `ms_hspp_opts ms` (`:210`), i.e.
the module's effective flags including `OPTIONS_GHC`. Spec V2.3 documents this asymmetry
("`opt` … does not see `OPTIONS_GHC`"), so it is a *declared* bound, not a defect — but a module
with `{-# OPTIONS_GHC -O2 #-}` produces a document whose header says `-O0` while its `opt_flags`
show the `-O2` switch set. Any consumer that keys a cache or a differential comparison on `opt`
alone will pair documents that came from different optimisation levels.

**Fix.** Reject an option value beginning with `-` unless preceded by `--`. For the header, either
record `opt` from `ms_hspp_opts` too, or add a V2.3 note that `opt` is not a sufficient key.

**Regression tests.** (−) `--jstg-out -O1 …` exits 2. (+) `--jstg-out dir -O1 …` still works.
(−) a module with `{-# OPTIONS_GHC -O2 #-}` whose document is compared against a command-line
`-O2` document.

### FE-12 — LOW — a missing interface silently shrinks `interface.imports`

`frontend/app/Main.hs:148-153`:

```haskell
      forM_ (reverse held) $ \(name, this, imports, doc) -> liftIO $ do
        own <- hashOf hug this
        deps <- concat <$> mapM (\m -> maybe [] (\h -> [(moduleNameString (moduleName m), h)]) <$> hashOf hug m) imports
        case own of
          Nothing -> modifyIORef' failures ((name, ["no interface after compilation"]) :)
          Just h -> writeDocument dir written name (withInterface h (nubSort deps) doc)
```

FACT: the module's own missing interface is a hard failure; a *dependency's* missing interface is
silently dropped from `deps`. The resulting document declares fewer imports than the module has.
Spec V2.7 says `imports` "has one entry for each module of the same unit that the module imports
directly". A consumer comparing `imports` hashes against the imported modules' own documents
(`Reader.java:84-98` builds exactly that map) sees no entry and therefore no mismatch — the
staleness check that V2.7 exists to provide is skipped precisely for the module it could not
resolve. **Fix:** treat a `Nothing` dependency hash as a module failure, like the module's own.
**Tests:** (−) a synthetic run where a home import has no interface must exit 3 naming the module;
(+) the normal multi-module run still writes complete `imports`.

### FE-13 — MEDIUM — document construction is `String`-shaped throughout

`frontend/src/GhcJvm/Frontend/Export.hs:621-625`:

```haskell
hexBytes :: BS.ByteString -> String
hexBytes = concatMap (hexN 2 . fromIntegral) . BS.unpack

hexN :: Int -> Word64 -> String
hexN width w = let h = showHex w "" in replicate (width - length h) '0' ++ h
```

and `frontend/app/Main.hs:192`:

```haskell
  withBinaryFile tmp WriteMode $ \h -> BB.hPutBuilder h (BB.stringUtf8 (render doc))
```

FACT: `J` holds `JStr String`; `render` is `ShowS`-based (so the *output* streams lazily), but the
`J` tree itself is fully forced before rendering — `exportModule` pattern-matches on
`reverse (stErr final)`, which forces the whole state including every `stCons`/`stTyCons`/`stExt`
entry and every `JStr`. Every `StgTopStringLit` is expanded to two `Char`s per source byte and
held as a cons list.

INFERENCE (scaling): a `String` costs roughly 24 bytes per character on 64-bit GHC (cons cell +
`Char` box). A 1 MB top-level string literal becomes a 2 M-character `String` ≈ 48 MB resident,
before `BB.stringUtf8` re-walks it. `Export.hs:262` additionally calls `render` once per binder
introduction (`nsKey`), and `:309`/`:345` once per external/constructor *use*, not per first use.

This is invisible on the 16-module corpus (largest fixture is a few hundred KB) and becomes a
resource question at Goal 0016 (Cabal packages: `text`, `bytestring` and any module with embedded
data). AGENTS.md's resource-budget rule (`docs/operations/RESOURCE-BUDGETS.md`) makes it worth
measuring before it is a problem, per the project's own instrument-first discipline.

**Fix (only after measurement).** Move `J` to `ByteString.Builder`/`ShortByteString` for `JStr`,
and hex-encode with `Data.ByteString.Builder.byteStringHex` instead of `concatMap`. Memoize
`render` keys by `Unique` instead of re-rendering per use.

**Regression tests.** Per AGENTS.md "Performance work": *instrument first*. Add a timed/RSS-bounded
e2e case compiling a module with a ~1 MB `Addr#` literal and record the actual split before
touching the representation. A correctness regression test is independent of that: a module with a
1 MB string literal must produce a document whose `bytes` round-trips byte-for-byte.

### FE-14 — LOW — the v1 gate is coupled to an open retirement decision

`patches/ghc/identity/boundary.py:28-34`:

```python
# backend/ is the general-backend tree (Goal 0004). It MUST exist and be
# non-empty so the check cannot pass by scanning nothing. runtime/ is
# scanned too when present (Goal 0005+); a missing runtime/ is not a pass
DENY_REQUIRED = ("backend/",)
DENY_OPTIONAL = ("runtime/",)
DENY = DENY_REQUIRED
```

FACT: `runtime/` does not exist in the tree (`ls -d runtime` → No such file or directory); the RTS
lives in `jvm/rts/`. FACT: `make check` → `corpus-phase-check` → `patches/ghc/rerun_criteria.py
--gate-committed` runs the arm labelled `"no GHC-internal import under backend/"`
(`rerun_criteria.py:118-126`), and `boundary.check` exits 2 with `MISSING_DENY_ROOT` when a
required deny root is absent (`:144`, `:187`).

INFERENCE: `docs/research/PYTHON-BACKEND-RETIREMENT-PROPOSAL.md` is an open operator decision to
remove `backend/`. Acting on it turns `make check` red through a Goal-0002 gate that has nothing
to do with the Python backend's retirement, and the diagnostic will say "MISSING_DENY_ROOT",
which does not point at the cause.

Second-order observation: the boundary check's scope is now vestigial. It scans only `backend/`
(Python). The component that legitimately imports GHC internals today is `frontend/` (~40
`import GHC.*` lines in `Export.hs` alone), which is neither allow-listed nor deny-listed in
`boundary.py`'s docstring, and `jvm/` is Java, where the check is meaningless. The
"GHC-internal import boundary" is therefore not enforcing anything about today's architecture.

**Fix.** Either make `backend/` a `DENY_OPTIONAL` root with an explicit "at least one deny root
must exist" assertion, or retire the arm together with `backend/` in one commit. Record in
`docs/research/PYTHON-BACKEND-RETIREMENT-PROPOSAL.md` that this gate is a dependency of the
decision. Separately, update `boundary.py`'s docstring to state the current allow-list
(`frontend/` may import GHC internals by ADR 0010; nothing else may).

**Regression tests.** A foundation test asserting `effective_deny` returns a non-empty tuple of
existing directories, and that removing every deny root fails loudly with a message naming the
retirement decision.

---

## (d) Coverage gaps

Measured over the 16 captured positives (`jstg2/fixtures/pos.*.json`) plus the 4 synthetic
positives, by walking every node (FACT — script output reproduced in the session log).

**Never present in any positive fixture:**

| Surface | Spec | Never seen | Why it matters |
|---|---|---|---|
| `update` | V5.3 | **`single-entry`** | `Admission.isThunkShape` (`:78-81`) admits it as a thunk shape and `Codegen` emits `Abi.THUNK` for it; the one-shot no-update path has no fixture at all |
| `constructors` | V9.1 | **`unboxed: "sum"`** | `Admission:255-257` refuses it; unboxed sums are core STG and a Goal 0012+ certainty |
| `let` | V6.5 | **`rec: true` on a plain `let`** (only `let-no-escape` rec:true, once, in `pos.C4Rec-O0.json`) | cyclic let-bound closures are a Goal 0006 acceptance criterion |
| `externals.lf` | V9.4 | **`thunk`, `unknown`, `unlifted`, `let-no-escape`** (only `absent`, `constructor`, `function`) | imported CAFs (`lf: thunk`) are the documented Goal 0006 cross-module case |
| `externals.details` | V9.4 | **`con-wrapper`, `record-selector`, `primop`, `foreign`** (only `class-op`, `con-worker`, `other`) | `foreign` is the separate-compilation FFI case |
| `REP` | V8.1 | **`boxed`, `int16`, `int32`, `int64`, `word16`, `word32`** | `Admission.concrete()` (`:675-677`) has explicit logic for `Rep.BOXED` that no fixture exercises |
| `tick` kinds | V6 | **`hpc`, `breakpoint`** (only `source`, and `prof` on a con rhs) | unreachable while `-fhpc`/`-g` are refused flags; reachable at Goal 0015 (GHCi/TH) |
| foreign `conv` | V6.3 | **`capi`, `stdcall`, `prim`, `javascript`** (only `ccall`) | `capi` is common in real packages |
| foreign `safety` | V6.3 | `interruptible` (only `unsafe`, `safe`, one each) | INV-FFI-002 names interruptible explicitly |
| number `type` | V7.2 | **`int16`, `int32`, `int64`, `word16`, `word32`** | |
| `ns` | §3 | **`tv`** (v/d/t/f present; `f` only via one record field, parent `R`) | |
| features | V2.4 | `ticks`, `profiling`, `rubbish`, `bignat` occur **only in one synthetic fixture**; `vec` and `prim-call` in one captured fixture each | four of seven features have a single witness |

**Constructs with exactly one witness** (a single fixture failure would remove all coverage):
`e: "let-no-escape"`, `update: "jumped-to"`, `k: "primcall"`, `l: "rubbish"`, `e: "tick"`,
`ccs: "singleton"`, `numtype: "bignat"`, `lf: "function"`.

**Wider corpora.** `oracle/0005` (98), `oracle/0006` (102), `oracle/0007` (80) and `oracle/0022`
(16) hold Haskell sources and expected results, not captured JSTG — `find oracle -name '*.jstg.json'`
returns nothing. Documents are regenerated per test run, so those corpora do exercise more of the
producer than the fixtures do, but they pin *program behaviour*, not *document shape*: a producer
change that alters how `single-entry` is emitted would not be caught by any frozen artefact.

**Related, still open (2026-09-15 `L-frontend-6`):** nothing checks that the current frontend's
output still equals the frozen fixture captures (`jstg2/make_fixtures.py` pins captures from an
earlier build). Combined with the single-witness list above, a serialization regression in a
rebuilt frontend has a narrow chance of being caught.

**Suggested minimal additions** (each is one Haskell source in the corpus plus a recapture):
a `case x of _ -> …` one-shot binding (`single-entry`); an unboxed sum (`(# Int | Bool #)`);
`let xs = 1 : xs in …` (recursive `let`); a module importing a CAF from another module
(`lf: thunk`); a record selector and a `foreign import capi` (`details`); `Int32#`/`Word16#`
arithmetic (the missing reps and number types); a levity-polymorphic binder (`boxed`).

---

## (e) What JSTG must grow for Goals 0012–0016, and the case for freezing it up front

### What each goal adds to the contract

| Goal | New GHC surface | New JSTG surface needed | Size |
|---|---|---|---|
| **0012** weak pointers, finalizers, stable names/pointers | all primops (`mkWeak#`, `finalizeWeak#`, `makeStableName#`, …) | **none in the document** — these are primops, already carried as `{"k":"primop","name":…}`. The work is `Primops.java` + RTS. INV-HEAP-003 constraints are runtime, not contract | **zero** |
| **0013** full primop set | ~1500 primops incl. vector primops | **`vec` reps must become real** (FE-2): `Rep` needs count + element. Possibly a `requires` entry per primop family | **small, localized** |
| **0014** FFI imports/exports | `StgFCallOp` already carried; **foreign *exports*** are `foreign export` stubs, which GHC compiles to ordinary top-level bindings plus a C stub — the Haskell side is already in the document | reader must stop dropping `conv`/`safety`/`target`/`is_function` (FE-2); `LitLabel name`/`what` must survive; `externals` with `details: "foreign"` need the call spec, which today is **not** carried (only the tag `"foreign"`) | **one new external field** |
| **0015** TH / GHCi | `Breakpoint` ticks; bytecode objects; `-fhpc` | tick payloads (breakpoint id, module) — currently all ticks collapse to a kind string (`Export.hs:614-619`, spec §10:334 declares the drop) | **tick payload record** |
| **0016** separate compilation / Cabal | multiple units; package-qualified names; interface-only knowledge of imported bindings | the big one — see below | **substantial** |

### Goal 0016 is the one that forces a decision

FACT: identities already carry `unit` (`Export.hs:270`) and `interface.imports` already carries
ABI hashes per imported module (V2.7). FACT: `externals` already carries `arity`, `lf`, `details`
and *result* `reps` for each imported `Id`. What is missing, and what the current one-unit
pipeline hides:

1. **External argument representations.** `externals.reps` is `typePrimRep_maybe (idType i)` — the
   representation of the identifier's *type*, which for a function is its result after full
   application, not its parameter lanes. `Admission.argReps` returns `List.of(Rep.LIFTED)` for
   every non-local variable (`:522`) precisely because it has nothing better. A cross-unit known
   call or PAP needs the callee's parameter reps. The Goal 0006 gap analysis (§1.2 d) already
   flagged this and correctly parked it while the pipeline is one unit
   (`Main.java` refuses mixed units).
2. **Cross-unit constructor descriptors.** `Admission.agree()` (`:277-299`) checks a constructor
   against the *owning module's own document* — only possible because every module of the program
   is compiled in one invocation. With separate compilation there is no sibling document; the
   descriptor must be authoritative in the importing document and verified against a recorded hash.
3. **`interface.imports` covers only same-unit modules** (`Main.hs:212` builds from `ms_home_imps`).
   Cross-package staleness has no representation.
4. **Package-qualified symbols.** `unitString` already gives the unit id; nothing in the spec
   constrains it, and `Codegen`'s naming/link manifest is defined for one unit.

### Can the extensions be frozen up front? Yes — and they should be.

**The argument for contract-first.** Three independent readers must move in lockstep for any key
change (documented in the Goal 0006 gap analysis §5.3 and the Goal 0005 freeze §14): `header.py`
`TOP_KEYS`, `schemas/jstg-v2.schema.json`, `Reader.java` `TOP_KEYS`, and `Export.hs`. The freeze
already *mandates* that "JSTG v2 semantics and version change only in one commit … made before any
code that consumes the change". That rule makes incremental, per-goal contract growth maximally
expensive — every increment costs a spec edit, a schema edit, three reader edits, a fixture
recapture, MANIFEST/SHA256SUMS regeneration and a freeze revision. Five such rounds for Goals
0012–0016 is five of those, serialized, each blocking the goal behind it.

**Concrete proposal — JSTG v3, specified once, implemented incrementally.**

Freeze the following as `docs/spec/JSTG-V3.md` before Goal 0012 starts. Every item is a *shape*
decision that can be made today from the pinned GHC's types, without implementing anything:

1. `REP` gains a structured vec form the reader must not collapse: keep the string
   `vec:<count>:<elem>` (no change to the wire) but make `Rep` in every reader carry `count` and
   `elem`. **Contract change: none. Reader change: mandatory.** This is FE-2 and can land now.
2. `externals` entry gains optional `arg_reps: [REPS, …]` — the parameter lanes of an imported
   binding, from `idType`'s argument types where `typePrimRep_maybe` gives them. Absent means
   "GHC gave no representation", exactly as `reps` does today. Unblocks cross-unit PAPs and
   closes FE-4's external half.
3. `externals` entry gains optional `foreign: OP` — the `CCallSpec` for a `details: "foreign"`
   identifier, reusing the existing `OP` shape from V6.3. No new vocabulary.
4. `constructors` entry gains optional `hash: HASH` — the defining module's ABI hash at the time
   the descriptor was captured, so `Admission.agree()` has something to check against when no
   sibling document exists.
5. `interface` gains `units: [{"unit": string, "hash": HASH}, …]` for cross-package dependencies,
   sorted, alongside the existing same-unit `imports`.
6. `tick` gains an optional payload object per kind — `{"kind": "source", "module": …, "span": …}`,
   `{"kind":"breakpoint","module":…,"id":number}` — replacing today's bare kind string. Declared
   as a feature, so a compiler that refuses `ticks` is unaffected.
7. `requires` gains the feature names the later goals will need (`weak`, `stable`, `foreign-export`,
   `bytecode`, `multi-unit`) **now**, as a closed set, with V2.5 exactness unchanged. A reader that
   refuses an unimplemented feature (FE-3) then gives every future goal a free, loud gate.

Items 1, 2, 3 and 7 are the load-bearing ones; 4, 5, 6 can be declared "reserved, producer must not
emit" until their goal. Reserving a key costs one schema property and one spec sentence; adding it
later costs the full lockstep round.

**What contract-first buys.** With the shapes frozen, frontend work (emit the new fields), validator
work (new rules + fixtures) and backend work (consume them) become three independent slices that can
proceed in parallel against a written contract, which is exactly the delegation model AGENTS.md §
"Multi-agent policy" wants — disjoint, mechanically reviewable slices. Without it, every slice is
serialized behind the next contract amendment.

**What it does not buy, and the honest caveat.** Freezing shapes for constructs nobody has measured
risks specifying the wrong shape — which is precisely the failure ADR 0009 records for JSTG v1
("corpus-bounded"). The mitigation is to freeze only shapes that are *direct transcriptions of GHC
types already in the pinned source* (all seven items above are: `PrimRep`, `Type`'s argument reps,
`CCallSpec`, `Fingerprint`, `UnitId`, `GenTickish`), and to reserve rather than define anything that
would require a design decision. A shape that transcribes a GHC type cannot be wrong about GHC; it
can only be wrong about what the backend needs, and that is recoverable by ignoring a field.

**Recommended sequencing.** (i) Land FE-2/FE-3/FE-5 now — they are reader bugs, not contract
changes, and they convert the whole latent class into loud refusals. (ii) Write `JSTG-V3.md` with
items 1–7 and a version bump to `3.0-draft`, as one commit per the freeze §14 rule, before Goal 0012
opens. (iii) Implement per goal against the frozen text.

---

## (f) Open questions

1. **Is the ADR 0010 transparency evidence provably hook-free?** FE-1 makes the flag
   combination unsafe but every recorded run used `--jstg-no-hook` alone. The evidence directory
   `oracle/0022/evidence/2026-09-14-stg-hook-probe/` was not opened in this review; whether the
   original probe's driver had the same structure is unverified.
2. **Was the `Reader.java` lossiness a deliberate scoping decision?** No comment in `Reader.java`
   or `Jstg.java` says "dropped because Admission refuses it". If it was deliberate, it should be
   stated at each site; if it was not, FE-2 is a genuine oversight. The Goal 0022 completion record
   was not read for this.
3. **Does the pinned GHC's `typePrimRep_maybe` ever return `Nothing` for a binder that reaches the
   hook?** `Export.hs:428-429` makes that a hard module failure. The corpus never triggers it
   (every fixture validates), but a levity-polymorphic binder surviving to codegen-input STG would
   fail a whole module with "representation not known: binder x". Whether that is reachable at all
   on real packages is unmeasured and is the single likeliest Goal 0016 blocker in `Export.hs`.
4. **Is `StgRhsClosure`'s result `Type` reliable enough to be load-bearing?** `type_reps` is
   optional by design, and `Admission.concrete()` treats `boxed` and empty as "may be used at
   another representation". No fixture contains `boxed`, so that arm is untested.
5. **What is the actual memory/time cost of `Export.hs` on a real package?** FE-13 is an
   inference from the data representation, not a measurement. Per AGENTS.md's performance loop it
   must be instrumented before anything is changed.
6. **Should `jstg2` grow the ADR 0010 §5 checks, or should ADR 0010 §5 be amended?** This is an
   operator decision, not a technical one. Leaving it as-is is the only option that is clearly
   wrong.
7. **What is the retirement plan for `patches/ghc/`?** ADR 0010 freezes it as Goal 0002/0003
   records, and `make check` runs 347 of its tests plus 7 committed-dump arms on every invocation.
   That is correct as evidence preservation, but FE-14 shows the coupling is not inert.
