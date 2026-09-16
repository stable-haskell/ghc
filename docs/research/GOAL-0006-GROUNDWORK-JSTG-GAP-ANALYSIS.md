# Groundwork 1/4 — JSTG v2 Contract Gap Analysis for Goal 0006

**Date:** 2026-09-16 · **Status:** research draft for governor/operator review (not a decision)
**Question:** Does JSTG v2 carry everything Goal 0006 (lazy closures, PAPs, black holes, CAFs) needs, or does the contract need amending before 0006 can start?
**Headline answer:** **No spec amendment is needed.** Everything Goal 0006 needs to *describe* programs is already in JSTG v2 and already reaches the documents today — thunk-ness, CAF-ness, arity, and recursion shape are all inferable from existing fields, and the validator already accepts all of it. The gap is purely implementation: named refusal arms in `jvm/compiler` that must flip, and RTS structures that must be built. The real risk is not the contract but the **frozen negative corpus**, which pins today's refusal diagnostics verbatim.

---

## 0. What Goal 0006 requires (baseline)

FACT — `goals/0006-lazy-closures-paps-blackholes-cafs.md:17` requires: call-by-need closure entry, update/sharing, indirections, PAP/undersaturation/oversaturation, recursive/cyclic closure environments, contention-ready black holes, RTS-owned CAFs — "with rigorous state-machine tests". Acceptance criteria at :89-99 (evaluation only on entry, sharing, PAP arity/rep preservation, no host-stack overflow on cycles/BH detection, per-transition fault coverage, CAF module loading without `<clinit>`). Protected surfaces: "Thunk/CAF state-machine contract and VarHandle order table. No `<clinit>` evaluation" (:49-50).

The current runtime is deliberately a strict subset: ADR 0012 refuses "unknown calls, partial and over-saturated application (Goal 0006)" (`docs/adr/0012-dispatcher-execution-abi.md:112-114`); "Thunks, function values, PAPs, black holes and indirections are not part of this version. `Info` reserves kinds for them" (:165-166); "A cycle among [top-level constructors] is refused in this version; Goal 0006 owns static closures and CAFs" (:163-164). Its "Why" section pre-commits the extension shape: "thunks add `Info` kinds and UPDATE frames" (:186-188).

## 1. Inventory — what JSTG v2 carries per binding today

### 1.1 The spec (`docs/spec/JSTG-V2.md`, version `2.0-draft`)

FACT — Header stance: "JSTG v2 describes what GHC produced. It does not say what the JVM backend supports. The compiler decides support per binding (ADR 0012 §8)" (JSTG-V2.md:15-16). So all thunk-relevant GHC data is *recorded*, nothing is *refused*, by the contract.

Per-binding surface, by rule:
- **V5.1 items** (:177-183): each `bindings` element is `{"binds": [BIND,…], "kind": "bind", "rec": boolean}` (non-recursive group has exactly one BIND) or a top-level `string` item. A top BIND is `{"binder": TOPBINDER, "rhs": RHS}`.
- **V5.2 binders** (:186-187): `TOPBINDER = {"exported", "id", "reps"}`; local `BINDER = {"id", "reps"}`. **No arity field, no kind field, no thunk flag on a binder.**
- **V5.3 closures** (:189-196): closure RHS has `args`, `body`, `ccs`, `free`, `kind: "closure"`, `update` ∈ {`reentrant`, `updatable`, `single-entry`, `jumped-to`}, optional `type_reps`. `ccs` ∈ {`current`, `dont-care`, `caf`, `singleton`}.
- **V5.4 constructor RHS** (:198-200): `{"args", "ccs", "con", "kind": "con"}` — no update flag (GHC's `StgRhsCon` has none; §10 :322-325).
- **§10 completeness** (:309-353): `ReEntrant, Updatable, SingleEntry, JumpedTo → reentrant, updatable, single-entry, jumped-to` (:343); binder `Id` → identity + reps + `exported`, "**all other `IdInfo` is dropped**" (:348); `referenced imported Id → externals entry: arity, lf, details, reps` (:353).
- **V9.4 externals** (:301-307): `{"arity", "details", "id", "lf", optional "reps"}`; `LF` ∈ {`function`, `thunk`, `constructor`, `unknown`, `unlifted`, `let-no-escape`, `absent`}. **The only arity field in the contract, and the only place the word `thunk` appears.**

FACT — Scope rules relevant to recursion/cycles: §4 scope (:149-157) — a recursive group's binders are in scope in every `rhs` of the group and in `body`; **V4.2** (:167-169) "A top-level closure's `free` is empty" — so a mutually recursive top-level group (an SCC) is expressed as one `bind` item with `rec: true` whose members reference each other through `app`/`var` uses (V4.1 :159-165), never through `free`. Inside a `let`, a recursive group's binders are entered before the RHSs are checked (validator `jstg2/validate.py:747-750`), so a let-bound cyclic thunk's `free` may name its group siblings.

FACT — V2.4 known features (:63-74) is a closed set {`bignat`, `ffi`, `prim-call`, `profiling`, `rubbish`, `ticks`, `vec`} with **no laziness-related feature**; V2.5 (:76-77) requires it to exactly match occurring constructs. `interface` (V2.7, :85-99) records ABI hashes only.

### 1.2 Does the document distinguish (a)–(d)?

- **(a) thunk-able vs function bindings — not as a field; fully inferable.** INFERENCE: a binding is a thunk iff its RHS is `kind: "closure"` with `args: []` (any `update`, but GHC emits `updatable` or `single-entry`); a function iff closure with non-empty `args` and `update: "reentrant"`; a value iff `kind: "con"` or `kind: "string"`. FACT: the schema fixes these shapes (`schemas/jstg-v2.schema.json:209-235`; `closure.update` enum :216). No jstg2 rule ties `update` to `args` length (no such check in `jstg2/validate.py:629-658`), so the contract permits e.g. a `reentrant` zero-arg closure without complaint — the relation is a GHC invariant, not a validated one.
- **(b) updatable vs non-updatable — YES, explicitly.** FACT: V5.3 `update` (JSTG-V2.md:194-196), §10 row :343, schema enum :216. This is GHC's own update flag, carried faithfully for every closure RHS.
- **(c) top-level CAF vs value — not as a field; inferable with one caveat.** FACT: the frontend maps GHC's CAF cost centre: `frontend/src/GhcJvm/Frontend/Export.hs:442-451` — "GHC gives a CAF a singleton stack of its CAF cost centre even without profiling (measured on the corpus: N01Thunk, S10Unused), so that form is `caf` and declares no feature". So a top-level CAF today appears as `closure` with `args: []`, `update: "updatable"`, `ccs: "caf"`. INFERENCE: `ccs: "caf"` is a *cost-centre observation*, not a contract-level CAF declaration; the reliable contract test is `args: [] ∧ kind: "closure"` at top level. Imported CAFs are visible as externals with `lf: "thunk"` (V9.4 :305).
- **(d) arity — derivable, not recorded, for in-program bindings.** FACT: there is **no `source_arity` in JSTG v2** — that field exists only in the frozen Goal-0004 backend's own IR, with the doctrine "MUST NOT affect lowering" (`backend/lowering/ir.py:141-151`, `lower.py:495-517`, test `test_source_arity_is_not_an_input_to_lowering` `backend/tests/test_lower.py:470-476`; doctrine source `docs/architecture/GOAL-0004-JVM-IR-AND-BLOCK-ABI.md:41-46` "counts **slots, never source arity**"). What `jvm/compiler` does: derives arity from the closure's `args` list (`Admission.java:83-84`; manifest `Codegen.java:1686`). The `externals.arity` field is read (`Reader.java:130`) but used only to recognise nullary constructor workers (`Admission.java:310`); the external's `lf` is parsed and never consulted by admission. INFERENCE: for Goal 0006, arity of any in-program binding is contract-visible as `len(args)`; external argument *representations* are not in the document — relevant only for cross-unit PAPs, which the one-unit pipeline refuses anyway (`Main.java:107-111`).

### 1.3 What jstg2 accepts/refuses

FACT — `jstg2/validate.py` phases: V1.x + canonical (:858-883), schema structure (:222-233), then semantics (V3/V4 scope+resolution, V5 groups, V6 cases, V2.5 features, header rules per `jstg2/header.py`: exact `TOP_KEYS` :29-45/90-91, V2.6 profile :99-116, V2.7 interface :128-150).

INFERENCE — the validator accepts, without any refusal arm: `updatable`/`single-entry`/`jumped-to` closures at any level, zero-argument closures, recursive groups of closures, `ccs: "caf"` anywhere, and externals with `lf: "thunk"`. **The whole lazy-evaluation surface of the contract is already accepted end-to-end by jstg2.**

FACT — positive fixtures already carry thunks: `jstg2/fixtures/pos.C4Rec-O0.json` has 8 updatable zero-arg closures; `pos.C3Clos-O0.json` 3; `pos.C2Data-O0.json`, `pos.F2Lits-O1.json` 1 each; `pos.C3Clos-O1.json` 2 (one top-level, one let-bound). The documents the producer already emits contain lazy bindings; only the Java compiler refuses them.

## 2. Frontend — what Export.hs matches, and what it refuses

FACT — `frontend/src/GhcJvm/Frontend/Export.hs` is total over post-unarise STG ("It decides no support: every construct is serialized, or the module fails with a message", :6-8).
- Top level: `StgTopStringLit` (:217-225), `StgTopLifted` (:226-234); `StgRec` → one `bind` item with `rec: true` (:434-436). **Recursive groups (SCCs) already appear as single `rec:true` items.**
- RHS: `StgRhsClosure fvs ccs upd args body` (:455-471) — emits `update` via `updName` (`ReEntrant→reentrant, Updatable→updatable, SingleEntry→single-entry, JumpedTo→jumped-to`, :479-483), `ccs` via `ccsJ` (:446-451). `StgRhsCon` (:472-477).
- Expr: `StgApp/Lit/ConApp/OpApp/Case/Let/LetNoEscape/Tick` (:485-516).
- All six `failWith` sites (:135-138) are representation- or name-resolution failures (:236, :264-266, :300-305, :359-362, :423-426, :560-565). **None is thunk-relevant.**

INFERENCE — **nothing thunk-relevant is dropped or refused by the frontend.** The only lazy-relevant drops are spec-mandated: all `IdInfo` except reps/`exported` (§10 :348 — GHC's lambda-form info for *local* binders, which would say `LFThunk`, is dropped; thunk-ness must be inferred from `update`+`args`).

## 3. Compiler / RTS readiness

### 3.1 The exact refusal arms that would need to flip (`jvm/compiler`)

FACT — `Admission.java` class javadoc states the subset (:39-53). Arms by Goal-0006 feature:

| Arm | Location | Blocks |
|---|---|---|
| `top-level closure is <update> (a thunk or CAF)` | :111-113 | 1, 2, 7 |
| `top-level closure has no arguments (a function value or CAF)` | :114-117 | 1, 7, function values |
| `top-level string literal (Addr#) is not supported` | :100-102 | 7 (adjacent: `$tc…`/string CAFs) |
| `let-bound closure <id> is <update> (a thunk or function value)` | :389-394 (refuse :393) | 1, 2, 4 |
| `recursive let-bound constructors` | :384-387 | 5 (cyclic data) |
| `local function <id> used as a value` / `join point … used as a value` | :300-305 | 4 |
| `function <id> used as a value` | :321-324 | 4 |
| `unknown call of <local value>` | :555-557 | 4 |
| `call of <f> with n arguments, arity m` (top-level, n==0 or n≠arity) | :572-579 | 4 |
| `call of local function <f> with n arguments, arity m` | :550-553 | 4 |
| `call of <f>, which is not a function` / `call of constructor value <f>` | :595-598, :590-593 | 4 |
| join-point saturation check (`:545-549`) — **stays** (joins are blocks, not closures) | — | — |

Supporting facts: `Admission.top()` classification :83-89 (`FUNCTION` / `STATIC_CON` / **`OTHER`** — a thunk enters the topology only as refused `OTHER`; reachability carries the refusal, :324-325, :596-598). `LocalFunctions.java` gate `cl.update().equals("reentrant") && !cl.args().isEmpty()` (:157, javadoc :32-38) — a let-bound thunk can never become a known function. `Info.kind` values actually emitted today: only FUNCTION/JOIN/RETURN_POINT (+ CONSTRUCTOR, STOP); `Abi` kinds THUNK/PAP/BLACKHOLE/INDIRECTION are never constructed anywhere (repo-wide grep).

### 3.2 RTS structures: existing vs to-build

FACT — **Already exists** (`jvm/rts/src/ghcjvm/rts/`):
- Reserved Info kinds for exactly this goal: `Abi.java:30-39` ("THUNK and later are reserved for Goal 0006"); THUNK=6, PAP=7, BLACKHOLE=8, INDIRECTION=9. Reserved statuses usable for BH waiting: ENTER=1, BLOCK=3, RAISE=5 (:19-28), currently faulted at `Dispatcher.java:45-47`.
- The explicit stack UPDATE frames attach to: `Fiber.java` (`reserve` :68-89, `pushInfo`/`topInfo` :107-129, live extent :175-188). ADR 0012 (:186-188) and `docs/architecture/RTS-SEMANTICS.md:43-56` designate UPDATE/APPLY frames as the Goal 0006 mechanism.
- A heap-value family with the right discipline: `Con.java:11-59` — final fields, Info-tagged, closed shape family. The planned thunk/PAP/BH objects are siblings ("A runtime-private Java object described by an info/shape table", RTS-SEMANTICS.md:24-27; PAPs "retain argument representations and preserve application order" :29).
- RTS-owned static construction, CAF-adjacent, `<clinit>`-free: `Linker.java` reachability before construction (:158-185; class doc :15-28), build-once sharing (`staticValues` :276-291), interned nullary constructors (:328-334), iterative construction via `StaticFrame` (:44-60, :269-325), cycle refusal (:337-340 — the defined refusal Goal 0006 replaces with semantics); `<clinit>` ban enforced at `Loader.java:108-111`.

FACT — **Must be built (none exists):** a closure/thunk heap object with an owner state machine; claim/CAS, waiter registration, update/indirection transitions ("CAS or equivalent single owner claim; waiter registration resilient to owner completion races; acquire observation of completed indirectee; release publication …; owner death cannot wedge a permanent black hole", RTS-SEMANTICS.md:66-77); generic entry dispatch distinguishing evaluated/function/thunk/PAP/indirection/BH/invalid (:30-38); PAP capture + generic apply; a CAF registry with failure/retry (goal 0006 :25, :60); deterministic BH wait abstraction (goal 0006 :43).

## 4. Gap table (the deliverable)

| # | Goal-0006 feature | JSTG v2 current state | Gap classification | Concrete suggestion |
|---|---|---|---|---|
| 1 | Call-by-need closure entry | **Complete**: V5.3 closure `args: []` + `update` (:189-196); producer emits (Export.hs:455-471); jstg2 accepts; fixtures contain them | **None (spec) / compiler + RTS work** | No spec change — thunk-ness inferable from `kind:"closure" ∧ args=[]`. Flip `Admission.java:111-117` and :389-394; add THUNK entry path distinguishing object kinds (RTS-SEMANTICS.md:31-41) |
| 2 | Update / sharing | **Complete for description** (`update` flag); sharing is runtime property | **Compiler + RTS work** | Emit UPDATE frames on the existing explicit stack per ADR 0012 :186-188, RTS-SEMANTICS.md:48; one mutable cell (thunk → evaluated) with a documented VarHandle order table (goal 0006 :49) |
| 3 | Indirections | **Nothing, correctly** — runtime object, not GHC output; INDIRECTION=9 reserved | **RTS work only** | No spec text; optionally one non-normative sentence in the 0006 state-machine doc that INDIRECTION never appears in a JSTG document |
| 4 | PAP / under/oversaturation | **Arity derivable**: in-program `len(args)`; external `arity` (V9.4) | **Compiler + RTS work**; spec change only if PAPs must be built over out-of-unit externals (HYPOTHESIS — carries no external arg reps; out of scope while one-unit, `Main.java:107-111`) | Flip saturation arms :572-579, :550-557, value-uses :300-305/:321-324; add PAP object + APPLY frame (RTS-SEMANTICS.md:51) + generic apply; keep join saturation check |
| 5 | Recursive / cyclic closure environments | **Complete**: `rec:true` groups + §4 scope + V4.2; producer emits both levels | **None (spec) / compiler + linker/RTS work** | Flip `Admission.java:384-387` and `Linker.java:337-340`; cycles among static constructors become thunk-CAF or refused-with-diagnostic per chosen profile; closure cycles terminate via BH detection (AC :92) |
| 6 | Contention-ready black holes | **Nothing needed**; BLACKHOLE=8 + BLOCK=3 reserved | **RTS work** (+ small codegen: claim/update around thunk entry) | Build BH owner/waiter state per RTS-SEMANTICS.md:66-77, §7 waiters (:85-87); deterministic wait harness explicitly allowed (goal 0006 :43); shares the feature-1 entry path |
| 7 | RTS-owned CAFs | **Inferable today**: top-level `closure` `args:[] ∧ updatable`, corroborated by `ccs:"caf"` (Export.hs:442-451); imported CAFs = externals `lf:"thunk"` | **Compiler + linker/RTS**; spec change not required. HYPOTHESIS: add one *Bound* note to V5.3 that `ccs` MUST NOT be used to decide CAF-ness (a clarification, not new surface) | Flip :111-117 so a top-level thunk gets a registry entry (manifest `kind:` gains `"caf"`, Codegen.java:1675-1692); extend Linker static machinery to store a *suspended entry Info* instead of a finished `Con`, plus failure/retry policy (goal 0006 :60, :94) |

**Summary:** no rule in JSTG-V2.md needs new normative text for the seven features. New document surface would appear only if the operator chose (a) a binding-level `kind:` field (schema V5.1/V5.2 change + all fixtures recaptured) or (b) external argument reps for cross-unit PAPs — neither is required.

## 5. Risks — where flipping arms conflicts with frozen things

1. **`oracle/0005` frozen negatives encode today's refusal arms verbatim.** FACT — `oracle/0005/corpus/*/EXPECT` files pin `phase: link, status: 5` and a diagnostic substring (`scripts/goal0005_negative.py:206-218`): "top-level closure is updatable" (N01Caf), "let-bound closure … is updatable" (N01Stream, N01LazyField), "let-bound closure … is reentrant" (N02Lambda, N02Partial), "function … used as a value" (N02RecursiveApply), "unknown call of …" (N02Stored). Also `tests/e2e/test_execution.py:178-194` (N01Thunk/N02Unknown/N05Cycle, exit 5, no jar) and `tests/goal0005/test_audit.py:93-96` (an admitted thunk is an audit violation). `oracle/README.md:4-8`: `expected/` is coordinator-owned; implementation slices may not edit it. **Consequence:** flipping arms requires the freeze's invalidating-revision machinery (`GOAL-0005-FREEZE.md:387-439` §14 revisions 1–2 precedent), not a silent edit.
2. **The jstg2 spec guard makes any spec text change expensive.** FACT — `jstg2/test_fixtures.py:6-46`: every `**Vx.y —` rule needs positive AND negative fixtures; positives are byte-exact frontend captures. 181 fixture files. Any new rule forces spec edit + validator + schema + frontend + recapture + MANIFEST/SHA256SUMS. **If JSTG v2 stays unchanged (the recommendation), none of this fires.**
3. **New keys land in three readers at once** (if ever needed): `header.py TOP_KEYS` (:29-45), schema `required` (:8), `Reader.TOP_KEYS` (:60-61, `exactKeys` check :67, refuse :151-155), frontend (`Export.hs:168-182`). Nested shapes are gated by the schema's `additionalProperties: false` (jstg2 is the gate); top-level keys must move in lockstep. V2.7 precedent: commit `6509ac68` did spec + pins + frontend + validator + readers + re-captured fixtures + freeze §14 rev 2 in one commit, and the freeze now mandates exactly that pattern ("JSTG v2 semantics and version change only in one commit … made before any code that consumes the change", `GOAL-0005-FREEZE.md:423-439`).
4. **Frontend-output pins beyond jstg2**: `tests/e2e/test_jstg_export.py` (13 tests) and the profile test against `profiles/initial-profile.json` (Export.hs:142-143) — only relevant if the frontend changes (none needed for 0006).
5. **Version string stays `2.0-draft`**: V2.7 changed nothing about that (`Abi.JSTG_ABI = "jstg-2.0-draft"`, `Abi.java:13`; `Reader.java:71-73`; `header.py:112`). If 0006 ever amended binding shapes, the operator must decide `2.0-draft` vs version bump under the §14-rev-2 rule.

## 6. Bottom line for sequencing

Goal 0006 can start with **zero contract changes**: the work is (1) the freeze-revision commit that re-classifies the N01/N02-family negatives as the laziness boundary moves (per §14 machinery), (2) compiler-side admission flips with their replacement diagnostics, (3) the RTS thunk/PAP/BH/CAF build (companion document 02 covers the ordering groundwork). A small optional spec *clarification* (a V5.3 Bound note on `ccs`) can ride the §14-rev-2 pattern if the operator wants it, but it is not load-bearing.
