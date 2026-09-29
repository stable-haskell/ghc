<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0016: Amend ADR 0012 §8: link module import cycles per strongly connected component

- **Status:** Accepted (governor commit 2026-09-28; verdict `coord/verdicts/XS-R2-ADR-R3-aa2f6892.md`; fresh adversarial review F1–F7 applied and verified)
- **Date:** 2026-09-28
- **Goal:** XUNIT cross-unit linking (Hello STRICT-linking path)
- **Amends:** ADR 0012 §8 one rule only — the line "Module import cycles
  (`hs-boot`) are refused in this version."
  (`docs/adr/0012-dispatcher-execution-abi.md:183` at `aa2f6892`) —
  and the ADR 0012 §7 sentence "A cycle among them is refused in this
  version." (`:162-164`), superseded by the exact replacement text in
  §3 item 3 (XS-OD-2); ADR 0012 §7 bullet 4 ("indirections are not part
  of this version") is superseded for link holders only
- **Does not amend in place:** the accepted ADR 0012 body; this document is
  the sole normative supersession of those two rules once Status is accepted
- **Refines:** ADR 0012 §1 (§1 table-timing sentence refined for every
  module — §2 item 3; XS-OD-1 one fill rule);
  INV-STACK-001..003 (linking still completes before any block runs).
  The rest of §8 besides the amended rule is unchanged (see Amends).
- **Implements operator decision:** item 1 in
  `coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md:7-9` (admit
  `hs-boot` cycles, link per strongly connected component; fresh
  adversarial review before acceptance per AGENTS rule 7)
- **Research basis (evidence, not authority):**
  `coord/reviews/XUNIT-LINK-NOTE-aa2f6892-REVIEW.md` §XU-1 (`:51-74`),
  probes E5–E6 (`:44-46`)
- **Revision history:** round 2 (2026-09-28) answers the §8 adversarial
  review A8-1..A8-9 per verdict R1–R9
  (`coord/verdicts/ADR0012-S8-aa2f6892.md`) and the operator addendum
  SCC-D1..D4 (`coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md`);
  only the §1 header line above, Decision §1 (one sentence), §2/§3/§4/§6,
  and Consequences changed — every other section is byte-identical to
  round 1. Round 3 (2026-09-28) merges the R2 delta findings A82-1..A82-4
  (`coord/verdicts/ADR0012-S8-R2-aa2f6892.md`), the XS-OD-1 one-fill wording
  (§1/§7) and the XS-OD-2 intra-module constructor-cycle rule (§2 item 7,
  §3 item 3, §6); only the header lines above, Decision §1 (two
  sentences), §2 items 3 and 7, §3 item 3, §4, §5, §6 and Consequences
  changed. Fold-ins (2026-09-28) per verdict
  `coord/verdicts/XS-R2-ADR-R3-aa2f6892.md` over review
  `coord/reviews/XS-R2-ADR-R3-REVIEW.md` (XR-8..XR-11): §2 item 1
  (static-owner edges, one-pass build), §3 item 3 (exact §7
  replacement text), §4 (TL-9 prerequisite), Consequences
  (every-module timing), and the header Amends/Refines lines above;
  nothing else changed. Acceptance fold-ins (2026-09-28): fresh
  adversarial review F1–F7 (SCC-graph term, fill-timing reconciliation,
  §7 cross-reference pin, precedent-cite deletion, scope-line
  completion); nothing else changed.

**Acceptance record.** This document was committed as ADR 0016 by an
operator-authorized governor commit after the verdict-ordered text fixes
(XR-8..XR-11) and one fresh adversarial review of the fixed text (F1–F7,
all applied; operator decision item 1; AGENTS rule 7). It is the sole
normative supersession of the two amended rules; the historical ADR 0012
file stays byte-identical as an audit trail.

**Labels.** FACT = read from the tree at `aa2f6892` (worktree
`jvm-ghc-wt-xunit-link-note`, branch `agent/grok/xunit-link-note`,
read-only use) or from the cited gates record. INFERENCE = derived from
source, not executed. Every tree claim cites `file:line`.

## Context

Accepted ADR 0012 §8 (FACT —
`docs/adr/0012-dispatcher-execution-abi.md:168-183`) currently ends with:

> Module import cycles (`hs-boot`) are refused in this version.
> (`:183`)

The rest of §8 (FACT — `:170-182`) is: per-module link manifests; the
compiler refuses unsupported bindings one at a time (module-wide refusal
is forbidden because every module carries `Addr#`-based Typeable
bindings); the linker loads modules in dependency order, computes
bindings reachable from the program entry, resolves each import a
reachable binding uses with kind/arity/representation checks while
leaving unreachable imports unresolved; and a missing identity, a
mismatch, or a reachable refused binding stops the link with the recorded
reason before any block runs.

The linker cannot represent a cycle even apart from the refusal (FACT):
`plan()` throws when its `planning` set sees a module twice
(`jvm/rts/src/ghcjvm/rts/Linker.java:258-261`), and `instance()`
constructs each module's `Code` with the `Info[]` of imports that are
**already instantiated** (`:365-377`, built at `:368-371` from
`instances.get(...)`, constructed reflectively at `:377`).

The XUNIT adversarial review establishes (FACT — review `:44-46`,
probes E5–E6): the Hello link closure is 143 modules, and **22 of the 24
`hs-boot` modules are in that closure** (34 `{-# SOURCE #-}` imports).
INFERENCE (source-traced — review `:63-67`): a reachable cycle exists on
the Hello path — `Err.error` → `Exception.errorCallWithCallStackException`
(`Err.hs:29,36`, SOURCE import) → `toExceptionWithBacktrace` →
`Backtrace`/`Show`/`OldList` → `Err.errorWithoutStackTrace`, plus
`Base` → SOURCE `IO`, `Num`, `Real` (`Base.hs:334-340`). Consequence
(INFERENCE — review `:68-69`): as soon as `error` is reachable — and
`error` is reachable from nearly every library function — the link
refuses. Hello cannot link under STRICT linking without admitting
cycles. Binding-level confirmation of the exact reachable cycle is still
blocked on the X0 frontend fix (review XU-2 `:76-93`; the pinned
frontend panics at node 58 of 231 and writes no documents).

Operator decision item 1 (FACT — verdict `:7-9`) resolves the review's
raised decision 1 (review `:262-263`): amend ADR 0012 §8 to admit
`hs-boot` cycles, linked per strongly connected component, with a fresh
adversarial review of the amendment text before acceptance.

## Decision

### 1. The amended rule (exact replacement text)

On acceptance, the ADR 0012 §8 rule at `:183` is **superseded** by the
rule below. All other §8 rows (`:170-182`) and every other ADR 0012 section
are unchanged by this ADR, except the §1 table-timing sentence refined in
§2 item 3 (XS-OD-1: every module) and the §7 sentence at `:162-164`
amended by the exact replacement text in §3 item 3 (XS-OD-2: intra-module
cycles admitted; the cross-module refusal, owned by Goal 0006, stays);
§7 bullet 4 is superseded for link holders only (§3 item 3).
Readers of
ADR 0012 must treat the superseded rule as replaced by this section; the
historical ADR 0012 file is left byte-identical as an audit trail.

> **Amended rule.** Module import cycles (`hs-boot`) link per strongly
> connected component (SCC) of the SCC graph (§2 item 1): the linker
> plans each SCC as one unit, instantiates every class in the SCC, then
> fills the SCC's import tables. A cycle that is internally inconsistent
> — a missing identity, a kind/arity/representation mismatch, or a
> reachable refused binding within the SCC — still stops the link with
> the recorded reason, naming the exact module and binding, before any
> block runs.

### 2. Linker design shape (mechanism only, no code)

The SCC-linking slice reshapes `plan()` and `instance()`; `reach()` is
unchanged. The existing phase structure is the scaffold: `plan()` at
`Linker.java:248`, `instance()` at `:346`, the `Plan` record at `:49-50`
(`importModules`/`importLabels` edges), and the iterative `ModuleFrame`
(`:71-84`, "phase 0 expands imports; phase 1 finishes the module") which
already keeps long import chains off the Java stack (RC-10).

1. **Edges.** SCCs are computed over every reachable cross-module
   reference that needs the target module's instance: one edge per
   manifest import whose target binding is reachable and accepted
   (`:267-297`), **plus** one edge per reachable cross-module CAF
   static (a `"caf"` static whose owning module differs from the
   importing module), **plus** one edge per reachable cross-module
   static-constructor reference that needs the target owner's instance
   — a function, CAF, or constructor value inside a reachable static
   constructor whose owning module differs from the importing module
   (the XS-4 hole: in p2, E's manifest has no D import, so D is
   otherwise never instantiated). The instantiation set is all owners
   of reachable import targets, CAF statics, and function/CAF values
   inside reachable static constructors, taken transitively; these
   references are SCC edges, not inclusion-only. (The import + CAF +
   static-owner edge set is called **the SCC graph** below.)
   Rationale (FACT —
   review A8-1, probes P0/P1): a
   cross-module CAF reference today creates no import edge — the
   importer records a `"caf"` static (`Codegen.java:2704-2731`) while
   the owner's module is neither planned nor instantiated from the
   importer (edges come only from `importModules` at `:325-330`) —
   and the slot links as `null` (`Linker.staticValue` returns `null`
   for `"caf"` at `Linker.java:396-398`; only the owner's own
   `cafLabels` are filled in `<init>` at `Codegen.java:428-447`,
   collected from its own bindings at `Codegen.java:312-317`). Without
   CAF edges a cycle closed through a CAF is not seen as a cycle, and
   the intra-SCC CAF slot would stay `null` even after the §4 fix (the
   fix needs the owner's `Thunk`, which exists only after the owner's
   constructor runs). Under A82-1 plus the one post-instance pass, CAF
   and static-owner references need the owner only to be
   **instantiated**; extra-SCC CAF/static-owner ordering comes from
   SCC-DAG topological order via these edges; intra-SCC ordering comes
   from the fill pass. Static constructors needing an instance are
   built in the one
   post-instance pass (XS-OD-1), not in `plan()`: a function field
   needs `Pap.ofFunction(owner.info(label))`, so it needs the owner's
   *instance*, and `instance()` follows static-owner edges (XS-4).
   Reachability-gated resolution is unchanged — unreachable imports,
   unreachable CAF statics, and unreachable static-constructor
   references contribute no edges and may stay unresolved, exactly as
   §8 `:177-180` requires.
2. **`plan()` per SCC.** The `planning`-set refusal (`:258-261`) is
   replaced by SCC discovery over the SCC graph
   (Tarjan index/lowlink carried on the existing explicit
   `ModuleFrame` stack, preserving RC-10: no Java recursion). SCCs
   plan in topological order of the SCC DAG. Within one SCC, every
   member passes the existing per-module checks — manifest presence,
   import kind/arity/`arg_reps` agreement (`:270-288`), result-reps
   agreement (`:289-295`), unit/module namespace check and loader
   verification (`:311-317`) — before any member's `Plan` is
   published. A singleton SCC with no self-edge plans exactly as
   today. Import signatures (kind, arity, `arg_reps`, `result_reps`,
   CAF-ness) come only from the defining module's JSTG in the same
   compiler program — never from `hs-boot`-derived externals (FACT —
   today `Codegen.importLoad(f, callee)` derives the record from the
   callee's real closure at `Codegen.java:2648-2658`; the program is
   "module name to document, all in one unit" at
   `Admission.java:91-95`; out-of-program references are refused at
   `Admission.java:411-427, 865-870`). Rationale (FACT — review A8-4,
   probe P2b): through a `SOURCE` import the importer's JSTG external
   is the boot view (`arity 0`, `lf "absent"`, `reps ["lifted"]`)
   while the real binding may be arity 1 with `arg_reps ["int"]`;
   GHC itself checks boot/real type consistency when compiling the
   real module, so a source-level mismatch never reaches JSTG and any
   such mismatch at link time is a tampered manifest (§6). All
   members of one SCC are compiled in one program invocation (true
   for one unit today).
3. **`instance()` per SCC.** SCCs instantiate in the same topological
   order, so every extra-SCC import resolves from an already-instantiated
   SCC as today (`:368-371`). Within one SCC the linker works in two
   phases. First it allocates each member's `Info[]` import table (static
   tables were allocated in `plan()`, FACT — `Linker.java:299-305`) and
   constructs every member's
   `Code`, passing the tables in through the unchanged constructor
   descriptor (`Codegen.java:396-403`); intra-SCC import slots and
   intra-SCC CAF static slots are still blank at this point. Then —
   once all member `Code` objects exist — the linker itself fills each
   member's intra-SCC import slots from the sibling instances'
   `info(label)` (the abstract accessor at
   `jvm/rts/src/ghcjvm/rts/Code.java:22-24`) and each intra-SCC CAF
   static slot from the owner's CAF cell, obtained by the linker as
   `CafRegistry.RUNTIME.putIfAbsent(<defining key>, new
   Thunk(owner.info(label)))` after the owner is constructed
   (INFERENCE/decision — A82-1: the owner's `<init>` registers no cell
   for a CAF its own statics table never names, FACT —
   `Codegen.java:430-433`, so the fill cannot read "the registered cell";
   P1's `PA.link.json` has `"statics": []`). The defining key is the key
   the owner's `<init>` uses (`doc.module() + "." + id.key()`, FACT —
   `Codegen.java:437`), so owner and importers share one cell; the exact
   form is fixed by CAF-XMOD. In the amended rule's phrase "fills the SCC's
   import tables", the tables include the intra-SCC CAF static slots.
   There is no generated import-fill step: the linker only writes
   elements of arrays it allocated and passed in (import tables in
   `instance()`, static tables in `plan()`); the same rule covers the
   X-statics deferred static build, which fills statics-array slots after
   construction. Linker-built `Con` objects are not written after
   `Con.make` (FACT — `Linker.java:425`). The generated
   `imports` field stays `private final Info[]`
   (`Codegen.java:369`); the constructor only stores the array
   references (`Codegen.java:401-403`) and blocks read
   `imports[index]` lazily at use (`importLoad` at
   `Codegen.java:2660-2666`). **Codegen invariant:** a generated
   constructor never reads, copies, or indexes its import table, and
   never reads a foreign CAF static slot (its existing `statics` use
   is write-only, to its own `cafLabels` slots — FACT,
   `Codegen.java:428-447`, which reads only `infos`). The invariant
   is checked by a bytecode scan of every generated `<init>`: no
   `getfield imports` and no `aaload` on the passed-in import table read
   through the parameter local (`aload_1 … aaload`) or through the field
   (FACT — `<init>` legitimately uses `aaload` on `infos` at
   `Codegen.java:441-443` and receives the import table as local 1 at
   `:402`, so a plain rule misfires either way), with a planted control
   for each form that the scan must catch (§6; cf. the AC10
   `hidden_state` gate at `tests/e2e/test_execution.py:113-121,
   264-271`, which flags `putfield` outside `<init>` but would not
   catch an `aastore` from generated code — hence the dedicated
   `<init>` scan). The same parameter-aware rule applies to the statics
   table when X-statics adds it. **ADR 0012 §1 refinement (XS-OD-1 one
   fill rule, all modules):** the §1 sentence "receives its resolved
   import and static tables from the linker" (`0012:59-60`) is refined for
   every module — import and static tables may be filled after
   construction and before any block runs, and are never read in `<init>`;
   in particular, statics-array slots are filled by the linker after all
   instances exist, in one pass inside `link()` before it returns, also
   in `--link-only`. One mechanism serves CAF-XMOD, cycles and static
   constructors. CAF static slots are filled both per-SCC in
   topological order and by the global one-pass fill; both writes use
   the same idempotent `putIfAbsent` on the defining key, so the two
   timings coincide on one cell. **§7 build-order wording (XS-OD-1):**
   §7's "built …
   in dependency order" includes instance dependencies — static
   constructors are built after the instances they need.
   (The round-1 "§1 Code constructor contract unchanged" claim is
   corrected accordingly: the constructor still runs no Haskell code
   and has no `<clinit>` — FACT, `0012:59-61` — but table-resolution
   timing is explicitly two-phase — within an SCC per round 2, every
   module per the XS-OD-1 refinement above.) The existing
   publication note (FACT — `Code.java:11-14`: the linker publishes
   `Info` objects to a fiber only after construction, on the linking
   thread) extends to cover the fill phase: publication to any fiber
   happens only after the whole SCC is filled. **Happens-before:**
   all fills happen-before the first fiber run through program order
   on the linking thread plus the `Thread.start`/scheduler hand-off
   to later carrier threads; the launcher links, then creates the
   first `Fiber`, on the same thread (FACT —
   `Main.java:95-140`). Linking never runs concurrently with any
   fiber. The final-field freeze covers the array references, not
   the post-construction element writes, so any future concurrent or
   lazy linking needs an ADR 0013-style release/acquire publication
   (INV-RTS-004); no fence is added now.
4. **`reach()` unchanged.** Binding-level reachability already tolerates
   cycles: it is a worklist over a `reachable` visited set (FACT —
   `Linker.java:213-240`). No change is needed there.
5. **Determinism.** SCC discovery order is independent of `HashMap`
   iteration (seed from the entry; members sorted by module name);
   members plan, instantiate, and fill in that deterministic order so
   repeated links of the same inputs produce the same `Info` tables
   and byte-identical refusal text for the same inconsistent SCC (the
   first-reported refusal is deterministic). Class naming is
   unaffected: one class per module at `hs/<unit>/<module>`.
6. **Safe-point invariant untouched.** Linking still completes before any
   block runs (§8 `:181-182`, carried into the amended rule), so no
   fiber, frame, or safe-point state is involved (INV-STACK-001..003
   unaffected). Linking runs on one thread and never concurrently with
   any fiber (the item-3 happens-before rule).
7. **Intra-module constructor cycles (XS-OD-2).** `plan()` computes
   per-module constructor SCCs over `static_defs` (deterministic: members
   sorted, the item-5 rule). A constructor SCC wholly inside one module
   links: in the one XS-OD-1 fill pass the linker allocates one holder per
   member, builds each member `Con` whole (final fields unchanged) with
   holder references in back-edge fields only, publishes each holder to
   its built `Con` exactly once on the linking thread, then fills the
   statics-array slots. Any constructor cycle with a cross-module edge
   stays refused (§3 item 3). Publication reuses the item-3 happens-before
   rule (program order on the linking thread plus `Thread.start`/hand-off;
   no fiber or carrier runs during link; no new fence); the holder form
   (recommended: a link-time `Thunk` pre-published to `INDIRECTION`) is
   fixed by the X-statics slice per `coord/tasks/X-STATICS-DESIGN.md`
   Round 2, which this item follows.

### 3. What stays refused (the refusal rule)

STRICT linking is otherwise unchanged. The following still stop the link
with the recorded reason before any block runs:

1. **Self-inconsistent SCCs.** A missing identity, a kind/arity/`arg_reps`
   /`result_reps` mismatch, or a reachable refused binding anywhere in
   the SCC — including across the cycle edge — refuses the link. The
   diagnostic names the exact importing module, the exact imported
   identity, and the reason (the §8 `:181-182` rule, applied at SCC
   planning granularity but reported at binding granularity).
2. **Cross-unit SCCs** (operator SCC-D2). An SCC whose members span more
   than one unit refuses with `cross-unit module cycle through …` and a
   deterministic member list. (Only reachable from mismatched or
   tampered artefacts — INFERENCE, review A8-5 — but the refusal keeps
   the integrity signal the linker currently gets for free. Package
   dependencies are acyclic and every SCC edge kind implies a
   source-level module import, so a mixed cross-unit cycle still
   implies mismatched or tampered artefacts.) The linker
   does not verify that each cycle edge closes through a `{-# SOURCE #-}`
   import: no schema field records it, and adding one is a protected
   JSTG change that is not needed.
3. **Constructor cycles.** Intra-module top-level constructor cycles link
   via final-after-link indirection (operator XS-OD-2; §2 item 7, §6):
   each cyclic static is built whole with final fields and the `Con`
   final-fields rule is unchanged. Cross-module top-level constructor
   cycles via `hs-boot` stay refused as target-defined behaviour until
   Goal 0006 static closures land (operator SCC-D3; re-measured with the
   census after X0, now counting supported intra-module cycles separately).
   CAF linking edges and fill are defined in §2, with the acyclic CAF fix
   as the §4 prerequisite. Intra-SCC static references that form a
   cross-module constructor cycle remain refused under §7.
   **Exact replacement text for the ADR 0012 §7 sentence at `:162-164`
   ("A cycle among them is refused in this version"):**

   > A cycle among them within one module links: each member is built whole
   > with final fields, and a field naming a not-yet-built member holds a
   > link-time indirection published to that member before any block runs
   > (see §2 item 7 of this amendment). A cycle with an edge across
   > modules is refused (Goal 0006). No block may elide ENTER on
   > strictness or tag evidence while such indirections exist.

   ADR 0012 §7 bullet 4 ("indirections are not part of this version") is
   superseded for link holders only. Rationale for the "of this
   amendment" deviation from the XR-9 suggested text: ADR 0012 §2 is
   "The fiber machine" with unnumbered bullets, so the bare "§2 item 7"
   would misresolve; the phrase pins it to Decision §2 item 7 of this
   document.
4. **Per-binding compiler refusal granularity** (FACT — §8 `:173-176`):
   refused bindings still emit no code and are still recorded with their
   reason; no module-wide refusal.
5. **Unverifiable classes and namespace violations** (the `:311-317`
   checks): unchanged, still per module including SCC members.
6. No stub, relaxed, or partial link is introduced: anything reachable
   and not accepted refuses, exactly as §8 requires.

### 4. Ordering constraint

The SCC-linking slice (review's X-cycle) lands **before any differential
that reaches `error`** (INFERENCE — review `:70-73` and ordering
`:228-238`: X0 frontend fix and XU-3/XU-4 gates first, then X1/X2, then
X-cycle, then X-roots before H3). Rationale: `error` is reachable from
nearly every library function (INFERENCE — review `:68-69`), so any
differential past trivial pure functions hits the current `:258-261`
refusal without this slice.

The acyclic cross-module CAF fix is a prerequisite slice (code WP
**CAF-XMOD**, owned by Goal 0006, which owns CAFs per ADR 0012 §7) that
is its own slice, integrated before X-cycle (operator SCC-D4: "CAF-XMOD
is its own slice, integrated before X-cycle"). It is recorded here as
a defect, not a refinement: probe P1 (FACT — review A8-1, `:31-41`)
shows a reachable reference from module B to a CAF owned by module A
linking cleanly and then faulting at run time (`ENTER of
non-closure: null`, rc 4) where native GHC prints `12`. Reproducer:
module `PA` owns `table = mkBox 7#` (CAF, `NOINLINE mkBox`); module
`PB.entry` uses it (`entry n = case table of Box x -> x +# n`);
`ghc_jvm.py build -O0`, `run … PB.entry 5` faults; `PB.link.json`
shows `"imports":[]` with a `"caf"` static for `PA.table`. The CAF-XMOD
slice carries P1 failing-first; X-cycle then extends the same fill to
intra-SCC CAF slots (§2 item 3) and must not land first.

The TL-9 fix is a prerequisite slice for the XS-OD-2 part of X-statics
only (review XR-1/XR-11): a zero-argument application of a local lifted
variable in tail position must ENTER its result (today it returns the
raw reference, and `q14` faults with `ClassCastException` where native
prints `45`). X-cycle import-SCC linking does not depend on it;
intra-module constructor cycles do, because a linked holder can come
back as a thunk's result. The TL-9 slice lands before the XS-OD-2 part
of the X-statics code WP, with `q14` failing-first and `q15`
(`tail`-CAF over `xs = 1 : xs`, native `6`) as the X-statics positive
that kills a reverted fix.

### 5. Explicit non-goals

- No change to per-binding refusal granularity (§2 item 3 above restates
  it as preserved).
- No change to reachability-gated resolution: unreachable imports,
  CAF statics, and static-constructor references still contribute no
  SCC edges and may stay unresolved.
- No change to strict linking otherwise: still a single program-entry
  root until the X-roots slice lands (RTS root set / CP-2 retirement is
  review XU-5, a separate operator decision); no relaxed linking, no
  stubs (cf. review XU-10: refusal reporting improvements are
  deterministic-report tooling, not relaxed links).
- No M4/hash-gate change (review XU-4, operator decision item 2 — a
  protected JSTG schema matter, separate amendment if any).
- No frontend X0 change (review XU-2 — the panic fix is a prerequisite
  slice, not this rule).
- No `foreign import prim` / RTS-intrinsic `ccall` policy (review XU-6,
  still open per the verdict `:21-23`).
- No build-model or platform-profile change (operator decision items
  3–4).
- No change to §7 values/constructors beyond the §3 item 3 intra-module
  cycle rule (XS-OD-2), and no change to the frames, dispatcher, fuel, or
  stack-limit sections of ADR 0012.

### 6. Tests

Erratum 1 (below) amends this section (E1.1 XS-OD-3, E1.2 ADR 0013
§1, E1.3 CafRegistry, E1.4 fill rule); read them together.

Required of the SCC-linking slice (the slice, not this text, carries
them). Every new behaviour below is failing-first per AGENTS rules;
probes P0/P1/P2/P2b are FACT from the §8 review (`:31-41`).

- Positive (P2, failing-first): the user `hs-boot` cycle links and
  runs. Fixture: `CA.hs-boot` (`f :: Int# -> Int#`), `CA` importing
  `CB`, `CB` with `import {-# SOURCE #-} CA (f)`; today the driver
  writes both documents and the link refuses with `module import
  cycle through [CA, CB]`. The fixture ships its `.hs-boot` and the
  harness passes it to the driver (the harness today only globs
  `*.hs` — FACT, `tests/e2e/test_execution.py:51-52` — so the slice
  extends it). Expected output is the native-GHC differential.
- Positive: a cyclic module pair (mutual `{-# SOURCE #-}` imports,
  modelled on the `Err`↔`Exception` shape) links and runs a
  differential that reaches `error`.
- Positive: a three-module cycle links; a self-importing module links
  via a synthetic-manifest test (GHC forbids self-import even with
  `SOURCE`, and intra-module calls never become manifest imports —
  FACT, `own` → `infoLoad` at `Codegen.java:1130-1157` — so no
  source-built self-import fixture exists).
- Positive (CAF, failing-first): P1 as the acyclic regression — the
  cross-module CAF reference (`PA` owns `table`, `PB.entry` uses it)
  links and `PB.entry 5` prints `12` (native parity; today it faults
  with `ENTER of non-closure: null`) — plus an intra-SCC CAF case: a
  boot-exported CAF modelled on `divZeroException` (which
  `Exception/Type.hs-boot` exports across a cycle edge — FACT,
  review A8-1: `Exception/Type.hs:311-315`,
  `IO/StdHandles.hs-boot`, `StdHandles.hs:49-53` in the pinned
  source) resolves inside the SCC instead of staying `null`. The
  acyclic P1 case belongs to the CAF-XMOD slice (§4) — its own slice,
  integrated (green) before X-cycle.
- Negative: an SCC with a missing identity refuses, naming the module
  and identity; an SCC with a kind/arity/reps mismatch across the cycle
  edge refuses with both sides quoted; an SCC containing a reachable
  refused binding refuses with the recorded reason. The boot/real
  mismatch case is a tampered manifest (an arity-0 import of an
  arity-1 target across a cycle edge — the P2b boot view versus the
  real `arg_reps ["int"]`), and the diagnostic quotes both sides
  (import signatures come only from the defining module's JSTG per §2
  item 2, so a source-level mismatch never reaches the linker).
- Negative (cross-unit, SCC-D2): an SCC whose members span more than
  one unit refuses (`cross-unit module cycle through …`) with a
  deterministic member list; repeated links produce byte-identical
  refusal text.
- Negative (constructor cycle, SCC-D3): a cross-module top-level
  constructor cycle via `hs-boot` still refuses under §7 as
  target-defined behaviour until Goal 0006 static closures.
- Positive (intra-module constructor cycle, XS-OD-2, failing-first):
  `xs = Cons 5# xs` links and `entry 5` prints `15`; `xs = 1 : xs`
  links and prints `7`; the `numberToFixed_xs` shape (`xs = C d xs`
  with a dictionary element) links and prints `12` — each at `-O0` and
  `-O1` against the native differential (values captured in
  `coord/tasks/X-STATICS-DESIGN.md` Round 2, recaptured by the tool on
  the pinned oracle). Tail pointer identity (`reallyUnsafePtrEquality#`
  of tail vs whole, native `1`) is measured on the JVM and any
  divergence is filed as classified, never silently blessed.
- Negative (Hello-gate): the pre-slice `:258-261` refusal is gone only
  for consistent cycles — `SelfCheck.java:452-457` ("two-module import
  cycle is refused (RC-10 control)", a consistent cycle at `:478-489`)
  is inverted to "links" in the X-cycle commit, explicitly authorized
  by acceptance of this ADR (operator SCC-D1; the behaviour change is
  the decision, not a weakening per INV-TEST-003), with a replacement
  negative in the same commit: the same cycle with an arity mismatch
  on the back edge still refuses.
- Codegen invariant: a bytecode scan of every generated `<init>`
  asserts no `getfield imports` and no `aaload` on the passed-in
  import table read through the parameter local or the field (the §2
  item-3 invariant), with a planted control for each form that the
  scan must catch.
- Determinism: SCC discovery order is seeded from the entry with
  members sorted (independent of `HashMap` iteration); repeated links
  of the same cyclic inputs produce identical `Info` tables and
  byte-identical refusal text for the same inconsistent SCC (an
  ordering-insensitive comparison alone cannot detect order
  nondeterminism).
- RC-10 preserved: a long import chain ending in a large SCC links
  without Java-stack growth (explicit-stack property, `-Xss256k`
  probe).

## Consequences

- Hello STRICT linking is unblocked at the link layer for the 22
  `hs-boot` closure modules (FACT — review `:44-46`): consistent cycles
  link; inconsistent ones still refuse with binding-level reasons.
- The `planning`-set refusal at `Linker.java:258-261` is retired and
  replaced by SCC discovery; `instance()` gains the construct-then-fill
  two-phase step per SCC, performed entirely by the linker on arrays it
  allocated (no generated-code change, no loader-verification scope
  change, no AC10 impact). `reach()` and manifests are unchanged in
  force; the §1 Code constructor contract is refined only on
  table-resolution timing (resolved after construction, before any
  block runs — §2 item 3), for every module (XS-OD-1).
- Acceptance unblocks scheduling X-cycle before the first `error`-
  reaching differential; it does not unblock library JSTG production
  (X0 frontend panic) or piped-Hello output (X-roots) — those stay on
  their own slices.
- The XS-OD-1 one fill rule and the XS-OD-2 intra-module cycle rule are
  part of this amendment: every module's statics-array slots fill in one
  linker pass after all instances exist (also in `--link-only`), and
  intra-module constructor cycles link; the §7 cross-module refusal and
  Goal 0006 ownership of static closures stay.

## Rejected alternatives

- Keep the `:183` refusal and break cycles by refactoring `ghc-internal`
  sources (rejected: the 22 `hs-boot` modules are the pinned upstream
  build's own structure; forking the library's module graph invites
  ABI drift and contradicts the XU-3 use-the-installed-sources rule).
- Per-module lazy/proxy `Info` stubs resolved on first use (rejected:
  defers a link-time refusal to run time, violating §8's
  before-any-block-runs rule and complicating the safe-point story).
- Whole-program single-plan linking instead of per-SCC plans (rejected:
  abandons separate compilation and the existing `Plan`-per-module
  structure at `:49-50` for no gain — SCCs are the minimal
  cycle-closing unit).
- Relaxed linking that skips unresolvable cycle edges (rejected: a stub
  by another name; review XU-10 forbids stubs and relaxed links).
- Editing the accepted ADR 0012 body in place (rejected: audit-trail
  rule — the historical file stays byte-identical; this document
  supersedes the one rule on acceptance).

## Acceptance checklist (operator / reviewer)

1. One fresh adversarial review of **this text** returns no
   CRITICAL/HIGH finding against §1–§3 (operator decision item 1;
   AGENTS rule 7).
2. Governor commit adds this file under `docs/adr/` with an assigned
   number and Status accepted, recording the operator decision; it does
   **not** rewrite the historical ADR 0012 body.
3. The XUNIT note's "must not be reopened" list drops the
   `hs-boot`/cycle-refusal item (review `:70-73`) in the same or a
   linked governor action — the note text changes only via the governor.
4. The X-cycle slice (plan/instance SCC linking + §6 tests, failing-first
   per AGENTS rules) is reviewed and green before any differential
   reaching `error` is claimed.

## Erratum 1 (2026-09-29; EV-2/EV-3/EV-5/EV-6)

Authority: verdict `coord/verdicts/EVENT-REVIEW-ADR0016-CLOSE.md`
(FIX-THEN-CLOSE) over review `coord/reviews/EVENT-REVIEW-ADR0016.md`;
operator decision `coord/verdicts/OPERATOR-DECISION-XUNIT-2026-09-28.md`
Addendum 3 (XS-OD-3); `coord/tasks/X-STATICS-DESIGN.md` Round 3
(XR-4/XS-OD-3). An erratum, not a new ADR: a new ADR number would
collide with the live ADR 0017 draft. This section is normative on
landing and re-pins this file in the same batch. Nothing above this
section changed.

### E1.1 — XS-OD-3: pointer identity sees through link holders (EV-2)

The §6 sentence "Tail pointer identity (`reallyUnsafePtrEquality#` of
tail vs whole, native `1`) is measured on the JVM and any divergence is
filed as classified, never silently blessed." (`:490-492`) is
**superseded** by this section. That sentence implemented the review's
option (b) (classify as target-defined); the operator chose otherwise.

**Rule.** `reallyUnsafePtrEquality#` and `makeStableName#` unwrap link
holders first — a holder is recognised by its synthetic `Info` identity
and the comparison uses its acquired payload — so results through a
linked constructor cycle match native exactly. Exact parity for static
cycles; nothing else changes in behaviour: `sameMutVar#` desugars to
`reallyUnsafePtrEquality#` (FACT — the `Primops.java:2198` note), so
the code path is shared, but a `MutVar#` is never a holder and
`sameMutVar#` behaviour is untouched, as are ordinary thunks.
Rationale: `reallyUnsafePtrEquality#` is a raw `if_acmpeq`
with no ENTER (`Primops.java:2195-2207`), so without the unwrap the JVM
gives `0` where native gives `1`. The change is a failing-first
`primops/**` slice serialised with the family freeze.

**Tests.** q9 (`reallyUnsafePtrEquality# (tail xs) xs`, native `1`/`1`)
and q12 (review probe combining `ys` vs `tail ys` and whole vs `ys`,
native-captured (review value `3`/`3`)) are **positives**. The WP ships
both fixtures
failing-first and recaptures both values with the tool on the pinned
oracle. Any residual divergence under this rule is a defect, never a
classified filing.

This rule touches INV-HEAP-003 (stable names): the holder unwrap defines
the specified identity — identity is Java reference identity of the
unwrapped payload; never Java weak-reference identity.

### E1.2 — ADR 0013 §1 joins the XS-OD-1 refinement (EV-5)

This erratum records that the XS-OD-1 one-fill refinement covers ADR
0013 §1 alongside ADR 0012 §1 (the header `Refines` line is unchanged;
this section is the naming EV-5 requires). The ADR 0013 §1 sentence
"generated classes keep no mutable state outside constructors (ADR 0012)"
(`docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md:36-38`) is
refined the same way as ADR 0012 §1 (`0012:59-60`): generated classes
keep no mutable state outside constructors except linker-filled table
elements written after construction and before any block runs, published
by the §2 item-3 happens-before rule (program order on the linking thread
plus the `Thread.start`/scheduler hand-off). Not a semantic defect: same
thread, before any consumer runs. No fence is added now; any future
concurrent or lazy linking still needs an ADR 0013-style release/acquire
publication.

### E1.3 — CafRegistry program identity, cell lifetime, root classification (EV-3)

**Decision (CHOSEN): documented one-program-per-JVM plus distinct test
registries.** Production links exactly one program per JVM — the launcher
links once (`Main.java:95-123`), no RTS path links lazily or after fibers
start, and no dynamic-loading or REPL path exists — so
one-program-per-JVM is recorded here as a **target-defined constraint**,
not as a future multi-program design. Tests that link more than once in
one JVM use a fresh registry per link (below). Registry-per-Linker/Loader
passed to generated code is REJECTED for this slice: generated `<init>`
writes `CafRegistry.RUNTIME` directly, so per-link registries would need
a constructor-descriptor change across codegen, loader, and RTS with no
consumer; it returns only with a multi-program host proposal and an ADR.

**Cell lifetime rules.**

- Creation: during link only. FACT (current code): the owner's
  generated `<init>` writes its own-CAF slots (`Codegen.java:428-447`);
  the linker's one-pass `fillCafs` fills importer slots only —
  `cafFill` returns null on the self-module
  (`Linker.java:465-467`, `target.module().equals(module)`), so no
  `CafFill` exists for an own CAF — via idempotent `putIfAbsent` on
  the defining key (`module + "." + rendered id`, unit-qualified).
  No cell is created after `link()` returns.
- Sharing: one cell per defining key per program. Owner and importer
  writes converge on the resident. FACT: no XR-7 identity assertion
  exists in the tree today (`grep -rn 'XR-7\|identity assert' jvm/`
  is empty); the assertion is a future X-statics obligation, and
  until it lands the "one logical writer" is a requirement, not a
  mechanism.
- Removal: production never removes (retention bounded by program size;
  the registry lives for the JVM lifetime, which is the program lifetime
  under the constraint above). No per-key removal API exists: partial
  removal would strand importer slots. Program-lifetime CAF retention
  is a target-defined divergence recorded in the profile (INV-COMP-003);
  Goal 0012 owns CAF liveness (SRT-based collection) and the
  registry-weakening turn.
- `resetForTest` disposition: promoted from an uncalled package-private
  plant to the specified test-only seam. Contract: call only when no
  fibers run (linking quiescence — the same constraint as linking
  itself), between links, never during a link or run; it replaces the
  whole map with a single plain reference write (`CELLS_VH.set`, plain
  mode), under linking quiescence on the linking thread; old cells drop
  as a whole (thunks need no teardown). Production paths (`Main`,
  `Linker.link`) never call it.

**INV-HEAP-002 root classification.** Every `CafRegistry` root:

| Root | Class | Reason |
|---|---|---|
| `CafRegistry.RUNTIME` handle (static final) | non-semantic | Administrative singleton handle; the live CAF set is defined by the static code graph reachable from entry, not by the registry. |
| `cells` map and its VarHandle | non-semantic | Link-time sharing index; non-semantic ONLY while every resident cell is also held by a strong class statics slot (the owner `<init>` stores the resident; `fillCafs` stores it in importer slots), so registry edges are redundant. If Goal 0012 makes CAF liveness SRT-based, the strong registry map becomes a semantic leak and must turn weak or be cleared — owned by Goal 0012. |
| registry-to-cell edges | non-semantic | Same redundancy; retention bounded by program size and matches what the static code graph already roots. |
| class statics slots holding cells | semantic | The Haskell-reachable CAF references; dropping them changes program semantics. Program-lifetime retention is target-defined (profile, INV-COMP-003) until Goal 0012 implements CAF reachability. |
| cell Thunk payloads and their `Info` links | semantic | Ordinary closure reachability once published; `Info` points into program classes. |
| maps replaced by `resetForTest` | non-semantic | Unreachable test scrap; collected with no semantic effect. |

**Follow-on code plan (no code in this erratum).**

1. `jvm/rts/src/ghcjvm/rts/CafRegistry.java`: specify the `resetForTest`
   contract above in javadoc; keep it package-private with no behaviour
   change to `putIfAbsent`, `get`, or `size`. CHOSEN (review EG-7
   Option 1): cross-package test callers reach the seam through a public
   test-only trampoline in `jvm/rts/test/ghcjvm/rts` (same package
   `ghcjvm.rts`, so it can call the package-private seam); the follow-on
   wires the built `rts-test` classes onto the compiler-test classpath
   (the `compiler-test` recipe today runs with
   `rts:compiler:compiler-test` only — `Makefile:350`). Option 2 (a
   production visibility change guarded by a grep gate in
   `rts-iface-check`) is REJECTED for this slice: production
   encapsulation stays untouched.
2. Harness (`CompilerAbiCheck.java`, package `ghcjvm.compiler`,
   multi-link paths): route every in-JVM link after the first through
   trampoline-reset-then-link so each link fills a fresh registry; the
   production `Main` path is untouched.
3. X-cycle repeated-link determinism test: link the same cyclic inputs
   twice in one JVM with `resetForTest` between; compare `Info` tables
   structurally (sorted member order; import-slot targets by
   module-and-label; CAF-slot residents shared by identity within each
   link and distinct across links); assert byte-identical refusal text
   for inconsistent inputs across both links. An ordering-insensitive
   comparison alone is insufficient (ADR 0016 §6).
4. Multi-link collision cases from the review: link two programs sharing
   one unit/module/CAF identity (both `main:Main.table`) with a reset
   between — assert distinct cell objects across links and native parity
   on each link; plus a control linking twice without reset that asserts
   the shared cell. The control is a target-defined characterization of
   the one-program-per-JVM constraint, not a behaviour pin: it changes
   only with the ADR that lifts the constraint (INV-TEST-003).
5. EV-7 gates stay with their owners: the `<init>` bytecode scan lands
   with X-cycle before X-statics starts; the no-ENTER-elision check lands
   with X-statics. EV-8 dead-arm delete-or-annotate rides the follow-on.

### E1.4 — Fill-rule clarification and forward pointer (EV-6)

The §2 item-3 sentence "CAF static slots are filled both per-SCC in
topological order and by the global one-pass fill" (`:264-266`) is
clarified: X-cycle and X-statics extend the single global one-pass
`fillCafs` — no second pass (verdict CX123-3). Per-SCC topological order
governs instantiation order, not a separate fill; the writes coincide on
one cell through the same idempotent `putIfAbsent`. The ADR 0012 forward
pointer to ADR 0016 is noted for governor action: the accepted ADR 0012
body stays byte-identical as an audit trail, so this erratum cannot add
the pointer itself. EV-8 (dead `cafFill` arms, CX123-1) is follow-on
code, out of scope here — delete or annotate as the verdict says.
