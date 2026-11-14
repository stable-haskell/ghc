# ADR 0010 — Export JSTG v2, with program bodies, from the oracle GHC's codegen hook

- **Status:** accepted (2026-09-14, by the operator)
- **Date:** 2026-09-14
- **Goal:** 0022
- **Relates to:** ADR 0001 (the seam), ADR 0006 (profiles), ADR 0009 (v1 scope)

## Context

Facts at `3d0c92bc`:

- A JSTG v1 bundle holds, per module, a SHA-256 digest of the STG text, plus
  export, ref and status records. It holds no bodies, types, representations or
  arities (`patches/ghc/corpus/observed/bundle.txt`). ADR 0009 states that v1
  cannot describe a program Goal 0005 will compile.
- The adapter reads GHC's STG pretty-printer output with regular expressions
  (`patches/ghc/adapter/refuse.py`, `patches/ghc/identity/identity.py`), from
  dumps taken with `-dsuppress-uniques` (`patches/ghc/corpus/Makefile:43`).
  Distinct binders then print alike: `\r [us us] (#,#) [us us]`
  (`patches/ghc/corpus/observed/C5Unar-stg.txt:15`) and
  `C1Prim.addPrim 1# 2.0## mix_sat mix_sat`
  (`patches/ghc/corpus/observed/C6Xmod-stg.txt:24`). A hand transcription of
  `swapTup` was wrong until `b3a022ed`.
- ADR 0001 rejects serialized GHC datatype dumps as an interface. Architecture
  plan §5.2 allows "a tightly versioned external plugin/driver that reaches the
  same representation without relying on textual dumps".
- The text comes from a patched GHC
  (`oracle/0002/evidence/2026-09-06-overlay-built/0001-adapter-export-hook.patch`).
  Its only build is an untracked binary in a local worktree. It is not the
  Goal 0020 oracle, and `patches/ghc/series` lists no patch.

Facts in the pinned GHC source (`ghc_rev 2c2ebfa8`):

- `stgToCmmHook` exists (`compiler/GHC/Driver/Hooks.hs:150`). `doCodeGen` calls
  it with the same `[CgStgTopBinding]` list that it dumps as `Final STG`
  (`compiler/GHC/Driver/Main.hs:2297-2303`).
- On the hook path GHC passes an empty deterministic-unique map
  (`Main.hs:2303`). `-fobject-determinism` uses that map to rename IPE symbols
  (`Main.hs:2338`).
- A module whose interface and object are up to date gets `HscUpToDate`
  (`Main.hs:854,858,919`). Codegen does not run for it, so neither does the
  hook.
- Top-level bindings come out of a dependency analysis over a non-deterministic
  set (`compiler/GHC/Stg/FVs.hs:104,132`). The note at `FVs.hs:69-77` says the
  simplifier does not keep them in order.
- A data constructor's worker has the constructor's name in another namespace
  (`compiler/GHC/Types/Name/Occurrence.hs:1061`), and `occNameString` drops the
  namespace (`Occurrence.hs:865-866`).
- After unarisation, constructor applications and alternatives drop void
  arguments, while `StgApp` and `StgOpApp` keep them
  (`compiler/GHC/Stg/Syntax.hs:216-222`).
- The Goal 0020 oracle ships the `ghc` library
  (`lib/package.conf.d/ghc-9.14.conf`), which exposes `GHC.Driver.Hooks`,
  `GHC.StgToCmm` and `GHC.Stg.Syntax`.

A probe on 2026-09-14 measured the route
(`oracle/0022/evidence/2026-09-14-stg-hook-probe/`). A GHC API driver of about
100 lines, linked against the oracle's `ghc` library, compiled corpus modules
C1–C6 at `-O0` and `-O1`, into fresh output directories:

- The driver built in 5 s. Every compile exited 0.
- With the hook installed and chained to `StgToCmm.codeGen`, the `.hi` and
  `.o` files were byte-identical to the same driver without the hook, in the
  same output directory: 12 of 12.
- With `-dsuppress-uniques`, the driver's `-ddump-stg-final` output equalled the
  `ghc` binary's, except the timestamp line: 12 of 12.
- Two runs gave identical binding summaries.
- At `-O1`, every module has local binders whose `OccName` another binder also
  uses: 1 to 11 names per module. At `-O0`, at least two top-level binders in
  `C3Clos` share one `OccName`.
- Every module carries `$trModule…` Typeable bindings, including `Addr#` string
  literals. `C2Data`, which defines a type, also carries `$tc…` and `$krep…`.
- In different output directories the `.hi` bytes differed, and the interface
  text differed only in the interface hash and the flags fingerprint. The cause
  was not examined.

## Decision

### 1. Route

- The frontend is `ghc-jvm-frontend`, a GHC API driver linked against the
  Goal 0020 oracle's `ghc` library. It accepts GHC's command-line flags and
  compiles with `--make` semantics and `-j1`.
- It installs `stgToCmmHook`. The hook writes the JSTG v2 document for the
  module, atomically, then calls `StgToCmm.codeGen` unchanged, so interfaces and
  objects stay exactly those of the oracle.
- It always recompiles (`-fforce-recomp`), because an up-to-date module never
  reaches the hook. It fails if a compiled module produced no document.
- It refuses flags whose effect on the hook path has not been measured:
  `-fobject-determinism`, `-prof`, `-g`, `-fhpc`, and `-j` above 1.
- There is no GHC source patch and no second GHC build. The Goal 0002 hook
  patch and the text-dump adapter remain Goal 0002 and 0003 records. They are
  not extended.
- The goal that ships the frontend records the route and the JSTG ABI
  identifier in `profiles/initial-profile.json`. The `integration_route` enum in
  `schemas/profile.schema.json` (`in-tree-backend-hook`, `external-plugin`)
  gains a value for the driver.

### 2. Format

- JSTG v2 is a new version under `docs/policy/JSTG-VERSION-POLICY.md`, because
  readers must interpret new record kinds. A v1 reader refuses a v2 document,
  and a v2 reader refuses a v1 bundle.
- There is one document per module, in canonical JSON:
  - UTF-8, object keys sorted, no insignificant whitespace;
  - every literal value and every integer that can exceed 2^53 is a string;
  - floating-point literals are IEEE-754 bit patterns in hexadecimal.
- A reader refuses any input that is not in canonical form.

### 3. Content

- **Completeness rule.** `docs/spec/JSTG-V2.md` enumerates every constructor of
  the pinned STG syntax and literal types — `GenStgTopBinding`,
  `GenStgBinding`, `GenStgRhs`, `GenStgExpr`, `GenStgAlt`, `AltType`, `AltCon`,
  `StgArg`, `StgOp`, `UpdateFlag` and `Literal` — and says for each: serialized
  as this, or dropped because of that. Each entry has a positive and a negative
  fixture (ADR 0009's rule stays in force). The frontend never drops a construct
  the spec does not name as dropped.
- A module document carries at least:
  - **a header:** the profile tuple (ADR 0006), the unit, the module name, the
    compiler flags that change STG, and a `requires` feature list;
  - **top-level bindings, in GHC's order**, with recursive groups marked. A
    binding is a closure, a constructor application, or a string literal;
  - **closures:** argument binders, update flag, free variables, body, result
    representation, and cost-centre stack (a non-default one is a declared
    feature);
  - **expressions:** application of a variable to arguments; literal;
    constructor application; primitive operation by GHC primop name; primitive
    call (`StgPrimCallOp`), which is not a foreign call (INV-FFI-003); foreign
    call; case, with scrutinee, case binder, alternative type (`PolyAlt`,
    `MultiValAlt n`, `AlgAlt`, `PrimAlt`) and alternatives; let; let-no-escape;
    tick;
  - **arguments as GHC keeps them:** void arguments where `StgApp` and
    `StgOpApp` keep them, and none where constructor applications and
    alternatives drop them;
  - **literals of every kind**, including rubbish, null-address and label
    literals;
  - **representations:** GHC's `PrimRep` list for every binder, argument and
    result, after unarisation;
  - **constructor descriptors** for every referenced data constructor, local or
    from another unit, using the hook's `[TyCon]` input for local types:
    qualified name, tag, arity, field representations;
  - **external references:** every top-level binder of another module or unit
    that the module uses, with the arity and representations GHC records for
    it, and its kind as the interface records it — for example function,
    constructor worker, or thunk.

### 4. Identity

- An identity is a structured record, not a string: entity kind (binding or
  constructor), unit, module, GHC namespace, name, the parent for a record
  field, and an ordinal where §4 requires one.
- A binding or constructor that GHC makes external has no ordinal.
- An internal top-level binder has ordinal `k`: the number of earlier internal
  top-level binders with the same namespace and name, in document order.
- A local binder has ordinal `k` within its top-level binding: the number of
  earlier binders with the same namespace and name in that binding, in
  pre-order.
- No GHC unique appears in a document.
- Each binder has one binding occurrence. Every use must resolve to exactly one
  binder in scope, and two entities in one scope may not have equal records.
  The validator checks both.
- **Bound.** Document order is GHC's order, which comes from a dependency
  analysis over a non-deterministic set. An internal binder's ordinal can
  therefore change when GHC's unique allocation changes, even for the same
  source. Goal 0022 measures this with `-dinitial-unique` and
  `-dunique-increment` and records the result. External identities carry no
  ordinal and do not have this bound.

### 5. Who decides support

- The frontend serializes every binding, or fails the module with a diagnostic.
  It never decides support. It lists the features a module uses in `requires`.
- A v2 validator, independent of the frontend and the compiler (ADR 0011),
  checks the schema and the semantic rules: scoping, identity uniqueness,
  arguments against arity, representations at calls, constructor tag and arity
  agreement, feature declarations. The driver runs it before compilation. The
  compiler reads only documents that pass.
- The compiler and linker decide support per binding (ADR 0012 §8).

### 6. Determinism

The same sources, flags, package database, output paths and `-j1` give
byte-identical documents. A difference is investigated. It is never normalized
away.

### 7. `jstg-2.3-draft` optimization facts (amendment, 2026-11-13)

- The hook may emit `version: "2.3-draft"` (with
  `profile.jstg_abi: "jstg-2.3-draft"` alongside `"2.0-draft"`..`"2.2-draft"`)
  carrying the ADR 0001 amendment attributes on binding entries:
  `tag_sig`, `one_shot`, `strictness`, `cpr`. Each attribute is optional;
  when present it is normalized per §3 (scalar enums / token arrays, no GHC
  uniques, no GHC types) and keeps the canonical-JSON rules of §2.
- Every attribute has a positive and a negative fixture (the §3
  completeness rule stays in force): the independent v2 validator checks
  the schema and the semantic rules (version gate, enum/token validity,
  `strictness`/`one_shot` arity against closure arguments, closure-only
  placement), and the compiler reads only documents that pass. Omitted
  attributes compile exactly like their pre-2.3 document (sound
  conservative fallback).
- `2.3-draft`-only keys on `< 2.3-draft` documents are refused; malformed
  values are refused fail-closed on any version.

## Why

- The serializer reads GHC's own data structure at the point where codegen
  consumes it. Nothing is parsed, no unique is lost, and binders stay distinct.
- The frontend is the reproducible Goal 0020 oracle. Frontend and native
  reference are one compiler identity, and no separate patched GHC must be
  built, stored or kept in step.
- GHC-version drift stays in one place, the serializer module, which is where
  ADR 0001 puts it.
- Chaining keeps interfaces and objects identical (probe), so importing modules
  see exactly what native compilation gives them.

## Rejected alternatives

- **Keep parsing the pretty-printer.** Binders are ambiguous, representations
  and arities are missing, and ADR 0001 rules it out.
- **Serialize inside the in-tree patch.** Needs a patched GHC build separate
  from the oracle, and a patch to carry into each GHC release.
- **A `-fplugin` whose `driverPlugin` installs the hook.** The oracle has an
  interpreter and an RTS linker that loads objects, so this may work. It was
  not measured. The driver needs no plugin loading and was measured. The plugin
  stays an option if users later need `ghc -fplugin` integration.
- **A hook that does not chain to codegen.** The hook must return
  `ModuleLFInfos`, which feed the module's interface. Transparency was measured
  only for the chained form.

## Consequences

- Nix builds the frontend against the oracle's store path, offline. Only `ghc`
  and boot packages are needed. The oracle must stay realized and GC-rooted; the
  frontend build must never cause a GHC rebuild.
- Every frontend run recompiles all modules, and also writes native objects,
  which the JVM path does not use.
- The frontend's flag set is narrow until each refused flag is measured.
- Differential tests must give native compilation and the frontend the same
  flags. Goal 0022 fixes those flag sets.
- Internal binder identities may not be stable across changes in GHC's unique
  allocation (§4 bound).
- Each GHC release needs a serializer update when STG types change. That is the
  adapter maintenance ADR 0001 expects.
- The JSTG v1 spec, validator and adapter stay frozen as Goal 0002 and 0003
  records.
