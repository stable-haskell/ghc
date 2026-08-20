# JSTG v1 design contract

## Purpose

JSTG is the stable normalized boundary between GHC-version-specific frontend work and the JVM backend/RTS. It is intentionally narrower than GHC STG and richer than a generic expression tree where runtime requirements demand explicit metadata.

## Bootstrap encoding

Goal 0003 begins with:

- canonical UTF-8 JSON documents for human-readable golden fixtures;
- line-delimited canonical JSON for streamable module bundles where useful;
- JSON Schema for structural validation;
- a semantic validator implemented independently from schema validation;
- a content hash over canonical bytes.

A binary encoding may be introduced only after profiling demonstrates need. It must represent the same abstract JSTG model and preserve canonical hashing through a normative projection.

## Top-level bundle

```text
JstgBundle
  formatVersion
  sourceProfile
  frontendBuild
  unitGraph
  modules[]
  symbolTable
  string/literal pools
  featureManifest
  requiredPrimops
  sourceMapManifest
  contentHash
```

## Module

```text
JstgModule
  unitId
  moduleName
  dependencies[]
  exports[]
  statics[]
  closures[]
  foreignDecls[]
  rules/metadata needed after the seam
  source/profiling metadata
```

## Closure forms

Minimum forms:

- function;
- thunk;
- constructor/static constructor;
- CAF declaration;
- join/local block where retained by lowering;
- foreign/export wrapper declaration.

Every closure records:

- stable symbol ID;
- arity;
- update mode;
- free variables with concrete runtime reps;
- entry block;
- result representation;
- trace descriptor;
- source/profiling identity;
- direct-call facts that are evidence, not commands.

## Expressions and control

Minimum nodes:

- literal/variable;
- constructor allocation;
- let/recursive binding group;
- known call;
- unknown application;
- primitive operation;
- case with normalized alternatives;
- foreign call;
- raise/catch/runtime operation after explicit lowering where appropriate;
- terminal return/jump.

The adapter must preserve tail position and SCC relationships without encoding a JVM strategy.

## Runtime representations

Representations are explicit and finite:

```text
LiftedRef
UnliftedRef
Int8, Int16, Int32, Int64
Word8, Word16, Word32, Word64
Char32
Float32, Float64
Address
Vector(shape)
Void/StateToken
Product([...])
Sum(tagRep, alternatives)
```

After unarisation, products/sums describe flattened slots rather than allocating tuple/sum objects.

## Trace descriptors

Every object-bearing closure shape records semantic edge categories:

- `strong`: ordinary Haskell reachability;
- `weakKey`: key examined by ephemeron processing;
- `conditionalValue`: value/finalizer activated by key reachability rules;
- `waitResource`: scheduler resource relation;
- `waitFiber`: resource-to-blocked-fiber conditional relation;
- `administrative`: physically retained but not automatically a semantic root;
- `foreignOwner`: root/lifetime relation controlled by FFI frame;
- primitive/non-reference slot.

Goal 0001 validates whether these categories are sufficient. Unknown categories are required features and cause a version rejection.

## Safe-point metadata

Each code block declares:

- operations that may allocate, block, raise, callback, or request HRP;
- live semantic references at possible bounce points;
- required explicit frame state;
- whether a bounded direct region is eligible;
- loop backedges requiring polls under the selected profile.

The backend independently verifies safe-point completeness; it does not trust frontend hints blindly.

## Symbol identity

Stable symbol IDs derive from canonical unit/module/occurrence identity plus a deterministic disambiguator. Temporary compiler uniques never appear directly. Collision detection is mandatory.

## Validation layers

1. JSON/encoding structure.
2. Version/feature compatibility.
3. Referential integrity and unique IDs.
4. Type/runtime-representation shape consistency.
5. Closure arity and application consistency.
6. Case/tag consistency.
7. Control-flow termination/reachability.
8. Safe-point/live-location consistency.
9. Trace-descriptor field consistency.
10. FFI profile validity.
11. Deterministic canonical projection/hash.

Every layer has positive and negative fixtures.

## Evolution

- Major version: breaking abstract-model or semantic change.
- Minor version: additive optional fields/features.
- Required feature IDs: reader rejects if unknown.
- Optional diagnostic fields: reader may ignore.
- Adapter tests: each supported GHC version emits the common canonical corpus.
- Migration: explicit tool only; never silently reinterpret old bundles.
