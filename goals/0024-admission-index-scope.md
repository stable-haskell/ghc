# Goal 24 slice: Admission top-level lookup index — FROZEN scope

Decision: ACCEPT index direction (97s read-only semantic review). Not a measured
cause claim. One isolated writer, 600s budget (command 180s / heap 1g).

## Writer allowlist (3 paths only)

- `jvm/compiler/src/ghcjvm/compiler/Admission.java` (modify)
- `jvm/compiler/src/ghcjvm/compiler/Main.java` (ONE line only: line 168
  `admission = new Admission(program);` becomes the frozen-factory call;
  no other Main change)
- `jvm/compiler/test/ghcjvm/compiler/TopLookupCheck.java` (NEW)

No MainSchema / Spec / Codegen / oracle / broad-gate edits. All existing
`new Admission(...)` test/fixture call sites keep the old constructor untouched.

## Contract (exact, no behavior change)

- Lookup order preserved: null-module miss, program-entry module key first,
  then explicit `doc.unit` match; exact `Ident.key` string equality.
- First occurrence across BindGroup binds AND StringItems in source order,
  built with `putIfAbsent`; retain original doc/bind in `Top`.
- Existing lookup-time classification (THUNK/FUNCTION/STATIC_CON/OTHER/ADDR)
  and null misses unchanged. No eager RHS classification or shadowed-invalid
  inspection at index build (keys only).
- API boundary: public `Admission(Map)` keeps the dynamic linear scan
  (public-Jstg-record callers may mutate lists and must see live results);
  new package-private `Admission.forFrozenProgram(Map)` (or constructor flag)
  builds the index once for the Reader-frozen production path ONLY.

## Tests (`TopLookupCheck.java`)

Differential scan-vs-index coverage: Top kinds x arity; duplicate Bind/String
precedence (first wins); local, missing, wrong-unit, and distinct-Ident
equal-key cases; program-entry key != `Doc.module`; outer mutation after
construction (old mutable-list API stays dynamic, frozen path unaffected).

## Validation gates

1. `TopLookupCheck` + focused admission checks PASS on the new artifact.
   Existing 48 off/on parent/status/diag/jar equality carries until then;
   then a meaningful focused rerun on the new artifact.
2. Iff targeted PASS: one subsequent 205-doc / 280s / 1g measured validation
   with the existing Main tracer. No claimed speedup until remeasured.

Forbidden: any behavior or public-API change, any further Main edit, review
packet, budget increase, bare retry.
