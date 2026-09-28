<!-- SPDX-License-Identifier: Apache-2.0 -->
# JSTG v2 — executable module documents

- **Status:** draft for Goal 0022 (ADR 0010). Version string `2.0-draft`.
- **Producer:** `frontend/` (`ghc-jvm-frontend`), from codegen-input STG of the
  pinned GHC (`ghc_rev 2c2ebfa8`).
- **Readers:** the validator in `jstg2/` and the compiler in `jvm/compiler/`.
- **Structure:** `schemas/jstg-v2.schema.json` encodes the shapes in §2 and
  §5–§9. This document is normative where the two differ.

A rule is named `V<section>.<n>`. Every rule has at least one positive and one
negative fixture in `jstg2/fixtures/`. A reader that finds a rule broken refuses
the whole document; it never repairs it.

## Revisions

**Revision 1 — 2026-09-27 — V3.2 root-main.** V3.2 admits exactly one
top-level binder whose module is not the document module: the frontend
root-main binder. It is the global binding with unit `main`, module
`:Main`, name `main`, namespace `v` and no ordinal, and it may occur only
in a document whose unit is `main`. Authority: operator decision
`OPERATOR-DECISION-HELLO-PATH-2026-09-27` item 2 (staged H0: string literals
and `Addr#`, validator V3.2 `:Main.main`). A reader must accept that binder
inside a unit-`main` document and must still refuse every other top-level
binder whose unit or module differs from the document, including an ordinal
on `:Main.main`, a unit other than `main`, a name other than `main`, module
`Main`, and a second `:Main.main`.

**Revision 2 — 2026-09-29 — V6.6 result type constructors.** An `op`
expression whose primop result type is an enumeration type carries
`result_tycon`, the `TYCON` identity of that type (§6 table row, V6.1,
V6.6). A type constructor is used when it is named by `result_tycon`
(V9.2), and the §10 `StgOpApp` row exports the result type there.
Authority: ADR 0017 over operator decision
`OPERATOR-DECISION-TAGTOENUM-2026-09-29` items 1–2. A reader must accept
the field exactly on enumeration-result `op` sites and must still refuse
every document that lacks it there (including every pre-Revision 2
document with such a site), carries it on a non-enumeration result,
names an unknown or non-enumeration type constructor, or applies
`tagToEnum#` to an out-of-range tag at runtime (thrown error,
target-defined; see V6.6).

JSTG v2 describes what GHC produced. It does not say what the JVM backend
supports. The compiler decides support per binding (ADR 0012 §8).

## 1. Document and encoding

**V1.1 — canonical JSON.** A document is one JSON value in canonical form, as
UTF-8 bytes, with no byte-order mark and no trailing newline:

- object keys are sorted by Unicode code point, and a key occurs at most once;
- no whitespace occurs outside strings;
- in a string, `"` is written `\"`, `\` is written `\\`, U+0000 to U+001F are
  written `\u00xx` with lowercase hex digits, and every other character is
  written as itself;
- a number is a non-negative integer below 2^31, in decimal, without a leading
  zero (`0` itself is allowed), sign, fraction or exponent;
- `null` does not occur.

A reader refuses a document whose bytes differ from the canonical rendering of
the value they parse to.

**V1.2 — top-level keys.** The document is an object with exactly these keys:
`bindings`, `constructors`, `externals`, `format`, `interface`, `module`, `opt`,
`opt_flags`, `producer`, `profile`, `requires`, `tycons`, `version`. `format` is `"jstg"`.
`version` is `"2.0-draft"`; a reader refuses any other version.

**V1.3 — not v1.** A v2 reader refuses an input that is not a JSON object,
including a v1 bundle, whose first line is `GHC-JVM-ADAPTER-BUNDLE-v0`. A v1
reader refuses a v2 document by its first line (`docs/spec/JSTG-V1.md` R1.2).

## 2. Header

**V2.1 — producer.** `producer` is `{"frontend": string, "ghc": string}`.

**V2.2 — module.** `module` is `{"name": string, "unit": string}`, both
non-empty. `name` is the dotted module name; `unit` is the unit id string
(`main` for the program being compiled).

**V2.3 — flags.** `opt` is the last `-O` argument on the producer's command
line, or `"-O0"`; it does not see `OPTIONS_GHC`. `opt_flags` is an array of
strings, sorted and without duplicates: the names, as GHC's `Show` instance
writes them, of every general flag (`GeneralFlag`) that is on in the module's
effective flags — the command line together with the module's `OPTIONS_GHC`
pragmas.

**Bound.** Settings that are not general flags, such as `-fmax-worker-args=N`,
are not recorded. `-dinitial-unique` and `-dunique-increment` do not change a
document (`oracle/0022/evidence/2026-09-14-unique-perturbation/`).

**V2.4 — known features.** `requires` is an array of feature names, sorted and
without duplicates, each from this set:

| Feature | Construct |
|---|---|
| `bignat` | a `number` literal of type `bignat` |
| `ffi` | a `foreign` operation, or a `label` literal |
| `prim-call` | a `primcall` operation |
| `profiling` | a `ccs` of `singleton` |
| `rubbish` | a `rubbish` literal |
| `ticks` | a `tick` expression, or a `con` right-hand side with `ticks` |
| `vec` | a `vec:` representation anywhere |

**V2.5 — exact features.** `requires` lists exactly the features whose
constructs occur in the document.

**V2.6 — profile.** `profile` is `{"jstg_abi": string, "machine_model": string,
"profile_id": string, "source_profile": string, "word_bits": number}`: the
producer's part of the ADR 0006 profile tuple, with the values of
`profiles/initial-profile.json`. `jstg_abi` is `"jstg-"` followed by `version`.
A reader refuses a profile it was not built for.

**V2.7 — interface.** `interface` is `{"hash": HASH, "imports": [{"hash": HASH,
"module": string}, …]}`, where `HASH` is 32 lowercase hexadecimal digits.
`hash` is the module's ABI hash, as GHC computes it for the module's interface
(`mi_mod_hash`). `imports` has one entry for each module of the same unit that
the module imports directly, sorted by `module` and without duplicates. Its
`hash` is that module's ABI hash in the same producer run, the version this
module was compiled against.

A reader that compiles several documents of one unit can compare an `imports`
entry with the `hash` of that module's own document. A difference means the
document was produced against another version of the module.

**Bound.** The hash is GHC's. A change that GHC's ABI hash does not record,
such as a change to a binding the module does not export, leaves it
unchanged.

## 3. Identities

An identity is an object. Its keys determine its kind:

| Kind | Keys |
|---|---|
| global binding | `entity: "binding"`, `unit`, `module`, `ns`, `name` |
| internal top-level binding | `entity: "binding"`, `unit`, `module`, `ns`, `name`, `ord` |
| local binding | `entity: "binding"`, `ns`, `name`, `ord` |
| constructor | `entity: "constructor"`, `unit`, `module`, `ns: "d"`, `name` |
| type constructor | `entity: "tycon"`, `unit`, `module`, `ns: "t"`, `name` |

`ns` is one of `v` (value), `d` (data constructor), `t` (type constructor),
`tv` (type variable) and `f` (record field). An identity with `ns: "f"` also has
`parent`, a string; no other identity has `parent`. `ord` is a number.

Two identities are equal when their canonical renderings are equal.

**V3.1 — shape.** Every identity has exactly the keys of one kind above.

**V3.2 — top-level binders.** Every top-level binder identity (§5) is a global
or internal top-level binding whose `unit` and `module` equal the document's
`module`, except the frontend root-main binder (Revision 1). That binder is
the global binding with unit `main`, module `:Main`, name `main`, namespace
`v` and no ordinal. It may occur in a document whose unit is `main`. GHC
inserts `:Main.main` into the main module (`GHC.Tc.Module` Note [Root-main
Id], pinned `ghc-src` `2c2ebfa8`); the document module is the main module
(`Main` by default), not `:Main`. No two top-level binders are equal.

**V3.3 — internal ordinals.** For each `ns`, `parent` and `name`, the internal
top-level binders carry ordinals 0, 1, 2, … in document order.

**V3.4 — local ordinals.** Each top-level binding — one element of a top-level
`binds` array — numbers its local binders separately. For each `ns`, `parent`
and `name`, its local binders carry ordinals 0, 1, 2, … in the pre-order of §4.
A local identity is bound exactly once in its top-level binding.

**Bound (ADR 0010 §4).** Document order comes from GHC's dependency analysis
over a non-deterministic set. An internal ordinal can change when GHC's unique
allocation changes. Global identities carry no ordinal.

## 4. Pre-order and scope

**Pre-order** visits binders in this order:

- a closure: its `args` in order, then its `body`;
- a `case`: the binders inside `scrut`, then `binder`, then for each alternative
  in order its `binders` in order and then the binders inside its `rhs`;
- a `let` or `let-no-escape`: every `binder` of its `binds` in order, then the
  binders inside each `rhs` in order, then the binders inside `body`;
- a `tick`: the binders inside `body`;
- any other expression binds nothing.

**Scope:**

- a closure's `args` are in scope in its `body`;
- a `case` binder is in scope in every alternative's `rhs`;
- an alternative's `binders` are in scope in that alternative's `rhs`;
- a non-recursive `let` or `let-no-escape` binder is in scope in `body`;
- a recursive group's binders are in scope in every `rhs` of the group and in
  `body`;
- every top-level binder is in scope everywhere in the document.

**V4.1 — resolution.** Every use — an `app` `fun`, a `var` argument, and an
element of a closure's `free` — is one of:

- a local identity in scope at the use;
- a top-level binder of this document;
- an identity listed in `externals`, whose `unit` and `module` differ from the
  document's `module`.

**V4.2 — free variables.** A closure's `free` holds only local identities in
scope where the closure is defined, without duplicates. A top-level closure's
`free` is empty.

**V4.3 — externals.** `externals` lists each binding identity that §4.1
resolves through it exactly once, and nothing else. Entries are sorted by the
canonical rendering of their `id`.

## 5. Bindings

**V5.1 — items.** Each element of `bindings` is one of:

- `{"binds": [BIND, …], "kind": "bind", "rec": boolean}`, where a non-recursive
  group has exactly one `BIND`;
- `{"binder": TOPBINDER, "bytes": HEX, "kind": "string"}`, a top-level string
  literal. `HEX` is lowercase hexadecimal of even length.

A top-level `BIND` is `{"binder": TOPBINDER, "rhs": RHS}`.

**V5.2 — binders.** `TOPBINDER` is `{"exported": boolean, "id": IDENTITY,
"reps": REPS}`. A local `BINDER` is `{"id": IDENTITY, "reps": REPS}`.

**V5.3 — closures.** A closure right-hand side has the keys `args` (array of
`BINDER`), `body` (`EXPR`), `ccs`, `free` (array of identities), `kind`
(`"closure"`), `update`, and optionally `type_reps` (`REPS`): the representation
of the closure's result type, which `StgRhsClosure` records
(`GHC/Stg/Syntax.hs`), present only when GHC gives that type a representation.
`update` is one of
`reentrant`, `updatable`, `single-entry`, `jumped-to`. `ccs` is one of
`current`, `dont-care`, `caf`, `singleton`.

**V5.4 — constructor right-hand sides.** A constructor right-hand side has the
keys `args` (array of `ARG`), `ccs`, `con` (a constructor identity), `kind`
(`"con"`), and optionally `ticks`, a non-empty array of tick kinds (§6).

## 6. Expressions

An expression `EXPR` is an object with key `e`:

| `e` | Other keys |
|---|---|
| `app` | `fun` (binding identity), `args` (array of `ARG`) |
| `lit` | `lit` (`LIT`) |
| `con` | `con` (constructor identity), `args` (array of `ARG`), `arg_reps` (array of `REPS`) |
| `op` | `op` (`OP`), `args` (array of `ARG`), `result_reps` (`REPS`), and optionally `result_tycon` (`TYCON`, V6.6) |
| `case` | `scrut` (`EXPR`), `binder` (`BINDER`), `alt_type` (`ALTTYPE`), `alts` (array of `ALT`) |
| `let` | `rec` (boolean), `binds` (array of `{"binder": BINDER, "rhs": RHS}`), `body` (`EXPR`) |
| `let-no-escape` | as `let` |
| `tick` | `tick` (one of `prof`, `hpc`, `breakpoint`, `source`), `body` (`EXPR`) |

**V6.1 — keys.** An expression has exactly the keys its `e` names.

**V6.2 — constructor applications.** In `con`, `arg_reps` is derived from the
constructor's `DataCon`. In codegen-input STG it is always empty: the unariser writes `[]`
at every `StgConApp` it builds (`GHC/Stg/Unarise.hs`, lines 579 and 1167, pinned
revision). A reader refuses a non-empty `arg_reps`. Each argument's own
representation decides its lane.

**V6.3 — operations.** `OP` is one of:

- `{"k": "primop", "name": string}`;
- `{"k": "primcall", "label": string, "unit": string}`;
- `{"conv": CONV, "k": "foreign", "safety": SAFETY, "target": "dynamic"}`;
- `{"conv": CONV, "is_function": boolean, "k": "foreign", "label": string,
  "safety": SAFETY, "target": "static"}`.

`CONV` is one of `ccall`, `capi`, `stdcall`, `prim`, `javascript`. `SAFETY` is
one of `safe`, `interruptible`, `unsafe`.

**V6.4 — case.** `alts` is non-empty. `ALT` is
`{"binders": [BINDER, …], "con": ALTCON, "rhs": EXPR}`. `ALTCON` is
`{"c": "default"}`, `{"c": "data", "con": CONSTRUCTOR}` or
`{"c": "lit", "lit": LIT}`. At most one alternative is `default`, and if present
it is the first. Only a `data` alternative has binders. `ALTTYPE` is one of
`{"t": "poly"}`, `{"arity": number, "t": "multi"}`,
`{"t": "alg", "tycon": TYCON}` and `{"rep": REP, "t": "prim"}`. Under `alg`,
every `data` alternative names a constructor of that type constructor. Under
`prim`, alternatives are `default` or `lit`.

**V6.5 — let groups.** A non-recursive `let` or `let-no-escape` has exactly one
element in `binds`.

**V6.6 — result type constructors (Revision 2).** A primop result type is
an enumeration type when its head is a `TyCon` all of whose constructors
are nullary. `tagToEnum#` is the only such primop in the pinned GHC; the
rules below are stated generally.

- The frontend MUST emit `result_tycon` on an `op` expression exactly
  when the `StgOpApp` result type is an enumeration type, with the
  `TYCON` identity of that type's head. It MUST NOT emit the key
  otherwise — not on `primcall` or `foreign` operations, and not on a
  `primop` whose result is not an enumeration.
- The validator MUST refuse an `op` expression that carries
  `result_tycon` unless its `op` is `{"k": "primop"}`. It MUST refuse a
  `tagToEnum#` `op` expression — the only enumeration-result primop in
  the pinned GHC — that lacks `result_tycon`, including every
  pre-Revision 2 document with such a site: a missing field is never
  defaulted. It MUST refuse a `result_tycon` that names no entry
  of `tycons` (V9.2), or that names an entry any of whose constructors
  takes fields. `TYCON` identity shape follows §3 and V3.1.
- The reader MUST resolve the result value through the named type
  constructor's `tycons` entry and the matching `constructors` entries
  (V9.1, V9.3): tag *t* denotes the constructor with `"tag": t`.
- Out-of-range rule: a `tagToEnum#` application whose tag argument is
  outside the constructor range of the named result type constructor
  MUST fail closed with a thrown error. The error's class and message
  are target-defined in the compatibility profile. SHOULD: the profile
  SHOULD record the concrete error so differential runs can match on it
  rather than on native GHC, where the case is undefined and `-O0` and
  `-O1` differ.

## 7. Arguments and literals

**V7.1 — arguments.** `ARG` is `{"var": IDENTITY}` or `{"lit": LIT}`.

**V7.2 — literals.** `LIT` is an object with key `l`:

| `l` | Other keys |
|---|---|
| `number` | `type` (one of `int`, `int8`, `int16`, `int32`, `int64`, `word`, `word8`, `word16`, `word32`, `word64`, `bignat`), `value` (decimal string, optional `-`, no leading zero) |
| `char` | `value` (decimal string of a code point) |
| `string` | `bytes` (lowercase hex, even length) |
| `null-addr` | — |
| `float` | `bits` (8 lowercase hex digits, IEEE-754 binary32) |
| `double` | `bits` (16 lowercase hex digits, IEEE-754 binary64) |
| `rubbish` | `reps` (`REPS`) |
| `label` | `name` (string), `what` (`function` or `data`) |

A `value` fits its `type`: `int` and `int64` in signed 64 bits, `int8` to
`int32` in their signed widths, the `word` types in their unsigned widths.

## 8. Representations

**V8.1 — representations.** `REPS` is an array of `REP`. `REP` is one of
`lifted`, `unlifted`, `boxed`, `int`, `int8`, `int16`, `int32`, `int64`, `word`,
`word8`, `word16`, `word32`, `word64`, `addr`, `float`, `double`, or
`vec:<count>:<element>` with a decimal count and an element from `int8`,
`int16`, `int32`, `int64`, `word8`, `word16`, `word32`, `word64`, `float`,
`double`. An empty `REPS` is a zero-width value.

## 9. Tables

**V9.1 — constructors.** `constructors` is sorted by the canonical rendering of
`id`, without duplicates. An entry is `{"id": CONSTRUCTOR, "rep_arity": number,
"tag": number, "tycon": TYCON}` plus exactly one of `field_reps` (`REPS`) or
`unboxed` (`tuple` or `sum`). `tag` is at least 1. `rep_arity` is GHC's
`dataConRepArity`; `field_reps` concatenates the representations of the
constructor's representation argument types, so no relation between their
lengths is required. Every constructor identity used by a `con` expression, a
`data` alternative or a constructor right-hand side appears. The constructor
lists inside `tycons` entries (V9.2) are exempt: they name every constructor of
the type, described or not.

**V9.2 — type constructors.** `tycons` is sorted by the canonical rendering of
`id`, without duplicates. An entry is `{"constructors": [{"id": CONSTRUCTOR,
"tag": number}, …], "id": TYCON}`, with tags 1, 2, …, n in order. Every type
constructor identity used in the document appears. A type constructor is used
when it is the `tycon` of an `alg` alternative type, of a `constructors`
entry, or named by an `op` expression's `result_tycon` (Revision 2, V6.6).
An entry that nothing uses is allowed.

**V9.3 — agreement.** A constructor entry's `tycon` lists that constructor with
the same `tag`.

**V9.4 — externals.** An entry is `{"arity": number, "details": DETAILS, "id":
IDENTITY, "lf": LF}` and optionally `reps` (`REPS`), which is absent exactly when
GHC gives the identifier's type no representation (`typePrimRep_maybe` is
`Nothing`). `LF` is one of `function`,
`thunk`, `constructor`, `unknown`, `unlifted`, `let-no-escape`, `absent`.
`DETAILS` is one of `con-worker`, `con-wrapper`, `record-selector`, `class-op`,
`primop`, `foreign`, `other`.

## 10. Completeness (ADR 0010 §3)

Every constructor of the pinned STG syntax and literal types, and where it goes.

| GHC | JSTG v2 |
|---|---|
| `StgTopLifted` | a `bind` item |
| `StgTopStringLit` | a `string` item |
| `StgNonRec`, `StgRec` | `rec: false` with one `BIND`, `rec: true` |
| `StgRhsClosure` free variables (`DIdSet`) | `free`, in GHC's set order |
| `StgRhsClosure` cost-centre stack | `ccs` |
| `StgRhsClosure` update flag, arguments, body | `update`, `args`, `body` |
| `StgRhsClosure` type | `type_reps` when GHC gives the type a representation; otherwise dropped |
| `StgRhsCon` cost-centre stack, constructor, arguments | `ccs`, `con`, `args` |
| `StgRhsCon` `ConstructorNumber` | dropped: numbers info tables for IPE profiling only |
| `StgRhsCon` ticks | `ticks`, kinds only (feature `ticks`) |
| `StgRhsCon` type | dropped: GHC keeps it only to rewrite the right-hand side into a closure |
| `StgApp` | `app` |
| `StgLit` | `lit` |
| `StgConApp` constructor, arguments, representations | `con`, `args`, `arg_reps` (always empty in codegen-input STG, V6.2) |
| `StgConApp` `ConstructorNumber` | dropped: as for `StgRhsCon` |
| `StgOpApp` operation, arguments, result type | `op`, `args`, `result_reps`, and `result_tycon` when the result type is an enumeration (Revision 2, V6.6) |
| `StgCase` | `case` |
| `StgLet`, `StgLetNoEscape` | `let`, `let-no-escape`; the extension field is empty in the codegen pass |
| `StgTick` | `tick`, kind only (feature `ticks`) |
| tick contents (cost centre, HPC box, breakpoint, source span) | dropped: every tick requires feature `ticks`, which the Goal 0022 compiler refuses |
| `GenStgAlt` constructor, binders, right-hand side | `con`, `binders`, `rhs` |
| `PolyAlt`, `MultiValAlt`, `AlgAlt`, `PrimAlt` | `poly`, `multi`, `alg`, `prim` |
| `DEFAULT`, `DataAlt`, `LitAlt` | `default`, `data`, `lit` |
| `StgVarArg`, `StgLitArg` | `var`, `lit` |
| `StgPrimOp` | `primop` with GHC's primop name |
| `StgPrimCallOp` | `primcall` (feature `prim-call`) |
| `StgFCallOp` call specification | `foreign`: `target`, `label`, `is_function`, `conv`, `safety` (feature `ffi`) |
| `StgFCallOp` type, static target's source text and unit | dropped: arguments and `result_reps` carry the representations; the label names the target |
| `ReEntrant`, `Updatable`, `SingleEntry`, `JumpedTo` | `reentrant`, `updatable`, `single-entry`, `jumped-to` |
| `LitChar`, `LitNumber`, `LitString`, `LitNullAddr` | `char`, `number`, `string`, `null-addr` |
| `LitRubbish` | `rubbish` with its representations (feature `rubbish`); the type-or-constraint flag is dropped |
| `LitFloat`, `LitDouble` | `float`, `double`, as bit patterns |
| `LitLabel` | `label` (feature `ffi`) |
| binder `Id` | identity (§3), `reps`, and `exported` at top level; all other `IdInfo` is dropped |
| referenced `DataCon` | `constructors` entry |
| referenced `TyCon` | `tycons` entry |
| local algebraic `TyCon` that is neither a class nor a newtype | `tycons` entry, and a `constructors` entry for each of its constructors |
| local class or newtype `TyCon` not otherwise referenced | dropped: codegen-input STG does not use it |
| referenced imported `Id` | `externals` entry: `arity`, `lf` (from its lambda-form info), `details`, `reps` |

## 11. Determinism

The same sources, flags, package database, output paths and `-j1` give
byte-identical documents (ADR 0010 §6). A difference is investigated, never
normalized away.
