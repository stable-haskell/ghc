<!-- SPDX-License-Identifier: Apache-2.0 -->
# Structured normalized JSTG reader

`Jstg.Ast.readAstDoc :: JVal -> Either String AstDoc` reads compiler data
for the current pinned `jstg` / `2.2-draft` and `2.3-draft` documents
(2.3-draft opt facts validate and drop; see the Note in `Jstg.Ast`).
This new module has no
consumer yet. It does not replace `Jstg.Model`, `Gate`, `FullValidation`, or
the installed pipeline, and it does not establish admission or executable
backend support.

The reader models all eight expression tags (`app`, `lit`, `con`, `op`,
`case`, `let`, `let-no-escape`, `tick`), closure and constructor RHSs, bind
groups, top-level strings, arguments, every literal/operation/alternative
form, and constructor/tycon/external tables. Lists keep document order and
duplicates; they are never collapsed into name-keyed maps. Identities keep
entity, unit, module, namespace, name, parent and ordinal. Parent/ordinal
absence, and absent versus empty optional reps/ticks, remain distinct.
Local binders have no `exported` value; top binders retain the actual Boolean.

Literal decimal text, string hex and Float/Double bits remain strings.
There is no host floating-point conversion, NaN canonicalization, integer
wrapping, or vector-count narrowing. `AstRep` retains the checked scalar or
`vec:N:E` spelling. Later lowering still owns representation interpretation.
The six unmodeled header fields plus format/version are explicit raw
`astHeader` pairs: no metadata is silently discarded or given a default.

Objects in the modeled grammar require their specified fields and refuse
unknown fields/tags/types. Duplicate object keys anywhere refuse. The decoder
also checks binding-group cardinality, identity kind/scope, canonical literal
spellings, empty codegen-input constructor `arg_reps`, and `result_tycon`
presence exactly on `tagToEnum#`. Scope resolution, identity uniqueness and
ordinal sequencing, table coverage/agreement, numeric value ranges, exact
features/profile/header metadata and dead-end/empty-case evidence remain
the caller's **existing full-validation obligations**. Opaque header values
are retained even when they would not pass that validation. A reader success
is data extraction, never a substitute for `FullValidation.Pass`.

Callers must first retain bounded strict UTF-8 input and existing canonical,
schema and full semantic admission. The pure decoder defensively bounds a
finite JVal tree before recursive conversion: 512 open containers, 2049
children per container, 65537 value nodes, and 1 MiB cumulative key/string/
number characters. These follow the current canonical reader's bounds:
2048 commas permit 2049 children, and at most 65536 container/comma tokens
permit at most 65537 value nodes. Decoded text cannot exceed source text.
This defense neither parses a second JSON dialect nor qualifies a wider or
narrower admitted corpus. Infinite/lazy-invalid Haskell values are not input.

Explicitly unsupported here: older 2.0/2.1 documents, future document versions,
new expression/operation/literal tags, and undeclared modeled fields. This is
a pinned 2.2/2.3 data-reader slice, not a replacement compatibility claim.

`AstCheck.hs` contains synthetic shape, identity, order, optional-presence,
literal and resource-defense controls. Some vectors deliberately fail whole
document semantic rules (for example duplicate table IDs) to test that the
data reader preserves evidence rather than silently overwriting it. Resource
vectors use opaque metadata and are not accepted-program fixtures.

Maintained strict build: `make native-jstg-check-build` uses the pinned GHC, `--make -Wall -Werror -threaded
-rtsopts -hide-all-packages`, packages `base bytestring text`, include roots
`native-hs/jstg`, `native-hs/jstg`, `native-hs/jstg`,
`native-hs/jstg`, this `AstCheck.hs`, and separate owned object/dump/
binary paths. `make native-canonical-reader-check SCHEMA_JSON=<bound-schema> ACTUAL_JSTG=<bound-document>` also runs the canonical pipeline and decoder boundary checks. Run under
the existing admitted resource/sandbox guard with `+RTS -M384m -RTS`.

Optional `ast-check --actual HASH_BOUND_OWNED_JSTG` uses the existing
`BoundedInput` (1 MiB cap), `CanonicalValidate` and `Jstg.Json` parser before
reading the AST. It checks only a nonempty `main:Main` data document, not a
fresh compile or schema/full-validation proof. First retained candidate:
`/private/tmp/jvm-ghc-native-fresh-hello-prepared-20261018-4tr9_hrv/hello actual/work/demo-src-mnqd7vf_/Main.jar.stage/jstg/Main.jstg.json`,
9644 bytes, SHA-256 `59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5`.
Bind those bytes independently before using the optional check.

Primary contracts: `docs/spec/JSTG-V2.md` sections 3–9,
`schemas/jstg-v2.schema.json` (structure; spec prevails), and
`jvm/compiler/src/ghcjvm/compiler/{Jstg,Reader}.java`. Existing admission and
all independent oracles stay unchanged. Strict compilation, Haskell checks,
actual-document AST reading and compiler integration are **UNRUN**.
