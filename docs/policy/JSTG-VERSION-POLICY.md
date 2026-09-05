<!-- SPDX-License-Identifier: Apache-2.0 -->
# JSTG version and migration policy (v1)

Normative for Goal 0003. This is not a v2 specification. No v2 document
exists; this policy says what a **v1 reader** does today and what a
later change must not pretend is still v1.

## A v1 reader and a non-v1 document

A v1 reader admits exactly the magic `GHC-JVM-ADAPTER-BUNDLE-v0`
(`features.MAGIC`). A first line that differs is refused without further
interpretation (`features.check`, magic branch; spec **R1.2**). That is
the whole story for “a v2 document”: there is no v2 magic to recognise,
and guessing is forbidden.

## Compatible additions (no version bump)

These do not change v1 field meaning. A producer may emit them; a v1
reader’s behaviour is already defined.

- **`x-` optional headers.** A key prefixed `x-` is accepted, not
  interpreted, and named in the verdict (`features.check` /
  `OPTIONAL_PREFIX`; **R2.5**). Adding a new `x-` key is not a version
  bump.
- **New reserved feature names.** Names may be added to spec section 6
  as *known unspecified*. A producer that emits the construct MUST
  declare it in `requires`. A v1 reader still refuses every
  `requires` value (`SUPPORTED_FEATURES` is empty; `features.check`
  require-key loop; **R2.6**). Reserving a name is documentation, not
  implementation.

A header that is neither a R2.1 key, nor `requires`, nor `x-` prefixed
is refused (`features.check` unknown-key branch; **R2.4**). That is not
an extension point.

## Changes that force a version bump

A later encoding is not v1 if it does any of:

- **A new record kind the reader must interpret.** `canonical.parse`
  *preserves* unrecognised kinds (R1.5) so round-trip stays lossless;
  preservation is not a v1 meaning for the kind. Requiring readers to
  understand a new kind is a new version (or a declared feature with
  rules and fixtures), not a silent v1 extension.
- **A changed field meaning.** Example: treating `not=` as a version
  claim. v1 MUST NOT (`R2.1`; `features.KNOWN_HEADERS` carries `not`
  without interpreting its value).
- **A narrowed rule.** Making a previously accepted document invalid
  (or the reverse) is a version bump. v1’s fail-closed defaults
  (`SUPPORTED_FEATURES` empty, R2.4, R2.6) stay as specified.

## How section 6 names graduate

Spec section 6 lists reserved feature names (`safepoints`, `casts`,
`ffi`, `concurrency`, `unboxed-shapes`, `sized-numerics`,
`hierarchical-modules`). They are not v1 rules.

Graduation is the later goal that can exercise the construct:

1. Keep the name. Do not invent a parallel name.
2. Ship rules and fixtures together (ADR 0009).
3. Add the name to `SUPPORTED_FEATURES` only when the reader implements
   it. Until then **R2.6** still refuses `requires=<that name>`.
4. If the work needs a new record kind, a changed field meaning, or a
   narrowed rule, it is a **new version**, not a v1 `SUPPORTED_FEATURES`
   edit.

There is no v2 document to migrate toward. A producer targeting a v1
reader either stays inside the corpus-bounded v1 surface or declares a
feature and is refused.
