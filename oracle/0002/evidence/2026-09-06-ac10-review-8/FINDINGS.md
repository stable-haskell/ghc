# Goal 0002 AC10 — EIGHTH independent review

Read-only review at `a4d3349e`/`fb028f7b`. Verdict: **AC10 cannot be marked
satisfied** — one CRITICAL, three HIGH, two MEDIUM.

## Finding 1 — CRITICAL. AC8 was marked DEMONSTRATED on a measurement of AC1

AC8 (`goals/0002-ghc-to-jstg-adapter.md:97`) is *"Representative
frontend/typechecker/Core PLUGIN transformations appear correctly in exported
post-plugin JSTG."*

What `98558485` demonstrated is that the hook fires and its output is
post-unarise — AC1's property, in AC1's words. `ac8_rerun.py` prints exactly
that. There is **no plugin evidence anywhere**: no fixture, no run; the only
`plugin` hit outside a denylist token or a review quote was the AC-STATUS row
claiming DEMONSTRATED.

This was a false claim by the supervisor, of exactly the kind this goal has
spent the day correcting: a real measurement credited to a criterion it does
not address. **AC8 is reverted to NOT DEMONSTRATED.** It needs a Core plugin
that transforms something and an assertion that the transformation is visible
in the exported STG. That work has not started.

## Finding 2 — HIGH. An operator BINDER NAME defeated the denylist

`NOT_SIGNATURE` was a denylist searched over the text before the `::`. GHC
prints an operator binder as `(C1Arrow.-->)`, so the NAME matched, the region
was rejected, and the type was scanned as an expression:

    (C1Arrow.-->) :: GHC.Internal.Prim.Array# [GHC.Internal.Types.Int] -> ...
    -> REFUSE module=C1Arrow form=Array#

Reproduced on `-->`, `>->`, a class method, and `of'` (the word boundary in
`\bof\b` catching a trailing quote). Eighth consecutive defect in this
predicate, and the THIRD time a denylist here has failed.

Replaced with `SIG_PREFIX`, an allowlist of the shape a binder prefix has:
name, optionally parenthesised and qualified, optional occurrence-info bracket.
Saying what a signature IS cannot be defeated by an unanticipated operator.
Verified: all committed dumps and fixtures unchanged, corpus verdicts
unchanged, and the review-4 `case __ffi_... :: [p] of` arm still REFUSEs.

## Finding 3 — HIGH. `make check OUT=<scratch>` still rewrote committed files

`EMIT` was hardcoded to the committed path rather than derived from `OUT`, and
`refuse.py classify --emit` does `mkdir`/`write_text`/`unlink` there — seven
git-tracked files. Redirecting `OUT` was believed to make corpus targets safe
to run. It did not; the supervisor had been relying on that belief.

`EMIT` now follows `OUT`, keeping the canonical location only for the default
build, and the `--cmm-root` at the validation step uses `$(EMIT)` instead of a
hardcoded path. Verified: `make check OUT=<scratch>` leaves
`patches/ghc/adapter/emit` untouched.

## Finding 4 — HIGH. The corpus' only negative control could not say why it fired

`BOGUS_ETA` asserted `test $$R = 2` and nothing more, so it passed on exit 2
from ANY cause — a missing header, an empty file, unrelated text. It had in
fact been green for a while purely because the header was wrong.

The control now also requires the recorded diagnostic to NAME the needle and
the header to be present. Verified both ways: it passes for the right reason,
and handed a garbage dump it fails with `CONTROL FIRED FOR THE WRONG REASON:
header not present`.

## Finding 5 — MEDIUM. STG before the banner was invisible

`refuse` and `bundle` sliced at `text.index(header)`; `identity` read the whole
file. A binding PREPENDED to a dump therefore satisfied export-presence while
being invisible to the classifier and the digest: a `unpackClosure#` binding
gave ACCEPT and a bundle byte-identical to the baseline. Both existing F2
controls APPEND, so neither could see it.

A shared `observe.stg_body` now finds the banner as a LINE and refuses any
non-whitespace before it, rather than silently dropping it. A prepend control
was added.

## Finding 6 — MEDIUM. AC-STATUS self-contradictions

Sections still describing F3-F10 as unestablished, AC4/AC6 as NOT
DEMONSTRATED, `PRIMOP_APPLY` and `display_path` bodies that no longer exist,
and several stale numbers. Being corrected.

## Negative result: fail-open held again

The reviewer could not swallow a real application. Attacked with char literals
(GHC prints `'"'#` unescaped — a genuine gap in `STRING_LIT`, unreachable
because GHC floats every string to its own binding), type-level `Proxy '"'`,
escaped strings, `let`-hidden `unpackClosure#`, ffi-`::` plus deny form, case
alts, GADTs, type and data families, classes, `where`, newtype deriving,
LinearTypes, no-signature modules, `-dppr-cols` 1-200. A sweep over the corpus,
all fixtures and 25 scratch dumps found **15** applications suppressed by the
predicate, and all 15 are genuine type mentions. Zero fail-open instances.
