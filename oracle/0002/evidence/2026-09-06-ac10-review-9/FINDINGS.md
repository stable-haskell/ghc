# Goal 0002 AC10 — NINTH independent review

Read-only review at `e8c07b05`. Verdict: **AC10 cannot be marked satisfied** —
two HIGH, two LOW.

**Filed retroactively on 2026-09-06** (tenth review, finding 2). This round's
findings existed only as source comments and commit messages while
`refuse.py:249`, `rerun_criteria.py:47,60` and `corpus/Makefile:70` all cite
"ninth AC10 review, finding N" as the provenance of current code. Evidence that
code points at must exist.

## Finding 1 — HIGH. Nested binder signatures were unprotected

`_in_type_position` took the FIRST `::` in the segment. For a let-bound local
that is the ENCLOSING top-level binder's, whose region had already ended at its
`] =`, so every local signature was scanned as an expression. Measured on a
NOINLINE local typed `Array# [Int]`: `forms=['I#','Array#']` and REFUSE on a
module applying no primop, with `source=...:0` because `Array#` is not in the
source at all.

Ninth consecutive defect in this predicate. Fixed by `BINDER_SIG`,
line-anchored, taking the LAST match before the token, which selects the
innermost enclosing binder. Review 7's regression — the kind's `::` in
`forall {k} (a :: k)` — cannot return, because that `::` is not at a line start
with a binder-shaped prefix.

**The first version of this fix was a NO-OP.** The `SIG_PREFIX` check it
replaced was left in place, re-testing the whole segment prefix, which fails on
any segment holding more than one line — that is, every nested binder.
`BINDER_SIG` matched and `SIG_PREFIX` rejected it anyway. Caught only because
the red test stayed red.

## Finding 2 — HIGH. The committed AC4/AC6 artifacts were two fixes stale

`observed/bundle.txt` was written at `13d3e7da`, before `fa98affe` (F2) and
`c56cf583` (F8), and still demonstrated both: **0 stg lines** where current code
emits 7, and an embedded `oracle/0002/corpus` path giving three `LEAK` hits.
Today's `bundle.py` would refuse to emit its own artifact of record.

Eight further artifacts were orphaned by a `.txt` → `.log` rename: the
must-fail targets wrote `refuse-c7.log` and `accept-C*.log` while the committed
evidence was `refuse-c7.txt` and `accept-C*.txt`. Nothing regenerated or
referenced them, so they sat showing the pre-F8 path.

It survived nine rounds because **nothing compared the artifacts to the code**.
A harness arm now asserts the committed `bundle.txt` equals `bundle.py`'s
output byte-for-byte.

## Finding 3 — MEDIUM. A default-on warning would break every consumer

The dump rules merged stderr into the dump while the dump is on stdout, so an
ordinary `-Woverlapping-patterns` warning (no `-Wall` needed) prefixed the file
and made `observe.stg_body` FAIL-CLOSED in refuse, bundle and identity alike.
Diagnostics now go to a sidecar. The seven post-unarise dumps still regenerate
byte-identical.

## Finding 4 — MEDIUM. AC1's property was still labelled AC8

Two harness arms were labelled `AC8` for the post-unarise phase comparison,
which is AC1's property — the same mistake the eighth review caught in
AC-STATUS, corrected there in prose and left standing in the script the
document tells the reader to run.

## Finding 5 — LOW

AC-STATUS said 69 unit tests and identity 10; measured 71 and 11, with 13 arms
rather than 12.
