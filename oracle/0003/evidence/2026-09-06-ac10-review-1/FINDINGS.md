# Goal 0003 AC10 — first independent review

Read-only review at `a0023689`. Verdict returned: **AC10 cannot be marked
satisfied** — three HIGH. All three confirmed by the supervisor and addressed.

A methodological note from the reviewer worth keeping: mutation testing needs
`PYTHONDONTWRITEBYTECODE=1`. Without it a stale `.pyc` silently reused a prior
mutant and gave a false result.

## HIGH 1 — R5.1, the spec's only error condition, was unenforced

Verified: rewriting the golden bundle's `status C7Reject REFUSE ...` to
`ACCEPT` gave `bundle.txt: valid`, exit 0. Stripping `form=`/`reason=`/
`source=` from the REFUSE also validated clean.

**Fixed for the well-formedness half:** a `REFUSE` record must now carry all
three fields, with a fixture.

**Honestly bounded for the other half.** A v1 reader CANNOT determine that a
module ought to be refused: the document records a `stg` DIGEST, not the
module's forms. Flipping the verdict still validates clean, and no validator
patch can change that — the information is not in the document. Recorded as
spec rule **R5.1a**, with a test that asserts the limit so it cannot regress
silently: if the validator ever does catch it, that test fails and R5.1a is
stale. Closing it properly is a v1 encoding change, a governor decision.

## HIGH 2 — non-UTF-8 input failed open with absolute paths

`except OSError` did not cover `UnicodeDecodeError`. Verified: an uncaught
traceback naming the repository path and a `/nix/store/...` hash, exit **1**.
Both AC6's prohibition — a store hash is nondeterministic across machines —
and a fail-open on R1.1.

Fixed at both call sites. Now `notutf8.txt: cannot read (UnicodeDecodeError)`,
exit 2, zero absolute paths.

## HIGH 3 — ADR 0009 promised a spec item the spec omitted

The ADR's decision text names "the let-no-escape the corpus actually
contains"; the spec mentioned it zero times. The corpus does exercise it.

Added as **R4.4**. The first version of that rule described `\j` from
assumption; it was rewritten from the dump after checking — `C4Rec-stg.txt:36`
is `let-no-escape {`, line 40 carries `[LclId[JoinId(1)(Nothing)]...]`, line 41
is `{even} \j [k]`, two join binders in that dump and none elsewhere. Citing an
artifact without opening it is the reviewer's own finding 9.

## MEDIUM and LOW, fixed

  * **R2.2 was enforced for `export` only** — `stg` and `status` records naming
    an undeclared module were accepted. Now checked, with a fixture.
  * **An arm with no test**: `if 0:` on the R3.3 source-module branch produced
    ZERO failures. Fixture added.
  * **R3.5 was narrower than `bundle.py`'s `LEAK`** — it checked `"/"` only, so
    a Windows path, a pid or an ISO timestamp validated clean, and headers were
    not scanned at all. Widened to match, with fixtures for both.

## Cleared by the reviewer, verified not asserted

A full mutation matrix over `validate.py` and `features.py`: every check maps
1:1 to exactly one failing test. **The fuzz reaches its target** — instrumented,
5000/5000 cases parse and reach `validate`, 3116 produce errors, 454 hit a
feature rejection; not a control that cannot fail. **AC3 has no GHC-identity
coupling**: a second, independently written bundle (`modules=Alpha,Beta`)
validates clean. R4.1's table equals the measured corpus exactly, both
directions.

## Still open, recorded not fixed

Reviewer findings 6, 7, 9 and 10: record shape and ordering are unchecked
(digest shape, `ACCEPT|REFUSE` literal, sortedness, `modules` order,
duplicates); the identity grammar forbids dotted module names, so a real
`Data.List` would be refused; two coverage tests check less than their
docstrings claim; and `not=jstg-v1` is a defined key whose value nothing reads.
These are MEDIUM/LOW and go to the next round rather than being rushed.
