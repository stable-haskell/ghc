# Goal 0002 AC10 — SECOND independent review

Read-only review at `e573a7b9`, commissioned to attack the F1-F10 REPAIRS
rather than re-audit the original findings. Verdict returned: **AC10 cannot be
marked satisfied** — one CRITICAL and two HIGH.

Supervisor status: H1, H2, H3 CONFIRMED against source and FIXED. M4, M5
addressed. M6 accepted as already-disclosed.

## H1 — CRITICAL, and a regression inside the F1 repair

`refuse.py` `APPLY_AFTER` anchored the argument bracket immediately after the
token. GHC marks a SATURATED constructor or primop application with `!`
(`I#! [1#]`), so the bracket is not adjacent and the match failed.

Confirmed on the pinned corpus: C3Clos, C5Unar and C6Xmod observed **zero**
forms and were ACCEPTed on an empty observation — C6Xmod being the designated
cross-module module, carrying `D#!`, `I#!`, `TrNameS!`, `Module!`. A
`!`-marked `unpackClosure#` evaded the deny list outright.

This is the F1 defect class — invisible means accepted — reintroduced by the F1
repair. Fixed in `6bd498a5` with `!?`; verdict-neutral on the corpus.

## H2 — HIGH, in the re-demonstration evidence itself

`observe.check_disabled` asserted only the ABSENCE of dump headers.
`disabled.txt` is 0 bytes, because an ordinary compile with no dump flags
writes nothing — so the check passed on an empty file and on
`hello world, nothing to do with ghc` (verified, exit 0 for both). Nothing
established that a compiler had ever run.

Absence of evidence needed evidence of presence beside it. The recorded
compiler exit and the build products are now REQUIRED arguments, with two
controls that fail closed.

## H3 — HIGH

A `::` anywhere on a line exempted the whole line, and where GHC's
pretty-printer breaks is a formatting option (`-dppr-cols`), not a semantic
guarantee: `f :: Int = \r [x] unpackClosure# [x];` observed nothing.

The review proposed skipping only tokens right of the `::`. That would not fix
its own example, where the deny form is ALSO right of it. The exemption was
removed entirely instead: it existed to stop a type mention matching the next
line's binder metadata, and BINDER_META already rejects exactly that. Verified
module by module to change no observation on the pinned corpus.

## M4 — the "every criterion has a control" claim was false

Only AC1, AC4 and AC7 carry control arms in the harness. AC2, AC3, AC5 and AC6
rely on the F1-F10 regression tests instead. The overstatement is corrected in
`rerun_criteria.py` and `AC-STATUS.md` rather than repeated.

## M5 — non-POSIX paths

`LEAK` matched any `/` after F8 but a backslash path (`C:\Users\bob`,
`\\server\share`) contains none. Both spellings are now caught.

`ABSPATH` was NOT widened to `(/[^\s/]+)+` as proposed: that also matches a
division primop such as `/##`, scrubbing real STG out of the digest so two
different bodies hash alike — the F2 defect reintroduced through its own
repair. The pinned dumps contain no `/` at all, so nothing is scrubbed today,
and the limitation is recorded in `bundle.py`.

## M6 — the F4 repair guards nothing today

`backend/` holds one `.java` placeholder and `ghc_module_hits` applies only to
Haskell sources, so the allowlist is exercised by no file in the deny root.
AC-STATUS already says DEMONSTRATED (thin); "F4 fixed" describes the code, not
live coverage. Accepted as disclosed, not re-fixed.

## Confirmed sound by the reviewer

`propagate_refusal`'s `module_edges` genuinely closes the C6Xmod-only blindness
(synthetic C3Clos edge refuses with `via=C7Reject`, exit 2). The AC4 control
isolates the digest — exactly one line differs, `stg\tC1Prim\t<digest>`.
`BINDER_META` is fail-safe by construction: an unlisted key causes
over-refusal, never under-refusal. `ALLOW_FORMS` `+##` is exact-token and
admits no family. `duplicate_dump_binders` spans the two-line signature
correctly. All suites pass.
