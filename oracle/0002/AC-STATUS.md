# Goal 0002 acceptance criteria — current state

Derived from the tree at each landing commit, not from commit prose.

**2026-09-06: SEVEN CRITERIA WERE DOWNGRADED.** They were recorded as
DEMONSTRATED on 2026-09-05. The AC10 independent review refuted that, and the
supervisor confirmed the two CRITICAL findings and one HIGH against source
before accepting them. The earlier table was wrong; this one replaces it.

The reason the first table was wrong is the lesson this repository keeps
relearning: **a control that fires proves only what it actually perturbs.**
Every control listed in the old table did fire. None of them perturbed the
property its criterion claims.

| AC | criterion (abbreviated) | state | finding |
|---|---|---|---|
| 1 | hook demonstrated after unarisation, with sentinel | DEMONSTRATED | F6 fixed |
| 2 | general backend has no GHC-internal dependency | DEMONSTRATED (thin) | F4 fixed |
| 3 | no Cmm/native/info-table detail in what is emitted | DEMONSTRATED (thin) | F9 fixed |
| 4 | byte-identical bundles, 3 builds, distinct paths | DEMONSTRATED | re-based post-unarise |
| 5 | deterministic, referentially complete symbols | DEMONSTRATED | F5 fixed |
| 6 | unsupported STG forms fail with precise diagnostics | DEMONSTRATED | re-based post-unarise |
| 7 | native GHC green; disabled path non-invasive | DEMONSTRATED | F10 fixed |
| 8 | plugin transformations appear in exported output | NOT DEMONSTRATED | no plugin evidence |
| 9 | adapter patch small, documented, isolated | DEMONSTRATED (patch only) | `98558485` |
| 10 | independent review finds no unresolved critical/high | NOT SATISFIED after SEVEN reviews | see below |

**Re-run on 2026-09-06 against the repaired code**, artifacts regenerated:
`oracle/0002/evidence/2026-09-06-rerun/ARMS.txt` (12 arms, 0 failed) and
`patches/ghc/corpus/observed/bundle-runs.txt` (AC4). Reproduce with
`python3 patches/ghc/rerun_criteria.py` and
`python3 patches/ghc/adapter/ac4_rerun.py`. Exit codes are taken from
`subprocess.returncode`; the shell form `cmd | tail; echo $?` reports tail's
status and has produced false greens here before.

AC1, AC4 and AC7 carry explicit CONTROL arms in the harness. AC2, AC3, AC5 and
AC6 do NOT: their controls are the F1-F10 regression tests, each observed
failing before its fix. Saying "each criterion has a control" here was itself
an overstatement (second review, M4) and is corrected rather than repeated.

AC3 is also marked thin (third review, R7): its six `.txt` inputs are 20-21
byte `ACCEPT module=Cn` lines, so the Cmm scan covers `C7Reject.refuse` and
little else.

AC2 is marked DEMONSTRATED (thin): the check is now an allowlist rather than a
twelve-needle denylist, but `backend/` holds one placeholder file, so it scans
one file. It is honest about what it covers and will strengthen when Goal 0004
populates that tree.

AC4 now runs at THREE distinct absolute paths, all outside the
`oracle/0002/corpus/` marker the old `display_path` truncated at -- under F8
that alone would have moved the hash. Its control adds one STG binding, with no
new export, ref or verdict, and the hash moves from 2abbdb8d to bf8db8a8.

## AC8 was claimed on a measurement of AC1

**Withdrawn 2026-09-06** (eighth review, finding 1). AC8 asks that
"representative frontend/typechecker/Core PLUGIN transformations appear
correctly in exported post-plugin JSTG". What was demonstrated in `98558485`
is that the hook fires and its output is post-unarise — AC1's property, stated
in AC1's words.

There is no plugin evidence anywhere in the tree: no plugin fixture, no plugin
run, and `ac8_rerun.py` prints "hook fires and its output is post-unarise".
Marking AC8 DEMONSTRATED on that was a false claim by the supervisor, of
exactly the kind this goal has spent the day correcting — a real measurement
credited to a criterion it does not address.

AC8 needs a Core plugin that transforms something, and an assertion that the
transformation is visible in the exported STG. That work has not started.

## RESOLVED: the corpus is re-based onto the exported phase

The corpus dumps are now `-ddump-adapter-stg` output from the built overlay
compiler, and the pipeline's default header is `GHC-JVM-ADAPTER-STG:`. The
pre-unarise dumps are kept as `*-stg-initial.txt`, because AC8 compares BOTH
phases and deleting them would destroy that evidence.

Verified on the re-based corpus: six ACCEPT and C7Reject REFUSE with source line
and reason; Cmm scan `scanned=7`; AC4 three builds at three distinct paths, one
hash, control moving it; all 12 harness arms; 66 unit tests. Bundle hash is now
`2abbdb8d`.

`word2Int#` — the form that exposed the mismatch — is classified with its
justification rather than appended to restore a green.

**It is not the only form unarise introduces** (fifth review, finding 2, and my
commit `55610122` said otherwise). `GHC/Builtin/PrimOps/Casts.hs:getCasts`,
which `Unarise.mkCast` draws on, covers Float/Double, Addr/Word/Int and the
sized Int/Word conversions. The reviewer measured seven on a module with more
unboxed-sum slot mismatches than the pinned corpus has:
`int2Addr# int2Word# int8ToWord8# intToInt8# word8ToWord# wordToWord16#`.

The corpus exercises ONE sum shape, so the allowlist is under-exercised. This
is fail-closed — an unclassified introduced form REFUSES — but `int2Addr#`
materialises a machine address, so `word2Int#`'s reasoning does NOT generalise
to the class. The `getCasts` set has since been analysed in full against the GHC source:
`evidence/2026-09-06-corpus-phase-mismatch/GETCASTS-REPORT.md`, 30 primops, 21
observed in scratch overlay compiles, each with its `Casts.hs`,
`StgToCmm/Prim.hs` and `primops.txt.pp` citation. Same-width Int/Word and
integer widen/narrow are ALLOW-able on `word2Int#`'s ground; Float/Double casts
are never emitted by unarise at all, because those slots are deliberately not
shared (`RepType.hs:344-348`, verified).

**None were added to `ALLOW_FORMS`.** No pinned artifact exercises them, and an
unexercised allowlist entry is exactly how the phase mismatch hid. They go in
when a corpus shape producing them goes in.

**`int2Addr#` and `addr2Int#` are UNRESOLVED.** Both lower to `opNop` with
`code_size = 0` — `word2Int#`'s exact argument — but the RESULT TYPE is
`Addr#`, the type `unpackClosure#` uses for an info-table pointer. That a
native backend emits no instruction does not settle whether a JVM backend could
turn such an `Addr#` into a closure reference. Not ALLOW by analogy, not DENY
since the primop loads nothing. Fail-closed already REFUSES them as
unclassified, which is the correct conservative outcome for a null.

## The adapter WAS pointed at the wrong compilation phase

`oracle/0002/evidence/2026-09-06-corpus-phase-mismatch/FINDING.md`. HIGH, found
after the overlay compiler was built and invisible without it.

The adapter classifies `Initial STG:` dumps; the hook exports POST-unarise STG.
Unarise introduces forms, so the two differ: C5Unar's actual exported STG is
REFUSED for `word2Int#`, which occurs zero times in its pinned pre-unarise dump.
AC6's six-accepted and AC4's bundle are therefore statements about a program the
seam does not carry. Both are downgraded to (pre-unarise only) rather than
withdrawn — the machinery and its controls work; they are aimed at the wrong
phase.

## A SECOND review found three more, one CRITICAL, inside the repairs

`oracle/0002/evidence/2026-09-06-ac10-review-2/FINDINGS.md`. Commissioned to
attack the F1-F10 repairs rather than re-audit the originals, and it was right
to be:

  * **H1 CRITICAL** — `APPLY_AFTER` did not allow GHC's saturated-application
    marker `!`, so `I#! [1#]` was invisible. C3Clos, C5Unar and C6Xmod observed
    NOTHING and were ACCEPTed on an empty observation, and a `!`-marked
    `unpackClosure#` evaded the deny list. That is the F1 defect class
    reintroduced by the F1 repair. Fixed `6bd498a5` for C3Clos and C6Xmod.
    **C5Unar is still ACCEPTed on zero observations** (third review, R2): its
    only applications are the disclosed `(#,#)` gap and `TrNameS!`/`Module!`,
    which carry no `#` and are never tokenised. Two of the three named modules
    were cured, not all three, and saying otherwise here was an overstatement.
  * **H2 HIGH** — the AC7 arm passed on a 0-byte `disabled.txt`, and on
    unrelated text, with nothing establishing a compile had run. Fixed
    `4d5246e9`; the compiler exit and build products are now required.
  * **H3 HIGH** — a `::` anywhere on a line exempted the whole line. Fixed
    `6bd498a5` by removing the exemption, which BINDER_META already covers.

Two of the three were defects in work done to repair the first review. That is
the strongest available argument for keeping the review loop running rather
than declaring the seam sound.

## Every finding, and what closed it

| # | severity | closed by | test written first |
|---|---|---|---|
| F1 | CRITICAL | `f733f55d` | wrapped/underscore/multi-hash primops refused |
| F2 | CRITICAL | `fa98affe` | a body change must move the bundle |
| F3 | HIGH | `a1a3b88d` | a module reaching a refused module is refused |
| F4 | HIGH | `17a22896` | six GHC-internal imports each caught |
| F5 | HIGH | `51b1c92e` | duplicate top-level binder is a COLLISION |
| F6 | HIGH | `952fb002` | two-line and prose-mention POSTs rejected |
| F7 | LOW (was HIGH) | reclassified | no code change; see below |
| F8 | HIGH | `c56cf583` | no path token; corpus location cannot move the hash |
| F9 | MEDIUM | `fbfdaad5` | a Cmm token in a .refuse file is seen |
| F10 | MEDIUM | `fbfdaad5` | --disabled fails closed on a bad corpus |

## F7 is real but was graded too high

The review called it HIGH: `observed/bundle-runs.txt` records
`distinct_paths=2` while `13d3e7da`'s subject says "three checkout paths".
The artifact is right and the commit subject overstates it -- run1 and run2
share `.worktrees/0002-bundle`.

But `docs/testing/GOAL-0002-FREEZE.md` froze the interpretation as "N = 3 clean
builds MINIMUM, and at least TWO DISTINCT absolute checkout paths among them".
Three runs across two distinct paths MEETS that bar. F7 is an overstatement in
prose, not a shortfall against the criterion, so it is recorded as LOW with no
code change. AC4 fails on F2 and F8, not on F7.

This is the one place the review's grading was wrong while its fact was right,
which is why findings are reproduced before being adopted.

## Both CRITICAL findings are now fixed, and neither criterion is restored

F1 is fixed in `f733f55d` and F2 in `fa98affe`, each with a test written first
and OBSERVED FAILING against the shipped code. The criteria stay NOT
DEMONSTRATED regardless, because a criterion here is a statement about
artifacts, and the recorded AC4/AC6 artifacts were produced by the defective
code. AC4 additionally still carries F8 and F7.

Fixing F1 changed the published bundle hash from `a5f21b43...` to
`92e8d2d1...`: the scan now sees `+##` in C1Prim, present since slice 2 and
never classified because it was never visible, and F2 puts a body digest in the
bundle. Every recorded artifact naming the old hash is stale.

Two things worth keeping from the repair. The first F2 test PASSED against the
broken code -- name-only stubs happened to drop C6Xmod's content-derived ref
lines, so the green said nothing about bodies; the committed test holds
exports, refs and verdicts fixed and varies only a body. And the first F1 fix
over-corrected: letting whitespace span newlines made `:: GHC.Internal.Prim.Addr#`
match the next line's `[GblId, ...]`, inventing an `Addr#` application in all
seven modules. Over-refusal is safer than under-refusal and still wrong.

## The two CRITICAL findings, confirmed by the supervisor against source

**F1 — the refusal predicate is a same-line, alphanumeric regex.**
`patches/ghc/adapter/refuse.py:28` is
`PRIMOP_APPLY = re.compile(r"([A-Za-z+*-][A-Za-z0-9]*)#[ \t]+\[")`, and its own
comment says "Same-line". It therefore cannot see a primop application whose
dump line WRAPPED, which GHC's pretty-printer does on wide lines without any
adversarial input. `[A-Za-z0-9]*` excludes `_`, so `atomicModifyMutVar_#` is
invisible. `[ \t]+` after `#` means double-hash forms (`+##`, `==#`,
`reallyUnsafePtrEquality##`) are invisible. `DENY_FORMS` contains exactly one
name, `unpackClosure`.

The review injected a line-wrapped `unpackClosure#` into C1Prim and the gate
reported `CORPUS: six accepted, C7Reject refused`, exit 0, with the bundle
written and the published hash UNCHANGED. Raw closure and info-table access —
the one form this adapter exists to refuse — passed the whole AC6 gate.

**F2 — the bundle contains no STG.** `patches/ghc/adapter/bundle.py:59-76`
builds its text from MAGIC, `kind`, `not`, `scheme`, `unit`, `modules`, the
export names, the refs, and the ACCEPT/REFUSE status lines. **No dump content
reaches the bundle.** The dumps are read only to extract names and verdicts.
Replacing all seven dumps with 643 bytes of name-only stubs reproduced the
published hash exactly. AC4 hashes a template plus a name list, which is how F1
stays invisible: two semantically different corpora bundle identically.

**F8 — the bundle embeds a path, and prints NO_LEAK over it.**
`refuse.py:57-62` `display_path` returns `s[s.index(marker):]`, a string that
BEGINS `oracle/0002/corpus/`. `bundle.py:30-34` `LEAK` matches only `/Users/`,
`/home/`, `/nix/store/`, pid, hostname and timestamps, so a relative path is not
caught. The AC4 invariance across checkouts is invariance to the prefix the code
deletes; move the corpus outside that marker and the hash changes.

## Findings reported but NOT yet independently confirmed

F3 (refusal does not propagate across module refs), F4 (`boundary.py` denylist
misses `GHC.Exts.Heap`, the canonical info-table route, and skips several
suffixes), F5 (identities come from the source export list, never from dump
binders; the collision control injects the duplicate it then detects), F6 (a
two-line POST still satisfies the witness), F7 (`distinct_paths=2` in the
artifact against "three checkout paths" in `13d3e7da`'s subject), F9 (AC3 scans
six near-empty templates and skips the only file with content), F10 (the AC7
bundle half returns before reading input).

These are recorded as REPORTED. They are not counted as established, and they
are not counted as refuted, because the supervisor has not yet reproduced them.
Treating an unreproduced report as fact is the same error in the other
direction.

## What must happen before any criterion returns to DEMONSTRATED

A criterion returns only with a regression test that FAILS against the current
code and passes after the fix. The review notes that no existing test covers
line-wrapping, refusal propagation, bundle content-blindness, path-dependence,
or a degenerate POST — so each repair needs its test written first.
