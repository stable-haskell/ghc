# Tracked test modules fail, and no gate runs them

*(Title corrected: it said "47". On a clean archive the count is 46, and
the 46-vs-47 difference is a flaky module, not an environment. See the
corrections at the end, which supersede the numbers in the body above them.)*

Found while closing AC10 round 9's M5, which observed that
`test_gate_covers_all_suites` claims "every unit-test suite in the repository"
while asserting only over `patches/ghc/`.

## Measured

    tracked tests/provenance/test_*.py      215
    named anywhere in the Makefile           97
    NOT named                               118
    of those 118, FAILING on a clean archive 46
    (47 in this working tree; one differs)

Each of the 118 was run individually (`python3 -m unittest
tests.provenance.<module>`), not as a batch — a batch invocation silently
collapsed to one argument under zsh, which does not word-split unquoted
variables, and reported a single loader error instead of 118 results.

## They are real failures, not absent artifacts

Sampled `tests.provenance.test_optp_stage2_base_semantic`:

    FAIL: test_library_probe_false_without_x_no_implicit_prelude
          AssertionError: OptPOutStableError not raised
    FAIL: test_hashes
          AssertionError: '4dc4e509…' != 'de900dd4…'

An expected error that is not raised, and a pinned hash that no longer matches.

## CORRECTION AND CONFIRMATION, measured after filing

Two things above needed fixing, and the second changes the verdict.

**The count.** "47 failing" was measured in the WORKING TREE. On a clean
`git archive HEAD` the number is **46 of 118**. One module
(`test_optp_stage2_base_semantic`) I first read as locally contaminated is not:
it fails in both.

**They are a REGRESSION, confirmed.** My first bisect reported PASS at every
sampled commit and was measuring nothing:

    printf "%s %s" "$(echo $c | head -c 9)" "$([ $? -eq 0 ] && echo PASS || echo FAIL)"

The first command substitution runs and resets `$?`, so the second reads the
exit of `head`, not of the test run. Every PASS was an artifact — the
exit-code trap this project's standing rules name, inside the measurement meant
to settle the question. Re-run capturing the status immediately:

    9611418d  PASS   Propose bounded base library --make OptP semantic fix
    cce7fdb9f  FAIL  Record 043100Z host-starvation contamination finding
    c46736212  FAIL  …
    601d99efe  FAIL  (HEAD)

So the module passed when it was added and has failed since somewhere in
`9611418d..cce7fdb9f`. Bound stated: that range holds 75 commits and this
sampled six of them, so the transition is located to a range, not a commit.

## Scope, and why this is not fixed here

The failing modules are `optp_stage2_*`, `d9c_*` and similar — Goal 0020's
in-progress `-optP` stage-2 work, whose implementation lives on other branches
(`agent/cursor/0020-p-det-optp-*` worktrees exist). Their pins were written
against a tree that master does not carry.

So there are two defects here and neither belongs to Goal 0003:

1. **46 tracked tests fail on a clean archive.** Whether that is expected for
   work-in-progress pins, or a real regression, is Goal 0020's question.
2. **No gate runs them**, so nobody would notice either way. `make check` names
   97 of 215 provenance modules explicitly, one target per module, which is why
   the other 118 were never noticed.

Adding them to `check` would turn the gate red for another goal's unfinished
work, so the M5 repair narrows the over-broad claim instead and records this.
The narrowed claim is still a real property: a new suite under `patches/ghc/`
cannot escape the gate.

Recorded for the operator. The question worth answering is whether those 47
should pass on master at all — if they should, this is a live regression nobody
was watching; if they should not, they belong behind a target that says so.

## LOCATED: one commit, two independent regressions

A correct bisect over the 75-commit range narrows to a single commit.

    GOOD  0b15e3df3  (parent)
    BAD   510e8193d  Wire libffi no_out_optp rsp semantic helper 594d9b63
                     to native-ghc.   nix/optp_out_stable.py +1298 lines

Three of three sampled modules that exist at the parent pass there and fail at
this commit. Two separate faults, in different test classes, so neither masks
the other.

### A. A pin with 36 copies and no single source of truth

`nix/optp_out_stable.py` is hashed and the digest pinned literally in test
modules. The commit changed the file, so the digest moved
`de900dd4…` -> `594d9b63…`, and updated the pin in **2** modules. **34** still
carry the old digest today:

    pinning NEW (594d9b63):  2 modules
    pinning OLD (de900dd4): 34 modules

That is an exact grep count, not a sample. It is the dominant cause of the 46
failures, and it is mechanical: the value has 36 homes and nothing requires
them to agree. The commit's own subject line quotes the new digest, so the
author knew the value moved; what was missing was any way to find the other 34.

### B. A refusal that no longer happens

Independently, `BaseSemanticNegativeTests` fails 1 of 6 with

    test_library_probe_false_without_x_no_implicit_prelude
    AssertionError: OptPOutStableError not raised

The test asserts `transform()` refuses with `error_code == "missing-source"`.
It does not refuse. This is a behaviour change, not stale bookkeeping, and it
is in the fail-OPEN direction: a case that was refused is now accepted.

Whether the new behaviour is correct is Goal 0020's call, not this goal's, and
I am not adjudicating stage2 OptP semantics here. What is in scope to say is
that the change went unrecorded and unnoticed across that range **because none of
these modules is named in the Makefile**. A fail-open change to a refusal
path is exactly what a gate exists to catch.

### The structural point

Both faults share one root: a value with 36 copies, guarded by tests that
nothing runs. Fixing the 33 LIVE_SHA pins without gating them restores green and
restores the same blindness. The gate is the fix; the pins are the symptom.

## SECOND CORRECTION: not a regression from health, a discipline never kept

`check_live_sha.py` in this directory implements the guard proposed above:
every module binding `LIVE = ROOT / "<path>"` and `LIVE_SHA = "<hex>"` must pin
the digest of the file `LIVE` names. Running it changes the story twice.

**All the pins are stale.** *(This paragraph said "36, not 34"; both figures
were grep hit-counts that mixed LIVE_SHA pins with other mentions. The
defensible population is 33, established below.)* The live digest of
`nix/optp_out_stable.py`
today is `4dc4e509…`, which matches neither `de900dd4…` (34 modules) nor
`594d9b63…` (2 modules). The file moved again after `510e8193`, so even the two
that commit updated are now wrong. Restricting to modules that pin `LIVE_SHA`
against a file they name:

    checked=33  stale=33

Zero of thirty-three agree with the file they claim to digest, and they have
drifted into TEN distinct values.

**And it was never green.** Sampling history:

    1259a0b1  2026-09-06  checked=33 stale=33
    019dc32f  2026-09-05  checked=33 stale=33
    22e9074c  2026-08-31  checked=33 stale=33
    88a25070  2026-08-26  checked=33 stale=33
    c8691d04  2026-08-24  checked=24 stale=22
    d35e58a8  2026-08-21  checked=0  stale=0

The last row is NOT the guard passing. `checked=0` means no module pinned a
`LIVE_SHA` yet, so exit 0 there is a claim over zero observations and must not
be read as health. From the moment these pins existed in number, 22 of 24 were
already stale.

So my "live regression" framing above was too kind to the code and too harsh
about the moment. Both statements survive, and they are different statements:

- `test_optp_stage2_base_semantic` specifically passed at `9611418d` and broke
  at `510e8193`. That bisect stands.
- The `LIVE_SHA` population as a whole has been majority-stale since it
  appeared. There is no sampled commit where this guard was non-vacuously
  green.

The second is the more useful fact and the less comfortable one. This is not
one commit that broke a healthy invariant; it is an invariant that was written
down 33 times and maintained approximately never.

**Bound:** six samples across roughly 900 commits. Six draws locate nothing
finely, and they cannot establish that no green window existed between them.

## Status of the guard

`check_live_sha.py` is a demonstration, deliberately NOT wired into any target.
It exits 1 today by 33 violations. Arming a red gate, or repinning 33 modules
whose correct values depend on unresolved Goal 0020 semantics, is the
operator's call and not this goal's.

## THIRD CORRECTION, from the periodic review

Two numbers above were wrong and are fixed in place.

**"Eleven distinct values" is TEN.** Counted from the guard's own output:
21x `de900dd4`, 3x `8e49b028`, 2x `e7282a3d`, and SEVEN singletons
(21+3+2+7 = 33; an audit caught "six" here, which sums to 32 -- an
arithmetic error inside the correction that fixed an arithmetic error). The
`checked=33 stale=33` figure and the guard being unwired are both confirmed;
the distinct-value count was the one number I got wrong.

**"Updated the pin in 2 modules" counted two CORRECT pins of a different
file.** `test_optp_stage2_cabal_syntax_h2010_cross_store_shadow_rel_060700Z.py`
and `test_optp_stage2_libffi_no_out_optp_rsp_semantic.py` do not pin
`nix/optp_out_stable.py` with `594d9b63` at all — that is their `BASE_SHA` /
`PROPOSED_SHA`, the digest of a frozen evidence copy, and it is right. So the
"36 pins, all stale" framing folded two correct pins of another file into the
count. The defensible statement is the one the guard measures: **33 modules
bind `LIVE_SHA` against a file they name, and 33 of them are stale.**

**And the 46-vs-47 difference was attributed to a cause I never measured.** I
wrote that 47 was the working tree and 46 the clean archive. The review ran
each of the 118 modules in both a `git archive` extraction (46 nonzero) and a
`git clone --local` (47), and found the single differing module is not the one
I sampled: it is
`test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z`, which is FLAKY —
3 failures in 8 runs, always on the concurrent-cleanup case. So 46 and 47 are
one measurement taken twice on a population containing a ~40%-flaky member,
and my environment explanation was a story fitted to two numbers rather than a
cause I established. In a document whose own subject is a measurement taken
without checking `$?`, that is the same error one level up.

## FOURTH correction, from an independent audit of the third

A delegate audited the corrections above and found the third one incomplete in
exactly the way the first was: headline totals updated, adjacent figures left.

    "six singletons"            21+3+2+6 = 32, not 33.  It is SEVEN.
    "675 commits"               the named range holds 75. Fixed in two places.
    "47 tracked tests fail"     46 on a clean archive; the title kept 47.
    "the 34 pins" / "36 pins"   both are grep hit-counts for one digest, mixing
                                LIVE_SHA pins with other mentions. 33 is the
                                measured population.

The "six singletons" error is the instructive one: it sits INSIDE the
correction that fixed "eleven" to "ten". The distinct-value count was right and
the multiplicities under it did not add to the total they were explaining.

**One item of that audit is itself wrong, and is not adopted.** It reports that
four tracked provenance files contain `594d9b63`. Measured: **2** under
`tests/provenance/`, and 25 tree-wide counting MANIFEST, SHA256SUMS and Goal
0001 evidence. Neither is 4. The document's "2 modules" figure stands; what
needed retracting was its interpretation, which the third correction already
did.

That is three layers of check finding an error in the layer above, and the
bottom layer still producing one. The lesson is not that anyone was careless —
it is that a total and its parts are two claims, and updating one of them is a
repair to an instance.
