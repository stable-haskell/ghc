# The adapter validates a different program than the hook exports

Severity: **HIGH**. Found by the supervisor on 2026-09-06 after the overlay
compiler was built. None of the three AC10 reviews could have found it: it is
invisible without a patched compiler.

## The mismatch

The adapter pipeline — `refuse.classify_all`, `identity.extract`,
`bundle.build_text` — reads dumps headed `Initial STG:`
(`observe.PRE_HEADER`, the default `header` argument throughout). That is
**pre-unarise** STG.

The hook exports **post-unarise** STG. That is the whole point of the
attachment point, and AC8 confirms it: the unarise-sensitive needles are
present before and absent after.

So every AC6 and AC4 verdict is computed over a program the seam does not
carry.

## It is not hypothetical

Unarise INTRODUCES forms. Classifying C5Unar's actual exported STG, produced by
the built compiler:

    REFUSE module=C5Unar source=C5Unar.hs:0
           form=word2Int# reason=unclassified-stg-form

`word2Int#` appears **0 times** in the pinned pre-unarise
`C5Unar-stg.txt` and is not in `ALLOW_FORMS`. It arrives with unarise, which
lowers unboxed-sum tag dispatch through a `Word#`-to-`Int#` conversion.

Measured across all seven modules, pre-unarise against post-unarise form sets:
six agree, C5Unar does not — the module whose entire purpose is to exercise
unarisation.

## What it costs

  * **AC6** ("unsupported STG forms fail with precise diagnostics", six
    accepted): the six-accepted result does not hold on the exported STG. It is
    a statement about Initial STG.
  * **AC4** (byte-identical bundles): the bundle hashes `Initial STG:` bodies,
    so it is a canonical digest of the wrong phase.
  * Secondary: `source=C5Unar.hs:0`. `source_location` could not find
    `word2Int#` in the source because unarise introduced it, so a
    compiler-introduced form gets line 0. Diagnostics that name a source line
    cannot do so for forms with no source origin.

## What it does NOT cost

AC8 is unaffected and is the reason this was findable: it compares the two
phases directly and correctly reports them as different.

`word2Int#` is very likely benign — a tag conversion reaching no closure
payload or info table — so the eventual fix is probably to re-base the corpus on
post-unarise dumps and classify the introduced forms deliberately. That is real
work with real verdict consequences and is NOT being done here as a quick
allowlist edit; adding `word2Int#` to `ALLOW_FORMS` to restore a green would be
exactly the move this goal has spent the day correcting.

## Status

AC6 and AC4 are downgraded to DEMONSTRATED (pre-unarise only). They are not
withdrawn: the machinery works and its controls fire. What is now known is that
it has been pointed at the wrong phase.
