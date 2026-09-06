<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check of the R4.2 / R5.1a gap closure

Verified against source at `efb2cc8f`; one mutation re-run in the MAIN checkout.

## Cited sites, each read

    test_R4_2_shapes_are_pinned         test_spec_coverage.py:282, assertIn over the span   CONFIRMED
    _rule_span returns text[pos:end]    test_spec_coverage.py:261                           CONFIRMED
    test_R5_1a_..._is_NOT_detected      test_validate.py:507, asserts errors == []          CONFIRMED

## The mutation that mattered, re-run here

The question worth asking of a spec-text pin is whether it can pass having
compared nothing — round 10 found exactly that shape elsewhere, and this
project has hit it repeatedly. Mirror of HEAD, sentinel seeded with `cp -Rp`,
`test_spec_coverage.py` no-op control SURVIVED, anchor unique:

    return self.text[pos:end]  ->  return ""      KILLED, 7 tests red

including `test_R4_2_shapes_are_pinned` itself, plus the R2.1 and R3.5
span consumers. An `assertIn` of a non-empty needle cannot succeed against an
empty string, so the pin is real. Agrees with the delegate.

## Verdicts accepted, with the residual stated

**R4.2 — COVERED as a pin of the spec's wording.** It can fail two ways
(changing the sum in the spec; an empty span). Nothing about it is vacuous.

The delegate then volunteered the part that was not asked for and is the
honest half: **nothing would catch a new unboxed TYPE added to
`oracle/0002/corpus/C5Unar.hs`.** `test_R4_2_shapes_are_pinned` never opens
that file, and no test under `patches/ghc/` asserts the Int#/Char# sum except
as spec-span text. A third unboxed *application* in a dump is an R4.1 event —
`ALLOW_FORMS` refuses it as `unclassified-stg-form` — but a third unboxed
*type* in the corpus source is caught by nothing.

That residual is ADR 0009's corpus-bounded scope operating as designed rather
than a defect: v1's rules are pinned to the frozen corpus, and changing the
corpus is a goal-level act, not a silent edit. It is recorded here because a
gap that is by-design still deserves to be written down, not assumed.

**R5.1a — COVERED as a pin that a documented LIMIT still holds.** The test
passes *because* the validator cannot detect a flipped verdict, which is the
rule's content. That shape deserves suspicion — a test asserting something is
NOT detected could pass no matter what the code did — so it was probed:
hardcoding C7Reject-ACCEPT detection in the mirror validator turns it red.
It is a real pin, not a tautology.

Both rules keep their NO-SITE-FOUND label in the mutation matrix, because
neither has a reader MUST that can be broken open. COVERED and NO-SITE-FOUND
are answers to different questions and both are true.
