# Goal 0003 AC10 — third (confirmation) review

Read-only at `77749bff`. Verdict on entry: **one HIGH, three MEDIUM, one LOW**.
Round 2's three fixes confirmed genuine. All findings below are now fixed and
mutation-verified; the closing matrix is at the end.

## Confirmed fixed by the confirmation round

- Round 2's HIGH (`del f`, `UnboundLocalError`, absolute-path traceback, exit 1)
  is gone. 15 degenerate documents: zero exit 1, zero tracebacks, zero absolute
  paths. **13,000 fuzz cases** across three configurations: 0 crashes. Non-UTF-8,
  a directory and an empty file each exit 2 with basename-only diagnostics.
- Round 2's MEDIUM 1 (ref sortedness) and MEDIUM 2 (refusal contents) each kill
  a test when disabled.
- Mutation matrix redone in an isolated mirror with `PYTHONDONTWRITEBYTECODE=1`:
  **20 of 22 killed**, no-op control survived as designed.

## HIGH — R5.1a's bound was overbroad; R3.4's ACCEPT production had no code

`validate.py` inspected a status record only when the verdict read `REFUSE`.
Flipping the golden bundle's C7Reject verdict while **leaving the fields in
place** validated clean:

    status  C7Reject  ACCEPT  form=unpackClosure#  reason=...  source=C7Reject.hs:15
    -> valid; 32 records, 5 headers   rc=0

R4.1 names `unpackClosure#` DENIED and the form was **in the record**. So
R5.1a's premise — *"The document records a `stg` DIGEST, not the module's
forms"* — was FALSE for this document. Underneath it, R3.4 defines exactly two
productions and nothing checked arity, so `status C1Prim ACCEPT junk=whatever`
also validated: a normative production with no code, which is AC10's own clause.

**Fixed.** `STATUS_ARITY = {"ACCEPT": 2, "REFUSE": 5}` and a rewritten R3.4 loop
that rejects a duplicate status, a missing verdict, a bad verdict token, and any
field the production does not give. EXTRA fields are R3.4's and MISSING ones stay
R5.1's, kept disjoint so no fixture trips two rules — the subsumption that once
hid R3.1's duplicate check behind its order check.

**R5.1a narrowed** to the case it can honestly bound: a refusal whose fields are
STRIPPED and verdict flipped is still undetectable, because what remains is a
digest that says nothing about forms. The field-retained flip is now refused.
`test_R5_1a_flipping_a_refusal_to_accept_is_NOT_detected` still passes unchanged
— the documented limit was narrowed, not weakened.

## MEDIUM 1 — R5.1's empty-field arm had no fixture

Disabling `validate.py`'s empty-field arm produced ZERO failures in both sweeps.
Code correct, fixture missing — identical shape to round 2's MEDIUM 1.
**Fixed:** `test_R5_1_refusal_with_an_empty_field`.

## MEDIUM 2 — round 1's HIGH 2 fix was unguarded at BOTH call sites

Narrowing `except (OSError, UnicodeDecodeError)` to `except (OSError,)` produced
ZERO failures. `cli.py` reads its input in two places and neither had a
non-UTF-8 case. Round 2 already recorded a round-1 fix being reintroduced as a
defect; this is that shape. **Fixed:** a fixture at each site, and the matrix
below shows they are independent — each mutation kills its own test and only
its own.

## MEDIUM 3 — status uniqueness unenforced

A contradictory duplicate on an unreferenced module validated clean. R3.1
checked stg duplicates; R3.4 checked none. **Fixed**, with a fixture.

## Found while fixing, and not by the review: a test that could not fail

`test_every_negative_fixture_is_minimal` was a loop whose body was `continue`,
followed by `assertTrue(True)`. It asserted nothing while inflating the count —
the gate-that-cannot-fail class this goal exists to eliminate, inside my own
suite. Deleted rather than rewritten: the property it named (one fixture, one
rule) is genuinely carried by `_assert_only`, which every negative case uses.

## LOW — vacuous documents validate

Magic-only, `modules=`, and a lone bare line each report valid. No rule forbids
them: this is spec silence, not a code/spec mismatch. Recorded, not fixed —
closing it is a v1 encoding decision.

## Closing mutation matrix

Isolated mirror, `PYTHONDONTWRITEBYTECODE=1`, whole suite per mutation.

    CONTROL no-op (must SURVIVE)          SURVIVED
    R3.4 duplicate status                 killed (1): test_R3_4_two_statuses_for_one_module
    R3.4 no-verdict arm                   killed (1): test_R3_4_status_with_no_verdict_at_all
    R3.4 arity (extra fields)             killed (2): test_R3_4_accept_carrying_arbitrary_junk,
                                                      test_R3_4_accept_carrying_the_refusal_fields
    R3.4 verdict token                    killed (1): test_R3_4_verdict_is_not_accept_or_refuse
    R5.1 empty-field arm                  killed (1): test_R5_1_refusal_with_an_empty_field
    STATUS_ARITY ACCEPT widened           killed (2): test_R3_4_accept_carrying_arbitrary_junk,
                                                      test_R3_4_accept_carrying_the_refusal_fields
    cli VALIDATE-site UnicodeDecodeError  killed (1): test_non_utf8_fails_closed_at_the_validate_site
    cli FUZZ-site UnicodeDecodeError      killed (1): test_non_utf8_fails_closed_at_the_fuzz_site

**The harness lied twice before it was trusted.** Its first run reported the
control KILLED, because the mirror omitted `patches/ghc/sentinel` and
`patches/ghc/identity`, so one spec-coverage test errored on a missing import in
EVERY row. Two anchors were also wrong: `if len(f) < 2:` matched four sites and
was never applied, and the "validate-site" `except` anchor actually matched the
FUZZ site — which is why that row killed the wrong test. Both were visible only
because the row named which test died. A matrix whose control fires measures
nothing; the numbers above are from the run where it survived.

Suite: 57 tests, all green in the MAIN checkout.
