<!-- SPDX-License-Identifier: Apache-2.0 -->
# A hypothesis that did not survive: the accepted record-kind set

## What I suspected

`schema.record_kinds()` derives the v1 record kinds by regexing `canonical.py`'s
module DOCSTRING, and `test_record_kinds_are_pinned_against_the_spec` compares
that against kinds scraped from the spec. Both sides are documentation. Nothing
in that pair reads the validator. So: could the validator's accepted-kind set
drift from both, unnoticed?

## Measurement

Mutation, isolated mirror at HEAD, git-initialised, `PYTHONDONTWRITEBYTECODE=1`,
all four suites per row, anchor asserted to occur exactly once.

    NO-OP CONTROL   comment only                         SURVIVED  (harness sane)
    M-A  fail-OPEN  RECORD_ARITY += {"bogus": 1}         SURVIVED
    M-B  fail-CLOSED RECORD_ARITY -= "ref"               KILLED

The control took three repairs to survive. It was killed first by
`make -C` instead of `cd`, then by the sentinel suite's H8 dependency, then by
`cp -R` resetting mtimes so `check_disabled` saw build products postdating the
recorded exit. Each repair was caught by the control, which is what it is for.

## The hypothesis was WRONG

M-A survived, but not because of a hole. A direct reproducer shows the STOCK
validator already accepts an unknown record kind:

    b = Bundle(magic=m.magic, headers=m.headers,
               records=m.records + (("bogus", ("x",)),))
    validate.validate(b)  ->  Result(errors=[])       # stock AND mutant

`RECORD_ARITY` was never the gate for unknown kinds, so mutating it proved
nothing about one. And acceptance is what the spec REQUIRES: **R1.5** says a
reader MUST preserve records it does not recognise, and the version policy says
preservation "is not a v1 meaning for the kind". The spec defines R3.1-R3.4
without ever closing the set. Current behaviour is correct.

Recorded so the next reviewer does not re-run this. NOT a defect; NOT
CRITICAL/HIGH.

## What is left, and it is small

An asymmetry the spec does not justify: an unrecognised HEADER is refused
(R2.4, with a stated rationale -- "an unrecognised header is not assumed
harmless"), while an unrecognised RECORD is accepted (R1.5). The same
reasoning would argue for refusing both. The defence is that a genuinely new
encoding changes the magic and R1.2 refuses it; a producer that adds a new
record kind WITHOUT bumping is out of contract, and a v1 reader cannot detect
that. That is a producer-side policy violation the reader is not designed to
catch, which is defensible -- but it is unstated. One sentence in the spec
would settle whether the asymmetry is intended.
