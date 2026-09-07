<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review 983 — triage of three cleared-context reviews

Three reviewers ran with no prior context over the 51 commits since
`review-928`: validator semantics, the R1.6 single-model guards, and gate
wiring. Their reports are agent output and are **not** evidence; each item
below is marked by whether I verified it against source myself.

## Fixed in this review

| | finding | verified how |
|---|---|---|
| **H3** | `validate.py` accepted a refusal citing an **admitted** form as `unclassified-stg-form` — all 7 forms clean | reproduced through the suite's own fixture builder; red-green 7 failures / 91 OK |
| **H4** | `supervise_nix_realization.ROOT` pointed **outside the repository**; `SCRIPTS` did not exist, the evaluator import survived by accident, nix built with `cwd` outside the tree | computed the paths directly; red-green 2 failures / 19 OK |

## Confirmed by me, not fixed — operator decisions

| | finding | why not fixed here |
|---|---|---|
| **H5** | The R1.6 **runtime** guard's premise is false. It defines binary as control bytes or non-UTF-8; a base64-armoured pickle of the document is pure ASCII and passes. Confirmed **by construction** from the guard I wrote (`ALLOWED_CONTROL = {0x09, 0x0A}` plus a UTF-8 decode) — ASCII armour cannot trip either test. I did not re-run the reviewer's harness. | **This weakens an argument I gave the operator.** §11 cites the runtime guard as the mitigation that makes option A safe. It still kills round 18's control-byte codec, but it does not cover ASCII-armoured encodings, so its reach is narrower than I represented. §11 updated. |

## Reported, NOT yet verified by me

Listed so nothing is lost. Each needs source verification before it is treated
as fact — three of my own conclusions this week were wrong in the flattering
direction, and an agent report is weaker evidence than that.

**Gate wiring** — the freeze derivation covers four hardcoded `docs/` roots and
nothing binds the root list, with `docs/testing/GOAL-0002-FREEZE.md` reportedly
outside it; `SUITES` mirrors `patches/ghc/*/` unbound; `validate_handoff`'s
heading list is reportedly one short of `goals/TEMPLATE.md`; `check-report`'s
recipe is bound to `CHECKS` by name but not by its loop;
`test_no_test_hides_after_main` uses the last `__main__` block rather than the
first; `supervise_nix_realization`'s `--evidence-dir`/`--gate` are unbounded
while the marker walk scans only `oracle/0001/evidence/`.

**Single-model guards** — three further evasions (a codec in `cli.py` reached
by a flag; a payload on **stderr**, which the runtime guard never reads; a
`metavar=` that hides a subcommand from the `--help` scrape); false positives
on `dataclasses.replace` and on `from json import dumps`; `SCAN_FLOOR` is a
magnitude check that permits dropping a whole scanned root.

**Validator** — an unpinned exactness in the third R5.1 arm; the R2.1
duplicate-module check having no spec rule behind it; the M3 truncation guard
surviving restoration of both defects it names.

## Standing caution

Everything above is a candidate, not a finding. The two I acted on are the two
I reproduced myself.
