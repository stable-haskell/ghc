# Goal 0003 AC10 — seventh review

Read-only, built at `41495ff5` and **re-verified at `4fe33c9e`** after HEAD moved
mid-review. Verdict: **FAIL-IMPLEMENTATION**, CRITICAL empty, **four HIGH**, all
four class-versus-instance siblings of defects previously recorded as fixed.

Harness: 82 mutations across 5 batches, all four suites per row, anchors
asserted unique, a control per batch. **Its first batch-2 control FIRED** — a
timed-out run's python was racing the re-run against the same mirror — and that
batch was discarded and re-run serially. Every cited result comes from a batch
whose control survived.

## H2 — a test the governor's commit message claimed to have written did not exist

`d054d507` states "a new test asserts it ... If a future validator rule makes
the fixture invalid for some other reason, that test fails and says so".
`test_the_nonutf8_fixture_is_valid_except_for_its_encoding` existed **only as a
docstring reference**. The script that added it errored before reaching that
line, and the grep-it-back-out check looked for the helper rather than the
guard. **Sixth false claim in this project's history**, and the discipline that
exists to catch exactly this was applied too narrowly.

The reviewer proved the consequence rather than asserting it: adding a
plausible future rule -- refuse NUL in a header value, which is what
`\xff\xfe\x00` decodes to under latin-1 -- survives the whole suite, and then
the validate-site decode fixture passes while measuring nothing. That is round
6's H2 for the THIRD time. **Fixed**, and the guard verified to fire under
exactly that scenario.

## H1 — two AC7 guards passed having measured nothing on a clean checkout

`test_dump_header_still_rejected_with_good_evidence` and
`test_adapter_dump_is_a_leak` assert `check_disabled(...) == 2` using
`HERE/"build"`, which is gitignored. On a `git archive` the missing-product arm
returns 2 first, so both passed without reaching the dump-header check they
name. The un-swept siblings of round 6's H8: the recorded analysis noted the one
LOUD failure and not these two silent ones.

**Fixed** by provisioning real products into scratch. Verified on a clean
checkout: unmutated they pass, and with `hits` disabled they FAIL. Before, they
passed both ways.

## H3 — `diff` reported an incomplete difference set, live through the CLI

The multiset sweep was gated on the body being otherwise EMPTY. Round 5 fixed
the empty-body case; the non-empty case was untouched. A document differing in
a header value AND a duplicated record reported only the header:

    diff a.txt b.txt
    changed header unit main -> other        <- and nothing about the duplicate

Round 5's own words apply unchanged: an operator reading that concludes the
documents match. **Fixed** by always sweeping; the reviewer had measured that
removing the gate survives all 244 tests, so the correct behaviour was free.

## H4 — the arm the "every arm" test did not enumerate

`LEAK`/`LEAKY` have six alternatives; `test_leak_detects_every_arm_it_claims_to`
covered five. `\bpid\s+\d` had no fixture and was deletable from BOTH patterns
in silence -- round 6's H6 defect at the arm H6 itself did not enumerate.
**Fixed**, and the arm count is now pinned so a seventh cannot arrive
unfixtured.

## Still open

- **U1 / H8**: `make check` red on a clean checkout, pending an operator
  decision. Fully analysed in `../2026-09-06-h8-clean-checkout/ANALYSIS.md`.
- **M1** foreign-refusal reason unasserted; **M2** the adapter can emit a
  REFUSE record the reader rejects (`form=foreign:...` vs R5.1's vocabulary);
  **M3** R4.4 has NO enforcing code and its pin is defeatable; **M4** R5.1a is
  invisible to the citation check because `RULE` was widened in one test and
  not the other; **M5** R4.2's normative shapes pinned to nothing.

## Bound

82 mutations. Zero survivors in a category bounds that category at roughly 3/N
and establishes nothing stronger. Seven rounds have each found real defects.
