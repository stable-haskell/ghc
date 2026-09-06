<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC-EVIDENCE v2 re-verified at a later HEAD

v2 was measured at `c37b6ed2`. HEAD is now `0607d690`, roughly thirty commits
later, and those commits changed `cli.py`, `features.py`, `view.py`,
`refuse.py` and four test modules. The document's own opening warns that
"values under a moving target must not be ratified stale", so it was re-run
rather than carried forward.

## Method

Every `module.Class.test_name` token in the document was extracted, deduplicated,
and each run individually in its own suite directory with
`PYTHONDONTWRITEBYTECODE=1`. Exit codes read from `$?` on the next line, no
pipeline.

## Result

    unique IDs extracted   105
    resolve and pass       103
    do not resolve           2

The two that do not resolve are exactly the two the document ITSELF lists under
"v1 IDs that no longer resolve", both renamed earlier for overstating their
assertions:

    test_spec_coverage.SpecCoverageTests.test_no_rule_promises_a_path
    test_observe.DisabledEvidenceTests.test_unrelated_text_without_evidence_fails_closed

So the extraction picked up the retired pair from that table alongside the 103
live IDs, and the document's claim of "103 unique IDs, all resolved" is exact
and still true at this HEAD.

## What this establishes, and what it does not

Establishes: the evidence package has not gone stale under thirty commits, and
nothing this session renamed or removed a cited test without recording it.

Does not establish: that those 103 tests are ADEQUATE to the criteria they are
cited for. The document says this about itself and is right to; a test
resolving and passing shows the code does what the test checks, not that the
test checks what the criterion requires. That gap is AC10's, not this file's.
