<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-SHADOW-LIFECYCLE (not wired)

After annotated `review-146`. Live helper unchanged
(`6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`).

## Deliverables

| Path | Role |
|---|---|
| `diagnosis.md` | Facts + proof chain |
| `proposal.md` | MAY mapping (helper copy only) |
| `proposed_optp_out_stable.py` | Rev 7 lifecycle fix |
| `reproducer_concurrent_cleanup.py` | Deterministic concurrent proof |
| `captured/` | CmdLine excerpts + missing-rsp panic |
| `tests/provenance/test_optp_shadow_lifecycle.py` | Characterization + proposed |

## Status

Awaiting isolated adversarial/concurrency/security review before any
live helper edit or native-ghc build retry. E6/E7 forbidden. Goal 0020
AC6 empty. `oracle/expected/0001/` absent.
