<!-- SPDX-License-Identifier: Apache-2.0 -->
# 730000Z falsified wire — investigation + diagnostic capture proposal (740000Z)

Bounded read-only investigation of falsified semantic wire `730000Z`
(`9fab9f39…` over live `de900dd4…`). Live files unchanged.

| Artifact | Role |
|----------|------|
| `investigation-report.md` | Build vs host proof; 700000Z comparison; same/distinct invocation bounds |
| `proposal.md` | Diagnostic-only combined capture (falsified helper + v2) |
| `proposed_optp_out_stable.py` | `d55edb4a…` = semantic `9fab9f39` + v2 capture |
| `replay/d3402mv6_build_host_comparison.json` | Offline replay notes |
| `hypothesis.json` | Machine-readable verdict |

Adversarial review: `../2026-08-22T750000Z-0020-p-det-optp-stage2-cabal-syntax-make-investigation-review/`

Stop at **MAY / MUST-NOT-WIRE** for diagnostic capture.
