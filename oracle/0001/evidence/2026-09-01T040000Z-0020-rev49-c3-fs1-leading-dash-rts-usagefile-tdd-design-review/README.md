<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 039000Z rts-1.0.3 UsageFile TDD design

Cleared-context review of
`oracle/0001/evidence/2026-09-01T039000Z-0020-rev49-c3-fs1-leading-dash-rts-usagefile-tdd-design/`.

Consumes **038000Z** authorization:
`tdd_design_step_permitted=true` for the named surface only.

## Verdict

**ACCEPT-WITH-ERRATA.**

Design is sound for O3 on the named 199-only surface. Permits
failing-first test edit, allowlisted O3 implementation/fix, and a
local no-nix TDD step. Does **not** permit Rule-14, nix-build, retry,
AC6, push, or root-frontier closure.

## Artifacts

- `REVIEW.md` — independent checks and decision rationale
- `review.json` — machine-readable review record
- `conclusion.json` — explicit permission bits for the coordinator
- `SHA256SUMS`

## Exact named surface

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

## Touched-path allowlist (downstream only)

- `nix/optp_out_stable.py`
- `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py`
