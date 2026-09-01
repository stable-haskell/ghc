<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — O3 local-no-Nix TDD implementation (`aac89ba`)

Cleared-context review of commit
`aac89ba59519eaf65c16e88b0ea1840670eb1875`
(`Implement O3 rts-lib SHADOW -I and relative -ghcversion-file.`)
against Goal 0020, `Agents.md` INV-TEST-001/003, the 039000Z design, and
the 040000Z ACCEPT-WITH-ERRATA (local no-Nix TDD on the two-path
allowlist).

Consumes **040000Z** authorization:
`local_no_nix_tdd_implementation_step_permitted=true` for the named
surface only.

## Verdict

**ACCEPT-WITH-ERRATA.**

The allowlisted O3 TDD implementation matches the named 199-only
surface. Failing-first reds hold on parent `97127b8` / production
parent `0d969a9`. Specified O3 + L1 unit tests are green on the
subject. 040 errata are bound. Hygiene (`docs/progress/index.html`,
`MANIFEST.json`, `SHA256SUMS`) is not a production allowlist breach.

This is **not** AC6. TDD green is **not** Rule-14 permission. Do not
push. Do not close the root frontier. Success on this slice does not
cover the **34** minority seeds or **88** stage1 non-hi channels.

## Artifacts

- `REVIEW.md` — independent checks, FACT/INFERENCE/HYPOTHESIS, findings
- `review.json` — machine-readable review record
- `conclusion.json` — explicit permission bits for the coordinator
- `SHA256SUMS`

## Exact named surface

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

## Touched-path allowlist (040000Z)

- `nix/optp_out_stable.py`
- `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py`

Expected handoff hygiene in the same commit (not a production allowlist
breach): `docs/progress/index.html`, `MANIFEST.json`, `SHA256SUMS`.
