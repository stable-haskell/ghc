<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — F1 O1 local-no-Nix TDD implementation (`7edd4e1`)

Cleared-context review of commit
`7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`
(`Restore attached '=' after absolutize remainder peel (F1 O1).`)
against Goal 0020, `Agents.md` INV-TEST-001/003, the 042000Z design,
and the 043000Z ACCEPT-WITH-ERRATA (local no-Nix TDD on the two-path
allowlist).

Consumes **043000Z** authorization:
`local_no_nix_tdd_permitted=true` for the named wrap-path surface only.

Parent of impl: `a77270bbcfc5a9803a6f3900fe53188ef7414f43`.
Production TDD parent of reds: `aac89ba` / `8425c8d` (helper identical).

Reviewer is not the implementer. Production, tests, oracles, ADRs, and
goals were not patched in this pass. No commit, push, AUTHORIZED,
nix-build, or Rule-14. Goal 0020 is not marked complete.

## Verdict

**ACCEPT-WITH-ERRATA.**

The allowlisted O1 peel+restore matches the named wrap-path surface.
Failing-first reds hold on parent helper `4b559e2f…` (`a77270b` /
`aac89ba` / `8425c8d`). Specified F1 + 094800Z + L1 + O3 unit tests
are green on the subject. 043 errata are bound. Hygiene
(`docs/progress/index.html`, `MANIFEST.json`, `SHA256SUMS`) is not a
production allowlist breach.

This is **not** AC6. TDD green is **not** Rule-14 permission. Do not
push. Do not close the root frontier. Success on this slice does not
cover the **34** minority seeds or **88** stage1 non-hi channels.

## Artifacts

- `REVIEW.md` — independent checks, FACT/INFERENCE/HYPOTHESIS, findings
- `review.json` — machine-readable review record
- `conclusion.json` — explicit permission bits for the coordinator
- `SHA256SUMS`

## Exact named wrap-path surface (043000Z)

> attached `-ghcversion-file=/abs` reconstruction must restore `=`;
> wrap-path (absolutize then stabilize) must not leave a mangled `$out` token

O3 named surface remains unchanged and must not be broadened:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

## Touched-path allowlist (043000Z)

- `nix/optp_out_stable.py`
- `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py`

Expected handoff hygiene in the same commit (not a production allowlist
breach): `docs/progress/index.html`, `MANIFEST.json`, `SHA256SUMS`.
