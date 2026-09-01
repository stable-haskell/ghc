<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — 042000Z F1 attached-equals restore TDD design

Cleared-context review of
`oracle/0001/evidence/2026-09-01T042000Z-0020-rev49-c3-fs1-f1-attached-equals-restore-tdd-design/`.

Prior **041000Z** ACCEPT-WITH-ERRATA of O3 TDD left
`rule14_permitted=false` because wrap-path F1 leftover. This package is
docs/evidence only and proposes a local no-Nix TDD fix for F1 only.

Parent HEAD (committed): `8425c8dfd6eebc72b13f9a81e9589976da9500d1`.
O3 impl helper (identical at HEAD): `aac89ba59519eaf65c16e88b0ea1840670eb1875`.

Reviewer is not the designer. Production, tests, oracles, ADRs, and
goals were not patched. No commit, push, AUTHORIZED, nix-build, or
Rule-14 from this pass. Goal 0020 is not marked complete.
Implementation must not start in this review.

## Verdict

**ACCEPT-WITH-ERRATA.**

O1 (peel one leading `=` from attached rem, `abs_val(payload)`, rebuild
`prefix+sep+resolved`) is the correct local fix for the named wrap-path
surface. Independent live probe of `absolutize_non_optp_path_args` at
HEAD confirms the stored reconstruction facts for that surface.

This review permits **local no-Nix TDD** on the two-path allowlist
only, after this package is recorded. It does **not** permit Rule-14,
nix-build, AC6, push, or frontier closure. Success of F1 is not
coverage of the **34** minority seeds or **88** stage1 non-hi channels.

## Artifacts

- `REVIEW.md` — independent checks, FACT/INFERENCE/HYPOTHESIS, findings
- `review.json` — machine-readable review record
- `conclusion.json` — explicit permission bits for the coordinator
- `SHA256SUMS`

## Exact named wrap-path surface (042000Z)

> attached `-ghcversion-file=/abs` reconstruction must restore `=`;
> wrap-path (absolutize then stabilize) must not leave a mangled `$out` token

O3 named surface remains unchanged and must not be broadened:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

## Touched-path allowlist (for later TDD, not edited here)

- `nix/optp_out_stable.py`
- `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py`
