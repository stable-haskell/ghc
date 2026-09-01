<!-- SPDX-License-Identifier: Apache-2.0 -->
# TDD design — F1 attached `=` restore (042000Z)

Docs/evidence **only**. Consumes **041000Z** hold: wrap-path F1 blocks Rule-14.
No production, test, oracle, ADR, or goal edits in this package.
No nix-build / Rule-14 / AUTHORIZED / AC6 / push.

## Named surface

O3 199-only UsageFile channel, wrap-path only:

> attached `-ghcversion-file=/abs` reconstruction must restore `=`;
> wrap-path (absolutize then stabilize) must not leave a mangled `$out` token

Explicit noncoverage of **34** minority seeds and **88** stage1 non-hi.

## Preferred design (O1)

In `absolutize_non_optp_path_args` attached reconstruction, peel one leading
`=` from the remainder, resolve the payload with existing `abs_val`, then
rebuild `prefix + separator + resolved`. Do not parse mangled tokens in O3.

## Artifacts

- `DESIGN.md` — options, tests, allowlist, rollback, budget
- `design.json` — machine-readable summary
- `probes/reconstruction-probe.json` — live helper tokens at `8425c8d`
- `conclusion.json` — self permissions (design-only until 043)
- `SHA256SUMS`
