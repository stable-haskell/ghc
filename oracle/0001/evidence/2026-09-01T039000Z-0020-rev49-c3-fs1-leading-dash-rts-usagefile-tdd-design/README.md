<!-- SPDX-License-Identifier: Apache-2.0 -->
# TDD design — rts-1.0.3 UsageFile channel (039000Z)

Docs/evidence **only**. Consumes **038000Z** `tdd_design_step_permitted=true`
for the named partial surface:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

No production, test, oracle, ADR, or goal edits in this package.
No nix-build / Rule-14 / AUTHORIZED / AC6 / push.

## Scope and noncoverage

| In scope | Out of scope (explicit) |
|---|---|
| 199 `usagefile_out_selfref_nix_scratch_to_canonical_remap` seeds | **34** minority/non-remap corrected seeds |
| Absolute `$out/.../lib/rts-1.0.3/include/**` UsageFiles | **88** stage1 non-hi channels |
| Forced absolute `-include`/`-ghcversion-file` for `ghcversion.h` | L1 `rts-headers-*` (already separate) |
| | Relative SHADOW package-locals (already relative) |
| | AC6 / root-frontier closure |

## Preferred design (O3)

Reuse the existing L1 pattern (`materialize_include_tree` + early cmdline `-I`)
and add the **minimal** extra lever proven necessary by 037/039 probes:

1. **Discover** `$out`-rooted include-dirs for package units whose id matches
   `rts-` but **not** `rts-headers-` / `rts-fs-` (from `-package-id` and/or
   `-package-db` `rts-*.conf` under `$out`).
2. **Materialize** that include tree into `.p-det-optp-out-stable/<suffix>/`
   via existing recursive `materialize_include_tree` (regular files only;
   skip symlinks and `.hi`/`.o`/`.a`).
3. **Inject** `-I<SHADOW/…/rts-*/include>` ahead of `-package-db` (same insert
   policy as L1) so cmdline `-I` wins UsageFile path recording for
   `#include "MachDeps.h"` / nested `ghcautoconf.h` / rare `ghcplatform` /
   `rts/Signals.h`.
4. **Inject or rebase** `-ghcversion-file <SHADOW/…/ghcversion.h>` to a
   **relative** SHADOW path (split argv form preferred; attached
   `-ghcversion-file=` remainder preserved as relative). This is required
   because GHC’s forced `-include` of `ghcversion.h` ignores relative `-I`
   alone (037 confound; 039 O1 probe).

Rejected as insufficient alone: **O1** (`-I` only), **O2** (`-ghcversion-file`
only). Rejected as broader: package.conf mutation (**O4**), equal-length
`$out` placeholders (**O5**).

## Why this is smallest

- Reuses `materialize_include_tree` / L1 insert locus; no new FS primitive.
- Touches only `nix/optp_out_stable.py` (+ one new failing-first test file when
  test edit is permitted).
- Does not rewrite package.conf, GHC sources, or Paths_*.
- Behavior narrow: only when `$out`-rooted `rts-[0-9]*` include-dirs are
  discoverable; fail closed (no-op) on missing conf/parse/I/O.

## Artifacts

- `DESIGN.md` — full design, options, tests, allowlist, rollback, budget
- `design.json` — machine-readable summary
- `probes/option-probe.json` — offline GHC O1/O2/O3/neg evidence
- `conclusion.json` — self permissions (design-only; impl false until 040)
- `SHA256SUMS`
