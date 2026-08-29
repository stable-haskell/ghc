<!-- SPDX-License-Identifier: Apache-2.0 -->
# Rev49 residual .hi characterization (033000Z)

Read-only compare of baseline `3h1j8bps…` vs same-drv alternate `yw2v17c…`
using path-bound copies of the 093500Z forensics + deep-triage tools.

## Scope exclusions
Host ComponentsGraph D12 tokens / flag hash `e1be0f64` equal (030500Z).
Host+build `ComponentsGraph.hi` byte-identical on this pair.

## Tree
- content_changed: **8681** / common: 26506
- `.hi`: 5787; `.o`: 2506

## .hi primary classes
- abi_or_src_changed: **3913**
- interface_hash_only: **969**
- flags_fingerprint_class: **0** (prior residual closed)
- parse_failed_excluded: 905

## Smallest verified residual class
**`stage1_interface_hash_only`** (46 rows; stage1 + cabal-store/stage1).

Representative:
`stage1/build/host/…/Cabal-3.17.0.1/build/Distribution/Simple/Utils.hi`
(abi/src/flags equal; only interface hash differs).

AC6 false. No build/telemetry/code. No push.
