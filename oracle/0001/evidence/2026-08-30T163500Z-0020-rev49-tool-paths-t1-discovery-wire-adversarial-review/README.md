<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1 discovery wire — adversarial delta review (163500Z)

## Verdict

**ACCEPT** discovery equivalent for Darwin hash-rewrite `--check` only.
`implement_wire_permitted=true`. Rule-14 after gates. 0 P0.
Option A not broadened. L1 not altered. No eeee. AC6 false. No push.

**Do not edit** `docs/progress/index.html`: **063500Z** / **065500Z** must stay.

## Delta vs 162500Z

| 162500Z requirement | 163000Z / this review |
| --- | --- |
| Bake `GHC_JVM_ORACLE_DRV=unsafeDiscardStringContext finalAttrs.finalPackage.drvPath` | **Impossible** (self `drvPath` fixed-point / wrong overrideAttrs out) |
| Declared out from `.drv` parse | **Held** — discovery finds matching `.drv`, then parses `Derive(out)` |
| Never use rewritten `$out` as declared | **Held** — `$out` is match key only; unmatched raises |
| Datadir ≠ eeee | **Held** — rewrite target is real declared store path |
| Option A Cabal-only; L1 untouched | **Held** |

## Why accept

1. Bake wire cannot be implemented without recursion or wrong-out binding
   (bound 163000Z facts; no contrary evidence found).
2. Discovery still ends in `.drv` parse; unit coverage refuses bare unmatched
   `out` and proves `make_fallback_scratch(crac99dk, 0rrzas9h) == hnaca7la`
   uniquely among local oracle `.drv`s.
3. Datadir safety vs 090000Z preserved (declared path exists during Darwin
   `--check`).
4. Allowlist / Option A / L1 invariants intact; E4 sibling copy present.

## Top reasons (short)

| Gate | Result |
| --- | --- |
| mandatory declared-out (intent) | satisfied via discovery+parse |
| bake wire literal | impossible → equivalent accepted |
| datadir P0 like 090000Z | avoided |
| Option A / L1 / eeee | unchanged |
| AC6 / push | false |

## Non-claims

- Not Linux chroot / non-readable `.drv` store
- Not AC6 / not push / no heavy build launched by this review
- Progress HTML unchanged (063500Z/065500Z preserved)
