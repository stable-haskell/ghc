<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax --make semantic adversarial review (720000Z)

Isolated read-only review of `710000Z` proposal + `proposed_optp_out_stable.py`
+ fail-first tests. Parent: `e35d968` (700000Z v2 capture wire).

**VERDICT: MAY wire** proposed helper only after operator authorizes semantic
slice. **MUST NOT** wire in this evidence commit; no supervised build.

See `report.json` for scope, falsifier, and per-check observations (over-broad
matching, source semantics, shadow lifecycle, query passthrough, stable-ghc).
