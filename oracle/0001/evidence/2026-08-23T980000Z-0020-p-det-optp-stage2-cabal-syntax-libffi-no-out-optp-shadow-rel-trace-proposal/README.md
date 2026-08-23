<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi no_out_optp shadow-rel trace proposal (980000Z)

Bounded no-build proposal from `436e280` / `970000Z` capture: pin control flow
for stage2 host libffi `-c` / `no_out_optp` → `shadow relative path escapes cwd`;
add gate/site trace (Revision 23) without semantic change when flags off.

- `control-flow.md` — FACT chain from capture + static review
- `proposal.md` — diagnostic scope and falsifiers
- `proposed_optp_out_stable.py` — `0b4fe54e` + `OptPShadowRelTrace v1`
- `proposed_native_ghc_libffi_trace.fragment` — capture env (+ shadow-rel)

H2010 stage2 host Cabal-syntax falsifier **unevaluated**. No capture wire in
this commit; await `990000Z` adversarial review MAY.
