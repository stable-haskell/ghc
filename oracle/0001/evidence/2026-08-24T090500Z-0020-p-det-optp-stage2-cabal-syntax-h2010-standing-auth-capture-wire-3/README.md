<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire 3 (090500Z)

Third attempt under AGENTS.md item 14 after 092800Z include-dash fix.
Live helper `11071dc8…` from `f734d36`. Temporary capture for stage2-host
Cabal-syntax ord=1 traces. Caps: **no_output=3600s**, **wall=14400s**.
No `--rebuild`.

**Prior:** 082400Z wire (`…/-isrc`); 092800Z offline fix.

**Falsifier:** stage2-host Cabal-syntax completes without `OptPOutStableError`;
ord=1 `OptPShadowRelTrace` names gate on success path. Continue if gate passes.

See `preflight.md` — host is **not claimed fully idle**.
