<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire (073400Z)

First attempt under AGENTS.md item 14 after 070800Z rts shadow race fix.
Live helper `e7282a3d…` from `736c489`. Temporary capture for stage2-host
Cabal-syntax ord=1 traces. Caps: **no_output=3600s**, **wall=14400s**.
No `--rebuild`.

**Prior:** 063400Z wire (rts FileExists, pre-fix); 070800Z offline fix.

**Falsifier:** stage2-host Cabal-syntax completes without `OptPOutStableError`;
ord=1 `OptPShadowRelTrace` names gate on success path. Continue if gate passes.

See `preflight.md`, `diagnosis.md`, `measurements.json`, `orphan-cleanup.md` —
host is **not claimed fully idle**.
