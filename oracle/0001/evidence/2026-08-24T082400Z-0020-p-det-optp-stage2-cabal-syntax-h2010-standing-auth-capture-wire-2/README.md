<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire 2 (082400Z)

Second attempt under AGENTS.md item 14 after 081200Z package-env sentinel fix.
Live helper `b8c58f6f…` from `6660e1c`. Temporary capture for stage2-host
Cabal-syntax ord=1 traces. Caps: **no_output=3600s**, **wall=14400s**.
No `--rebuild`.

**Prior:** 073400Z wire (package-env …/=-); 081200Z offline fix.

**Falsifier:** stage2-host Cabal-syntax completes without `OptPOutStableError`;
ord=1 `OptPShadowRelTrace` names gate on success path. Continue if gate passes.

See `preflight.md` — host is **not claimed fully idle**.
