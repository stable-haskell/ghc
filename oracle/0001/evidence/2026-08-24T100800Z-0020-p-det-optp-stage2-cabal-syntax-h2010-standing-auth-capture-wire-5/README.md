<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire 5 (100800Z)

Fifth attempt under AGENTS.md item 14 after 095500Z infrastructure-invalid breach.
Live helper `77d5aae8…` from `f6c1cff`. Launch: **foreground Cursor-managed task**
(see `launch-verification.json`). Caps: **no_output=3600s**, **wall=14400s**.
No `--rebuild`.

**Prior:** 095500Z wire 4 supervision breach (orphan nix 32638); not semantic.

**Falsifier:** stage2-host Cabal-syntax completes without `OptPOutStableError`;
ord=1 `OptPShadowRelTrace` names gate on success path.

See `preflight.md` — host is **not claimed fully idle**.
