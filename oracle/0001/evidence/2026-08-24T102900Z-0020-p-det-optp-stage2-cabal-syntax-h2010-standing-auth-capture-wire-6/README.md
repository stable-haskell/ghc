<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 standing-auth production capture wire 6 (102900Z)

Sixth attempt under AGENTS.md item 14 after 100800Z GHC-82272 failure.
Live helper `0c23b738…` from `e6cf510`. Launch: **foreground Cursor-managed task**
(see `launch-verification.json`). Caps: **no_output=3600s**, **wall=14400s**.
No `--rebuild`.

**Prior:** 101500Z offline `-isrc`→`src` fix; wire 5 valid supervision with 82272.

**Falsifier:** stage2-host Cabal-syntax completes without `OptPOutStableError`;
ord=1 `OptPShadowRelTrace` names gate on success path.

See `diagnosis.md`.
