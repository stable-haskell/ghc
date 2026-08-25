<!-- SPDX-License-Identifier: Apache-2.0 -->
# Offline check — Rev36/37/38 identical on Cabal-rendered shape

Cwd = `/nix/store/6qyyjmklz3yi5d4yga0p4a07mp2870i1-source` (package source root).

Input argv (Cabal-rendered characterization, not production capture):

```
-i
-isrc
-i{build-target}
-i{autogen}
-no-link
Main
```

`absolutize_non_optp_path_args` output (relevant tokens) identical for:

- Revision 36 base (`131500Z/base_optp_out_stable.py`)
- Revision 37 base (`143500Z/base_optp_out_stable.py`)
- Revision 38 live (`nix/optp_out_stable.py` `dad2c192…`)

All emit attached `-i{source}/src` then absolutized build-target and autogen;
bare `-i` is consumed with `-isrc` (independent parser bug; not claimed as
GHC-82272 cause).

Class: **REPLAY / characterization**, not production capture.

### Errata (wire 16)

Production capture uses `-isrc/` (trailing slash). On that token, consume does
**not** hit `_I_INCLUDE_SHORTHAND_DIRS`, so relative `-isrc/` survives. This
offline check’s `-isrc` (no slash) therefore **missed** the production seam.
See wire-16 `CAPTURE-ANALYSIS.md`.
