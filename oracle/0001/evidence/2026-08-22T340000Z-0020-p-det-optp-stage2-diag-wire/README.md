<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-DIAG live helper copy (review MAY wire)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T320000Z-0020-p-det-optp-stage2-diag/proposed_optp_out_stable.py`
(SHA-256 `ed99618fc0b4649b2523b4f6392a72f595ce03f0c335f29fe078ad204b7a1aa8`,
`ARGV_SHAPE_ON_ERROR=True` + Rev 8 docstring) over
`nix/optp_out_stable.py` only.

Wrap script unchanged (`nix/cabal-e1-storedir-wrapper.py`
`28800b1e…`). `nix/native-ghc.nix` unchanged (`33b3e1f4…`). No query
broaden. No `-I.` / `-iquote .`. No fwrite restore. `cleanup_shadow`
stays out of `main()` `finally`.

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push. No `--rebuild`. No `nix build .#native-ghc` in this
wire step: recover trusted fail-closed `err=` via isolated wrap probes
against incomplete out
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`
using the live helper with `--real-ghc` / `--out` (do not mutate OUT).

After trusted `err=` capture, set `ARGV_SHAPE_ON_ERROR=False` in a
dedicated commit **before** any AC6 run. Any semantic fix requires a
separate MAY.

## Wrap probes (post-wire)

See `diagnosis.md` and `captured/`. Live helper + REAL stage1 host GHC
under incomplete out `izarymsg` (OUT not mutated). FACT recovered
`err=no-primary-source` for no-source `-optP-include -optP$OUT/.../cabal_macros.h`
(hp2ps and unlit macros). Also `err=other` for missing `$OUT/cabal_macros.h`.
Query passthrough OK. No `nix build .#native-ghc`. No `--rebuild`.
