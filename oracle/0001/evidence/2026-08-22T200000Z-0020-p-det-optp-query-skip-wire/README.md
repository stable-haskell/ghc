<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-QUERY-SKIP live helper copy (review 68c238f MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T180000Z-0020-p-det-optp-query-skip/proposed_optp_out_stable.py`
over `nix/optp_out_stable.py` only. Wrap script shape unchanged. No
`-I.` / `-iquote`. No fwrite restore. `nix/native-ghc.nix` unchanged
except the helper file it already exports.

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent. No push. No `--rebuild` until this first realization succeeds.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall
14400 s, no-output 1200 s, `nix build .#native-ghc --offline`.

First realization of drv `a1k70jpn` **failed** (non-AC6): wrap ghc
`--numeric-version` / `--print-libdir` with `$out` `-optP` now rc 0,
but Cabal install of C libraries still `OptPOutStableError`. See
`diagnosis.md`. No `--rebuild`. Allowlist not broadened.
