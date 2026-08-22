<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CONFIGURE live helper copy (review 370000Z MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T360000Z-0020-p-det-optp-stage2-configure/proposed_optp_out_stable.py`
(rev 9, SHA-256 `857208aac131503e289dc25cc3802ac87f2da05549237c4242083761444bb6fd`)
over `nix/optp_out_stable.py` only. Wrap script unchanged
(`nix/cabal-e1-storedir-wrapper.py` `28800b1e…`). `nix/native-ghc.nix` unchanged
(`33b3e1f4…`). `ARGV_SHAPE_ON_ERROR` is False. QUERY allowlist unchanged.
No `-I.`. No fwrite restore. Lifecycle rev 7 preserved (no `cleanup_shadow` in
`finally`).

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays absent. No
push. No `--rebuild` until the first realization of the **new** drv succeeds.
AC6 remains empty until two matching realizations of that drv.

Supervise scripts refuse unless `AUTHORIZED` exists (untracked). Wall 14400 s,
no-output 1200 s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-p-det-optp-stage2-configure`.

Incomplete out preserved:
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`
`/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14`

## First realization (FAILED)

drv `zw70mjmv…` failed ~2387s; no out-link. Terminal Cabal-7125 hp2ps+unlit.
Package logs copied from `m75zq7di` show bare `OptPOutStableError` during
Configuring (aggregated log 0). See `diagnosis.md`, `measurements.json`,
`captured/stage2-cabal-logs/`. rev 9 did not match actual invocation; synthetic
probe basis falsified. No `--rebuild`.
