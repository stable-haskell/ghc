<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-MAKE semantic wire (460000Z MAY)

Copy proposal helper from
`oracle/0001/evidence/2026-08-22T450000Z-0020-p-det-optp-stage2-make-semantic/proposed_optp_out_stable.py`
(rev 10, SHA-256 `40d54cf345db46a8c149edcc05b7cb5714dc6b0100c2723191f7cff8c4ae43c3`)
over `nix/optp_out_stable.py` only. Wrap script unchanged
(`nix/cabal-e1-storedir-wrapper.py` `28800b1e…`). `nix/native-ghc.nix` unchanged
(no capture enablement). `ARGV_SHAPE_ON_ERROR` is False. QUERY allowlist unchanged.
No `-I.`. Capture env off (`GHC_JVM_OPTP_CAPTURE` unset).

Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays absent. No
push. No `--rebuild` until the first realization of the **new** drv succeeds.
AC6 remains empty until two matching realizations of that drv.

Supervise script refuses unless `AUTHORIZED` exists (untracked). Wall 14400 s,
no-output 1200 s, `nix build .#native-ghc --offline`, out-link
`.cache/native-ghc-p-det-optp-stage2-make-semantic`.

Incomplete outs preserved:
`/nix/store/m75zq7di4p56mpp1dbcn3r0sphp0qqck-ghc-jvm-native-oracle-9.14`
`/nix/store/hr4ymp0qa767z3ijpbaf185v1lnsg0yw-ghc-jvm-native-oracle-9.14`
(and `izarymsg`, DX1 evidence).

Pre-wire helper: `prev_optp_out_stable.py` (`9446361e…`).

## First realization (FAILED)

Supervised NEW-drv build ~1304s, exit 1 (builder 2). **hp2ps/unlit Completed**
— semantic fix holds for captured `--make` class. Failed later at
`host:base-4.22.0.0` (Cabal-7125). Incomplete out `0c76rq9…`. See
`diagnosis.md`, `nix-build.log`, `wrapper.log`, `measurements.json`.
