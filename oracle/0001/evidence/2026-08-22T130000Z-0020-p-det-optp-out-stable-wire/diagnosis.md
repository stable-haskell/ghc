<!-- SPDX-License-Identifier: Apache-2.0 -->
# First realization failed: OptPOutStableError (non-AC6)

Drv
`/nix/store/gp8dpa9fn4d0zcs05mk5wzr92vg5r4l9-ghc-jvm-native-oracle-9.14.drv`
(`gp8dpa9f`). Incomplete output
`/nix/store/6276wphlilj62759c2s64s82czhn3zd7-ghc-jvm-native-oracle-9.14`
(`6276wphl`). Wall 873.5 s. Supervise exit 1. No `--rebuild`.

## FACT

Stage1 completed with unwrapped bootstrap GHC 9.8.4. Stage2 host wrap
materialized: `e4-host-ghc/bin/ghc` execs python3.14 +
`optp_out_stable.py` with `--real-ghc` stage1 ghc and `--out` `$out`.
Helper bytes match proposal `29390e1`
(`eb0209ee9ddbcc2eed7d28fdb63bfd88f7fd285702d487fac3e62d4b1baae224`).
No fwrite on the wrap script. No `-I.`.

Cabal stage2 then failed Cabal-7125 on the **install** step of C
libraries `libffi-clib-3.5.2`, `rts-fs-1.0.0.0`, and
`rts-headers-1.0.3`. Wrap ghc printed `OptPOutStableError`.

Direct probe of that wrap ghc:

- `--numeric-version` / `--print-libdir` / `--info` without `-optP`:
  rc 0.
- same queries with `-optP-include -optP$out/.../cabal_macros.h`:
  rc 2, `OptPOutStableError`.
- helper `transform(..., ["-optP-include", "-optP<macros>",
  "--numeric-version"])` raises `no primary source directory`.

Cabal's library install step invokes host GHC for libdir/version
**with** the component `-optP-include` of `$out` `cabal_macros.h` and
**without** a primary source leftover. The helper treats `$out` `-optP`
as requiring source identification and fail-closes.

This is not an AC6 mismatch. Do not broaden the wrap in this turn.

## INFERENCE

The hole is query-only wrap invocations that still carry `$out` `-optP`
from Cabal's component extra-options. A later MAY-scoped helper
revision may skip shadow creation **only** for GHC 2c2ebfa8 modes that
provably exit before compile/CPP. Observed failing probes are
`--numeric-version` (PreStartup `ShowNumVersion`) and `--print-libdir`
(PreLoad `PrintWithDynFlags` LibDir). `--info` is also PreLoad and
does not compile, but it is **not** in the skip allowlist (operator:
`--info` variations stay on the normal transform or fail closed).
`-E`/`-M` are PostLoad and must not skip. See
`oracle/0001/evidence/2026-08-22T180000Z-0020-p-det-optp-query-skip/`.
Not this wiring commit.

## Protected

E6/E7 still forbidden. Goal 0020 AC6 still empty. Preserve `0qpldayc`,
`1wax7zhy`, `y7gqq93d`, `d6gjiy0`, `gp8dpa9f`/`6276wphl`.
