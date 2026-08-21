<!-- SPDX-License-Identifier: Apache-2.0 -->
# First realization after query-skip still Cabal-7125 (non-AC6)

Drv
`/nix/store/a1k70jpn2xxapcykqh8qn05mdid1vkl6-ghc-jvm-native-oracle-9.14.drv`
(`a1k70jpn`). Incomplete output
`/nix/store/yfi9n4lyfsd2z9iyq37w0da8284p37gd-ghc-jvm-native-oracle-9.14`
(`yfi9n4ly`). Wall 882.6 s. Supervise exit 1. No `--rebuild`.

Parent gp8dpa9f / 6276wphl is preserved.

## FACT

Live helper at wiring `f59ed0f` SHA-256
`7d180cb77232b860daf8d19fdf8bf0dcf620d90e1a69a716d3e3c673eb7f4260`
matches the query-skip proposal and the helper copied into `$out`.
Wrap script shape unchanged (python helper `--real-ghc` `--out`).
No `-I.`. No fwrite. 9.8.4 still unwrapped.

Direct probe of wrap ghc on `yfi9n4ly` with
`-optP-include -optP$out/…/cabal_macros.h`:

- `--numeric-version`: rc 0, stdout `9.14` (gp8dpa9f hole **closed**)
- `--print-libdir`: rc 0, stage1 libdir (gp8dpa9f hole **closed**)
- `--info`, `--supported-languages`, `--supported-extensions`,
  `--show-options`, `--print-global-package-db`, `--version`,
  `--help`, `--print-project-version`: rc 2, `OptPOutStableError`
  (allowlist exclusion, as specified)

Cabal stage2 **install** of `libffi-clib-3.5.2`, `rts-fs-1.0.0.0`, and
`rts-headers-1.0.3` still fails Cabal-7125 with wrap ghc
`OptPOutStableError`. Package logs do not record the ghc argv.

This is not an AC6 mismatch. Do not `--rebuild`. Do not broaden the
allowlist in this turn.

## INFERENCE

The originally observed query probes are no longer the failing wrap
invocations. The residual install probe uses some other GHC mode
(or leftover) that is still fail-closed. `--info` is a PreLoad
candidate and remains excluded by operator instruction. Confirming
the exact argv needs a captured Cabal command line, not a wrap
broadening.

## Protected

E6/E7 still forbidden. Goal 0020 AC6 still empty. Preserve
`0qpldayc`, `1wax7zhy`, `y7gqq93d`, `d6gjiy0`, `gp8dpa9f`/`6276wphl`,
`a1k70jpn`/`yfi9n4ly`.
