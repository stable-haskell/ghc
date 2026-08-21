<!-- SPDX-License-Identifier: Apache-2.0 -->
# Captured OptPArgvShape: modes=--abi-hash (not --info)

Drv
`/nix/store/jrm84gk0vbykmfkm91d37i3hm5q4v1b3-ghc-jvm-native-oracle-9.14.drv`
(`jrm84gk0`). Incomplete output
`/nix/store/yx4xhv14dzmwcn0aimhk7ppwm9ln8d4h-ghc-jvm-native-oracle-9.14`
(`yx4xhv14`). Wall 852.7 s. Supervise exit 1. No `--rebuild`.

Helper SHA-256
`a754952491dce1bc9c948e74fc88bba952a3c955f2cecd845f8f43f8d296e903`
matches the wired diagnostic copy.

## FACT (captured stderr)

Cabal-7125 on install of `libffi-clib-3.5.2`, `rts-fs-1.0.0.0`, and
`rts-headers-1.0.3`. Each wrap ghc failure prints:

```
OptPOutStableError
OptPArgvShape v1 modes=--abi-hash leftover=0 rsp=0 n=40 err=no-primary-source
```

It is **not** `--info`. `leftover=0` (no source-like leftover).
`rsp=0`. `err=no-primary-source`. Token list includes `--abi-hash`,
`-optP-include`, `-optP<macros>`, `-this-unit-id <id>`, and many
`-i`/`-I`/`-odir` paths redacted as `<path>`. Exact excerpt:
`captured/stderr-shape-excerpt.txt`. Full log: `logs/nix-build.log`.

2c2ebfa8 `Mode.hs`: `--abi-hash` is PostLoad `DoAbiHash`.
`needsInputsMode` is False for `DoAbiHash`. `Main.hs` still dispatches
PostLoad through `main'`. This capture does **not** authorize adding
`--abi-hash` to the query-skip allowlist.

## Protected

Query-skip allowlist remains `{--numeric-version, --print-libdir}`.
No allowlist change without a separate source-backed review of
`DoAbiHash`. E6/E7 forbidden. Goal 0020 AC6 empty. Preserve
`gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`, `jrm84gk0`/`yx4xhv14`.

Set `ARGV_SHAPE_ON_ERROR = False` in a later commit before any AC6
run. Do not `--rebuild` this drv.
