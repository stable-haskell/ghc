<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ABI-HASH first realization (0rmxc88s) — non-AC6 failure

Supervised first realization of drv
`/nix/store/0rmxc88sfg8wi67cc15vki1dbpz2zyzm-ghc-jvm-native-oracle-9.14.drv`
failed (exit 1, wall 896.5s). Incomplete `$out`
`/nix/store/fin8mr4ir4ynd0fq1f3qx8gqchmv735i-ghc-jvm-native-oracle-9.14`.
No `--rebuild`. Helper and wrap were not broadened.

Live helper SHA-256
`6740cc618f201df561c3562610b689f92e1545599d556384c6b85481a0f5e57a`
(review 170b702 MAY copy). Wrap
`28800b1e835849bf50017bc0ab7bdd98bb97a0b773e8121c550373d02ec2fe39`.
`nix/native-ghc.nix`
`33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae`.

## FACT (jrm84gk0 closed)

The previous Cabal-7125 on C-library **install** with
`modes=--abi-hash leftover=0` did **not** recur.

- `OptPOutStableError` count in `nix-build.log`: **0**
- `OptPArgvShape` count: **0** (`ARGV_SHAPE_ON_ERROR` is False)
- `--abi-hash` count: **0**
- stage2 `rts-headers-1.0.3`, `rts-fs-1.0.0.0`, and stage1/stage2
  `libffi-clib-3.5.2` **Completed** / **Installing** succeeded

The `--abi-hash` empty-leftover skip did what the MAY authorized.

## FACT (new failure)

stage2 wrap GHC 9.14 panics while Cabal **configures** three `rts-1.0.3`
flavours:

```
ghc: panic! (the 'impossible' happened)
  GHC version 9.14:
	processArgs: no arg yet
```

| Flavour | processArgs panic | result |
|---|---|---|
| `threaded-nodebug` | no | Preprocess / Build / Install succeeded |
| `threaded-debug` | yes | Cabal-7125 |
| `nonthreaded-debug` | yes | Cabal-7125 |
| `nonthreaded-nodebug` | yes | Cabal-7125 |

`make: *** [Makefile:724: stage2] Error 1`.

2c2ebfa8 `compiler/GHC/Driver/CmdLine.hs`: `runEwM` seeds the current
parse arg with `panic "processArgs: no arg yet"`. `addErr` / `getArg`
pattern-match `L loc _` and force that seed. `@rsp` handling calls
`parseResponseFile` **without** `setArg`; a missing rsp therefore
panics instead of reporting `Could not open response file`.

## INFERENCE (not acted on)

`main()` always `cleanup_shadow(cwd)` after each wrap-ghc invocation.
That rmtree of `.p-det-optp-out-stable` is process-global in the Cabal
build cwd. Concurrent flavour configures sharing cwd can unlink
another invocation's in-flight `@rsp`. E5 wrap did not use this
helper, so it never hit this path. jrm84gk0 died earlier at
`--abi-hash` install, so it never reached rts flavour configure.

This is **not** an allowlist hole and **not** an AC6 result. Do not
broaden the helper in this evidence commit. Do not `--rebuild`.

## Protected

E6/E7. Goal 0020 AC6 empty. `oracle/expected/0001/`. Pin `2c2ebfa8`.
Preserve `gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`,
`jrm84gk0`/`yx4xhv14`, `0rmxc88s`/`fin8mr4i`.
