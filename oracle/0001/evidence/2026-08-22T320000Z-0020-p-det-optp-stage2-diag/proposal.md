<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-DIAG — argv-shape for stage2 hp2ps/unlit

Diagnostic-only proposal. Do **not** broaden `QUERY_PASSTHROUGH`.
Do **not** `--rebuild` until the OptPOutStableError subclass is known
and a separate MAY covers any semantic fix. Not E6/E7. Not Goal 0020
completion. Live `nix/optp_out_stable.py` stays
`ARGV_SHAPE_ON_ERROR = False` until an isolated MAY copies this
proposed helper over it.

Incomplete out (preserved; do not GC):
`/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

## FACT

Stage2 first realization of drv `2i7nbiyx` (evidence
`2026-08-22T310000Z-0020-p-det-optp-shadow-lifecycle-wire`) failed
Cabal-7125 on host `exe:hp2ps` and `exe:unlit` with exit 2.

Package logs show a bare banner only:

```
Configuring executable 'hp2ps' for hp2ps-0.1...
OptPOutStableError
```

(and the same for `unlit`).

| Observation | Value |
|-------------|--------|
| `processArgs` hits (nix-log-full / nix-build.log) | 0 / 0 |
| `OptPArgvShape` in package logs | absent |
| Live / store helper `ARGV_SHAPE_ON_ERROR` | `False` |
| Live / store helper SHA-256 | `a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c` |
| Wrap `e4-host-ghc/bin/ghc` SHA-256 | `3728b573451ae51e5d0c0b4bf94597dbe81dbc6cdb1871fe578011ffa41ab12c` |

Lifecycle race closed for that run (`processArgs=0`). The remaining
blocker is fail-closed OptP with no recoverable `err=` / modes /
leftover shape.

## GOAL

Recover `err=` code plus redacted `modes=` / `leftover=` via the
existing fail-closed argv-shape line (`OptPArgvShape v1 …`) so the
next supervised realization can classify the hp2ps/unlit configure
probe. Transform still raises. No query broaden. No `-I.` / `-iquote .`.
`cleanup_shadow` stays out of `main()` `finally`.

## MAP (after MAY)

Copy `proposed_optp_out_stable.py` over `nix/optp_out_stable.py`
**only** (`ARGV_SHAPE_ON_ERROR = True` flip + Rev 8 docstring). Wrap
script and `native-ghc.nix` unchanged. One supervised first
realization of the **new** drv. Stop when Cabal-7125 is captured with
the shape line. No `--rebuild` in that first realization.

## MUST NOT

- Broaden `QUERY_PASSTHROUGH_TOKENS`
- `--rebuild` until subclass known **and** a separate MAY for any
  semantic fix
- E6 / E7
- Complete Goal 0020 / capture `oracle/expected/0001/`
- Add `-I.` / `-iquote .`
- Restore `cleanup_shadow` into `main()` `finally`

## After diagnostic realization

After the diagnostic realization (or an isolated wrap probe that
already recovered a trusted `err=`), set `ARGV_SHAPE_ON_ERROR = False`
again in a dedicated commit **before** any AC6 run.

## Protected

- pin `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- query allowlist `{--numeric-version, --print-libdir, --abi-hash}`
- Goal 0020 AC6 empty until two matching realizations of the
  post-diagnosis drv
- preserve `2i7nbiyx` / `izarymsg` incomplete out
