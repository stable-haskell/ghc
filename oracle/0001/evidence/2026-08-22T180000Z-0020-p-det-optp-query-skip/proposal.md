<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-QUERY-SKIP — proposal only (not wired)

Revision 4 of P-DET-OPTP-OUT-STABLE. Addresses first realization
`gp8dpa9f` / incomplete `$out` `6276wphl` (non-AC6). Do **not** edit
`nix/optp_out_stable.py`, `nix/cabal-e1-storedir-wrapper.py`, or
`nix/native-ghc.nix` until an isolated review **MAY**. Do **not** start
`--rebuild`. Not E6/E7.

Live helper SHA-256 remains
`eb0209ee9ddbcc2eed7d28fdb63bfd88f7fd285702d487fac3e62d4b1baae224`
(proposal 29390e1 / wiring 23213fe). This file is a new proposed
helper only.

## FACT (gp8dpa9f)

Cabal stage2 **install** of C libraries (`libffi-clib-3.5.2`,
`rts-fs-1.0.0.0`, `rts-headers-1.0.3`) invokes wrap ghc with component
`-optP-include` of `$out/…/cabal_macros.h` plus `--numeric-version` or
`--print-libdir` and **no** primary source leftover. The wired helper
requires source identification whenever any `$out` `-optP` file is
present and fail-closes (`no primary source directory`). Wrap ghc
without `-optP` returns rc 0 for those queries; with `-optP` rc 2.

## FACT (pinned GHC 2c2ebfa8 mode dispatch)

Source: `ghc/GHC/Driver/Session/Mode.hs`, `ghc/Main.hs`.

| CLI token | Mode.hs | Main.hs | Compiles/preprocesses user source? |
|---|---|---|---|
| `--numeric-version` | PreStartup `ShowNumVersion` | `putStrLn cProjectVersion`; **no** `runGhc` | **No** |
| `--print-libdir` | PreLoad `PrintWithDynFlags` (`printSetting "LibDir"` → `"-print-libdir"`) | `runGhc`; `putStrLn (f dflags)` from **default** session DynFlags; **no** `main'` | **No** |
| `--info` | PreLoad `ShowInfo` | `showInfo dflags`; no `main'` | No, but **not** allowlisted |
| `-E` | PostLoad `StopBefore StopPreprocess` | `main'`; `needsInputsMode True` | **Yes** (preprocess) |
| `-M` | PostLoad `DoMkDependHS` | `main'`; `needsInputsMode True` | **Yes** |
| no mode flag | default `DoMake` | `main'` | **Yes** if inputs exist |

`isDominantFlag` is only `--help` / `--version` / `--numeric-version`.
`--print-libdir` is **not** dominant. Mixed `--print-libdir` + `-c`
is a GHC flag mismatch. `--numeric-version` + leftover `Dummy.hs`
still prints the version (GHC ignores leftovers on PreStartup). This
proposal still **does not skip** when any source-like leftover is
present.

`defFlag "-numeric-version"` matches CLI `--numeric-version` only.
FACT: pinned stage1 ghc rejects `-numeric-version` as unrecognised.

## FACT (irrelevant `-optP` on real stage1 ghc)

Incomplete `$out` `6276wphl` stage1 ghc (built from 2c2ebfa8):

- `--numeric-version` stdout `9.14\n` **byte-identical** with and
  without `-optP-include -optP$macros`.
- `--print-libdir` stdout (stage1 libdir) **byte-identical** with and
  without the same `-optP`.
- `-E` with no input: rc 1, `ghc: no input files` (does **not** exit
  before needing sources).

See `probes/`.

## Allowlist (closed)

Skip shadow creation and forward original user argv **if and only if**
expanded argv contains at least one of:

- `--numeric-version`
- `--print-libdir`

and contains **none** of: other Mode.hs mode flags (`-c`, `-E`, `-M`,
`--make`, `--info`, `--version`, `--help`, `--show-iface`, `-e`, …),
any other `--print-*` / `-print-*` token, `-x`, stdin `-`, or any
leftover that does not start with `-`.

HasArg/SepArg flags (`-optP`, `-package-env`, …) are consumed so their
arguments are not mistaken for sources.

## Skip behaviour

- Expand `@rsp` **only** to classify. Fail closed on bad `@` (same as
  today).
- If skip: return the **original** user argv byte-for-byte (`-optP`
  paths, original `@file` spelling). Create **no** shadow files. Wrap
  still prepends `-fobject-determinism`. `main` **may** forward the
  original `@` in this case only (real GHC expands it).
- Else: unchanged Revision 3 transform (identify sources, copy
  shadows, rewrite `$out` `-optP`, re-emit unique `@` under
  `.p-det-optp-out-stable`, refuse original `@`).

No `.hi` / `opt_P_signature` / CPP output can result from the
allowlisted modes, so leaving `$out` in unused `-optP` strings cannot
affect AC6 fingerprints.

## Must still transform or fail closed

- `--info` and `--info` mixed with allowlisted flags.
- `-E`, `-M`, `-c`, `--make`, `--interactive`, `-e`, `--frontend`,
  `--show-iface`, `--abi-hash`, `-C`, `-S`, `--run`, `--backpack`.
- Any other `--print-*` (`--print-project-version`,
  `--print-global-package-db`, …).
- `--version` / `-V` / `--help` / `--supported-languages` (not
  observed; not allowlisted).
- `--numeric-version Dummy.hs` / `--print-libdir Foo.hs` / stdin.
- Unknown mode tokens. Default `--make` with no query flag.
- Missing HasArg argument.

## Mapping (after MAY)

Copy this proposed helper over live `nix/optp_out_stable.py` **only**.
Do not change wrap script shape, do not add `-I.`, do not restore
fwrite, do not touch 9.8.4, do not add E6/E7. Then one supervised
first realization of the **new** drv. **No** `--rebuild` until that
first realization succeeds.

## Protected

- `oracle/expected/0001/`
- Goal 0020 AC6 checkbox
- E6/E7
- live recipe until MAY
- pin `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- preserve `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
  `0qpldayc`/`llniv2pm`/`9zx9g6p3`, `1wax7zhy`/`y7gqq93d`/`d6gjiy0`,
  `gp8dpa9f`/`6276wphl`
