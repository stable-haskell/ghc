<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-ABI-HASH — allowlist revision (not wired)

Add `--abi-hash` to the pure-query skip allowlist. Set
`ARGV_SHAPE_ON_ERROR = False` on the eventual live helper. Do **not**
edit `nix/optp_out_stable.py` until an isolated adversarial/security
review **MAY**. Not E6/E7. No native-ghc in this commit.

Live helper remains argv-shape SHA-256
`a754952491dce1bc9c948e74fc88bba952a3c955f2cecd845f8f43f8d296e903`
(`8b07c72`). Query-skip `{--numeric-version, --print-libdir}` stays.
`--info` stays excluded.

## FACT (2c2ebfa8 source)

`--abi-hash` is PostLoad `DoAbiHash` (`Mode.hs` `defFlag "-abi-hash"`).
`Main.hs` sends PostLoad through `main'`, which parses DynFlags
(including `-optP` **strings**) then `abiHash (map fst srcs)`.

`abiHash` (`Main.hs` 520–558):

- comment: modules **must already be compiled**; `-i` finds `.hi`;
  Cabal uses this at registration for ComponentId;
- `findImportedModule` then `loadUserInterface` / `loadInterface`
  **reads** on-disk `.hi` (`computeInterface`); it does not compile
  or preprocess Haskell;
- fingerprint is `hiVersion` plus each `mi_mod_hash`;
- empty leftover: `mapM find_it []` loads **no** interface; hash is
  `hiVersion` only.

`needsInputsMode DoAbiHash` is False. `checkOptions` therefore allows
empty `srcs` (`Lint.hs`). `showBanner` prints nothing at verbosity 1
for this mode.

`parseDynamicFlags` stores `-optP` values; the preprocessor runs in
the compile pipeline (`oneShot` / `doMake`), which `DoAbiHash` never
calls.

## FACT (pinned stage1 GHC probes)

Incomplete `yx4xhv14` stage1 ghc (`2c2ebfa8` built). Empty leftover
`--abi-hash`:

| Case | rc | stdout | files written |
|---|---|---|---|
| `--abi-hash` | 0 | `45381b12b3012c9090f28ee151e441de\n` | none |
| + `-optP-include -optP$macros` | 0 | **identical** | none |
| + other `-optP` file, different bytes | 0 | **identical** | none |
| captured-like `-package-env=- -O -odir -hidir -optP<macros> -this-unit-id -package-db -XHaskell2010` | 0 | **identical** | hidir/odir empty |
| same without `-optP` | 0 | **identical** | none |
| missing macros file + `-optP` | 0 | **identical** | none |

Missing macros still rc 0 proves this invocation **does not open**
`-optP` files. hidir/odir stay empty: **no `.hi` / `.o` emit**.

Mixed / malformed (must **not** skip):

| Case | rc | behaviour |
|---|---|---|
| `--abi-hash Dummy.hs` | 1 | `Could not find module ‘Dummy.hs’`; no compile; no files |
| `--abi-hash Dummy` | 1 | module not found; no compile |
| `--abi-hash -c Dummy.hs` | 1 | `cannot use '--abi-hash' with '-c'` |
| `--abi-hash -E` | 1 | flag mismatch |
| `--abi-hash --info` | 1 | flag mismatch |
| `-abi-hash` | 1 | unrecognised flag |
| `--abi-hash=Prelude` | 1 | unrecognised flag |

Wrap ghc of `yx4xhv14` (live diagnostic helper): `--abi-hash` rc 0;
`--abi-hash` + `$out` `-optP` rc 2 `modes=--abi-hash leftover=0`
(matches `jrm84gk0` capture).

See `probes/`.

## Allowlist revision

Skip iff expanded argv has at least one of:

- `--numeric-version`
- `--print-libdir`
- `--abi-hash`

and none of: other Mode.hs mode flags, other `--print-*`, `-x`,
stdin `-`, or any leftover that does not start with `-`.

`--info` remains excluded. Mixed `--abi-hash` + source leftover still
takes the normal transform or fail-closed even though GHC itself
does not compile that leftover. `--abi-hash` stays in
`OTHER_MODE_TOKENS` as a Mode.hs token; QUERY membership wins for
skip.

## Diagnostic disable

`ARGV_SHAPE_ON_ERROR = False` in this proposed helper so the
eventual AC6 drv does not print argv-shape lines. Capture `jrm84gk0`
already recorded `--abi-hash`.

## Mapping (after MAY)

Copy this helper over `nix/optp_out_stable.py` **only**. Wrap script
unchanged. One supervised first realization of the **new** drv. No
`--rebuild` until that succeeds.

## Protected

E6/E7. Goal 0020 AC6 empty. `oracle/expected/0001/`. Pin
`2c2ebfa8`. Preserve `gp8dpa9f`/`6276wphl`, `a1k70jpn`/`yfi9n4ly`,
`jrm84gk0`/`yx4xhv14`.
