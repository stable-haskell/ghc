<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax capture v2 realization (700000Z)

## Verified outcome (FACT)

Supervised `.#native-ghc-capture --offline` NEW-drv `jdhxa27w…` (~1892s;
nix exit 1) reached stage2 **host** `Cabal-syntax-3.17.0.0` after
`base-4.22.0.0` Completed. Incomplete out `5qbzcn4a…`. **v2 capture target
achieved** in package log (not parent `nix-build.log`).

```
OptPOutStableError
OptPCaptureExc v1 err=other msg=source dir is not writable
OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other
OptPRspCapture v1 leftover=140 n=215
```

v1 line also present (truncated at 40 tokens as before).

## Package progression (stage2 host)

| Package | Result |
|---------|--------|
| base-4.22.0.0 | Completed |
| Cabal-syntax-3.17.0.0 | Failed `[Cabal-7125]` exit 2 |

## Forensic closure vs 670000Z (FACT)

| Item | 670000Z status | 700000Z v2 capture |
|------|----------------|-------------------|
| In-build exception text | UNKNOWN | `source dir is not writable` |
| Full rsp expansion | UNKNOWN | `OptPRspCapture v1` (215 tok) |
| Full argv tail | v1 truncated | v2 shows `-XHaskell2010` + 140 modules + warning flags |

670000Z offline replay with `-XNoImplicitPrelude` predicted
`source dir is not writable`; **in-build argv uses `-XHaskell2010`**, same
exception message.

## Log routing (FACT / INFERENCE)

- **FACT:** Parent `nix-build.log` has zero `OptPCaptureExc` / `OptPArgvCapture v2` /
  `OptPRspCapture` lines.
- **FACT:** `stage2/logs/host/.../Cabal-syntax-3.17.0.0` contains all capture lines.
- **INFERENCE:** Package log remains authoritative; v2 lines do not surface in
  parent nix tee.

## Diagnosis status

**Verified:** stage2 host Cabal-syntax `--make` probe fails with
`OptPOutStableError("source dir is not writable")` (`err=other`), 140 module
arguments, rsp file present. Distinct from base install `--abi-hash` and
fn83yaj configure `missing-source` paths.

**Not yet known:** which specific path component is non-writable in the Nix
build sandbox; whether a bounded semantic rule can shadow without guessing.
Requires separate proposal + MAY.

## Hygiene

Temporary v2 capture enablement removed from live `nix/optp_out_stable.py`,
`nix/native-ghc.nix`, and `flake.nix` (restored `de900dd4…` / `33b3e1f4…` /
`da4f6fc3…`). Wired snapshots in evidence `wired_*` files.

## Unknowns

- Exact unredacted paths in the failing argv/rsp expansion.
- Whether `source dir is not writable` refers to `-outputdir`, `-odir`, or
  another `-fbuilding-cabal-package` path in the Nix stage2 layout.
- Whether a semantic cwd/shadow rule generalizes beyond this single package.

## Preserved outputs

- `nix-build.log`, `wrapper.log`, `supervise_nix_build.py`
- `captured/cabal-syntax-optp-capture-v2.txt`
- `captured/5qbzcn4a/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0`
- Incomplete store out `5qbzcn4a…` (not rebuilt)
- Prior incomplete outs unchanged: `bql5hykw`, `m9cw7y7s`, `idk3w4z`, etc.
