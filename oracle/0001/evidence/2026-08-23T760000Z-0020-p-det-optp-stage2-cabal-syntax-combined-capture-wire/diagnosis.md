<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax combined capture realization (760000Z)

## Verified outcome (FACT)

Supervised `.#native-ghc-capture --offline` NEW-drv `n3yi9jd…` (~1711s;
nix exit 1) reached stage2 **host** `Cabal-syntax-3.17.0.0` after
`base-4.22.0.0` Completed. Incomplete out `d4x8nwk…`. **Combined capture
target achieved** in package log (not parent `nix-build.log`).

Single OptP wrapper invocation at host Cabal-syntax configure, lines in order:

```
OptPOutStableError
OptPArgvCapture v1 modes=--make leftover=140 rsp=1 n=40 err=other
OptPCaptureExc v1 err=other msg=source dir is not writable
OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other
OptPRspCapture v1 leftover=140 n=215
```

Package log then continues with `Preprocessing library` and `Building library`
before Cabal reports `[Cabal-7125]` exit 2.

## Package progression (stage2 host)

| Package | Result |
|---------|--------|
| base-4.22.0.0 | Completed |
| Cabal-syntax-3.17.0.0 | Failed `[Cabal-7125]` exit 2 |

## Exit-2 cause (FACT)

Host `Cabal-syntax-3.17.0.0` configure probe raises `OptPOutStableError`;
combined helper emits `OptPCaptureExc v1 err=other msg=source dir is not writable`
with `--make leftover=140 rsp=1 n=215`. Nix aggregates as Cabal-7125 exit 2.

## Closure vs 700000Z v2-only capture (FACT / INFERENCE)

| Item | 700000Z (`5qbzcn4a`) | 760000Z (`d4x8nwk`) |
|------|---------------------|---------------------|
| Package log SHA-256 | `53bb69a0…` | `53bb69a0…` (identical) |
| Exception message | `source dir is not writable` | same |
| v2 argv shape | `modes=--make leftover=140 rsp=1 n=215` | same |
| Helper wired | `50fc152f…` (v2 diagnostics only) | `d55edb4a…` (9fab9f39 + v2) |
| Drv | `jdhxa27w…` | `n3yi9jd…` (NEW) |

**INFERENCE:** Combined helper `d55edb4a` preserves falsified 9fab9f39 semantic
behavior on this argv shape; v2 diagnostics match prior v2-only capture on
package-log content.

## Log routing (FACT)

- **FACT:** Parent `nix-build.log` has zero `OptPCaptureExc` / `OptPArgvCapture` /
  `OptPRspCapture` lines.
- **FACT:** Only `stage2/logs/host/.../Cabal-syntax-3.17.0.0` among host
  packages contains OptP capture lines (invocation count 1).
- **INFERENCE:** Package log remains authoritative; capture lines do not surface
  in parent nix tee.

## Diagnosis status

**Verified:** stage2 host Cabal-syntax `--make` probe fails with
`OptPOutStableError("source dir is not writable")` under combined helper;
140 module arguments, rsp file present. Distinct from base install `--abi-hash`
and fn83yaj configure `missing-source` paths.

**Not yet known:** which specific path component is non-writable in the Nix
build sandbox; whether a bounded semantic rule can shadow without guessing.
Requires separate proposal + MAY (`semantic_wire_may_proceed: false` per 750000Z).

## Hygiene

Temporary combined capture enablement removed from live `nix/optp_out_stable.py`,
`nix/native-ghc.nix`, and `flake.nix` (restored `de900dd4…` / `33b3e1f4…` /
`da4f6fc3…`). Wired snapshots in evidence `wired_*` files.

## Unknowns

- Exact unredacted paths in the failing argv/rsp expansion.
- Whether `source dir is not writable` refers to `-outputdir`, `-odir`, or
  another `-fbuilding-cabal-package` path in the Nix stage2 layout.
- Whether a semantic cwd/shadow rule generalizes beyond this single package.

## Preserved outputs

- `nix-build.log`, `wrapper.log`, `supervise.stdout`, `supervise_nix_build.py`
- `captured/cabal-syntax-optp-combined-capture.txt`
- `captured/d4x8nwk…/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0`
- Incomplete store out `d4x8nwk…` (not rebuilt)
- Prior incomplete outs unchanged: `d3402mv6`, `5qbzcn4a`, `bql5hykw`, etc.
