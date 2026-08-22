<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal-syntax path-trace realization (790000Z)

## Verified outcome (FACT)

Supervised `.#native-ghc-capture --offline` NEW-drv `l97g2ack…` (~1897s;
nix exit 1) reached stage2 **host** `Cabal-syntax-3.17.0.0`. Incomplete out
`12kacb1j…`. Path-trace target achieved in package log (not parent
`nix-build.log`).

Single OptP invocation (`ord=1`). Capture line order:

```
OptPOutStableError
OptPArgvCapture v1 … err=other
OptPCaptureExc v1 err=other msg=source dir is not writable
OptPArgvCapture v2 … modes=--make leftover=140 rsp=1 n=215 err=other
OptPRspCapture v1 leftover=140 n=215
OptPPathTrace v1 ord=1 evt=materialize role=dest_root … w_ok=0 …
OptPPathTrace v1 ord=1 evt=reject role=materialize_one branch=dest_root_not_writable … w_ok=0 …
```

## Rejection site (FACT — from trace only)

| Field | Value |
|-------|-------|
| Branch | `dest_root_not_writable` |
| Role | `materialize_one` |
| Topology (`topo`) | `nix/<store>/<store>/source/<store>/syntax/src/Distribution` |
| Topology hash (`topo_h`) | `83e4d9838257af90` |
| `w_ok` | `0` |
| `exists` / `is_dir` | `1` / `1` |
| `under_root` | `1` |

**FACT:** No `OptPPathTrace` lines with `evt=cwd_role`, `evt=dir_flag`,
`evt=candidate`, `evt=selected`, or `branch=no_writable_candidate` — the
`library_make_shadow_root` trace path did not emit.

**FACT:** v2 argv shows `-XHaskell2010` (not `-XNoImplicitPrelude`).

## Inference (labeled)

**INFERENCE:** Rejection occurs in `materialize_one` on a primary source
directory identified by `identify_source_dirs`, not in
`library_make_shadow_root` aggregate candidate scan. Consistent with
`is_cabal_library_make_optp_probe` requiring `-XNoImplicitPrelude` while
captured argv uses `-XHaskell2010`.

## Comparison to 760000Z (FACT)

| Item | 760000Z (`d4x8nwk`) | 790000Z (`12kacb1j`) |
|------|---------------------|----------------------|
| Exception message | `source dir is not writable` | same |
| v2 argv extension | `-XHaskell2010` | same |
| Package log (pre-trace) | `53bb69a0…` | differs (`bcb76eda…`; +2 trace lines) |
| Rejection branch | UNKNOWN | `dest_root_not_writable` |

## Hygiene

Path-trace capture enablement removed from live `nix/optp_out_stable.py`,
`nix/native-ghc.nix`, and `flake.nix` (restored `de900dd4…` / `33b3e1f4…` /
`da4f6fc3…`).

## Unknowns

- Exact unredacted absolute path for `topo_h=83e4d9838257af90`.
- Whether `-outputdir`/`-odir` candidates were writable but bypassed because
  probe class did not match.
- Semantic fix scope (separate proposal + MAY required).

## Preserved outputs

- `nix-build.log`, `wrapper.log`, `supervise.stdout`, `supervise_nix_build.py`
- `captured/cabal-syntax-optp-path-trace-capture.txt`
- `captured/12kacb1j…/stage2-logs/host/.../Cabal-syntax-3.17.0.0`
- Incomplete store out `12kacb1j…` (not rebuilt)
