# 054000Z D9c instrumented same-drv check — design-held

Smallest next diagnostic after 053000Z D9b post-run review. **Superseded for launch by 055000Z held review.**

## Intent

One future `nix-build --check` on instrumented drv `c6x86xrq…`, comparing first pass (`j3dw1avd…`) vs check pass for:

- `PathsSrcHashCapture v1` marker lines (Cabal package logs)
- marker `path=` and `src_hash=`
- autogen `Paths_*.hs` MD5
- lib `.hi` `src hash`

## Status

Design-held (`integration=false`, `launch=false`). Characterization tests strengthened. **Not launched.** Complete-tree Nix supervision not proven.

## Flags

fix=false retry=false wire20=false launch=false integration=false
