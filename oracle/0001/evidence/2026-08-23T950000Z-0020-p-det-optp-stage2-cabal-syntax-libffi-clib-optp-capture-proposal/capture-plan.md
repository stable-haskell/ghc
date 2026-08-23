<!-- SPDX-License-Identifier: Apache-2.0 -->
# Libffi-clib supervised capture plan (950000Z proposal; not executed)

## Preconditions

- 960000Z MAY authorizes **diagnostic capture wire only**
- Live helper `de900dd4…`, live nix/flake unchanged until wire slice
- Preserve incomplete outs: `xcgj3blf…`, `kv818iqs…`, `q1ggqd1…`, etc.

## Wire (temporary)

| Artifact | Action |
|----------|--------|
| `nix/optp_out_stable.py` | Copy `proposed_optp_out_stable.py` (`0b4fe54e…`) |
| `nix/native-ghc.nix` | Add libffi capture env block from fragment |
| `flake.nix` | `native-ghc-capture-libffi` with `optpCaptureBuild = true` |

Save `prev_*` snapshots to evidence dir before wire.

## Supervised build (one NEW-drv)

```
nix build .#native-ghc-capture-libffi -L --max-jobs 1 --cores 4 --offline \
  --out-link .cache/native-ghc-pdet-optp-libffi-clib-capture
```

Supervision: wall 14400s, no-output 1200s, full tee, offline.

Expected: nix exit 1 at stage2 host libffi (same ordering as 940000Z); wall TBD.

## Extract

From `stage2/logs/host/.../libffi-clib-3.5.2-*`:

- All `OptPLibffiTrace v1` lines per ord (enter/branch/exit|error)
- `OptPArgvCapture v2`, `OptPRspCapture`, `OptPCaptureExc` on error ords
- Optional `OptPPathTrace v1` when PATH_TRACE enabled

Record: Cabal-syntax stage2 host log **absent** → falsifier unevaluated.

## Cleanup (mandatory)

1. Restore `prev_optp_out_stable.py` → `nix/optp_out_stable.py` (`de900dd4…`)
2. Restore `prev_native_ghc.nix`, `prev_flake.nix`
3. Remove capture flake package / env injection
4. Round-trip tests pass; no `GHC_JVM_OPTP_CAPTURE*` in live nix/flake

## MUST NOT

- Wire `.#native-ghc` semantic `d1cc1226` in same slice
- `--rebuild` prior incomplete outs
- Claim H2010 Cabal-syntax falsifier result from capture alone
