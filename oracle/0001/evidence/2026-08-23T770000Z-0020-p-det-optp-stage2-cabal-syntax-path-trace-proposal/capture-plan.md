<!-- SPDX-License-Identifier: Apache-2.0 -->
# Path-trace supervised capture plan (770000Z proposal; not executed)

## Preconditions

- 780000Z MAY authorizes wire
- Live helper `de900dd4…`, live nix/flake unchanged until wire slice
- Preserve incomplete outs: `d4x8nwk`, `d3402mv6`, `5qbzcn4a`, `bql5hykw`, etc.

## Wire (temporary)

| Artifact | Action |
|----------|--------|
| `nix/optp_out_stable.py` | Copy `proposed_optp_out_stable.py` (`8436b95e…`) |
| `nix/native-ghc.nix` | Add `GHC_JVM_OPTP_CAPTURE_PATH_TRACE=1` to capture buildPhase |
| `flake.nix` | `native-ghc-capture` with `optpCaptureBuild = true` (if not present) |

Save `prev_*` snapshots to evidence dir before wire.

## Supervised build (one NEW-drv)

```
nix build .#native-ghc-capture -L --max-jobs 1 --cores 4 --offline \
  --out-link .cache/native-ghc-pdet-optp-cabal-syntax-path-trace-capture
```

Supervision (700000Z/760000Z class):

- Wall cap: 14400s
- No-output cap: 1200s
- Full tee to `nix-build.log`, `wrapper.log`, `supervise.stdout`
- Offline only

Expected: nix exit 1 at host Cabal-syntax; wall ~1700–1900s.

## Extract

From incomplete out `stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0`:

- All `OptPPathTrace v1` lines (ord=1 expected)
- Prior v2 capture lines for correlation
- Rejection `branch=` matching `source dir is not writable`

## Cleanup (mandatory)

1. Restore `prev_optp_out_stable.py` → `nix/optp_out_stable.py`
2. Restore `prev_native_ghc.nix`, `prev_flake.nix`
3. Verify SHA-256: `de900dd4…` / `33b3e1f4…` / `da4f6fc3…`
4. Confirm no `GHC_JVM_OPTP_CAPTURE*` in live nix/flake
5. Round-trip tests pass

## MUST NOT during capture slice

- `--rebuild` any prior incomplete out
- Semantic edits beyond proposed helper
- Leave capture enablement after evidence commit
