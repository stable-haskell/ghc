<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 probe-trace supervised capture plan (840000Z proposal; not executed)

## Preconditions

- 850000Z MAY authorizes diagnostic wire
- Live helper `de900dd4…`, live nix/flake unchanged until wire slice
- Preserve incomplete outs: `346c8c7…`, `12kacb1j…`, `d3402mv6…`, `d4x8nwk…`, etc.

## Wire (temporary)

| Artifact | Action |
|----------|--------|
| `nix/optp_out_stable.py` | Copy `proposed_optp_out_stable.py` (`5a7469c9…`) |
| `nix/native-ghc.nix` | Add `GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE=1` (+ v1/v2; optional PATH_TRACE) |
| `flake.nix` | `native-ghc-capture` with `optpCaptureBuild = true` |

Save `prev_*` snapshots to evidence dir before wire.

## Supervised build (one NEW-drv)

```
nix build .#native-ghc-capture -L --max-jobs 1 --cores 4 --offline \
  --out-link .cache/native-ghc-pdet-optp-cabal-syntax-h2010-probe-trace-capture
```

Supervision (760000Z class): wall 14400s, no-output 1200s, full tee, offline.

Expected: nix exit 1 at stage2 host Cabal-syntax; wall ~1640–1900s.

## Extract (host ord=1 only)

From `stage2/logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0`:

- `OptPH2010ProbeTrace v1` lines: `phase=predicate`, `phase=branch`, `phase=shadow`
- Correlate `h2010_probe=`, `fail_clause=`, `name=`, `branch=`
- Optional `OptPPathTrace v1` if PATH_TRACE enabled
- v2 argv/rsp capture lines

## Cleanup (mandatory)

1. Restore `prev_optp_out_stable.py` → `nix/optp_out_stable.py`
2. Restore `prev_native_ghc.nix`, `prev_flake.nix`
3. Verify SHA-256: `de900dd4…` / `33b3e1f4…` / `da4f6fc3…`
4. Confirm no `GHC_JVM_OPTP_CAPTURE*` in live nix/flake
5. Round-trip tests pass

## MUST NOT

- `--rebuild` prior incomplete outs
- Semantic edits beyond proposed helper
- Leave capture enablement after evidence commit
- Claim Goal 0020 completion or AC6 fill
