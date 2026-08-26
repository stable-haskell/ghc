# 042300Z D9b paths-srchash capture instrumented realization

Standing-operator-authorized **D9b** instrumented build (`pathsSrcHashCaptureBuild=true`) under AGENTS.md rule 14 standing capture retries. This authorization does **not** extend to D9c same-drv `--check` launch.
Not wire 20. Not check-rebuild. Not semantic fix.

## Outcome

| Item | Value |
|------|-------|
| Supervise | exit **0**, wall **2479.7s**, stop **None** |
| Out | `j3dw1avdnwm9dw0mnbm5iapkcqpmq856-ghc-jvm-native-oracle-9.14` |
| Out link | `.cache/native-ghc-standing-auth-rev47-d9b-capture` |
| Capture markers (nix stderr) | **0** |
| Capture markers (Cabal package logs) | **2** (`Paths_Cabal`, `Paths_haddock_api`) |
| Capture JSON under out | **0** (TMPDIR ephemeral) |
| Classification | **build success; capture succeeded via package logs** |

## Capture record

- `capture-markers.txt` — exact marker lines
- `capture-comparison.json` — capture vs realized `.hi` vs autogen MD5 vs 170000Z check-rebuild
- `package-logs/*.marker-excerpt` — preserved Cabal log excerpts (markers only)
- `target-artifact-hashes.json` — sha256 of **full** package logs and raw Paths `.hs`/`.hi`

## Post-run

- `measurements.json` — exact supervise/outcome metrics
- `post-run-diagnosis.json` — corrected classification (coordinator audit)
- `nix-build.stderr.log.gz` — deterministic gzip (`gzip -n -9`) of the exact raw stderr; recover with `gzip -cd`. Raw SHA-256: `002c60acaf688e34f0e5c94be59ee9bfc70a40239a078ec4793a80e74185e22c`
- Temporary `flake.nix` / `native-ghc.nix` wiring **restored**; out link **kept**

## Coordinator distinction (recorded precisely)

**D9b proves:** instrumentation worked; source-root path/hash chain validated for the first instrumented realization.

| Module | Capture | Autogen MD5 | lib `.hi` src hash |
|--------|---------|-------------|-------------------|
| Paths_Cabal | `6235d7a2c8444d38b6048f55d729b282` | `6235d7a2…` ✓ | `6235d7a2…` ✓ |
| Paths_haddock_api | `0bf8be894f6981466112cf2ad18fac0e` | `0bf8be89…` ✓ | `0bf8be89…` ✓ |

**D9b does not prove:** prior Rev47 same-drv check-side drift or same-drv comparison.

| Module | Rev47 orig `.hi` | Rev47 check `.hi` |
|--------|------------------|-------------------|
| Paths_Cabal | `eafa2c921a78178169d018b0f386ab51` | `569b96ae469fabf37c7da88f942da80b` |
| Paths_haddock_api | `f86ae5413fd67d6a5b707e07108c6b52` | `080a2e0c8d4dfa6316284c6f95158491` |

D9b drv/out (`c6x86xrq…` / `j3dw1avd…`) is distinct from 170000Z same-drv check-rebuild (`4wma2186…` / `vpfkzw57…`).

**No further build authorized** until fresh read-only adversarial review.
