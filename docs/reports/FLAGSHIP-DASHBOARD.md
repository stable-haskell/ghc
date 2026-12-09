# FLAGSHIP-DASHBOARD — nine-app, 10-variant build & telemetry status

Generated 2026-12-09 13:04 UTC; source `docs/reports/flagship-apps-status.json`.

Canonical variants (from `scripts/compiler_variants.py`, `VARIANT_ORDER`; all in principle cross-compilers): stock (Stock); stock-stable-ghc (Stable GHC); ghc-ng-ncg (ghc-ng NCG); ghc-ng-llvm (ghc-ng LLVM); temurin-jar (Temurin .jar); temurin-ncg (Temurin NCG); temurin-llvm (Temurin LLVM); graal-jar (Graal .jar); ghc-ng-wasmgc (WasmGC); ghc-ng-clr (CLR .NET 10).

Probe stubs passing: 9/9; Target-built apps passing: 0/9; build products verified: 12; test-suite: 10/10; CLI byte-identical apps: 6/6; target cells with telemetry: 54/90 (36 pending, 0 fail).

| app | Stock | Stable GHC | ghc-ng NCG | ghc-ng LLVM | Temurin .jar | Temurin NCG | Temurin LLVM | Graal .jar | WasmGC | CLR .NET 10 | probe suite |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| cabal-install | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 1/1 |
| ghcup | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 1/1 |
| pandoc | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 1/1 |
| simplex-chat | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 3/3 |
| cardano-node | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 3/3 |
| alex | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | n/a (driver) |
| happy | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | n/a (driver) |
| hscolour | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | n/a (driver) |
| ShellCheck | PROBED 0.1s/11MB | PROBED 0.0s/11MB | PROBED 0.0s/9MB | PROBED 0.3s/3MB | PENDING | PROBED 0.1s/45MB | PROBED 0.1s/45MB | PENDING | PENDING | PENDING | 1/1 |

Each variant cell shows the recorded build status plus wall time and peak RSS when telemetry exists (PENDING = no sampled build recorded yet). Probe suite is the oracle-compiled live-probe or driver-admission result per app.

No full-executable upstream build is claimed: every app is a probe closure or admission-evidence slice until its blocker links.
