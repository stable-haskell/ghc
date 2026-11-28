# FLAGSHIP-DASHBOARD — nine-app, eight-variant build & telemetry status

Generated 2026-11-28 13:36 UTC; source `docs/reports/flagship-apps-status.json`.

Canonical variants (from `scripts/compiler_variants.py`, `VARIANT_ORDER`; all in principle cross-compilers): stock (Stock); stock-stable-ghc (Stable GHC); ghc-ng-ncg (ghc-ng NCG); ghc-ng-llvm (ghc-ng LLVM); temurin-jar (Temurin .jar); temurin-ncg (Temurin NCG); temurin-llvm (Temurin LLVM); graal-jar (Graal .jar).

Apps passing: 9/9; build products verified: 12; test-suite: 10/10; CLI byte-identical apps: 6/6; target cells with telemetry: 54/72 (0 pending, 18 fail).

| app | Stock | Stable GHC | ghc-ng NCG | ghc-ng LLVM | Temurin .jar | Temurin NCG | Temurin LLVM | Graal .jar | probe suite |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| cabal-install | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 1/1 |
| ghcup | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 1/1 |
| pandoc | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 1/1 |
| simplex-chat | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 3/3 |
| cardano-node | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 3/3 |
| alex | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | n/a (driver) |
| happy | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | n/a (driver) |
| hscolour | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | n/a (driver) |
| ShellCheck | PROBED 0.1s/5MB | PROBED 0.1s/18MB | PROBED 0.2s/0MB | PROBED 0.1s/45MB | FAIL 0.1s/0MB | PROBED 0.1s/35MB | PROBED 0.1s/10MB | FAIL 0.2s/0MB | 1/1 |

Each variant cell shows the recorded build status plus wall time and peak RSS when telemetry exists (PENDING = no sampled build recorded yet). Probe suite is the oracle-compiled live-probe or driver-admission result per app.

No full-executable upstream build is claimed: every app is a probe closure or admission-evidence slice until its blocker links.
