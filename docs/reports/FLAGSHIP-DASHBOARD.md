# FLAGSHIP-DASHBOARD — nine-app build & test status

Generated 2026-11-28 12:41 UTC; source `docs/reports/flagship-apps-status.json`.

Apps passing: 9/9; build products verified: 12; test-suite: 10/10; CLI byte-identical apps: 6/6.

| app | scope | build | build products | test suite | CLI diff |
| --- | --- | --- | --- | --- | --- |
| cabal-install | Probe Closure | PROBE_PASS | 2/2 | 1/1 | byte-identical |
| ghcup | Probe Closure | PROBE_PASS | 2/2 | 1/1 | byte-identical |
| pandoc | Probe Closure | PROBE_PASS | 2/2 | 1/1 | byte-identical |
| simplex-chat | Probe Closure | PROBE_PASS | 1/1 | 3/3 | byte-identical |
| cardano-node | Probe Closure | PROBE_PASS | 1/1 | 3/3 | byte-identical |
| alex | Admission Evidence | PROBE_PASS (driver) | 1/1 | n/a (driver) | n/a (driver evidence, no CLI probe) |
| happy | Admission Evidence | PROBE_PASS (driver) | 1/1 | n/a (driver) | n/a (driver evidence, no CLI probe) |
| hscolour | Admission Evidence | PROBE_PASS (driver) | 1/1 | n/a (driver) | n/a (driver evidence, no CLI probe) |
| ShellCheck | Probe Closure | PROBE_PASS | 1/1 | 1/1 | byte-identical |

No full-executable upstream build is claimed: every app is a probe closure or admission-evidence slice until its blocker links.
