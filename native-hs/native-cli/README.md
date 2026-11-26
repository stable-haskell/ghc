<!-- SPDX-License-Identifier: Apache-2.0 -->
# Unified native CLI directory (`native-hs/native-cli/`)

Folded home (WO-Q5F, `INV-QUAL-001`) for the six retired native CLI/pipeline islands:

| Retired island | Contents now here |
|---|---|
| `native-hs/native-cli-frontend-checks/` | `NativeCliFrontendChecksCheck.hs` |
| `native-hs/native-cli-verbosity/` | `NativeCliVerbosityCheck.hs` |
| `native-hs/native-jar-accept/` | `SourceToJar*.hs`, `check_runtime.py`, `native_layout_check.py`, `fixtures/jar-accept/` (+ this note's `README.jar-accept.md`) |
| `native-hs/native-jar-cli/` | `JarMain.hs`, `EnvelopeMain.hs`, `NativeCliOptLevelCheck.hs`, `NativeCliPlanPairCheck.hs`, `NativeCliSaveJstgCheck.hs` |
| `native-hs/native-pipeline/` | `Pipeline*.hs` (`Pipeline`, `PipelineDigestBatch`, `PipelineTiming` libraries plus `*Check.hs` binaries) |
| `native-hs/native-pipeline-accept/` | `PipelineLiveCheck.hs`, `fixtures/pipeline-accept/` |

All check binaries compile with a single include root: `-inative-hs/native-cli`.
Module names are unchanged, so only `-i` flags, file paths, and the two
`fixtures/` subtree prefixes moved. The two fixture trees stay separate
(`fixtures/jar-accept/`, `fixtures/pipeline-accept/`) because each ships its
own `Broken.hs` negative fixture with different contents, consumed via the
check binaries' fixture-directory argv.

See `README.jar-accept.md` for the source-to-JAR acceptance design note.
