<!-- SPDX-License-Identifier: Apache-2.0 -->
# Flag Sprawl Audit (`-Dghcjvm.*`, `GHC_*`, Compiler `-f*` Toggles)

Source-verified inventory for the Flag Sprawl Audit & Branch Simplification pass (`TODO.md` lines 513-516). Every row below is extracted from live repository source by `scripts/audit_flag_sprawl.py`; the machine-readable contract is `docs/reports/flag-sprawl-registry.json`, and `audit_flag_sprawl.py --check` fails CI on any unregistered or drifted flag.

## Method

Scanned roots: `jvm/`, `native-hs/`, `scripts/`, `tests/`, `Makefile` (excluding `.git`, `.worktrees`, `.build`, `target`, `dist*`, `oracle`, `agent-scratch`, and the auditor's own `scripts/audit_flag_sprawl.py`, whose patterns and curated tables are not product ground truth). Production side = `jvm/*/src` (non-test paths), `native-hs/`, `scripts/`; test side = `jvm/*/test`, `tests/`, `Makefile`. Java properties match `Boolean.getBoolean` / `System.getProperty` / `Integer.getInteger` / `Long.getLong` (1- and 2-arg forms), `Boolean.parseBoolean(System.getProperty(..))`, bare `"ghcjvm.*"` literals (constant defs, docs), `System.setProperty` / `System.clearProperty` / `System.getProperties().remove` overrides, and `-Dghcjvm.*` CLI occurrences (including `"-D" + CONST` concatenations). Java `static final String <IDENT> = "ghcjvm..."` constant fields are resolved to their flag (same-file unqualified `PROPERTY` or class-qualified `ClassName.PROPERTY`; conflicting definitions fail closed), so indirect reads, overrides, and references count exactly once with no double counting. Trailing-dot namespace prefixes (`startsWith("ghcjvm.gen.")`, `Class.forName("ghcjvm.compiler." + cls)`, `-Dghcjvm.codegen.` prefix tuples, `-Dghcjvm.opt.*` doc globs) name no concrete toggle and are excluded from the inventory. Environment toggles match `System.getenv`, `lookupEnv`/`getEnv`, `os.environ`/`os.getenv`, shell `$VAR`/`${VAR}`, and `export`/`ifdef` sites. Compiler flags match `-fjvm-*`, `-fclr-*`, `--link-mode*`, `--opt-mstg*`, `-dmstg-*`, `-optjvm`/`-optclr`, `-fno-jvm-launcher`. Counts are per (file, line, role) occurrences; defaults are the first-seen (file, line) read default. Hot-path reads are production reads/mentions in `*/rts/src/*`, `*/compiler/src/*`, or `*Codegen*`/`*Thunk*`/`*Closure*`/ `*PAP*`/`*Stg*` files.

## Summary

| Bucket | Count | Meaning |
| --- | --- | --- |
| keep-user | 47 | Supported user-facing runtime/driver contract. |
| keep-diagnostic | 100 | Load-bearing diagnostic/verification/profiling or harness switch. |
| retire-commit-default | 40 | Experimental wave/ISO switch; commit to one default, delete the branch. |
| retire-dead | 240 | Unread/orphaned; delete lookup and plumbing. |
| **total** | **427** | across 1499 production references |

| Kind | Count |
| --- | --- |
| sysprop | 103 |
| env | 310 |
| compiler-flag | 14 |

## Priority Hot-Path Retirement Candidates

Top `retire-commit-default` flags by hot-path bytecode/branch impact. `First hot read` is the exact file:line to start the branch-deletion edit; the plan column names the concrete removal for the final hardening pass.

| Rank | Flag | Hot reads | Prod refs | Default | First hot read | Deletion plan |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | `ghcjvm.fastRuntime` | 28 | 28 | `unset` | `jvm/rts/src/ghcjvm/rts/Apply.java:36` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.fastRuntime`. |
| 2 | `ghcjvm.pkgCasDir` | 8 | 8 | `unset` | `jvm/compiler/src/ghcjvm/compiler/SourceDriver.java:841` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.pkgCasDir`. |
| 3 | `ghcjvm.w34q.disable` | 8 | 8 | `false` | `jvm/compiler/src/ghcjvm/compiler/Codegen.java:33366` | Commit to `false`; delete the property lookup and the non-default branch guarded by `ghcjvm.w34q.disable`. |
| 4 | `ghcjvm.codegen.selectorThunk` | 6 | 6 | `true` | `jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java:79` | Commit to `true`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.selectorThunk`. |
| 5 | `ghcjvm.rts.selectorThunk` | 6 | 6 | `true` | `jvm/compiler/src/ghcjvm/compiler/SelectorThunkLowering.java:82` | Commit to `true`; delete the property lookup and the non-default branch guarded by `ghcjvm.rts.selectorThunk`. |
| 6 | `ghcjvm.codegen.jvmDirectMaxDepth` | 5 | 5 | `unset` | `jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java:156` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.jvmDirectMaxDepth`. |
| 7 | `ghcjvm.opt.jstg` | 5 | 5 | `default` | `jvm/compiler/src/ghcjvm/compiler/Main.java:123` | Commit to `default`; delete the property lookup and the non-default branch guarded by `ghcjvm.opt.jstg`. |
| 8 | `ghcjvm.codegen.jvmDirect` | 4 | 4 | `unset` | `jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java:153` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.jvmDirect`. |
| 9 | `ghcjvm.codegen.singleEntryThunk` | 4 | 4 | `true` | `jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java:63` | Commit to `true`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.singleEntryThunk`. |
| 10 | `ghcjvm.rts.directThunkForce` | 4 | 4 | `true` | `jvm/compiler/src/ghcjvm/compiler/Codegen.java:25826` | Commit to `true`; delete the property lookup and the non-default branch guarded by `ghcjvm.rts.directThunkForce`. |
| 11 | `ghcjvm.codegen.prof` | 3 | 3 | `false` | `jvm/compiler/src/ghcjvm/compiler/Codegen.java:217` | Commit to `false`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.prof`. |
| 12 | `ghcjvm.codegen.refusalHistogram` | 3 | 3 | `unset` | `jvm/compiler/src/ghcjvm/compiler/RefusalHistogram.java:31` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.refusalHistogram`. |
| 13 | `ghcjvm.codegen.tailBudget` | 3 | 3 | `unset` | `jvm/compiler/src/ghcjvm/compiler/ImmediateContAndTailLowering.java:57` | Commit to `unset`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.tailBudget`. |
| 14 | `ghcjvm.codegen.unboxedPrimThunk` | 3 | 3 | `false` | `jvm/compiler/src/ghcjvm/compiler/Codegen.java:357` | Commit to `false`; delete the property lookup and the non-default branch guarded by `ghcjvm.codegen.unboxedPrimThunk`. |
| 15 | `ghcjvm.driver.inProcessBuildJvm` | 3 | 3 | `false` | `jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java:1048` | Commit to `false`; delete the property lookup and the non-default branch guarded by `ghcjvm.driver.inProcessBuildJvm`. |

## Full Sorted Inventory

| Flag | Kind | Bucket | Default | Prod reads | Test refs | Overrides | Hot |
| --- | --- | --- | --- | --- | --- | --- | --- |
| `--link-mode` | compiler-flag | keep-user | `driver default linker (aot and cas-condy are the exercised modes)` | 13 | 16 | 0 | 13 |
| `--opt-mstg` | compiler-flag | keep-user | `off unless passed (bare --opt-mstg runs default 6-pass pipeline; --opt-mstg=<passes> selects passes)` | 136 | 18 | 0 | 12 |
| `--pure-jvm-backend` | compiler-flag | keep-user | `false (opt-in pure-Haskell MSTG 3.0 -> ClassFile v69 standalone JAR backend with embedded bridge/rt/* RTS)` | 25 | 1 | 0 | 0 |
| `-dmstg-lint` | compiler-flag | keep-diagnostic | `off (opt-in MSTG lint pass)` | 68 | 18 | 0 | 2 |
| `-dmstg-lintx` | compiler-flag | keep-diagnostic | `driver default (see defining location)` | 1 | 0 | 0 | 0 |
| `-fclr-main` | compiler-flag | keep-user | `unset (no explicit entry class)` | 7 | 2 | 0 | 0 |
| `-fclr-ref` | compiler-flag | keep-user | `unset (no extra assembly references)` | 12 | 1 | 0 | 0 |
| `-fclr-target` | compiler-flag | keep-user | `net10 (clr-unknown-net10; 8 accepted, 10 current)` | 17 | 5 | 0 | 0 |
| `-fjvm-cp` | compiler-flag | keep-user | `[] (no extra classpath entries)` | 14 | 3 | 0 | 0 |
| `-fjvm-launcher` | compiler-flag | keep-user | `false (opt-in; -fno-jvm-launcher forces false)` | 16 | 14 | 0 | 0 |
| `-fjvm-target` | compiler-flag | keep-user | `25 (Java 25 baseline; releases below 25 refused by parseJvmTarget)` | 18 | 7 | 0 | 0 |
| `-fno-jvm-launcher` | compiler-flag | keep-user | `n/a (negation of -fjvm-launcher)` | 2 | 1 | 0 | 0 |
| `-optclr` | compiler-flag | keep-user | `[] (no extra CLR flags forwarded)` | 5 | 1 | 0 | 0 |
| `-optjvm` | compiler-flag | keep-user | `[] (no extra JVM flags forwarded)` | 18 | 9 | 0 | 0 |
| `GHC_914` | env | retire-dead | `unset` | 0 | 2 | 2 | 0 |
| `GHC_9141` | env | retire-dead | `unset` | 0 | 1 | 1 | 0 |
| `GHC_984` | env | retire-dead | `unset` | 0 | 3 | 3 | 0 |
| `GHC_API_FILES` | env | retire-dead | `unset` | 0 | 3 | 1 | 0 |
| `GHC_API_PKGS` | env | retire-dead | `unset` | 0 | 17 | 4 | 0 |
| `GHC_BIN` | env | keep-diagnostic | `unset` | 3 | 18 | 2 | 0 |
| `GHC_BOOTSTRAP_TIMEOUT` | env | keep-diagnostic | `unset` | 1 | 0 | 0 | 0 |
| `GHC_BUILD` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_BUILD_DIR` | env | keep-diagnostic | `unset` | 1 | 0 | 0 | 0 |
| `GHC_BUILD_REL` | env | retire-dead | `unset` | 0 | 17 | 2 | 0 |
| `GHC_CLR_DAEMON_DIR` | env | keep-diagnostic | `unset` | 1 | 0 | 0 | 0 |
| `GHC_CLR_DAEMON_IDLE_SECS` | env | keep-diagnostic | `unset` | 3 | 0 | 0 | 0 |
| `GHC_CONFIG_SHA256` | env | keep-diagnostic | `unset` | 2 | 1 | 1 | 0 |
| `GHC_DAEMON` | env | keep-diagnostic | `unset` | 2 | 3 | 0 | 0 |
| `GHC_DAEMON_COMPILER_ID` | env | keep-user | `unset` | 10 | 23 | 4 | 0 |
| `GHC_DAEMON_CORES` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_DAEMON_EPOCH_SHA` | env | keep-diagnostic | `unset` | 4 | 4 | 0 | 0 |
| `GHC_DAEMON_IDLE_MS` | env | keep-diagnostic | `unset` | 3 | 0 | 0 | 0 |
| `GHC_DAEMON_IDLE_SECS` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_DAEMON_SOCKET` | env | keep-user | `unset` | 21 | 56 | 2 | 0 |
| `GHC_DAEMON_TARGET` | env | keep-user | `unset` | 6 | 22 | 4 | 0 |
| `GHC_ENVIRONMENT` | env | keep-diagnostic | `unset` | 5 | 10 | 1 | 0 |
| `GHC_FLAGS` | env | retire-dead | `unset` | 0 | 10 | 3 | 0 |
| `GHC_HOST_VM_FFI` | env | keep-diagnostic | `unset` | 3 | 1 | 1 | 0 |
| `GHC_JOBS` | env | keep-diagnostic | `unset` | 1 | 0 | 0 | 0 |
| `GHC_JVM_AGENT_CLEANUP` | env | keep-diagnostic | `unset` | 1 | 3 | 0 | 0 |
| `GHC_JVM_AGENT_LOGS_DIR` | env | keep-diagnostic | `unset` | 3 | 3 | 1 | 0 |
| `GHC_JVM_AGENT_REPORT` | env | keep-diagnostic | `unset` | 1 | 5 | 0 | 0 |
| `GHC_JVM_AGENT_RUN_ID` | env | keep-diagnostic | `unknown` | 1 | 2 | 0 | 0 |
| `GHC_JVM_AOT_CACHE` | env | keep-user | `unset` | 14 | 11 | 0 | 4 |
| `GHC_JVM_AOT_CACHE_DIR` | env | keep-diagnostic | `unset` | 3 | 1 | 0 | 0 |
| `GHC_JVM_APP_JAR` | env | keep-diagnostic | `unset` | 3 | 0 | 0 | 3 |
| `GHC_JVM_ARGV0` | env | keep-user | `unset` | 7 | 0 | 1 | 0 |
| `GHC_JVM_ARITH_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_ARITH_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_ARITH_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_BCO_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_BCO_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_BCO_O0` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_BCPROV_JAR` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_BOOT_ARCHIVE_JAR` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_BOOT_CAP` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_BOOT_CORPUS_LIST` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_BOOT_DOC` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_BOOT_DOCS` | env | keep-diagnostic | `unset` | 4 | 6 | 0 | 0 |
| `GHC_JVM_BOOT_EPOCH_SHA` | env | keep-diagnostic | `unset` | 1 | 0 | 1 | 0 |
| `GHC_JVM_BOOT_REF` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_BOOT_SCHEMA` | env | retire-dead | `unset` | 0 | 7 | 0 | 0 |
| `GHC_JVM_BOOT_VALIDATOR_CLASSPATH_JSON` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_BOOT_VALIDATOR_JAVA` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_BOOT_VALIDATOR_JAVA_SHA256` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_BUILD_ROOT` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_BYTEARRAY_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_BYTEARRAY_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_BYTEARRAY_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CABAL` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_CANARY` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_CATCH_STM_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CATCH_STM_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CATCH_STM_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CATCH_STM_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_CLOCK_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_CLOCK_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_CLOCK_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_COCKPIT_WAKE_URL` | env | keep-diagnostic | `unset` | 2 | 1 | 0 | 0 |
| `GHC_JVM_COMPACT_AUTOGROW_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_COMPACT_AUTOGROW_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_COMPACT_AUTOGROW_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_COMPACT_GRAPH_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_COMPACT_GRAPH_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_COMPACT_GRAPH_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_COMPACT_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_COMPACT_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_COMPACT_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_COMPILER_JAVA_OPTS` | env | keep-diagnostic | `unset` | 4 | 11 | 0 | 0 |
| `GHC_JVM_CP` | env | keep-user | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_CSTRING_LENGTH_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CSTRING_LENGTH_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_CSTRING_LENGTH_RESULTDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_DAEMON_CORES` | env | keep-user | `unset` | 4 | 0 | 0 | 0 |
| `GHC_JVM_DAEMON_IDLE_MS` | env | keep-user | `unset` | 5 | 0 | 0 | 0 |
| `GHC_JVM_DAEMON_IDLE_TIMEOUT` | env | keep-diagnostic | `900` | 1 | 2 | 0 | 0 |
| `GHC_JVM_DAEMON_JOBS` | env | keep-diagnostic | `unset` | 2 | 1 | 0 | 0 |
| `GHC_JVM_DAEMON_SOCKET` | env | keep-user | `unset` | 22 | 32 | 2 | 0 |
| `GHC_JVM_DEMO_CMD` | env | keep-diagnostic | `unset` | 5 | 145 | 7 | 0 |
| `GHC_JVM_DONOR` | env | keep-diagnostic | `unset` | 3 | 2 | 0 | 0 |
| `GHC_JVM_DOUBLECLASS_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_DOUBLECLASS_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_EPOCH_SHA` | env | keep-diagnostic | `unset` | 13 | 10 | 2 | 0 |
| `GHC_JVM_EXEC_BATCH` | env | keep-diagnostic | `ORIGINAL_BATCH` | 16 | 1 | 0 | 0 |
| `GHC_JVM_EXEC_INSTALL_HOME` | env | keep-diagnostic | `unset` | 3 | 3 | 0 | 0 |
| `GHC_JVM_EXEC_NATIVE_GHC` | env | keep-diagnostic | `unset` | 2 | 3 | 0 | 0 |
| `GHC_JVM_EXEC_RESULTDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_EXTRA_CLOSURE_DOCS_DIR` | env | keep-diagnostic | `unset` | 10 | 10 | 1 | 0 |
| `GHC_JVM_EXTRA_CLOSURE_JAR` | env | keep-diagnostic | `unset` | 9 | 12 | 1 | 0 |
| `GHC_JVM_EXTRA_JAVA_OPTS` | env | keep-user | `unset` | 10 | 4 | 0 | 0 |
| `GHC_JVM_FIXTURE_A` | env | retire-dead | `unset` | 0 | 6 | 0 | 0 |
| `GHC_JVM_FIXTURE_B` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_FIXTURE_C` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_FLOATCLASS_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FLOATCLASS_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FLOATCLASS_O0` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FMAMINMAX_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FMAMINMAX_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FMAMINMAX_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FOREIGNLOWERING_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FOREIGNLOWERING_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_FP_NATIVE_EVIDENCE` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_FRONTEND` | env | keep-user | `str(FRONTEND` | 2 | 104 | 0 | 0 |
| `GHC_JVM_FRONTEND_BIN` | env | retire-dead | `unset` | 0 | 26 | 1 | 0 |
| `GHC_JVM_FRONTEND_COTUNE` | env | keep-diagnostic | `unset` | 16 | 7 | 0 | 4 |
| `GHC_JVM_FRONTEND_REUSE` | env | retire-dead | `unset` | 0 | 7 | 0 | 0 |
| `GHC_JVM_FULL_VALIDATION_ACTUAL` | env | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `GHC_JVM_FULL_VALIDATION_CHECKER` | env | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `GHC_JVM_FULL_VALIDATION_CHECKER_SHA256` | env | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `GHC_JVM_FULL_VALIDATION_LEASED` | env | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `GHC_JVM_FULL_VALIDATION_RESULTDIR` | env | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `GHC_JVM_GHCD_SOCK` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_GHCSOURCE` | env | retire-dead | `unset` | 0 | 8 | 0 | 0 |
| `GHC_JVM_GHC_LIBDIR` | env | retire-dead | `unset` | 0 | 16 | 0 | 0 |
| `GHC_JVM_GHC_ROOT` | env | keep-diagnostic | `unset` | 5 | 0 | 0 | 0 |
| `GHC_JVM_GOAL_STATE` | env | keep-diagnostic | `str(ROOT` | 2 | 3 | 0 | 0 |
| `GHC_JVM_HOME` | env | keep-user | `unset` | 78 | 184 | 5 | 3 |
| `GHC_JVM_INNER_TIMER_STDERR` | env | keep-diagnostic | `unset` | 7 | 1 | 0 | 3 |
| `GHC_JVM_INSTALLED_PACKAGES` | env | keep-diagnostic | `unset` | 5 | 2 | 0 | 0 |
| `GHC_JVM_INSTALL_LAYOUT_MAKEFILE` | env | retire-dead | `str(ROOT` | 0 | 2 | 0 | 0 |
| `GHC_JVM_INSTALL_PREFIX` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_INTDIV_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_INTDIV_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_INTDIV_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_IO_MANAGER_STORE_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_IO_MANAGER_STORE_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_IO_MANAGER_STORE_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_JARS` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_JAVA` | env | keep-user | `unset` | 13 | 10 | 0 | 0 |
| `GHC_JVM_JAVA_DRIVER` | env | retire-dead | `unset` | 0 | 32 | 0 | 0 |
| `GHC_JVM_JAVA_TOOLCHAIN_CMD` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_JSTG_SCALAR_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 1 | 0 |
| `GHC_JVM_JSTG_SCALAR_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_LEASES` | env | keep-diagnostic | `unset` | 1 | 3 | 0 | 0 |
| `GHC_JVM_LIST_THREADS_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_LIST_THREADS_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_LIST_THREADS_O0` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_LONE_DELAY_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_LONE_DELAY_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_LONE_DELAY_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_MEMCPY_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_MEMCPY_LEASE` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_MEMCPY_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_MEMCPY_RESULTDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_CLASSPATH` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_HELPER` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_MEMDIAG` | env | keep-diagnostic | `unset` | 8 | 0 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_PREPARED_INPUTS` | env | retire-dead | `unset` | 0 | 6 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_PREPARED_SHA256` | env | retire-dead | `unset` | 0 | 6 | 0 | 0 |
| `GHC_JVM_METADATA_PRUNE_TIMINGS` | env | keep-diagnostic | `unset` | 1 | 0 | 0 | 0 |
| `GHC_JVM_NARROW_CAS_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_NARROW_CAS_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_NARROW_CAS_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_NATIVE_CLI_FRONTEND_CHECKS` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_JVM_NATIVE_CLI_FRONTEND_CHECKS_PRUNE` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_NATIVE_CLI_O2` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_NATIVE_CLI_PROGRESS_PROBE` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_NATIVE_CLI_VERBOSITY` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_NATIVE_CLI_VERBOSITY_PRUNE` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_NATIVE_ONLY_FIXTURE` | env | retire-dead | `unset` | 0 | 10 | 0 | 0 |
| `GHC_JVM_NATIVE_PLAN_LEASED` | env | keep-diagnostic | `unset` | 5 | 171 | 13 | 0 |
| `GHC_JVM_NATIVE_WORKER_LEASED` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_NO_AOT` | env | keep-user | `unset` | 17 | 15 | 0 | 4 |
| `GHC_JVM_NO_COCKPIT_WAKE` | env | keep-diagnostic | `unset` | 2 | 3 | 0 | 0 |
| `GHC_JVM_NO_DAEMON` | env | keep-user | `unset` | 17 | 16 | 1 | 0 |
| `GHC_JVM_OFFADDR_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_OFFADDR_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_OFFADDR_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_OPAQUE_EXPORT_PATH` | env | keep-diagnostic | `unset` | 3 | 0 | 0 | 0 |
| `GHC_JVM_OPTP_CAPTURE` | env | retire-dead | `unset` | 0 | 35 | 2 | 0 |
| `GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE` | env | retire-dead | `unset` | 0 | 9 | 0 | 0 |
| `GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE` | env | retire-dead | `unset` | 0 | 10 | 0 | 0 |
| `GHC_JVM_OPTP_CAPTURE_PATH_TRACE` | env | retire-dead | `unset` | 0 | 14 | 0 | 0 |
| `GHC_JVM_OPTP_CAPTURE_SHADOW_REL_TRACE` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_OPTP_CAPTURE_V2` | env | retire-dead | `unset` | 0 | 31 | 2 | 0 |
| `GHC_JVM_OPTP_CG_ARGV_CAPTURE` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_OPTP_CG_ARGV_CAPTURE_DIR` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_JVM_OPTP_HELPER` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_OPTP_HSC2HS_DIAG` | env | retire-dead | `unset` | 0 | 6 | 1 | 0 |
| `GHC_JVM_OPTP_HSC2HS_DIAG_DIR` | env | retire-dead | `unset` | 0 | 7 | 1 | 0 |
| `GHC_JVM_ORACLE_DRV` | env | retire-dead | `unset` | 0 | 10 | 1 | 0 |
| `GHC_JVM_PARENT_SHA` | env | retire-dead | `a895838e` | 0 | 3 | 0 | 0 |
| `GHC_JVM_PATHS_OUT_PLACEHOLDER` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_JVM_PATHS_SRCHASH_CAPTURE` | env | retire-dead | `unset` | 0 | 12 | 1 | 0 |
| `GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR` | env | retire-dead | `unset` | 0 | 9 | 1 | 0 |
| `GHC_JVM_PKG_CAS_DIR` | env | keep-diagnostic | `unset` | 8 | 6 | 0 | 8 |
| `GHC_JVM_PLAN_ROUTE` | env | retire-dead | `unset` | 0 | 5 | 0 | 0 |
| `GHC_JVM_PROBE_SECRET_TOKEN` | env | retire-dead | `unset` | 0 | 9 | 4 | 0 |
| `GHC_JVM_PROFILE` | env | keep-user | `unset` | 3 | 6 | 0 | 1 |
| `GHC_JVM_PRUNE_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_PURETH` | env | keep-diagnostic | `unset` | 12 | 23 | 0 | 4 |
| `GHC_JVM_PYTHON_ASSETS_FIXTURE` | env | retire-dead | `unset` | 0 | 8 | 0 | 0 |
| `GHC_JVM_REAL_COMPILER` | env | keep-user | `DEFAULT_COMPILER` | 3 | 3 | 0 | 0 |
| `GHC_JVM_RESIDENT_WORKER` | env | keep-diagnostic | `unset` | 11 | 14 | 2 | 0 |
| `GHC_JVM_RESIDENT_WORKER_SOCK` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_RTS_CLASSES_DIR` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_RUNNER_HEAP` | env | keep-diagnostic | `unset` | 16 | 33 | 1 | 1 |
| `GHC_JVM_SCHED_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_SCHED_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_SHARED_JAR` | env | keep-user | `unset` | 9 | 5 | 0 | 0 |
| `GHC_JVM_SRC` | env | keep-user | `unset` | 11 | 16 | 0 | 1 |
| `GHC_JVM_STAGE2_WORKER_EXE` | env | keep-diagnostic | `unset` | 9 | 2 | 4 | 0 |
| `GHC_JVM_STAGED_PACKAGES` | env | keep-diagnostic | `unset` | 5 | 12 | 2 | 0 |
| `GHC_JVM_STATIC_READ8_COMPILER_JAR` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_STATIC_READ8_RESULTDIR` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_STATIC_READ8_RTS_JAR` | env | retire-dead | `unset` | 0 | 7 | 0 | 0 |
| `GHC_JVM_STM_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 8 | 2 | 0 |
| `GHC_JVM_STM_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_JVM_STM_O0` | env | retire-dead | `unset` | 0 | 5 | 1 | 0 |
| `GHC_JVM_STOCK_CONFIG` | env | keep-user | `unset` | 8 | 0 | 0 | 0 |
| `GHC_JVM_STOCK_SETUP_ONLY` | env | keep-user | `unset` | 1 | 0 | 0 | 0 |
| `GHC_JVM_STRUCT_CHECK_CLASSES` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_STRUCT_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_STRUCT_NATIVE_LIBDIR` | env | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `GHC_JVM_TAILTHROW_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_TAILTHROW_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_TAILTHROW_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_TARGET_TRIPLE` | env | keep-diagnostic | `unset` | 2 | 0 | 0 | 0 |
| `GHC_JVM_TEST_ACCEPTED_BINDINGS` | env | keep-diagnostic | `unset` | 1 | 3 | 0 | 0 |
| `GHC_JVM_TEST_COMPILER` | env | keep-diagnostic | `unset` | 25 | 17 | 2 | 0 |
| `GHC_JVM_TEST_COMPILER_PROFILE` | env | keep-diagnostic | `unset` | 15 | 140 | 12 | 0 |
| `GHC_JVM_TEST_COMPILER_TIMINGS` | env | retire-dead | `unset` | 0 | 5 | 0 | 0 |
| `GHC_JVM_TEST_DIRECTORY` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_TEST_HASHER_DEP_ROOT` | env | retire-dead | `unset` | 0 | 5 | 0 | 0 |
| `GHC_JVM_TEST_INSTALL_SOURCE_COMMIT` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_TEST_ONLY` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_TEST_REQUIRE_BOOT_ARCHIVE` | env | keep-diagnostic | `unset` | 9 | 1 | 0 | 0 |
| `GHC_JVM_TEST_RUNTIME_PROFILE` | env | keep-diagnostic | `unset` | 16 | 22 | 4 | 0 |
| `GHC_JVM_TEST_VARIANT` | env | keep-diagnostic | `unset` | 6 | 5 | 0 | 0 |
| `GHC_JVM_TEST_WORK_ROOT` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_THUNKOBS_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_THUNKOBS_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_THUNKOBS_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_THUNKSIZE_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_THUNKSIZE_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_THUNKSIZE_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_TIMER_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 4 | 0 | 0 |
| `GHC_JVM_TIMER_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_TOOL_PATHS_NORMALIZE` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_JVM_UNPACK_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_UNPACK_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_UNPACK_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_USE_DAEMON` | env | keep-user | `unset` | 23 | 53 | 1 | 0 |
| `GHC_JVM_USE_GHCD` | env | keep-diagnostic | `unset` | 16 | 46 | 3 | 0 |
| `GHC_JVM_UTF8_DRIVER` | env | retire-dead | `python` | 0 | 4 | 0 | 0 |
| `GHC_JVM_UTF8_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_UTF8_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_UTF8_RESULTDIR` | env | retire-dead | `unset` | 0 | 5 | 0 | 0 |
| `GHC_JVM_WAKEUP_COMPILER` | env | retire-dead | `legacy` | 0 | 7 | 1 | 0 |
| `GHC_JVM_WAKEUP_COMPILER_PROFILE` | env | retire-dead | `unset` | 0 | 6 | 1 | 0 |
| `GHC_JVM_WAKEUP_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 0 | 0 |
| `GHC_JVM_WAKEUP_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 6 | 1 | 0 |
| `GHC_JVM_WHEREFROM_HIT_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_WHEREFROM_HIT_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_WHEREFROM_HIT_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_WHEREFROM_INSTALL_HOME` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_JVM_WHEREFROM_NATIVE_GHC` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_JVM_WHEREFROM_O0` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_WORKER_CLASSPATH` | env | keep-diagnostic | `unset` | 9 | 10 | 0 | 0 |
| `GHC_JVM_WORKER_ENCODER_BIN` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_JVM_WRITEWIDECHAR_RUNTIME_COMMIT` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_LIB_DIRS` | env | keep-diagnostic | `unset` | 13 | 1 | 1 | 0 |
| `GHC_NO_DAEMON` | env | keep-user | `unset` | 17 | 17 | 1 | 0 |
| `GHC_NO_MMAP` | env | keep-diagnostic | `unset` | 17 | 0 | 4 | 0 |
| `GHC_ORACLE` | env | keep-diagnostic | `unset` | 3 | 2 | 0 | 0 |
| `GHC_ORACLE_OUT` | env | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `GHC_PACKAGE_DB` | env | keep-diagnostic | `unset` | 1 | 1 | 0 | 0 |
| `GHC_PACKAGE_PATH` | env | keep-diagnostic | `unset` | 12 | 11 | 1 | 0 |
| `GHC_PIN` | env | keep-diagnostic | `unset` | 9 | 0 | 1 | 0 |
| `GHC_PINNED` | env | retire-dead | `unset` | 0 | 3 | 1 | 0 |
| `GHC_PINNED_SRC` | env | keep-diagnostic | `unset` | 2 | 60 | 1 | 0 |
| `GHC_PKG` | env | keep-diagnostic | `unset` | 53 | 78 | 8 | 0 |
| `GHC_PKG_CANDIDATE` | env | keep-diagnostic | `unset` | 13 | 0 | 3 | 0 |
| `GHC_PKG_EXPLICIT` | env | keep-diagnostic | `unset` | 3 | 0 | 2 | 0 |
| `GHC_PKG_VERSION` | env | keep-diagnostic | `unset` | 3 | 0 | 1 | 0 |
| `GHC_PROBE_HS` | env | retire-dead | `unset` | 0 | 6 | 2 | 0 |
| `GHC_PROBE_VALUES` | env | retire-dead | `unset` | 0 | 10 | 2 | 0 |
| `GHC_RENAMED` | env | retire-dead | `unset` | 0 | 9 | 1 | 0 |
| `GHC_REV` | env | keep-diagnostic | `unset` | 4 | 21 | 3 | 0 |
| `GHC_REVISION` | env | retire-dead | `unset` | 0 | 15 | 4 | 0 |
| `GHC_ROOT_ENV` | env | keep-diagnostic | `unset` | 3 | 0 | 1 | 0 |
| `GHC_RTS_SEED` | env | keep-diagnostic | `unset` | 3 | 1 | 0 | 0 |
| `GHC_SHA` | env | retire-dead | `unset` | 0 | 7 | 2 | 0 |
| `GHC_SHA256` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_SOURCE` | env | keep-diagnostic | `unset` | 6 | 2 | 1 | 0 |
| `GHC_SOURCE_PROFILE` | env | keep-diagnostic | `unset` | 2 | 0 | 1 | 0 |
| `GHC_SOURCE_REVISION` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_SRC` | env | keep-diagnostic | `unset` | 37 | 92 | 14 | 0 |
| `GHC_SRC_DIR` | env | keep-diagnostic | `unset` | 19 | 0 | 3 | 0 |
| `GHC_STABLE_REV` | env | retire-dead | `stable-ghc-9.14` | 0 | 2 | 0 | 0 |
| `GHC_STABLE_TREE` | env | retire-dead | `/Users/angerman/Projects/stable-haskell/ghc` | 0 | 2 | 0 | 0 |
| `GHC_TARGET_EMULATOR` | env | keep-diagnostic | `unset` | 11 | 5 | 0 | 0 |
| `GHC_TESTSUITE_ADAPTER_DIAG_LOG` | env | keep-diagnostic | `unset` | 5 | 6 | 0 | 0 |
| `GHC_TESTSUITE_ADAPTER_VERBOSE` | env | keep-diagnostic | `unset` | 5 | 2 | 0 | 0 |
| `GHC_TESTSUITE_LEDGER` | env | retire-dead | `unset` | 0 | 3 | 1 | 0 |
| `GHC_TESTSUITE_LEDGER_CURSOR` | env | retire-dead | `unset` | 0 | 4 | 1 | 0 |
| `GHC_TOOLCHAIN_BIN` | env | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `GHC_UNIT` | env | retire-dead | `unset` | 0 | 15 | 0 | 0 |
| `GHC_USAGE_TRAILER` | env | keep-diagnostic | `unset` | 8 | 1 | 1 | 0 |
| `GHC_USE_DAEMON` | env | keep-user | `unset` | 26 | 35 | 0 | 0 |
| `GHC_VER` | env | retire-dead | `unset` | 0 | 7 | 2 | 0 |
| `GHC_VERSION` | env | retire-dead | `unset` | 0 | 23 | 3 | 0 |
| `GHC_VERSIONS` | env | retire-dead | `unset` | 0 | 34 | 6 | 0 |
| `ghcjvm.a` | sysprop | retire-dead | `unset` | 0 | 3 | 3 | 0 |
| `ghcjvm.allowUserFfi` | sysprop | keep-user | `false` | 60 | 745 | 502 | 60 |
| `ghcjvm.aot` | sysprop | keep-user | `unset` | 2 | 12 | 29 | 2 |
| `ghcjvm.app.jar` | sysprop | keep-user | `unset` | 4 | 4 | 21 | 4 |
| `ghcjvm.b` | sysprop | retire-dead | `unset` | 0 | 2 | 2 | 0 |
| `ghcjvm.bench.metrics` | sysprop | keep-diagnostic | `unset` | 0 | 0 | 3 | 0 |
| `ghcjvm.bignat.showMaxBytes` | sysprop | keep-diagnostic | `2048` | 1 | 1 | 2 | 1 |
| `ghcjvm.bootDocsDir` | sysprop | retire-dead | `unset` | 0 | 6 | 1 | 0 |
| `ghcjvm.build.root` | sysprop | retire-dead | `unset` | 0 | 3 | 0 | 0 |
| `ghcjvm.buildRoot` | sysprop | retire-dead | `unset` | 0 | 3 | 1 | 0 |
| `ghcjvm.checkPrimBounds` | sysprop | keep-diagnostic | `false` | 7 | 51 | 40 | 7 |
| `ghcjvm.codegen.boundedLazySpillWindow` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.codegen.cafBootstrap` | sysprop | retire-commit-default | `unset` | 1 | 6 | 6 | 1 |
| `ghcjvm.codegen.closedWorld` | sysprop | retire-commit-default | `false` | 1 | 17 | 14 | 1 |
| `ghcjvm.codegen.condyCrossModule` | sysprop | retire-commit-default | `false` | 2 | 13 | 13 | 2 |
| `ghcjvm.codegen.demandProducerCloning` | sysprop | retire-commit-default | `false` | 2 | 37 | 33 | 2 |
| `ghcjvm.codegen.fabricatedGate` | sysprop | retire-dead | `unset` | 0 | 1 | 1 | 0 |
| `ghcjvm.codegen.grinPointsToEvalDevirt` | sysprop | retire-commit-default | `true` | 2 | 29 | 25 | 2 |
| `ghcjvm.codegen.hotCondyInfoCon0` | sysprop | retire-dead | `unset` | 0 | 3 | 2 | 0 |
| `ghcjvm.codegen.importBootstrapForce` | sysprop | retire-commit-default | `false` | 1 | 32 | 19 | 1 |
| `ghcjvm.codegen.jvmDirect` | sysprop | retire-commit-default | `unset` | 4 | 40 | 23 | 4 |
| `ghcjvm.codegen.jvmDirectMaxDepth` | sysprop | retire-commit-default | `unset` | 5 | 19 | 13 | 5 |
| `ghcjvm.codegen.linkerCondy` | sysprop | retire-commit-default | `unset` | 1 | 7 | 6 | 1 |
| `ghcjvm.codegen.optimisticEvalV2` | sysprop | retire-commit-default | `false` | 2 | 17 | 18 | 1 |
| `ghcjvm.codegen.prof` | sysprop | retire-commit-default | `false` | 3 | 40 | 43 | 3 |
| `ghcjvm.codegen.profScope` | sysprop | retire-commit-default | `unset` | 2 | 27 | 30 | 2 |
| `ghcjvm.codegen.pureRec` | sysprop | retire-dead | `unset` | 0 | 4 | 3 | 0 |
| `ghcjvm.codegen.refusalHistogram` | sysprop | retire-commit-default | `unset` | 3 | 12 | 8 | 3 |
| `ghcjvm.codegen.selectorThunk` | sysprop | retire-commit-default | `true` | 6 | 19 | 13 | 6 |
| `ghcjvm.codegen.singleEntryThunk` | sysprop | retire-commit-default | `true` | 4 | 13 | 10 | 4 |
| `ghcjvm.codegen.stingySelectorPeek` | sysprop | retire-commit-default | `true` | 2 | 6 | 9 | 2 |
| `ghcjvm.codegen.tailBudget` | sysprop | retire-commit-default | `unset` | 3 | 9 | 6 | 3 |
| `ghcjvm.codegen.tmc` | sysprop | retire-commit-default | `true` | 1 | 26 | 23 | 1 |
| `ghcjvm.codegen.unboxedPrimThunk` | sysprop | retire-commit-default | `false` | 3 | 5 | 7 | 3 |
| `ghcjvm.codegen.wideConSubclasses` | sysprop | retire-dead | `unset` | 0 | 1 | 1 | 0 |
| `ghcjvm.codegen.wideFlatThunk` | sysprop | retire-commit-default | `unset` | 1 | 3 | 2 | 1 |
| `ghcjvm.compiler` | sysprop | retire-dead | `unset` | 0 | 8 | 0 | 0 |
| `ghcjvm.driver.inProcessBuildJvm` | sysprop | retire-commit-default | `false` | 3 | 7 | 4 | 3 |
| `ghcjvm.fastRuntime` | sysprop | retire-commit-default | `unset` | 28 | 590 | 460 | 28 |
| `ghcjvm.ffi.allowJavaFfi` | sysprop | retire-dead | `unset` | 0 | 6 | 5 | 0 |
| `ghcjvm.ffi.javaAllowlist` | sysprop | retire-dead | `unset` | 0 | 6 | 5 | 0 |
| `ghcjvm.fixture` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.alpha` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.beta` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.deepCamelCase` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.gamma` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.ghost` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.root` | sysprop | retire-dead | `.` | 0 | 2 | 0 | 0 |
| `ghcjvm.fixture.traceFoo` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.fixture.waveX` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.foo` | sysprop | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `ghcjvm.fooBar` | sysprop | retire-dead | `d` | 0 | 6 | 0 | 0 |
| `ghcjvm.ghostFlag` | sysprop | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `ghcjvm.innerTimer` | sysprop | retire-commit-default | `false` | 2 | 16 | 35 | 1 |
| `ghcjvm.jfr.causal` | sysprop | keep-diagnostic | `false` | 1 | 0 | 2 | 1 |
| `ghcjvm.jfr.maxThunkDepth` | sysprop | keep-diagnostic | `0` | 1 | 0 | 1 | 1 |
| `ghcjvm.lazyShards` | sysprop | retire-commit-default | `false` | 1 | 13 | 2 | 1 |
| `ghcjvm.lazySpillWindow` | sysprop | retire-commit-default | `false` | 2 | 9 | 16 | 1 |
| `ghcjvm.loader.condySpecialize` | sysprop | retire-dead | `unset` | 0 | 1 | 1 | 0 |
| `ghcjvm.nativeCache` | sysprop | keep-user | `unset` | 2 | 5 | 2 | 2 |
| `ghcjvm.nativeCacheRoot` | sysprop | keep-user | `unset` | 2 | 7 | 5 | 2 |
| `ghcjvm.opt.demandWorker` | sysprop | retire-dead | `unset` | 0 | 3 | 3 | 0 |
| `ghcjvm.opt.emitDir` | sysprop | keep-user | `unset` | 1 | 0 | 1 | 1 |
| `ghcjvm.opt.jstg` | sysprop | retire-commit-default | `default` | 5 | 21 | 19 | 5 |
| `ghcjvm.opt.lint` | sysprop | keep-diagnostic | `true` | 3 | 9 | 4 | 3 |
| `ghcjvm.opt.statsJson` | sysprop | keep-user | `unset` | 1 | 0 | 1 | 1 |
| `ghcjvm.optimisticEval` | sysprop | retire-commit-default | `true` | 1 | 31 | 21 | 1 |
| `ghcjvm.pinnedBignatJstg` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.pinnedJstgDir` | sysprop | retire-dead | `unset` | 0 | 2 | 1 | 0 |
| `ghcjvm.pkgCasDir` | sysprop | retire-commit-default | `unset` | 8 | 5 | 0 | 8 |
| `ghcjvm.posi.lib` | sysprop | keep-user | `unset` | 5 | 94 | 66 | 5 |
| `ghcjvm.probeFreshSpill` | sysprop | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `ghcjvm.profile` | sysprop | keep-user | `unset` | 0 | 16 | 17 | 0 |
| `ghcjvm.program.jar` | sysprop | retire-dead | `unset` | 0 | 4 | 3 | 0 |
| `ghcjvm.reexec.granted` | sysprop | retire-dead | `unset` | 0 | 5 | 5 | 0 |
| `ghcjvm.reexec.xrs` | sysprop | keep-user | `unset` | 5 | 47 | 63 | 3 |
| `ghcjvm.regionEscape` | sysprop | retire-commit-default | `true` | 1 | 35 | 29 | 1 |
| `ghcjvm.rts` | sysprop | retire-dead | `unset` | 0 | 6 | 0 | 0 |
| `ghcjvm.rts.counters` | sysprop | keep-diagnostic | `unset` | 2 | 75 | 74 | 2 |
| `ghcjvm.rts.directThunkForce` | sysprop | retire-commit-default | `true` | 4 | 14 | 13 | 4 |
| `ghcjvm.rts.fastRuntime` | sysprop | retire-commit-default | `false` | 0 | 76 | 75 | 0 |
| `ghcjvm.rts.flatExactPic` | sysprop | retire-commit-default | `false` | 1 | 2 | 1 | 1 |
| `ghcjvm.rts.flatPap` | sysprop | retire-commit-default | `unset` | 1 | 18 | 15 | 1 |
| `ghcjvm.rts.prof` | sysprop | retire-commit-default | `false` | 2 | 32 | 43 | 2 |
| `ghcjvm.rts.profOutput` | sysprop | keep-diagnostic | `unset` | 3 | 15 | 29 | 3 |
| `ghcjvm.rts.releaseBoundedTail` | sysprop | retire-commit-default | `unset` | 3 | 3 | 2 | 3 |
| `ghcjvm.rts.selectorThunk` | sysprop | retire-commit-default | `true` | 6 | 16 | 9 | 6 |
| `ghcjvm.rts.stackLimit` | sysprop | keep-diagnostic | `unset` | 4 | 10 | 15 | 4 |
| `ghcjvm.rts.topCache` | sysprop | retire-dead | `unset` | 0 | 1 | 1 | 0 |
| `ghcjvm.rts.traceJit` | sysprop | retire-dead | `unset` | 0 | 3 | 3 | 0 |
| `ghcjvm.rts.wideFlatThunk` | sysprop | retire-commit-default | `true` | 1 | 1 | 1 | 1 |
| `ghcjvm.rts.xc` | sysprop | retire-commit-default | `false` | 2 | 21 | 36 | 2 |
| `ghcjvm.sccSupermethod` | sysprop | retire-commit-default | `true` | 1 | 25 | 15 | 1 |
| `ghcjvm.secretNewFlag` | sysprop | retire-dead | `false` | 0 | 2 | 0 | 0 |
| `ghcjvm.slicei` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.startup.noop.trace` | sysprop | retire-dead | `unset` | 0 | 1 | 0 | 0 |
| `ghcjvm.startup.trace` | sysprop | keep-diagnostic | `unset` | 3 | 16 | 21 | 3 |
| `ghcjvm.test.nativeasset` | sysprop | retire-dead | `unset` | 0 | 6 | 1 | 0 |
| `ghcjvm.tracejit` | sysprop | keep-diagnostic | `unset` | 0 | 1 | 3 | 0 |
| `ghcjvm.unapproved` | sysprop | retire-dead | `unset` | 0 | 2 | 0 | 0 |
| `ghcjvm.user.libs` | sysprop | keep-user | `unset` | 1 | 22 | 17 | 1 |
| `ghcjvm.validator` | sysprop | retire-dead | `unset` | 4 | 2 | 0 | 0 |
| `ghcjvm.w34q.disable` | sysprop | retire-commit-default | `false` | 8 | 24 | 24 | 8 |

Regenerate deterministically with `python3 scripts/audit_flag_sprawl.py --write`; verify with `--check`.
