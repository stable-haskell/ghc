# TODO

## Compiler driver

The design is [`docs/architecture/UNIFIED-DESIGN.md`](docs/architecture/UNIFIED-DESIGN.md).

That document is the target shape for this compiler: `jvm-unknown-java25-ghc` is the configure-time GHC for that triple, JSTG is a pipeline phase the driver can dump and read back, the daemon is a mode of `ghc`, and ABI-incompatible bindists are separate compilers. Library `.class` and `.java` files are the proposed `jvm-sources` field, with both Cabal spellings recorded there.

- [x] **§1 Input Files and Compilation Phases:** Stop flags (`-E`, `-C`, `-S`, `-c`) and extension/override triggers (`.hs`, `.lhs`, `.c`, `.h`, `.s`, `.j`, `.jstg`, `.class`, `.jar` + `-x hs|lhs|c|jstg|j|class|jar`) implemented in [`PureCompilerMain.hs`](native-hs/classfile-writer/PureCompilerMain.hs), [`PureSourceToJar.hs`](native-hs/classfile-writer/PureSourceToJar.hs), and [`ExecutableJarAssembler.hs`](native-hs/classfile-writer/ExecutableJarAssembler.hs) with 30 e2e tests in [`tests/e2e/test_unified_driver_phases_and_target.py`](tests/e2e/test_unified_driver_phases_and_target.py).
- [x] **§2 Platform, Target, and Ways:** `jvm-unknown-java25-ghc --info` target keys (`Target platform` = `jvm-unknown-java25`, `Target arch` = `ArchJava`, `Target OS` = `OSJava "25"`, `Have native code generator` = `YES`), target CPP defines (`jvm_HOST_ARCH=1`, `java25_HOST_OS=1`), host macro rejection (`x86_64_HOST_ARCH`, `aarch64_HOST_ARCH`, `linux_HOST_OS`, `darwin_HOST_OS`, `mingw32_HOST_OS`), and way handling (`-dynamic`/`-static` no-op, `-threaded` default, `-prof` refusal when unbuilt).
- [x] **§3 JVM-Specific Flags:** `-fjvm-target=25` (rejects `< 25`), `-fjvm-verify`, `-fjvm-cp <path>`, `-fjvm-main=<Class>`, and `-optjvm <arg>` launcher forwarding (`GHC_JVM_EXTRA_JAVA_OPTS` + `META-INF/ghcjvm/jvm-opts.txt`).
- [x] **§4 Compiler Daemon Mode (`--daemon` / `-fdaemon`):** Single-binary `jvm-unknown-java25-ghc --daemon` / `-fdaemon` / `--stop-daemon` with Unix domain socket lock (`$XDG_RUNTIME_DIR/ghc-jvm-<uid>/` or `$TMPDIR/ghc-jvm-<uid>/`, mode `0700`, `flock(LOCK_EX | LOCK_NB)`), 300s idle timeout (`GHC_DAEMON_IDLE_SECS`), per-request `cwd`/`argv`/`env`/`stdin` isolation, and `ghcd` compatibility alias in [`PureCompilerDaemon.hs`](native-hs/classfile-writer/PureCompilerDaemon.hs) with 63 tests in [`tests/e2e/test_unified_driver_daemon.py`](tests/e2e/test_unified_driver_daemon.py).
- [ ] **§2 Cabal `jvm-sources` Field:** Support library `.class` and `.java` entries via `jvm-sources` in Cabal package descriptions.

This GHC is built with cabal-install. Hadrian is a legacy build system and is not a work item. Do not express a task here as a Hadrian flag or a Hadrian target.
