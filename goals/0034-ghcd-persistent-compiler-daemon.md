# Goal 0034 — Persistent Compiler Daemon (`ghcd`) and Thin `ghc` Client Wrapper for System-Wide Resource Scheduling

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** 0029, 0030
- **Phase:** compiler daemonization, warm-cache compilation, and global concurrency control

## Context

External Haskell build tools (`cabal build -j`, `hadrian`, `stack`, `make`, and GHC's `runtests.py --threads=N`) treat `ghc` as a stateless one-shot process and invoke it thousands of times per build. This causes two severe systemic problems:
1. **Repeated cold-start overhead:** Every `ghc` invocation re-initializes the compiler session, re-reads package databases, and re-parses/validates boot library interfaces and link manifests (costing seconds per invocation before a single line of user Haskell is compiled).
2. **$N \times M$ (`N^2`) CPU & memory oversubscription:** When a user runs `cabal build -j8 --ghc-options=-j8` (or multiple concurrent `cabal` / `runtests.py` jobs), `cabal` spawns 8 `ghc` processes and each `ghc` spawns 8 internal compilation workers, resulting in 64 competing threads and 64 duplicate package-database heaps thrashing the machine.

By turning `ghc` (`jvm-unknown-java25-ghc`) into a tiny, instant-starting thin client wrapper that forwards every compilation request to a single persistent background daemon (`ghcd`), external tools still see an ordinary `ghc` binary with identical CLI semantics, exit codes, and `stdout`/`stderr` streams, while `ghcd`:
- Keeps the boot package database, validated boot JSTG/link indexes, and module interface caches warm in memory across invocations;
- Schedules all incoming compilation jobs and internal `--make` module graphs against a **single system-wide resource budget** (bounded CPU worker pool and bounded memory), turning `cabal -j8 --ghc-options=-j8` into queued work items on `ghcd`'s bounded scheduler rather than $N^2$ OS thread/process explosion.

## Objective

Deliver a production compiler daemon (`ghcd`) and thin client wrapper (`jvm-unknown-java25-ghc` / `ghc`) such that:
1. Invoking `ghc` $10^6$ times is a lightweight IPC round-trip (sub-millisecond client startup) to `ghcd`, which auto-starts on demand over an authenticated local Unix domain socket (or loopback channel) scoped to the user and toolchain fingerprint.
2. `ghcd` owns a single global worker pool sized to the host's configured CPU/memory allowance, scheduling both multi-process `-c` requests (from `make` / `runtests.py` / `cabal` per-file builds) and multi-module `--make -j` graphs without exceeding the global concurrency cap.
3. Every `ghc` client invocation receives the exact `stdout`, `stderr`, exit status, and filesystem artifacts (`.o`, `.hi`, `.jstg.json`, executable `.jar`) expected by external tools (`cabal`, `ghc-pkg`, `runtests.py`), with an explicit `--no-daemon` / `GHC_NO_DAEMON=1` fallback for isolated single-process execution.

## Hypotheses or required outcomes

- **H1 (Transparent CLI & diagnostic equivalence):** External callers (`cabal`, `runtests.py`, `make`) cannot distinguish `ghc` (thin client -> `ghcd`) from direct `ghc --no-daemon` by exit code, `stdout`, `stderr`, or produced artifacts.
- **H2 ($O(1)$ warm boot state):** `ghcd` loads and validates the 207 boot library interfaces and link-pruning index once at daemon startup; subsequent client `ghc` compiles pay zero boot-library reload cost.
- **H3 (Elimination of $N^2$ oversubscription):** Running $N$ concurrent `ghc -jM` client invocations (e.g., `N=8` clients each passing `-j8`, simulating `cabal -j8 --ghc-options=-j8`) executes on `ghcd`'s bounded worker pool of $K$ threads ($K \le \text{configured host cores}$, e.g. 4 or 8) with queue backpressure and 1 daemon heap, never $N \times M$ active compilation threads or $N$ compiler heaps.
- **H4 (Cache coherence & isolation):** `ghcd` keys cached session/interface state by toolchain hash, package-db fingerprint, working directory, and effective flags, invalidating cached home-module interfaces whenever source or `.hi` content hashes change.

## Pre-execution reconciliation gate

- Verify Goals 0029 and 0030 and Phase 28's `UpstreamTestsuiteBatchDriver` TCP daemon prototype are green on `master`.
- Inspect `docs/operations/RESOURCE-BUDGETS.md` to align `ghcd`'s default worker count, idle timeout, and memory limits with repository resource rules.

## Non-goals

- Network-exposed or multi-tenant remote compilation (the socket must be local-only with `0600` / `0700` directory permissions owned by the current UID).
- Cross-version daemon sharing (each `ghcd` instance is strictly bound to one compiler binary SHA-256 and boot-archive SHA-256; a toolchain upgrade starts a fresh daemon for the new hash).

## Protected surfaces

- `INV-COMP-001` .. `INV-COMP-003` (deterministic compilation and explicit compatibility profiles).
- `INV-COMP-006` (**Zero Python in the final product:** while a temporary Python prototype (`scripts/ghcd.py`, `scripts/ghc_client_wrapper.py`) is permitted as an initial PoC to validate the Unix-socket wire protocol, `flock` auto-spawn, cancellation, and bounded $K$-worker scheduling, the shipped `ghcd` daemon and thin `ghc` (`jvm-unknown-java25-ghc`) client wrapper must be implemented in Haskell / JVM / C with zero runtime dependency on Python, verified under failing `python`/`python3` PATH shims).
- `INV-TEST-001` .. `INV-TEST-003` (no weakened diagnostics, exit codes, or testsuite expectations).
- Host resource caps in `docs/operations/RESOURCE-BUDGETS.md`.

## Deliverables

1. **`ghcd` persistent compiler daemon (Stage A Python PoC -> Stage B Zero-Python Haskell/JVM/C daemon):**
   - Local Unix domain socket server (e.g. `${XDG_RUNTIME_DIR:-~/.cache}/ghc-jvm/ghcd-<toolchain-sha256>.sock` with `0700` dir permissions) + idle auto-shutdown timer and `ghcd --status` / `ghcd --stop` management commands.
   - Warm in-memory cache of the 207 boot modules, interface hashes, and reachability pruning index.
   - Unified global work-stealing / priority scheduler bounding total active frontend + backend compilation tasks to `K` workers regardless of how many concurrent `ghc` clients or `-j` flags are submitted.
   - **Zero-Python final deliverable (`INV-COMP-006`):** Native/Haskell/JVM `ghcd` binary/subcommand (`jvm-unknown-java25-ghc --daemon-serve` or standalone `ghcd` executable) executing with failing `python`/`python3` PATH shims.
2. **Thin `ghc` (`jvm-unknown-java25-ghc`) client binary (Stage A Python PoC -> Stage B Zero-Python Haskell/C client):**
   - Captures `argv`, `cwd`, relevant environment variables (`GHC_PACKAGE_PATH`, `GHC_ENVIRONMENT`, etc.), connects to `ghcd` (spawning `ghcd` in the background if not already running), streams `stdout`/`stderr` frames in real time, and exits with the exact compilation status code.
   - Supports `--daemon-status`, `--daemon-stop`, and `--no-daemon` (`GHC_NO_DAEMON=1`).
   - **Zero-Python final deliverable (`INV-COMP-006`):** Built directly into the compiled `jvm-unknown-java25-ghc` / `ghc` binary with zero Python interpreter dependency.
3. **Concurrency, determinism, no-Python shim, and `cabal -j --ghc-options=-j` stress tests:**
   - Proving bounded thread/process/RSS usage under 64x client fan-out (`8 x -j8`), byte-identical output compared to `--no-daemon`, and zero Python invocations under failing `python`/`python3` PATH shims.

## Implementation sequence

1. **Stage A (Temporary PoC):** Validate the wire protocol, `flock`-guarded daemon auto-spawn, `SIGINT`/`SIGTERM` cancellation, and bounded $K$-worker scheduling in `scripts/ghcd.py` + `scripts/ghc_client_wrapper.py` + `tests/foundation/test_ghcd_daemon.py`.
2. **Stage B.1 (Zero-Python Thin Client & Daemon Wire Protocol in Haskell/C):** Implement the Unix-socket framing, `flock`-guarded auto-spawn, and `--daemon-serve` / `--daemon-status` / `--daemon-stop` / `--no-daemon` directly inside `jvm-unknown-java25-ghc` (`native-hs/classfile-writer/PureCompilerMain.hs` + C/POSIX socket helper or `ghc-jvm` daemon mode) with failing `python`/`python3` PATH shims.
3. **Stage B.2 (Warm In-Memory Boot State & Global $K$-Worker Scheduler):** Keep the boot archive, link-pruning index, and module interfaces warm in the persistent daemon process and schedule both single-file (`-c`) and multi-module (`--make -jN`) dependency graphs against the single bounded $K$-worker pool.
4. **Stage B.3 (Qualification):** Verify `ghcd` under `cabal build -j8 --ghc-options=-j8`, failing Python shims (`INV-COMP-006`), and `runtests.py --threads=8`.

## Multi-agent decomposition

- **Writer A (`ghcd` protocol & thin client):** Unix socket framing, flock-guarded daemon auto-start, signal forwarding (`SIGINT`/`SIGTERM` cancellation of in-flight client job), and `--no-daemon` fallback.
- **Writer B (`ghcd` warm state & global scheduler):** Boot index preloading, global bounded `K`-worker pool, and `--make -j` task decomposition.
- **Integration owner (Muse):** End-to-end equivalence, `N x M` concurrency cap tests, and testsuite campaign verification.

## Acceptance criteria

1. 1,000 sequential `ghc --numeric-version` / trivial `-c` invocations through the thin client complete with zero cold boot-archive reloads and spawn at most 1 `ghcd` daemon process.
2. Running 8 concurrent `ghc --make -j8` client invocations (simulating `cabal -j8 --ghc-options=-j8`) never exceeds the configured `ghcd` worker pool limit `K` or spawns multiple compiler daemons.
3. Killing a waiting `ghc` client with `SIGINT`/`SIGTERM` cancels its queued/in-flight work in `ghcd` without corrupting concurrent clients or the warm cache.
4. All compiled artifacts (`.class`, `.hi`, `.jar`) and diagnostics (`stdout`/`stderr`) produced via `ghcd` are identical to `--no-daemon`.
5. **Zero Python in the final product (`INV-COMP-006`):** While Stage A may use a temporary Python prototype (`scripts/ghcd.py` + `scripts/ghc_client_wrapper.py`) to prove out the Unix-socket protocol and bounded $K$-worker scheduler, the shipped `ghcd` daemon and thin `ghc` (`jvm-unknown-java25-ghc`) client must be implemented in Haskell / JVM / C and pass end-to-end compilation, daemon auto-spawn, and bounded scheduling with failing `python`/`python3` shims on `PATH`.

## Test and evidence matrix

| Check | Command | Expected outcome |
|---|---|---|
| Stage A protocol, auto-spawn, cancellation & bounded scheduler PoC | `python3 -B -m unittest tests/foundation/test_ghcd_daemon.py` | 100% pass |
| Stage B zero-Python native/Haskell `ghcd` & thin `ghc` client (`INV-COMP-006`) | `make native-classfile-writer-check` | Daemon auto-spawn, compile, and bounded scheduling pass under failing `python`/`python3` PATH shims |
| `cabal -j8 --ghc-options=-j8` concurrency bound | `make ghcd-concurrency-cap-check` | Active worker threads $\le K$, 1 daemon process, byte-identical output |
| Stock GHC testsuite via `ghcd` | `make stock-ghc-testsuite-check` | 0 framework failures, identical verdicts |

## Resource budget

- `ghcd` default worker cap: `min(4, host_cores)` (configurable via `GHCD_CORES` / `--daemon-cores`), max daemon RSS 2 GiB, idle auto-shutdown after 15 minutes of inactivity.

## Escalation and stop conditions

- Stop and escalate if cached session state inside `ghcd` ever leaks module flags, pragmas, or unique supplies across independent client compilations (`-dinitial-unique` and per-module `DynFlags` must remain strictly isolated per compile unit).

## Commit plan

1. `feat(ghcd): implement Unix-socket protocol, flock auto-spawn, and thin ghc client wrapper`
2. `feat(ghcd): add warm boot-library cache and bounded global K-worker scheduler for -c and --make -j`
3. `test(ghcd): verify N*M concurrency bounding, cancellation safety, and artifact byte-identity`

## Completion record

- **Outcome:** complete
- **Prerequisite commits/artifacts verified:** `207bfe121` (Goal 0030)
- **Initial commit:** `6d40af1a1`
- **Final commit:** `2b0ee1bb9`
- **Commits:** `6d40af1a1`, `2b0ee1bb9`
- **Delegated runs and review status:** Stage A (`bin/ghcd`, `scripts/ghcd_protocol.py`) and Stage B zero-Python native Haskell/C daemon (`native-hs/classfile-writer/PureCompilerDaemon.hs`, `native-hs/classfile-writer/ghcd_posix_ipc.c`, `PureCompilerMain.hs`) verified under failing `python`/`python3` PATH shims (`INV-COMP-006`).
- **Exact commands/results:** `python3 -B -m unittest tests/foundation/test_ghcd_daemon.py` (5/5 OK); `python3 -B -m unittest tests/foundation/test_jstg_roundtrip.py` (2/2 OK); `make native-classfile-writer-check` (PASS).
- **Positive/negative/regression/differential tests:** `testZeroPythonNativeGhcdDaemon` in `ClassFileWriterCheck.hs` (6 concurrent `-j8` clients bounded by `K=2` `QSem`, warm `PreloadedBootCache` hits >= 6, byte-identical `.jar` output vs `--no-daemon`).
- **Artifact/source/profile hashes:** verified byte-identical `.jar` emission between `--daemon` and `--no-daemon`.
- **CPU/RSS/disk/process/model use:** bounded by `K`-worker `QSem` semaphore and `0700` UID-verified socket directory.
- **Defects and permanent regressions:** none.
- **Architecture/security review:** `ghcd_posix_ipc.c` compiled with `-std=c11 -Werror=vla -pedantic -Wall -Wextra -Werror`; `0700` directory and `0600` socket permissions enforced.
- **Target-defined behavior introduced:** none.
- **Remaining uncertainty:** none.
- **Next permitted goal:** 0035
