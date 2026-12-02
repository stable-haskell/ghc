# Goal 0037: Upstream-GHC-Identical Single-Binary Build (`alpha.2`)

- **Status:** `planned` (`alpha.2`, post-`alpha.1` cutover)
- **Depends on:** `0033`, `0034`, `0036`
- **Primary Invariant:** `INV-COMP-007` (alongside `INV-COMP-006`, `INV-QUAL-001`, `INV-QUAL-002`, `INV-QUAL-004`, `INV-QUAL-007`)

## Objective

Eliminate the external pinned-GHC-frontend -> JSTG/MSTG-over-disk -> Java-compiler split and fold `ghcd` (`--daemon` / `--lsp` / `--dap` / `--mcp`) directly into `ghc`, so that `stable-ghc-ng-9.14` builds **identically to upstream GHC** via standard `./boot && ./configure && hadrian/build` and ships **one unified `ghc` binary**.

## Phases & Work Breakdown

1. **`unified:fold-ghcd-into-ghc` (Phase A):**
   - Wire `--daemon`, `--lsp`, `--dap`, and `--mcp` subcommands from `native-hs/ghcd` directly into the unified `ghc` driver executable (`GHC.Driver.*`).
   - Retain a thin compatibility symlink/alias for `ghcd` only if needed during transition; default installs expose a single `ghc` executable.
2. **`unified:haskell-jvm-backend` (Phase B1):**
   - Port the remaining JVM `.class`/`.jar` emitter, `MstgOpt` pipeline, and `BootArchive` linker from `jvm/compiler/src/` (Java) into Haskell under `GHC.Driver.Backend.JVM` (consistent with `cil-writer`, `wasmgc-writer`, `llvm-bitcode`, and native NCG already written in Haskell).
   - Verify 100% HotSpot bytecode verifier + `Loader.check` + `207/207` `boot-archive` + differential testsuite & NoFib parity against the retiring Java compiler.
3. **`unified:hadrian-upstream-build` (Phase B2):**
   - Integrate `GHC.Driver.Backend.{JVM,CLR,WasmGC,NCG,LLVM}` and the folded daemon/LSP/DAP/MCP modules cleanly into the upstream GHC `compiler/ghc.cabal` and Hadrian build graph so `./boot && ./configure && hadrian/build` produces the single unified `ghc` binary (and self-hosted `ghc-on-jvm.jar` compiles all targets in-process in one JVM).
   - Retire the external `jvm/compiler/` Java compiler split (only the target runtime `jvm/rts/` remains as a runtime library).

## Acceptance Criteria

- Clean `./boot && ./configure && hadrian/build` succeeds on a clean checkout with zero Python runtime dependency (`INV-COMP-006`).
- Single `ghc` binary supports `--backend=ncg|llvm|jvm|clr|wasmgc` and `--daemon|--lsp|--dap|--mcp` in-process with zero external JSTG-over-disk or Java-compiler subprocesses.
- Passes `207/207` `boot-archive` verification, `HotSpot` bytecode verifier + `Loader.check`, representative upstream GHC `testsuite/` differential parity, and `INV-QUAL-007` `+ / - / regression` triads.
