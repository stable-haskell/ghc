# Goal 0036 — Drop-In Stock Toolchain UX (`ghc`, `cabal-install`, `hls`)

- **Status:** active
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** 0034, 0035
- **Phase:** zero-Python drop-in CLI/LSP compatibility for `ghc`, `cabal-install`, and `haskell-language-server`

## Context

Under the hood, `jvm-ghc` uses a fundamentally different compiler architecture than stock GHC: persistent single-engine daemon (`ghcd --lsp / --dap / --mcp`), content-addressed `.pkg-cas` unit archives, zero-`/tmp` in-memory compilation, `PureTH` hermetic Template Haskell, and JVM / multi-backend code generation.

From a Haskell developer's and editor's perspective, however, adopting the toolchain must require **zero workflow or editor reconfiguration**. Standard Haskell tooling — `ghc`, `ghc-pkg`, `cabal` (`cabal-install`), `haskell-language-server-wrapper`, `haskell-language-server`, and `hls` — must present stock-compatible CLI surfaces, exit codes, version probes, and stdio LSP framing so VS Code (`vscode-haskell`), Neovim (`nvim-lspconfig` `hls`), Emacs (`lsp-haskell`), Zed, Helix, and CI scripts treat them as direct drop-in replacements.

Per `INV-COMP-006`, all shipped wrappers and binaries in this drop-in surface must have **zero runtime dependency on Python**.

## Objective

Deliver and qualify a cohesive, zero-Python drop-in toolchain surface installed in a single prefix (`$PREFIX/bin/`):

1. **Drop-In `hls` / `haskell-language-server-wrapper` / `haskell-language-server` (Backed by `ghcd --lsp`):**
   - Self-locating zero-Python shims (`haskell-language-server-wrapper`, `haskell-language-server`, `hls`) translating stock HLS CLI probes (`--lsp`, `--version`, `--numeric-version`, `--project-ghc-version`, `--probe-tools`, `--cwd <dir>`, `-l`/`--logfile`, `-d`/`--debug`, `--test`) directly into `ghcd --lsp` over stdio without polluting `stdout` JSON-RPC framing.
   - Live LSP `initialize` $\rightarrow$ `didOpen` $\rightarrow$ `diagnostics` / `hover` $\rightarrow$ `shutdown` roundtrip verified with `python3` shadowed by a failing shim on `PATH`.
2. **Drop-In `ghc` / `ghc-pkg` Client Surface (Backed by `ghcd` + `.pkg-cas`):**
   - Stock-compatible `--numeric-version`, `--info`, `--print-libdir`, `--make`, `-c`, `-o`, `-O0`/`-O1`/`-O2`, `-prof`/`-xc`, `-package-db`, and `ghc-pkg` queries routed seamlessly to `ghcd` and `.pkg-cas` unit archives.
3. **Drop-In `cabal` (`cabal-install`) Experience:**
   - Standard `cabal build`, `cabal test`, `cabal run`, and `cabal repl` invocations against `--with-compiler=$PREFIX/bin/ghc` (and bundled `cabal` wrapper/config) working seamlessly against our `ghc`/`ghc-pkg`/`.pkg-cas` stack.

## Acceptance Criteria

- **Zero Python (`INV-COMP-006`):** Representative `ghc`, `ghc-pkg`, `cabal`, and `haskell-language-server-wrapper` / `hls` invocations succeed with failing `python`/`python3` shims on `PATH`.
- **Editor-Probe Parity:** `--numeric-version` (`^\d+\.\d+\.\d+\.\d+$`), `--project-ghc-version` (`^9\.14\.\d+$`), `--probe-tools`, and `--cwd <dir> --lsp` match stock editor expectations and pass live JSON-RPC LSP roundtrips.
- **Mandatory Triad (`INV-QUAL-007`):** Every wrapper and CLI adapter ships with `+` (valid stock-flag & live-LSP), `-` (unknown flags, missing `--cwd`, missing `ghcd` fail closed on `stderr` with non-zero exit and zero `stdout` corruption), and regression tests (symlink invocation parity across `haskell-language-server-wrapper`, `haskell-language-server`, and `hls`).
