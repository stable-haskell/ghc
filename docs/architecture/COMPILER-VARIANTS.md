# Canonical Compiler & Target Variant Naming

This document is the normative naming contract for compiler and runtime variants
across all dashboards, benchmark suites, testsuite matrices, flagship builds,
reports, and automation scripts in `jvm-ghc`.

The machine-readable registry lives in [`scripts/compiler_variants.py`](../../scripts/compiler_variants.py).
All scripts and dashboards should import variant keys, display labels, and hover
descriptions from that module rather than hardcoding ad-hoc strings.

## Source Trees & Cross-Compiler Principle

There are three distinct compiler source trees (all on the `9.14` series):
- **`stock`** — unmodified upstream `ghc-9.14`
- **`stock-stable-ghc`** — `stable-haskell/ghc` (`stable-ghc-9.14` branch)
- **`stable-ghc-ng-9.14`** (*next generation*, shortened to `ghc-ng` in variant keys) — our current latest source in this repository

All compiler variants below are in principle **cross-compilers** (`host -> target`).
Even when `host == target` (for example `aarch64-darwin -> aarch64-darwin`), the
variant key identifies **which source tree, host runtime, and output backend**
(`-ncg`, `-llvm`, `-jar`) is being exercised.

## Canonical Variants

| Variant Key | Display Label | Source Tree | Host Runtime | Output Backend |
|---|---|---|---|---|
| `stock` | Stock GHC 9.14 | `stock` (unmodified upstream `ghc-9.14`) | Native (`aarch64-darwin` / `x86_64-linux`) | Native (`-fasm` NCG) |
| `stock-stable-ghc` | Stock Stable GHC | `stock-stable-ghc` (`stable-haskell/ghc` `stable-ghc-9.14`) | Native (`aarch64-darwin` / `x86_64-linux`) | Native (`-fasm` NCG) |
| `ghc-ng-ncg` | `ghc-ng` (NCG) | `stable-ghc-ng-9.14` (next generation) | Native (`aarch64-darwin`) | Native (`-fasm` NCG) |
| `ghc-ng-llvm` | `ghc-ng` (LLVM) | `stable-ghc-ng-9.14` (next generation) | Native (`aarch64-darwin`) | Native (LLVM) |
| `temurin-jar` | Temurin (`.jar`) | `stable-ghc-ng-9.14` (next generation) | Eclipse Temurin 25 | JVM bytecode (`.jar`) |
| `temurin-ncg` | Temurin (NCG) | `stable-ghc-ng-9.14` (next generation) | Eclipse Temurin 25 | Native (`-fasm` NCG) |
| `temurin-llvm` | Temurin (LLVM) | `stable-ghc-ng-9.14` (next generation) | Eclipse Temurin 25 | Native (LLVM) |
| `graal-jar` | GraalVM (`.jar`) | `stable-ghc-ng-9.14` (next generation) | GraalVM 25 | JVM bytecode (`.jar`) on GraalVM |
| `ghc-ng-wasmgc` | `ghc-ng` (WasmGC) | `stable-ghc-ng-9.14` (next generation) | Native (`aarch64-darwin`) | WasmGC bytecode (`.wasm`) via MSTG 3.0 (Wasmtime 47) |
| `ghc-ng-clr` | `ghc-ng` (CLR .NET 10) | `stable-ghc-ng-9.14` (next generation) | Native (`aarch64-darwin`) | CLR IL assembly (`.dll` / .NET 10) via MSTG 3.0 |

## Usage Rules

1. **Never conflate `stock`, `stock-stable-ghc`, and `ghc-ng`.**
   - `stock` is strictly unmodified upstream `ghc-9.14`.
   - `stock-stable-ghc` is strictly the `stable-haskell/ghc` `stable-ghc-9.14` branch.
   - `ghc-ng` (*next generation*) is our current latest repository source.
2. **Always name the output backend explicitly (`-ncg`, `-llvm`, `-jar`).**
   - Do not use ambiguous `temurin-native` or bare `graal`: distinguish `temurin-jar`, `temurin-ncg`, `temurin-llvm`, and `graal-jar` (with `graal-ncg` / `graal-llvm` reserved if GraalVM-hosted native codegen is added later).
3. **Compatibility tuples still apply (`INV-COMP-003`).**
   - Recording a variant key does not replace recording the exact GHC source
     profile, JSTG/MSTG ABI, RTS ABI, JVM version, host/target triple, and
     pure/native profile in machine-readable receipts.
