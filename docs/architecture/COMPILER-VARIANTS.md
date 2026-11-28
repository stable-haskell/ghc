# Canonical Compiler & Target Variant Naming

This document is the normative naming contract for compiler and runtime variants
across all dashboards, benchmark suites, testsuite matrices, flagship builds,
reports, and automation scripts in `jvm-ghc`.

The machine-readable registry lives in [`scripts/compiler_variants.py`](../../scripts/compiler_variants.py).
All scripts and dashboards should import variant keys, display labels, and hover
descriptions from that module rather than hardcoding ad-hoc strings.

## Cross-Compiler Principle

All compiler variants below are in principle **cross-compilers** (`host -> target`).
Even when `host == target` (for example `aarch64-darwin -> aarch64-darwin`), the
variant key identifies **which compiler source tree, host runtime, and target
artifact class** is being exercised.

## Canonical Variants

| Variant Key | Display Label | Source Tree | Host Runtime | Target Output |
|---|---|---|---|---|
| `stock` | Stock GHC 9.14 | Unmodified upstream `ghc-9.14` | Native (`aarch64-darwin` / `x86_64-linux`) | Native binary (baseline oracle) |
| `stock-stable-ghc` | Stock Stable GHC | `stable-haskell/ghc` (`stable-ghc-9.14` branch) | Native (`aarch64-darwin` / `x86_64-linux`) | Native binary |
| `native` | Native (current) | Our current `jvm-ghc` latest source | Native (`aarch64-darwin [-> aarch64-darwin]`) | Native binary |
| `temurin-jar` | Temurin (`.jar`) | Our current `jvm-ghc` latest source | Eclipse Temurin 25 JVM | JVM bytecode (`.jar`) |
| `temurin-native` | Temurin (native) | Our current `jvm-ghc` latest source | Eclipse Temurin 25 JVM | Native code (LLVM / native backend) |
| `graal` | GraalVM | Our current `jvm-ghc` latest source | GraalVM 25 | JVM bytecode on Graal JIT / Graal native-image |

## Usage Rules

1. **Never conflate `stock`, `stock-stable-ghc`, and `native`.**
   - `stock` is strictly unmodified upstream `ghc-9.14`.
   - `stock-stable-ghc` is strictly the `stable-haskell/ghc` `stable-ghc-9.14` branch.
   - `native` is our current latest repository source compiled as a native compiler (`aarch64-darwin [-> aarch64-darwin]`).
2. **Distinguish Temurin output targets explicitly.**
   - Use `temurin-jar` when the Temurin-hosted compiler emits `.jar` JVM bytecode.
   - Use `temurin-native` when the Temurin-hosted compiler emits native machine code.
3. **Compatibility tuples still apply (`INV-COMP-003`).**
   - Recording a variant key does not replace recording the exact GHC source
     profile, JSTG/MSTG ABI, RTS ABI, JVM version, host/target triple, and
     pure/native profile in machine-readable receipts.
