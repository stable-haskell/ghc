#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Canonical compiler and target variant registry.

Single source of truth for compiler/runtime variant keys, display labels, and
hover descriptions used across dashboards, testsuite matrices, flagship builds,
and benchmark runners. See ``docs/architecture/COMPILER-VARIANTS.md``.

Source trees (9.14 series):
  - ``stock``: unmodified upstream ``ghc-9.14``
  - ``stock-stable-ghc``: ``stable-haskell/ghc`` ``stable-ghc-9.14`` branch
  - ``stable-ghc-ng-9.14``: next-generation compiler (our current latest source)

All variants are in principle cross-compilers (``host -> target``).
"""
from __future__ import annotations

from dataclasses import asdict, dataclass


@dataclass(frozen=True)
class CompilerVariant:
    key: str
    label: str
    short_label: str
    source_tree: str
    host_runtime: str
    backend: str
    target_output: str
    description: str


COMPILER_VARIANTS: tuple[CompilerVariant, ...] = (
    CompilerVariant(
        key="stock",
        label="Stock GHC 9.14",
        short_label="Stock",
        source_tree="stock (unmodified upstream ghc-9.14)",
        host_runtime="native",
        backend="ncg",
        target_output="native binary (-fasm NCG)",
        description=(
            "Unmodified upstream ghc-9.14 baseline compiler emitting native code "
            "via NCG (-fasm; cross-capable)."
        ),
    ),
    CompilerVariant(
        key="stock-stable-ghc",
        label="Stock Stable GHC",
        short_label="Stable GHC",
        source_tree="stock-stable-ghc (stable-haskell/ghc stable-ghc-9.14)",
        host_runtime="native",
        backend="ncg",
        target_output="native binary (-fasm NCG)",
        description=(
            "stable-haskell/ghc stable-ghc-9.14 branch built as a native compiler "
            "emitting native code via NCG (-fasm; cross-capable)."
        ),
    ),
    CompilerVariant(
        key="ghc-ng-ncg",
        label="ghc-ng (NCG)",
        short_label="ghc-ng NCG",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="native (aarch64-darwin)",
        backend="ncg",
        target_output="native binary (-fasm NCG)",
        description=(
            "ghc-ng (next generation) built as a native "
            "(aarch64-darwin [-> aarch64-darwin]) compiler emitting native code "
            "via NCG (-fasm; cross-capable)."
        ),
    ),
    CompilerVariant(
        key="ghc-ng-llvm",
        label="ghc-ng (LLVM)",
        short_label="ghc-ng LLVM",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="native (aarch64-darwin)",
        backend="llvm",
        target_output="native binary (LLVM)",
        description=(
            "ghc-ng (next generation) built as a native "
            "(aarch64-darwin [-> aarch64-darwin]) compiler emitting native code "
            "via LLVM (cross-capable)."
        ),
    ),
    CompilerVariant(
        key="temurin-jar",
        label="Temurin (.jar)",
        short_label="Temurin .jar",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="Eclipse Temurin 25",
        backend="jar",
        target_output="JVM bytecode (.jar)",
        description=(
            "ghc-ng running on Eclipse Temurin 25 producing JVM bytecode (.jar) "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="temurin-ncg",
        label="Temurin (NCG)",
        short_label="Temurin NCG",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="Eclipse Temurin 25",
        backend="ncg",
        target_output="native binary (-fasm NCG)",
        description=(
            "ghc-ng running on Eclipse Temurin 25 producing native code via NCG "
            "(-fasm; cross-capable)."
        ),
    ),
    CompilerVariant(
        key="temurin-llvm",
        label="Temurin (LLVM)",
        short_label="Temurin LLVM",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="Eclipse Temurin 25",
        backend="llvm",
        target_output="native binary (LLVM)",
        description=(
            "ghc-ng running on Eclipse Temurin 25 producing native code via LLVM "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="graal-jar",
        label="GraalVM (.jar)",
        short_label="Graal .jar",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="GraalVM 25",
        backend="jar",
        target_output="JVM bytecode (.jar) on GraalVM",
        description=(
            "ghc-ng running on GraalVM 25 producing JVM bytecode (.jar) "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="ghc-ng-wasmgc",
        label="ghc-ng (WasmGC)",
        short_label="WasmGC",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="native (aarch64-darwin)",
        backend="wasmgc",
        target_output="WasmGC bytecode (.wasm)",
        description=(
            "ghc-ng (next generation) emitting WasmGC bytecode (.wasm) "
            "via MSTG 3.0 -> WasmGC (Wasmtime 47; cross-capable)."
        ),
    ),
    CompilerVariant(
        key="ghc-ng-clr",
        label="ghc-ng (CLR .NET 10)",
        short_label="CLR .NET 10",
        source_tree="stable-ghc-ng-9.14 (next generation)",
        host_runtime="native (aarch64-darwin)",
        backend="clr",
        target_output="CLR IL assembly (.dll / .NET 10)",
        description=(
            "ghc-ng (next generation) emitting .NET 10 CLR IL assemblies "
            "via MSTG 3.0 -> CLR (cross-capable)."
        ),
    ),
)

VARIANT_ORDER: tuple[str, ...] = tuple(v.key for v in COMPILER_VARIANTS)
VARIANT_BY_KEY: dict[str, CompilerVariant] = {v.key: v for v in COMPILER_VARIANTS}


def variant_dicts() -> list[dict[str, str]]:
    """Return JSON-serializable variant metadata in canonical order."""
    return [asdict(v) for v in COMPILER_VARIANTS]
