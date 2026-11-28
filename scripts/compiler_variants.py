#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Canonical compiler and target variant registry.

Single source of truth for compiler/runtime variant keys, display labels, and
hover descriptions used across dashboards, testsuite matrices, flagship builds,
and benchmark runners. See ``docs/architecture/COMPILER-VARIANTS.md``.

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
    target_output: str
    description: str


COMPILER_VARIANTS: tuple[CompilerVariant, ...] = (
    CompilerVariant(
        key="stock",
        label="Stock GHC 9.14",
        short_label="Stock",
        source_tree="unmodified upstream ghc-9.14",
        host_runtime="native",
        target_output="native binary",
        description=(
            "Unmodified upstream ghc-9.14 baseline compiler "
            "(cross-capable; default host -> host native binary)."
        ),
    ),
    CompilerVariant(
        key="stock-stable-ghc",
        label="Stock Stable GHC",
        short_label="Stable GHC",
        source_tree="stable-haskell/ghc (stable-ghc-9.14 branch)",
        host_runtime="native",
        target_output="native binary",
        description=(
            "stable-haskell/ghc stable-ghc-9.14 branch built as a native compiler "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="native",
        label="Native (current)",
        short_label="Native",
        source_tree="current latest jvm-ghc source",
        host_runtime="native (aarch64-darwin)",
        target_output="native binary (aarch64-darwin)",
        description=(
            "Our current latest source built as a native "
            "(aarch64-darwin [-> aarch64-darwin]) compiler (cross-capable)."
        ),
    ),
    CompilerVariant(
        key="temurin-jar",
        label="Temurin (.jar)",
        short_label="Temurin .jar",
        source_tree="current latest jvm-ghc source",
        host_runtime="Eclipse Temurin 25",
        target_output="JVM bytecode (.jar)",
        description=(
            "GHC-JVM running on Eclipse Temurin 25 producing JVM bytecode (.jar) "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="temurin-native",
        label="Temurin (native)",
        short_label="Temurin native",
        source_tree="current latest jvm-ghc source",
        host_runtime="Eclipse Temurin 25",
        target_output="native code",
        description=(
            "GHC-JVM running on Eclipse Temurin 25 producing native machine code "
            "(cross-capable)."
        ),
    ),
    CompilerVariant(
        key="graal",
        label="GraalVM",
        short_label="Graal",
        source_tree="current latest jvm-ghc source",
        host_runtime="GraalVM 25",
        target_output="JVM bytecode on Graal JIT / Graal native-image",
        description=(
            "GHC-JVM running on GraalVM 25 (cross-capable)."
        ),
    ),
)

VARIANT_ORDER: tuple[str, ...] = tuple(v.key for v in COMPILER_VARIANTS)
VARIANT_BY_KEY: dict[str, CompilerVariant] = {v.key: v for v in COMPILER_VARIANTS}


def variant_dicts() -> list[dict[str, str]]:
    """Return JSON-serializable variant metadata in canonical order."""
    return [asdict(v) for v in COMPILER_VARIANTS]
