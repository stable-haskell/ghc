# SPDX-License-Identifier: Apache-2.0
"""Thin GHC invocation/probe adapter for testsuite work (probe surface only).

This module builds GHC-compatible command lines as plain argv lists and
labels capability reports; it never executes anything. There is no
``subprocess`` import here on purpose: no GHC run, no ``java`` run, no
heavy build. The existing ``scripts/testsuite_exec_route.py`` runner stays
independent oracle/execution tooling and is not imported.

Scope rules (fail closed):

- every caller-supplied flag is preserved verbatim and in order; a flag
  that cannot be represented exactly raises instead of being dropped;
- host capability observations are always labeled host-only and are never
  reported as JVM-target support (there is no host-to-target mapping
  helper here by design).
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Mapping, Sequence

#: GHC build-mode flag shared with the upstream testsuite recipe.
MAKE_FLAG = "--make"
#: GHC output-selection flag.
OUTPUT_FLAG = "-o"
#: Quiet diagnostics flag for probe invocations.
QUIET_FLAG = "-v0"


def check_argv(argv: Sequence[str]) -> list[str]:
    """Validate a probe argv list and return it as a fresh ``list``.

    Raises ``ValueError`` on an empty argv, a non-string entry, or an
    empty-string entry; ``TypeError`` propagates for non-sequence input
    via the length/iteration protocol.
    """
    items = list(argv)
    if not items:
        raise ValueError("refusing empty argv: nothing to invoke")
    for entry in items:
        if not isinstance(entry, str):
            raise ValueError(
                "refusing non-string argv entry: "
                f"{type(entry).__name__} (would mis-parse)"
            )
        if entry == "":
            raise ValueError("refusing empty-string argv entry: not a flag")
    return items


def compile_argv(
    compiler: str,
    source: str,
    output: str,
    extra_flags: Sequence[str] = (),
) -> list[str]:
    """Build ``<ghc> --make <source> -o <output> [extra...]`` as an argv list."""
    return check_argv([compiler, MAKE_FLAG, source, OUTPUT_FLAG, output, *extra_flags])


def version_argv(compiler: str) -> list[str]:
    """Build ``<ghc> --version`` (human-readable version probe)."""
    return check_argv([compiler, "--version"])


def numeric_version_argv(compiler: str) -> list[str]:
    """Build ``<ghc> --numeric-version`` (machine-readable version probe)."""
    return check_argv([compiler, "--numeric-version"])


def info_argv(compiler: str) -> list[str]:
    """Build ``<ghc> --info`` (compiler info-field probe)."""
    return check_argv([compiler, "--info"])


def print_field_argv(compiler: str, field: str) -> list[str]:
    """Build ``<ghc> --print-<field>`` for a GHC ``--print-`` query field."""
    if not isinstance(field, str) or field == "":
        raise ValueError("refusing empty --print- field: not a query")
    if field.startswith("-") or any(c.isspace() for c in field):
        raise ValueError(f"refusing malformed --print- field: {field!r}")
    return check_argv([compiler, f"--print-{field}"])


def package_list_argv(ghc_pkg: str, package: str) -> list[str]:
    """Build ``<ghc-pkg> list <package>`` (package-presence probe)."""
    return check_argv([ghc_pkg, "list", package])


def apply_test_flags(base_argv: Sequence[str], test_flags: Sequence[str]) -> list[str]:
    """Append per-test flags verbatim after a validated base argv.

    Every flag is preserved in order. An empty-string or non-string flag
    raises ``ValueError`` instead of being silently dropped or coerced;
    an empty ``test_flags`` sequence returns the base argv unchanged
    (boundary case, still a fresh list).
    """
    base = check_argv(base_argv)
    extra = list(test_flags)
    for flag in extra:
        if not isinstance(flag, str):
            raise ValueError(
                "refusing to silently drop non-string test flag: "
                f"{type(flag).__name__}"
            )
        if flag == "":
            raise ValueError("refusing to silently drop empty test flag")
    return base + extra


@dataclass(frozen=True)
class CapabilityReport:
    """Capability observation explicitly scoped to the host toolchain.

    ``scope`` is always the host-only marker: host observations are never
    JVM-target support claims. There is intentionally no constructor or
    helper that upgrades a host report to a target claim.
    """

    scope: str
    entries: tuple[tuple[str, str], ...]


HOST_ONLY_SCOPE = "host-only; not JVM-target support"


def mark_host_only(caps: Mapping[str, str]) -> CapabilityReport:
    """Label a host capability mapping as host-only (never target support)."""
    items = tuple((str(k), str(v)) for k, v in caps.items())
    return CapabilityReport(scope=HOST_ONLY_SCOPE, entries=items)
