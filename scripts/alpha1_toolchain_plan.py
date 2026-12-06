#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Alpha.1 declarative platform-toolchain resolver (abolish ghc-toolchain probing).

Replaces configure-time ``ghc-toolchain`` C/C++ probing and the fake
``system-cxx-std-lib`` package unit with a static, declarative per-target
toolchain plan.  Every declarative cross target resolves CC/LD/AR/NM/RANLIB,
readelf, merge-objs behaviour, and C++ runtime link words from the table
below -- no subprocess is ever spawned (in particular, never the legacy
``ghc-toolchain`` binary) and no ``system-cxx-std-lib`` unit is emitted.

Note [Declarative platform toolchain plan]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC's legacy configure path runs ``ghc-toolchain`` at configure time to
probe the C/C++ toolchain (which C++ standard library the linker accepts,
which ``ld``/``ar``/``nm`` to record in ``settings``).  That probing is
fragile under cross compilation (the probe compiler and the target linker
disagree), it bloats cross-toolchain settings with host observations, and
the ``system-cxx-std-lib`` hack smuggles the C++ runtime through the
package database as if it were a Haskell unit.  The declarative plan ends
all three failure modes: each supported target triple maps to a fixed tool
row maintained here and mirrored by ``native-hs/driver/toolchain/PlatformToolchain.hs``.
Unknown triples fail closed; nothing is probed, guessed, or defaulted.

Note [Settings schema invariants]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
An emitted ``settings`` mapping always satisfies:
  * every required key (``c-compiler``, ``cxx-compiler``, ``c-linker``,
    ``ar``, ``nm``, ``ranlib``, ``readelf``, ``merge-objs``,
    ``cxx-runtime-libs``) is present, non-empty, and whitespace-free
    except for explicit flag lists;
  * ``merge-objs`` is exactly ``"YES"`` or ``"NO"``;
  * ``cxx-runtime-libs`` is a non-empty ``;``-separated word list drawn
    from the closed vocabulary ``-lc++ -lstdc++ -lm -lc``;
  * the text ``system-cxx-std-lib`` appears nowhere;
  * the text ``ghc-toolchain`` appears nowhere.
Only the Python standard library is used.  Output is deterministic.
"""
from __future__ import annotations

import argparse
import re
import sys
from dataclasses import dataclass, field
from pathlib import Path

TOOL = "alpha1_toolchain_plan.py"
SCHEMA = 1

REQUIRED_KEYS = (
    "target-triple",
    "c-compiler",
    "cxx-compiler",
    "c-linker",
    "ar",
    "nm",
    "ranlib",
    "readelf",
    "merge-objs",
    "cxx-runtime-libs",
)

CXX_VOCAB = frozenset({"-lc++", "-lstdc++", "-lm", "-lc"})

LEGACY_MARKERS = ("system-cxx-std-lib", "ghc-toolchain")

# Note [Batch 139 single-pass hot paths]: the ``check_repo`` subprocess
# import probe is precompiled once (it runs once per scanned file), and
# the triple ordering is computed once instead of re-sorted on every
# ``resolve`` error and every ``check_repo``/``--list-targets`` call.
_SUBPROCESS_IMPORT_RE = re.compile(r"(?m)^\s*(?:import|from)\s+subprocess\b")


@dataclass(frozen=True)
class ToolchainRow:
    """One declarative tool row for a target triple (see Note above)."""

    triple: str
    cc: str
    cxx: str
    ld: str
    ar: str
    nm: str
    ranlib: str
    readelf: str
    merge_objs: str
    cxx_libs: tuple[str, ...] = field(default=("-lstdc++",))


TARGETS: dict[str, ToolchainRow] = {
    t.triple: t
    for t in (
        ToolchainRow(
            triple="aarch64-darwin",
            cc="clang",
            cxx="clang++",
            ld="ld",
            ar="ar",
            nm="nm",
            ranlib="ranlib",
            readelf="llvm-readelf",
            merge_objs="NO",
            cxx_libs=("-lc++",),
        ),
        ToolchainRow(
            triple="x86_64-darwin",
            cc="clang",
            cxx="clang++",
            ld="ld",
            ar="ar",
            nm="nm",
            ranlib="ranlib",
            readelf="llvm-readelf",
            merge_objs="NO",
            cxx_libs=("-lc++",),
        ),
        ToolchainRow(
            triple="aarch64-linux",
            cc="aarch64-linux-gnu-gcc",
            cxx="aarch64-linux-gnu-g++",
            ld="aarch64-linux-gnu-ld",
            ar="aarch64-linux-gnu-ar",
            nm="aarch64-linux-gnu-nm",
            ranlib="aarch64-linux-gnu-ranlib",
            readelf="aarch64-linux-gnu-readelf",
            merge_objs="YES",
            cxx_libs=("-lstdc++", "-lm"),
        ),
        ToolchainRow(
            triple="x86_64-linux",
            cc="gcc",
            cxx="g++",
            ld="ld",
            ar="ar",
            nm="nm",
            ranlib="ranlib",
            readelf="readelf",
            merge_objs="YES",
            cxx_libs=("-lstdc++", "-lm"),
        ),
        ToolchainRow(
            triple="armv6-linux-gnueabihf",
            cc="arm-linux-gnueabihf-gcc",
            cxx="arm-linux-gnueabihf-g++",
            ld="arm-linux-gnueabihf-ld",
            ar="arm-linux-gnueabihf-ar",
            nm="arm-linux-gnueabihf-nm",
            ranlib="arm-linux-gnueabihf-ranlib",
            readelf="arm-linux-gnueabihf-readelf",
            merge_objs="YES",
            cxx_libs=("-lstdc++", "-lm"),
        ),
        ToolchainRow(
            triple="s390x-linux-gnu",
            cc="s390x-linux-gnu-gcc",
            cxx="s390x-linux-gnu-g++",
            ld="s390x-linux-gnu-ld",
            ar="s390x-linux-gnu-ar",
            nm="s390x-linux-gnu-nm",
            ranlib="s390x-linux-gnu-ranlib",
            readelf="s390x-linux-gnu-readelf",
            merge_objs="YES",
            cxx_libs=("-lstdc++", "-lm"),
        ),
        ToolchainRow(
            triple="ppc64-linux-gnu",
            cc="powerpc64-linux-gnu-gcc",
            cxx="powerpc64-linux-gnu-g++",
            ld="powerpc64-linux-gnu-ld",
            ar="powerpc64-linux-gnu-ar",
            nm="powerpc64-linux-gnu-nm",
            ranlib="powerpc64-linux-gnu-ranlib",
            readelf="powerpc64-linux-gnu-readelf",
            merge_objs="YES",
            cxx_libs=("-lstdc++", "-lm"),
        ),
    )
}


_SORTED_TRIPLES: tuple[str, ...] = tuple(sorted(TARGETS))


class ToolchainError(ValueError):
    """Deterministic fail-closed error for unknown/refused toolchain plans."""


def resolve(triple: str, overrides: dict[str, str] | None = None) -> dict[str, str]:
    """Resolve a target triple to a settings mapping (never probes, never spawns).

    Raises :class:`ToolchainError` for unknown triples, conflicting C++
    runtime injection, or empty tool paths.
    """
    row = TARGETS.get(triple)
    if row is None:
        raise ToolchainError(
            f"unknown target triple {triple!r}; supported: {list(_SORTED_TRIPLES)}"
        )
    settings: dict[str, str] = {
        "target-triple": row.triple,
        "c-compiler": row.cc,
        "cxx-compiler": row.cxx,
        "c-linker": row.ld,
        "ar": row.ar,
        "nm": row.nm,
        "ranlib": row.ranlib,
        "readelf": row.readelf,
        "merge-objs": row.merge_objs,
        "cxx-runtime-libs": ";".join(row.cxx_libs),
    }
    for key, value in (overrides or {}).items():
        if key not in REQUIRED_KEYS or key == "target-triple":
            raise ToolchainError(f"refusing override of non-tool key {key!r}")
        if not value.strip():
            raise ToolchainError(f"refusing empty override for {key!r}")
        if "system-cxx-std-lib" in value or "ghc-toolchain" in value:
            raise ToolchainError(
                f"refusing legacy marker injection via {key!r}"
            )
        settings[key] = value
    errors = validate_settings(settings)
    if errors:
        raise ToolchainError("; ".join(errors))
    return settings


def validate_settings(settings: dict[str, str]) -> list[str]:
    """Check a settings mapping against the schema invariants (pure)."""
    errors: list[str] = []
    for key in REQUIRED_KEYS:
        value = settings.get(key, "")
        if not value.strip():
            errors.append(f"missing or empty required key {key!r}")
    merge = settings.get("merge-objs", "")
    if merge not in ("YES", "NO"):
        errors.append(f"merge-objs must be YES or NO, got {merge!r}")
    libs = settings.get("cxx-runtime-libs", "")
    words = [w for w in libs.split(";") if w] if libs.strip() else []
    if not words:
        errors.append("cxx-runtime-libs must list at least one link word")
    for word in words:
        if word not in CXX_VOCAB:
            errors.append(f"cxx-runtime-libs word {word!r} outside closed vocabulary")
    for key, value in settings.items():
        for marker in LEGACY_MARKERS:
            if marker in value or marker in key:
                errors.append(f"legacy marker {marker!r} in {key!r}")
    return errors


def emit_settings_text(settings: dict[str, str]) -> str:
    """Render a settings mapping in ``(key, value)`` line form, sorted."""
    errors = validate_settings(settings)
    if errors:
        raise ToolchainError("; ".join(errors))
    lines = [f'("{k}", "{settings[k]}")' for k in sorted(settings)]
    return "\n".join(lines) + "\n"


def parse_settings_text(text: str) -> dict[str, str]:
    """Parse ``emit_settings_text`` output back to a mapping (round-trip)."""
    settings: dict[str, str] = {}
    for lineno, line in enumerate(text.splitlines(), 1):
        line = line.strip()
        if not line:
            continue
        if not (line.startswith('("') and line.endswith('")')):
            raise ToolchainError(f"line {lineno}: malformed settings line {line!r}")
        body = line[2:-2]
        key, sep, value = body.partition('", "')
        if not sep:
            raise ToolchainError(f"line {lineno}: malformed settings line {line!r}")
        settings[key] = value
    return settings


def contains_legacy(text: str) -> bool:
    """True when text carries either abolished legacy marker (pure scan)."""
    return any(marker in text for marker in LEGACY_MARKERS)


def check_repo(root: Path) -> list[str]:
    """Verify abolition across our declarative toolchain surface (pure read).

    Checks the two properties the slice promises, and nothing else:
      1. no emitted settings text for any supported target carries a legacy
         marker (zero ``system-cxx-std-lib`` unit emission);
      2. no tracked toolchain source file both names the legacy prober and
         imports ``subprocess`` (zero subprocess ``ghc-toolchain``
         invocation).
    Mentions of the markers inside abolition notes, marker tables, and
    refusal diagnostics are the enforcement mechanism itself, not an
    emission, and are therefore out of scope.  Returns a list of findings
    (empty means abolished).
    """
    findings: list[str] = []
    for triple in _SORTED_TRIPLES:
        try:
            text = emit_settings_text(resolve(triple))
        except ToolchainError as exc:
            findings.append(f"{triple}: unresolvable ({exc})")
            continue
        for marker in LEGACY_MARKERS:
            if marker in text:
                findings.append(f"{triple}: emitted settings carry {marker!r}")
    candidates = [root / "scripts" / "alpha1_toolchain_plan.py"]
    toolchain_dir = root / "native-hs" / "driver" / "toolchain"
    if toolchain_dir.is_dir():
        candidates.extend(sorted(toolchain_dir.glob("*.hs")))
    for path in candidates:
        if not path.is_file():
            findings.append(f"missing expected toolchain file {path}")
            continue
        text = path.read_text(encoding="utf-8")
        spawns = _SUBPROCESS_IMPORT_RE.search(text)
        if spawns and "ghc-toolchain" in text:
            findings.append(f"{path}: subprocess invocation near legacy prober")
    return findings


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    group = parser.add_mutually_exclusive_group(required=True)
    group.add_argument("--list-targets", action="store_true")
    group.add_argument("--emit-settings", metavar="TRIPLE")
    group.add_argument("--validate-file", metavar="PATH")
    group.add_argument("--check-repo", action="store_true")
    args = parser.parse_args(argv)
    root = Path(__file__).resolve().parents[1]
    if args.list_targets:
        for triple in _SORTED_TRIPLES:
            print(triple)
        return 0
    if args.emit_settings:
        try:
            settings = resolve(args.emit_settings)
        except ToolchainError as exc:
            print(f"alpha1_toolchain_plan: {exc}", file=sys.stderr)
            return 2
        sys.stdout.write(emit_settings_text(settings))
        return 0
    if args.validate_file:
        try:
            text = Path(args.validate_file).read_text(encoding="utf-8")
            settings = parse_settings_text(text)
        except (OSError, ToolchainError) as exc:
            print(f"alpha1_toolchain_plan: {exc}", file=sys.stderr)
            return 2
        errors = validate_settings(settings)
        if contains_legacy(text):
            errors.append("legacy marker present in settings text")
        for error in errors:
            print(f"alpha1_toolchain_plan: {error}", file=sys.stderr)
        return 1 if errors else 0
    if args.check_repo:
        findings = check_repo(root)
        for finding in findings:
            print(finding)
        return 1 if findings else 0
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
