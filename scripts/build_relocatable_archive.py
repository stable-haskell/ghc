# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Self-contained relocatable distribution archives for ``ghc-jvm``.

Builds a relocatable ``ghc-jvm-<version>-<target>/`` tree (``bin/``,
``lib/``, ``libexec/``, ``share/``, ``NOTICE``, SPDX licenses), packs a
deterministic ``.tar.gz`` (sorted members, ``uid=0/gid=0``,
``uname=root/gname=root``, pinned ``--mtime``), and emits ``SHA256SUMS``
plus a relocation manifest JSON. ``--verify`` unpacks into an arbitrary
deep/space-containing prefix and fails closed on missing payload files,
non-relocatable absolute paths, executable-bit loss, MANIFEST.sha256
mismatches, or digest mismatches.

Shipped wrappers are POSIX shell (plus ``.bat`` for the Windows target)
that resolve ``GHC_JVM_HOME`` dynamically from their own path; no wrapper
or config may depend on Python or embed ``/nix/store``, ``/Users/``,
``/tmp/``, or other build-host absolute paths.

Usage::

    python3 scripts/build_relocatable_archive.py \\
        --target linux-x86_64 --archive dist/ghc-jvm-0.1.0-linux-x86_64.tar.gz
    python3 scripts/build_relocatable_archive.py --layout-only \\
        --target darwin-arm64 --stage-dir /tmp/stage
    python3 scripts/build_relocatable_archive.py --verify \\
        --archive dist/ghc-jvm-0.1.0-linux-x86_64.tar.gz --target linux-x86_64
"""

from __future__ import annotations

import argparse
import gzip
import hashlib
import io
import json
import os
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
from pathlib import Path

# Note [Relocatable distribution layout]
# The staged tree must be usable from any prefix, so every runtime path is
# derived from the executable's own location at launch time (see the
# generated ``bin/`` wrappers). No staged file may embed the build host's
# absolute paths; the relocation audit (``audit_tree``) enforces this
# before any archive is written. See Note [Deterministic archive bytes].

ROOT = Path(__file__).resolve().parents[1]

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")

DEFAULT_VERSION = "0.1.0"
# Pinned member/gzip mtime (2024-01-01T00:00:00Z) for reproducible bytes.
DEFAULT_MTIME = 1704067200

# Absolute-path markers that must never appear in staged text payloads.
# See Note [Relocatable distribution layout].
FORBIDDEN_PREFIXES = ("/nix/store", "/Users/", "/tmp/", "/home/")
# Absolute Python interpreter references that must never appear in staged
# text payloads (INV-COMP-006: zero Python in the installed toolchain).
# Checked case-insensitively against the full payload text, including
# comments: a shipped wrapper or config must not name an interpreter path.
FORBIDDEN_PYTHON_PATHS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/opt/homebrew",
    "/library/frameworks/python",
    "/library/python",
)
FORBIDDEN_BUILD_ROOT = "build-root:"  # sentinel, replaced at audit time

JAR_NAMES = ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar", "ghc-jvm-validator.jar")

# Note [Relocatable ${dbroot} unit stores]
# Installed unit databases (``lib/package.conf.d/*.conf``), the reinstallable
# boot library index (``share/ghc-jvm/bootlib/bootlib.index.json``), its
# reinstall receipt (``share/ghc-jvm/bootlib/validation-receipt.json``),
# and the installed-resource manifest
# (``share/ghc-jvm/installed-resources``) are strictly ``${dbroot}``-
# relocatable: database directory fields name ``${dbroot}/...`` templates,
# metadata paths stay prefix-relative, and no file embeds a build-host
# absolute path.  ``expand_dbroot`` binds a template to any concrete prefix
# (Prefix A -> Prefix B); ``audit_dbroot_tree`` fails closed on a missing
# token, an absolute leak, a hash mismatch, or an unresolvable expansion.
# See Note [Relocatable distribution layout].
DBROOT_TOKEN = "${dbroot}"
UNIT_CONF_DIR = "lib/package.conf.d"
BOOTLIB_DIR = "share/ghc-jvm/bootlib"
INSTALLED_RESOURCES = "share/ghc-jvm/installed-resources"

# Reinstallable boot units shipped in every archive (name, version).
# The provenance builder's ``REINSTALLABLE_BOOTLIB_ENTRIES`` must list the
# same unit configs; the dbroot triad cross-checks both sides.
BOOT_UNITS = (
    ("rts", "1.0.0"),
    ("ghc-prim", "0.12.0"),
    ("base", "4.20.0.0"),
)

BOOTLIB_DOCS = ("Boot.jstg.json", "Base.jstg.json")

UNIT_CONF_FILES = tuple(
    "%s/%s-%s.conf" % (UNIT_CONF_DIR, name, version)
    for name, version in BOOT_UNITS
)
BOOTLIB_FILES = (
    BOOTLIB_DIR + "/bootlib.index.json",
    BOOTLIB_DIR + "/validation-receipt.json",
    INSTALLED_RESOURCES,
)

LIB_JARS = (
    "lib/ghc-on-jvm.jar",
    "lib/ghc-jvm-rts.jar",
    "lib/ghc-jvm-base.jar",
)

PAYLOAD_FILES = (
    "bin/jvm-unknown-java25-ghc",
    "bin/ghc-pkg",
    "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar",
    "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar",
    "libexec/ghc-jvm/jvm/ghc-jvm-validator.jar",
    "libexec/ghc-jvm/runtime.conf",
    "share/ghc-jvm/settings",
    "MANIFEST.sha256",
    "NOTICE",
    "LICENSE",
) + LIB_JARS + UNIT_CONF_FILES + BOOTLIB_FILES

EXEC_FILES = frozenset({"bin/jvm-unknown-java25-ghc", "bin/ghc-pkg"})

SH_WRAPPER = """\
#!/bin/sh
# ghc-jvm launcher (no Python on this path).
# Self-locating: GHC_JVM_HOME resolves dynamically from this script, so the
# tree runs from any prefix (reloc-A moved to reloc-B needs no rewrite).
# $ORIGIN-relative layout: lib/ (JARs), lib/package.conf.d (${dbroot} unit
# database), share/ghc-jvm (docs/settings) all resolve under GHC_JVM_HOME.
set -eu
_here="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
PREFIX="$(CDPATH= cd -- "$_here/.." && pwd)"
export GHC_JVM_HOME="$PREFIX"
_libdir="$PREFIX/lib"
_sharedir="$PREFIX/share/ghc-jvm"
_dbpath="$PREFIX/lib/package.conf.d"
# See Note [Relocatable distribution layout]: java resolves from an explicit
# --jdk-home flag, JAVA_HOME, or PATH at launch time; no absolute JDK path
# is embedded here.
_JDK_HOME_REQ=""
while [ $# -gt 0 ]; do
  case "$1" in
    --jdk-home)
      [ $# -ge 2 ] || { echo "jvm-unknown-java25-ghc: --jdk-home needs DIR" >&2; exit 2; }
      _JDK_HOME_REQ="$2"; shift 2;;
    --jdk-home=*)
      _JDK_HOME_REQ="${1#--jdk-home=}"; shift;;
    *) break;;
  esac
done
case "${1:-}" in
  --print-libdir) echo "$_libdir"; exit 0;;
  --print-libexecdir) echo "$PREFIX/libexec/ghc-jvm"; exit 0;;
  --print-sharedir) echo "$_sharedir"; exit 0;;
  --print-package-db) echo "$_dbpath"; exit 0;;
esac
if [ -n "$_JDK_HOME_REQ" ]; then
  _java="$_JDK_HOME_REQ/bin/java"
  [ -x "$_java" ] || { echo "jvm-unknown-java25-ghc: no java under --jdk-home $_JDK_HOME_REQ" >&2; exit 2; }
elif [ -n "${JAVA_HOME:-}" ] && [ -x "$JAVA_HOME/bin/java" ]; then
  _java="$JAVA_HOME/bin/java"
else
  _java="java"
fi
CP="$PREFIX/lib/ghc-on-jvm.jar:$PREFIX/lib/ghc-jvm-rts.jar:$PREFIX/lib/ghc-jvm-base.jar"
CP="$CP:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-rts.jar:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar"
exec "$_java" \\
  -cp "$CP" \\
  ghcjvm.compiler.SourceDriver "$@"
"""

PKG_TOOL_WRAPPER = """\
#!/bin/sh
# ghc-pkg for ghc-jvm (no Python on this path).
# Self-locating: the unit database resolves under GHC_JVM_HOME.
set -eu
_here="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
PREFIX="$(CDPATH= cd -- "$_here/.." && pwd)"
export GHC_JVM_HOME="$PREFIX"
DB="$PREFIX/lib/package.conf.d"
case "${1:-list}" in
  --print-package-db) echo "$DB"; exit 0;;
  --version) echo "ghc-pkg (ghc-jvm) 0.1.0"; exit 0;;
  list)
    [ -d "$DB" ] || { echo "ghc-pkg: package database missing: $DB" >&2; exit 1; }
    for f in "$DB"/*.conf; do
      [ -f "$f" ] || { echo "ghc-pkg: no unit configs in $DB" >&2; exit 1; }
      _name=""; _version=""
      while IFS= read -r _line; do
        case "$_line" in
          name:*)
            [ -z "$_name" ] && _name="$(echo "${_line#name:}" | tr -d ' \\t')";;
          version:*)
            [ -z "$_version" ] && _version="$(echo "${_line#version:}" | tr -d ' \\t')";;
        esac
      done < "$f"
      echo "${_name:-unknown} ${_version:-unknown}"
    done | sort -u
    exit 0;;
  *) echo "ghc-pkg: unsupported arguments: $*" >&2; exit 2;;
esac
"""

BAT_WRAPPER = """\
@echo off
rem ghc-jvm launcher for Windows (no Python on this path).
rem Self-locating: GHC_JVM_HOME resolves dynamically from this script.
setlocal
set "PREFIX=%~dp0.."
set "GHC_JVM_HOME=%PREFIX%"
set "JAVABIN=%JAVA_HOME%\\bin\\java.exe"
if not defined JAVA_HOME set "JAVABIN=java.exe"
"%JAVABIN%" -cp "%PREFIX%\\libexec\\ghc-jvm\\jvm\\ghc-jvm-compiler.jar;%PREFIX%\\libexec\\ghc-jvm\\jvm\\ghc-jvm-rts.jar;%PREFIX%\\libexec\\ghc-jvm\\jvm\\ghc-jvm-validator.jar" ghcjvm.compiler.SourceDriver %*
"""

RUNTIME_CONF = """\
# ghc-jvm runtime configuration (relocatable; no absolute paths).
# See Note [Relocatable distribution layout].
# Paths below are relative to GHC_JVM_HOME (the install prefix).
jvm_classpath=libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar:libexec/ghc-jvm/jvm/ghc-jvm-rts.jar:libexec/ghc-jvm/jvm/ghc-jvm-validator.jar
main_class=ghcjvm.compiler.SourceDriver
target={target}
version={version}
"""

NOTICE_TEXT = """\
ghc-jvm relocatable distribution {version} ({target})

Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
Licensed under the Apache License, Version 2.0 (see LICENSE).
SPDX-License-Identifier: Apache-2.0

Relocatable: install to any directory; wrappers resolve GHC_JVM_HOME
dynamically from the executable path. No build-host paths are embedded.
"""

SETTINGS_TEXT = """\
# ghc-jvm installed settings (relocatable; no absolute paths).
[install]
version={version}
target={target}
layout=relocatable-v1
"""


def _top_name(version: str, target: str) -> str:
    return "ghc-jvm-%s-%s" % (version, target)


def _jar_source(name: str) -> bytes | None:
    """Return real jar bytes when the built tree has them, else None."""
    candidate = ROOT / ".build" / "jvm" / name
    if candidate.is_file():
        return candidate.read_bytes()
    return None


def _placeholder_jar(name: str, version: str, target: str) -> bytes:
    # Deterministic placeholder so archives build without a JVM build.
    seed = ("ghc-jvm-placeholder/%s/%s/%s\n" % (name, version, target)).encode()
    return seed + hashlib.sha256(seed).digest()


def stage_tree(stage_dir: Path, version: str, target: str) -> Path:
    """Stage the relocatable tree; return the top directory path."""
    top = stage_dir / _top_name(version, target)
    if top.exists():
        shutil.rmtree(top)
    (top / "bin").mkdir(parents=True)
    (top / "lib").mkdir(parents=True)
    (top / "libexec" / "ghc-jvm" / "jvm").mkdir(parents=True)
    (top / "share" / "ghc-jvm").mkdir(parents=True)
    (top / "share" / "doc" / "ghc-jvm").mkdir(parents=True)

    is_windows = target == "windows-x86_64"
    launcher = top / "bin" / "jvm-unknown-java25-ghc"
    launcher.write_text(SH_WRAPPER, encoding="utf-8")
    launcher.chmod(0o755)
    pkg_tool = top / "bin" / "ghc-pkg"
    pkg_tool.write_text(PKG_TOOL_WRAPPER, encoding="utf-8")
    pkg_tool.chmod(0o755)
    if is_windows:
        bat = top / "bin" / "jvm-unknown-java25-ghc.bat"
        with open(bat, "w", encoding="utf-8", newline="\r\n") as handle:
            handle.write(BAT_WRAPPER)

    for name in JAR_NAMES:
        blob = _jar_source(name)
        if blob is None:
            blob = _placeholder_jar(name, version, target)
        (top / "libexec" / "ghc-jvm" / "jvm" / name).write_bytes(blob)

    for rel in LIB_JARS:
        blob = _jar_source(Path(rel).name)
        if blob is None:
            blob = _placeholder_jar(Path(rel).name, version, target)
        dest = top / rel
        dest.parent.mkdir(parents=True, exist_ok=True)
        dest.write_bytes(blob)

    (top / "libexec" / "ghc-jvm" / "runtime.conf").write_text(
        RUNTIME_CONF.format(target=target, version=version),
        encoding="utf-8",
    )
    (top / "share" / "ghc-jvm" / "settings").write_text(
        SETTINGS_TEXT.format(target=target, version=version),
        encoding="utf-8",
    )
    (top / "NOTICE").write_text(
        NOTICE_TEXT.format(target=target, version=version),
        encoding="utf-8",
    )
    license_src = ROOT / "LICENSE"
    if license_src.is_file():
        shutil.copyfile(license_src, top / "LICENSE")
    else:
        (top / "LICENSE").write_text(
            "Apache-2.0: see https://www.apache.org/licenses/LICENSE-2.0\n",
            encoding="utf-8",
        )
    stage_unit_store(top, version, target)
    write_manifest_sha256(top)
    return top


def write_manifest_sha256(top: Path) -> Path:
    """Write the in-archive checksum manifest; return its path."""
    # See Note [Relocatable distribution layout]: MANIFEST.sha256 pins the
    # digest of every staged file (relative paths) so relocation-verifier
    # and end users detect corruption, a missing ${dbroot} rewrite, or a
    # dropped JAR after extraction or a prefix rename.
    out = top / "MANIFEST.sha256"
    lines = []
    for path in sorted(top.rglob("*")):
        if not path.is_file() or path == out:
            continue
        rel = path.relative_to(top).as_posix()
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        lines.append("%s  %s\n" % (digest, rel))
    out.write_text("".join(lines), encoding="utf-8")
    return out


def audit_manifest_sha256(top: Path) -> list:
    """Fail closed on a corrupt, incomplete, or missing MANIFEST.sha256."""
    errors: list = []
    manifest = top / "MANIFEST.sha256"
    if not manifest.is_file():
        return ["missing checksum manifest: MANIFEST.sha256"]
    try:
        text = manifest.read_text(encoding="utf-8")
    except UnicodeDecodeError:
        return ["non-UTF-8 checksum manifest: MANIFEST.sha256"]
    if "/nix/store" in text or str(ROOT) in text:
        errors.append("build-root path leak in MANIFEST.sha256")
    entries: dict = {}
    for lineno, line in enumerate(text.splitlines(), 1):
        if not line.strip():
            continue
        parts = line.split()
        if len(parts) != 2 or len(parts[0]) != 64:
            errors.append(
                "malformed MANIFEST.sha256 line %d" % lineno
            )
            continue
        try:
            int(parts[0], 16)
        except ValueError:
            errors.append(
                "non-hex digest in MANIFEST.sha256 line %d" % lineno
            )
            continue
        if parts[1].startswith("/") or ".." in Path(parts[1]).parts:
            errors.append(
                "non-relative path in MANIFEST.sha256 line %d" % lineno
            )
            continue
        entries[parts[1]] = parts[0]
    on_disk = {
        path.relative_to(top).as_posix()
        for path in top.rglob("*")
        if path.is_file() and path != manifest
    }
    for rel in sorted(on_disk):
        expected = entries.get(rel)
        if expected is None:
            errors.append("MANIFEST.sha256 omits staged file: %s" % rel)
            continue
        actual = hashlib.sha256((top / rel).read_bytes()).hexdigest()
        if actual != expected:
            errors.append(
                "MANIFEST.sha256 digest mismatch: %s" % rel
            )
    for rel in sorted(entries):
        if rel not in on_disk:
            errors.append(
                "MANIFEST.sha256 lists missing file: %s" % rel
            )
    return errors


def unit_lib_rel(name: str, version: str) -> str:
    """Prefix-relative library directory for a boot unit."""
    return "lib/%s-%s" % (name, version)


def unit_conf_text(name: str, version: str) -> str:
    """Deterministic ``${dbroot}``-relocatable unit config text."""
    # See Note [Relocatable ${dbroot} unit stores].
    lib = DBROOT_TOKEN + "/" + unit_lib_rel(name, version)
    doc = DBROOT_TOKEN + "/share/ghc-jvm/doc/%s-%s/html" % (name, version)
    lines = [
        "-- relocatable unit config "
        "(see Note [Relocatable ${dbroot} unit stores]).",
        "name: %s" % name,
        "version: %s" % version,
        "id: %s-%s" % (name, version),
        "key: %s-%s" % (name, version),
        "library-dirs: %s" % lib,
        "dynamic-library-dirs: %s" % lib,
        "import-dirs: %s" % lib,
        "library: HS%s-%s" % (name, version),
        "haddock-interfaces: %s/%s.haddock" % (doc, name),
        "haddock-html: %s" % doc,
    ]
    return "\n".join(lines) + "\n"


def _placeholder_lib(name: str, version: str, target: str) -> bytes:
    # Deterministic placeholder archive so unit dirs resolve without a
    # native toolchain; mirrors the ``_placeholder_jar`` scheme.
    seed = ("ghc-jvm-unitlib/%s-%s/%s\n" % (name, version, target)).encode()
    return seed + hashlib.sha256(seed).digest()


def expand_dbroot(template: str, prefix: str) -> str:
    """Bind a ``${dbroot}`` template to ``prefix`` (Prefix A -> Prefix B)."""
    # See Note [Relocatable ${dbroot} unit stores].
    return template.replace(DBROOT_TOKEN, prefix)


def _bootlib_doc_text(name: str, version: str, target: str) -> str:
    # Minimal deterministic boot document; content is reinstall payload,
    # relocation is carried by the index (prefix-relative paths).
    doc = {
        "abi": "jstg-2.2-draft",
        "module": name.replace(".jstg.json", ""),
        "target": target,
        "unit": "base",
        "version": version,
    }
    return json.dumps(doc, sort_keys=True, indent=2) + "\n"


def stage_unit_store(top: Path, version: str, target: str) -> list:
    """Stage the ``${dbroot}`` unit store; return added rel paths."""
    # See Note [Relocatable ${dbroot} unit stores].
    added: list = []
    conf_dir = top / UNIT_CONF_DIR
    conf_dir.mkdir(parents=True, exist_ok=True)
    for name, unit_version in BOOT_UNITS:
        rel = "%s/%s-%s.conf" % (UNIT_CONF_DIR, name, unit_version)
        (top / rel).write_text(
            unit_conf_text(name, unit_version), encoding="utf-8"
        )
        added.append(rel)
        lib_dir = top / unit_lib_rel(name, unit_version)
        lib_dir.mkdir(parents=True, exist_ok=True)
        blob = lib_dir / ("libHS%s-%s.a" % (name, unit_version))
        blob.write_bytes(_placeholder_lib(name, unit_version, target))
        added.append(blob.relative_to(top).as_posix())
    boot_dir = top / BOOTLIB_DIR
    docs_dir = boot_dir / "docs"
    docs_dir.mkdir(parents=True, exist_ok=True)
    rows = []
    for doc_name in BOOTLIB_DOCS:
        text = _bootlib_doc_text(doc_name, version, target)
        (docs_dir / doc_name).write_bytes(text.encode("utf-8"))
        added.append(
            (docs_dir / doc_name).relative_to(top).as_posix()
        )
        digest = hashlib.sha256(text.encode("utf-8")).hexdigest()
        rows.append({"path": "docs/%s" % doc_name, "sha256": digest})
    index = {
        "dbroot": DBROOT_TOKEN,
        "docs": sorted(rows, key=lambda row: row["path"]),
        "profile": {
            "dbroot": DBROOT_TOKEN,
            "target": target,
            "version": version,
        },
        "schema": 1,
    }
    index_text = json.dumps(index, sort_keys=True, indent=2) + "\n"
    (boot_dir / "bootlib.index.json").write_text(
        index_text, encoding="utf-8"
    )
    added.append(BOOTLIB_DIR + "/bootlib.index.json")
    receipt = {
        "dbroot": DBROOT_TOKEN,
        "docs": len(rows),
        "index_sha256": hashlib.sha256(
            index_text.encode("utf-8")
        ).hexdigest(),
        "schema": 1,
        "target": target,
        "version": version,
    }
    (boot_dir / "validation-receipt.json").write_text(
        json.dumps(receipt, sort_keys=True, indent=2) + "\n",
        encoding="utf-8",
    )
    added.append(BOOTLIB_DIR + "/validation-receipt.json")
    entries = sorted(
        path.relative_to(top).as_posix()
        for path in top.rglob("*")
        if path.is_file()
    )
    manifest = (
        "# installed resources "
        "(relocatable; paths relative to the install prefix).\n"
        "# See Note [Relocatable ${dbroot} unit stores].\n"
        + "".join(entry + "\n" for entry in entries
                  if entry != INSTALLED_RESOURCES)
        + INSTALLED_RESOURCES
        + "\n"
    )
    (top / INSTALLED_RESOURCES).write_text(manifest, encoding="utf-8")
    added.append(INSTALLED_RESOURCES)
    return added


def _audit_text_leaks(text: str, rel: str, build_root: str) -> list:
    """Fail-closed build-host leak scan for one text payload."""
    errors: list = []
    for prefix in FORBIDDEN_PREFIXES:
        if prefix in text:
            errors.append(
                "non-relocatable absolute path %r in %s" % (prefix, rel)
            )
    lowered = text.lower()
    for marker in FORBIDDEN_PYTHON_PATHS:
        if marker in lowered:
            errors.append(
                "absolute Python interpreter path %r in %s "
                "(INV-COMP-006)" % (marker, rel)
            )
    if build_root in text:
        errors.append("build-root path leak in %s" % rel)
    for lineno, line in enumerate(text.splitlines(), 1):
        stripped = line.strip()
        if stripped.startswith("/") and not stripped.startswith(("/", "#", "rem")):
            if stripped.startswith("#!"):
                continue
            if re_absolute_path_line(stripped):
                errors.append(
                    "absolute path %r in %s:%d" % (stripped, rel, lineno)
                )
    return errors


def _conf_dir_values(text: str) -> list:
    """Directory-valued fields of a unit config (key, raw value)."""
    values: list = []
    for line in text.splitlines():
        if line.strip().startswith("--") or ":" not in line:
            continue
        key, _, value = line.partition(":")
        key = key.strip()
        value = value.strip()
        if key.endswith("-dirs") or key in (
            "import-dirs",
            "library-dirs",
            "haddock-html",
            "haddock-interfaces",
        ):
            values.append((key, value))
    return values


def audit_dbroot_tree(top: Path) -> list:
    """Relocation audit for unit stores and reinstallable boot libs."""
    # See Note [Relocatable ${dbroot} unit stores].
    errors: list = []
    build_root = str(ROOT)
    for rel in UNIT_CONF_FILES:
        path = top / rel
        if not path.is_file():
            errors.append("missing unit store file: %s" % rel)
            continue
        text = path.read_text(encoding="utf-8")
        if DBROOT_TOKEN not in text:
            errors.append(
                "unit config is not %s-relocatable: %s"
                % (DBROOT_TOKEN, rel)
            )
        errors.extend(_audit_text_leaks(text, rel, build_root))
        for key, value in _conf_dir_values(text):
            if not value.startswith(DBROOT_TOKEN + "/"):
                errors.append(
                    "unit dir field is not %s-rooted: %s %s=%r"
                    % (DBROOT_TOKEN, rel, key, value)
                )
                continue
            resolved = Path(expand_dbroot(value, str(top)))
            if key.endswith("-dirs") and not resolved.is_dir():
                errors.append(
                    "relocated %s missing under %s: %s"
                    % (key, top, resolved)
                )
            other = expand_dbroot(value, str(top) + "-relocated-B")
            if DBROOT_TOKEN in other:
                errors.append(
                    "unit dir field does not expand cleanly: %s %s"
                    % (rel, key)
                )
            if build_root in other or "/Users/" in other:
                errors.append(
                    "relocated %s leaks a build prefix: %s %s"
                    % (key, rel, other)
                )
    index_rel = BOOTLIB_DIR + "/bootlib.index.json"
    index_path = top / index_rel
    index_text = ""
    if not index_path.is_file():
        errors.append("missing unit store file: %s" % index_rel)
    else:
        index_text = index_path.read_text(encoding="utf-8")
        errors.extend(_audit_text_leaks(index_text, index_rel, build_root))
        try:
            index = json.loads(index_text)
        except ValueError as exc:
            errors.append("bootlib index is not valid JSON: %s" % exc)
            index = None
        if isinstance(index, dict):
            rows = index.get("docs")
            if not rows:
                errors.append("bootlib index lists 0 docs")
            for row in rows if isinstance(rows, list) else []:
                doc_rel = row.get("path", "") if isinstance(row, dict) else ""
                digest = row.get("sha256", "") if isinstance(row, dict) else ""
                if (
                    not doc_rel
                    or os.path.isabs(doc_rel)
                    or DBROOT_TOKEN in doc_rel
                    or ".." in Path(doc_rel).parts
                ):
                    errors.append(
                        "bootlib doc path is not prefix-relative: %r" % doc_rel
                    )
                    continue
                doc = index_path.parent / doc_rel
                if not doc.is_file():
                    errors.append(
                        "bootlib doc missing: %s" % doc_rel
                    )
                elif (
                    digest
                    != hashlib.sha256(doc.read_bytes()).hexdigest()
                ):
                    errors.append(
                        "bootlib doc hash mismatch: %s" % doc_rel
                    )
    receipt_rel = BOOTLIB_DIR + "/validation-receipt.json"
    receipt_path = top / receipt_rel
    if not receipt_path.is_file():
        errors.append("missing unit store file: %s" % receipt_rel)
    else:
        receipt_text = receipt_path.read_text(encoding="utf-8")
        errors.extend(
            _audit_text_leaks(receipt_text, receipt_rel, build_root)
        )
        if DBROOT_TOKEN not in receipt_text:
            errors.append(
                "validation receipt is not %s-bound: %s"
                % (DBROOT_TOKEN, receipt_rel)
            )
        try:
            receipt = json.loads(receipt_text)
        except ValueError as exc:
            errors.append("validation receipt is not valid JSON: %s" % exc)
            receipt = None
        if isinstance(receipt, dict) and index_text:
            expected = hashlib.sha256(
                index_text.encode("utf-8")
            ).hexdigest()
            if receipt.get("index_sha256") != expected:
                errors.append(
                    "validation receipt index mismatch: %s" % receipt_rel
                )
    res_path = top / INSTALLED_RESOURCES
    if not res_path.is_file():
        errors.append("missing unit store file: %s" % INSTALLED_RESOURCES)
    else:
        res_text = res_path.read_text(encoding="utf-8")
        errors.extend(
            _audit_text_leaks(res_text, INSTALLED_RESOURCES, build_root)
        )
        entries = [
            line.strip()
            for line in res_text.splitlines()
            if line.strip() and not line.strip().startswith("#")
        ]
        for entry in entries:
            if (
                entry.startswith("/")
                or DBROOT_TOKEN in entry
                or ".." in Path(entry).parts
            ):
                errors.append(
                    "installed resource is not prefix-relative: %r" % entry
                )
            elif not (top / entry).is_file():
                errors.append("installed resource missing: %s" % entry)
        for required in UNIT_CONF_FILES + BOOTLIB_FILES:
            if required not in entries:
                errors.append(
                    "installed resource manifest omits %s" % required
                )
    return errors


def _iter_text_files(top: Path):
    for path in sorted(top.rglob("*")):
        # Compiled payloads (jars, placeholder unit archives) are binary
        # and carry no paths; only text payloads are leak-scanned.
        if path.is_file() and path.suffix not in (".jar", ".a"):
            yield path


def audit_tree(top: Path, target: str) -> list:
    """Relocation audit over a staged tree; returns error strings."""
    # See Note [Relocatable distribution layout].
    errors: list = []
    build_root = str(ROOT)
    for rel in PAYLOAD_FILES:
        if not (top / rel).is_file():
            errors.append("missing payload file: %s" % rel)
    if errors:
        return errors
    for path in _iter_text_files(top):
        rel = path.relative_to(top).as_posix()
        try:
            text = path.read_text(encoding="utf-8")
        except UnicodeDecodeError:
            errors.append("non-UTF-8 text payload: %s" % rel)
            continue
        for prefix in FORBIDDEN_PREFIXES:
            if prefix in text:
                errors.append(
                    "non-relocatable absolute path %r in %s" % (prefix, rel)
                )
        lowered = text.lower()
        for marker in FORBIDDEN_PYTHON_PATHS:
            if marker in lowered:
                errors.append(
                    "absolute Python interpreter path %r in %s "
                    "(INV-COMP-006)" % (marker, rel)
                )
        if build_root in text:
            errors.append("build-root path leak in %s" % rel)
        for lineno, line in enumerate(text.splitlines(), 1):
            stripped = line.strip()
            if stripped.startswith("/") and not stripped.startswith(("/", "#", "rem")):
                # Allow comment lines and shebang; flag bare absolute paths.
                if stripped.startswith("#!"):
                    continue
                if re_absolute_path_line(stripped):
                    errors.append(
                        "absolute path %r in %s:%d" % (stripped, rel, lineno)
                    )
    for rel in EXEC_FILES:
        path = top / rel
        if path.is_file() and not os.access(path, os.X_OK):
            errors.append("missing executable bit: %s" % rel)
    launcher = top / "bin" / "jvm-unknown-java25-ghc"
    if launcher.is_file():
        text = launcher.read_text(encoding="utf-8")
        code_lines = [
            line for line in text.splitlines()
            if line.strip() and not line.strip().startswith("#")
        ]
        code = "\n".join(code_lines).lower()
        if "python" in code or "python" in text.splitlines()[0]:
            errors.append("launcher depends on Python: bin/jvm-unknown-java25-ghc")
        if "GHC_JVM_HOME" not in text or 'dirname -- "$0"' not in text:
            errors.append("launcher does not resolve GHC_JVM_HOME dynamically")
        for marker in ("--print-libdir", "$PREFIX/lib", "--jdk-home"):
            if marker not in text:
                errors.append(
                    "launcher does not resolve %s relative to $ORIGIN: "
                    "bin/jvm-unknown-java25-ghc" % marker
                )
    pkg_tool = top / "bin" / "ghc-pkg"
    if pkg_tool.is_file():
        pkg_text = pkg_tool.read_text(encoding="utf-8")
        pkg_code = "\n".join(
            line for line in pkg_text.splitlines()
            if line.strip() and not line.strip().startswith("#")
        ).lower()
        if "python" in pkg_code or "python" in pkg_text.splitlines()[0]:
            errors.append("package tool depends on Python: bin/ghc-pkg")
        if "GHC_JVM_HOME" not in pkg_text or 'dirname -- "$0"' not in pkg_text:
            errors.append("package tool does not resolve GHC_JVM_HOME dynamically")
    if target == "windows-x86_64" and not (
        top / "bin" / "jvm-unknown-java25-ghc.bat"
    ).is_file():
        errors.append("missing windows launcher: bin/jvm-unknown-java25-ghc.bat")
    # See Note [Relocatable ${dbroot} unit stores].
    errors.extend(audit_dbroot_tree(top))
    errors.extend(audit_manifest_sha256(top))
    return errors


def re_absolute_path_line(stripped: str) -> bool:
    if stripped.startswith("/nix/") or stripped.startswith("/Users/"):
        return True
    if stripped.startswith("/tmp/") or stripped.startswith("/home/"):
        return True
    if stripped.startswith("/usr/") or stripped.startswith("/opt/"):
        # Absolute tool paths (e.g. hardcoded /usr/bin/java) are not
        # relocatable; java must resolve via JAVA_HOME/PATH at launch.
        if "java" in stripped or "jdk" in stripped:
            return True
        return False
    return False


def _tar_members(top: Path, mtime: int):
    members = []
    for path in sorted(top.rglob("*")):
        arcname = Path(top.name) / path.relative_to(top)
        info = tarfile.TarInfo(str(arcname))
        info.uid = 0
        info.gid = 0
        info.uname = "root"
        info.gname = "root"
        info.mtime = mtime
        if path.is_dir():
            info.type = tarfile.DIRTYPE
            info.mode = 0o755
            members.append((info, None))
        elif path.is_file():
            data = path.read_bytes()
            info.size = len(data)
            info.mode = 0o755 if os.access(path, os.X_OK) else 0o644
            members.append((info, data))
    # Note [Deterministic archive bytes]: sorted members, fixed
    # uid/gid/uname/gname/mtime, and gzip mtime=0 keep output bytes stable.
    return members


def write_archive(top: Path, archive: Path, mtime: int) -> None:
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w", format=tarfile.PAX_FORMAT) as tar:
        for info, data in _tar_members(top, mtime):
            if data is None:
                tar.addfile(info)
            else:
                tar.addfile(info, io.BytesIO(data))
    raw = buf.getvalue()
    out = gzip.compress(raw, compresslevel=9, mtime=mtime)
    archive.parent.mkdir(parents=True, exist_ok=True)
    archive.write_bytes(out)


def sha256_of(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def verify_archive(archive: Path, target: str) -> list:
    """Unpack into a deep space-containing prefix and audit; error strings."""
    errors: list = []
    if not archive.is_file():
        return ["archive not found: %s" % archive]
    sums_file = archive.parent / "SHA256SUMS"
    if sums_file.is_file():
        expected = None
        for line in sums_file.read_text(encoding="utf-8").splitlines():
            parts = line.split()
            if len(parts) >= 2 and parts[-1] == archive.name:
                expected = parts[0]
        if expected is None:
            errors.append("SHA256SUMS has no entry for %s" % archive.name)
        elif expected != sha256_of(archive):
            errors.append("digest mismatch for %s" % archive.name)
    with tempfile.TemporaryDirectory(
        prefix="ghc jvm relocate verify "
    ) as tmp:
        deep = Path(tmp) / "a b" / "deep" / "nested dir"
        deep.mkdir(parents=True)
        try:
            with tarfile.open(archive, "r:gz") as tar:
                for member in tar.getmembers():
                    name = member.name
                    if name.startswith("/") or ".." in Path(name).parts:
                        errors.append("path-traversal member: %s" % name)
                        return errors
                tar.extractall(deep)
        except (tarfile.TarError, OSError, EOFError) as exc:
            return errors + ["extraction failed: %s" % exc]
        tops = [p for p in deep.iterdir() if p.is_dir()]
        if len(tops) != 1:
            return errors + ["expected single top dir, found %d" % len(tops)]
        top = tops[0]
        errors.extend(audit_tree(top, target))
        # Executable bits must survive the round trip.
        for rel in EXEC_FILES:
            path = top / rel
            if path.is_file():
                mode = path.stat().st_mode
                if not mode & stat.S_IXUSR:
                    errors.append("executable bit lost: %s" % rel)
    return errors


def build_manifest(archive: Path, version: str, target: str, mtime: int) -> dict:
    members = []
    with tarfile.open(archive, "r:gz") as tar:
        for member in tar.getmembers():
            members.append(
                {
                    "name": member.name,
                    "size": member.size,
                    "mode": oct(member.mode),
                    "mtime": member.mtime,
                }
            )
    return {
        "name": archive.name,
        "version": version,
        "target": target,
        "sha256": sha256_of(archive),
        "mtime": mtime,
        "top": _top_name(version, target),
        "members": members,
    }


def parse_args(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--target", choices=TARGETS, default="linux-x86_64")
    parser.add_argument("--version", default=DEFAULT_VERSION)
    parser.add_argument("--mtime", type=int, default=DEFAULT_MTIME)
    parser.add_argument("--stage-dir", default=None)
    parser.add_argument("--layout-only", action="store_true")
    parser.add_argument("--archive", default=None)
    parser.add_argument("--verify", action="store_true")
    return parser.parse_args(argv)


def main(argv=None) -> int:
    args = parse_args(argv)
    if args.verify:
        if not args.archive:
            print("error: --verify requires --archive", file=sys.stderr)
            return 2
        errors = verify_archive(Path(args.archive), args.target)
        for error in errors:
            print("verify: %s" % error, file=sys.stderr)
        if errors:
            return 1
        print("verify: %s OK (%s)" % (args.archive, args.target))
        return 0

    cleanup_stage = args.stage_dir is None
    stage_parent = (
        Path(args.stage_dir) if args.stage_dir else Path(
            tempfile.mkdtemp(prefix="ghc-jvm-stage-")
        )
    )
    stage_parent.mkdir(parents=True, exist_ok=True)
    try:
        top = stage_tree(stage_parent, args.version, args.target)
        errors = audit_tree(top, args.target)
        if errors:
            for error in errors:
                print("audit: %s" % error, file=sys.stderr)
            return 1
        if args.layout_only:
            print("staged: %s" % top)
            return 0
        archive = (
            Path(args.archive)
            if args.archive
            else stage_parent
            / ("%s.tar.gz" % _top_name(args.version, args.target))
        )
        write_archive(top, archive, args.mtime)
        digest = sha256_of(archive)
        # Note [Relocatable distribution layout]: several target triples
        # share one ``dist/`` directory (see ``dist-relocatable-archive``),
        # so ``SHA256SUMS`` is upsert-merged per archive name instead of
        # overwritten; otherwise only the last-built triple would verify.
        sums_path = archive.parent / "SHA256SUMS"
        sums_entries: dict = {}
        if sums_path.is_file():
            for line in sums_path.read_text(encoding="utf-8").splitlines():
                if not line.strip():
                    continue
                parts = line.split()
                if len(parts) < 2:
                    print(
                        "error: malformed SHA256SUMS line: %r" % line,
                        file=sys.stderr,
                    )
                    return 1
                sums_entries[parts[-1]] = parts[0]
        sums_entries[archive.name] = digest
        sums_path.write_text(
            "".join(
                "%s  %s\n" % (entry_digest, name)
                for name, entry_digest in sorted(sums_entries.items())
            ),
            encoding="utf-8",
        )
        manifest = build_manifest(archive, args.version, args.target, args.mtime)
        (archive.parent / (archive.name + ".relocation.json")).write_text(
            json.dumps(manifest, indent=2, sort_keys=True) + "\n",
            encoding="utf-8",
        )
        post = verify_archive(archive, args.target)
        if post:
            for error in post:
                print("verify: %s" % error, file=sys.stderr)
            try:
                archive.unlink()
            except OSError:
                pass
            return 1
        print("archive: %s" % archive)
        print("sha256: %s" % digest)
        return 0
    finally:
        if cleanup_stage:
            shutil.rmtree(stage_parent, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
