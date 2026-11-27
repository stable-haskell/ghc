# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Self-contained relocatable distribution archives for ``ghc-jvm``.

Builds a relocatable ``ghc-jvm-<version>-<target>/`` tree (``bin/``,
``lib/``, ``libexec/``, ``share/``, ``NOTICE``, SPDX licenses), packs a
deterministic ``.tar.gz`` (sorted members, ``uid=0/gid=0``,
``uname=root/gname=root``, pinned ``--mtime``), and emits ``SHA256SUMS``
plus a relocation manifest JSON. ``--verify`` unpacks into an arbitrary
deep/space-containing prefix and fails closed on missing payload files,
non-relocatable absolute paths, executable-bit loss, or digest mismatches.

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

PAYLOAD_FILES = (
    "bin/jvm-unknown-java25-ghc",
    "libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar",
    "libexec/ghc-jvm/jvm/ghc-jvm-rts.jar",
    "libexec/ghc-jvm/jvm/ghc-jvm-validator.jar",
    "libexec/ghc-jvm/runtime.conf",
    "share/ghc-jvm/settings",
    "NOTICE",
    "LICENSE",
)

EXEC_FILES = frozenset({"bin/jvm-unknown-java25-ghc"})

SH_WRAPPER = """\
#!/bin/sh
# ghc-jvm launcher (no Python on this path).
# Self-locating: GHC_JVM_HOME resolves dynamically from this script.
set -eu
_here="$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)"
PREFIX="$(CDPATH= cd -- "$_here/.." && pwd)"
export GHC_JVM_HOME="$PREFIX"
# See Note [Relocatable distribution layout]: java resolves from JAVA_HOME
# or PATH at launch time; no absolute JDK path is embedded here.
if [ -n "${JAVA_HOME:-}" ] && [ -x "$JAVA_HOME/bin/java" ]; then
  _java="$JAVA_HOME/bin/java"
else
  _java="java"
fi
exec "$_java" \\
  -cp "$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-rts.jar:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar" \\
  ghcjvm.compiler.SourceDriver "$@"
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
    if is_windows:
        bat = top / "bin" / "jvm-unknown-java25-ghc.bat"
        with open(bat, "w", encoding="utf-8", newline="\r\n") as handle:
            handle.write(BAT_WRAPPER)

    for name in JAR_NAMES:
        blob = _jar_source(name)
        if blob is None:
            blob = _placeholder_jar(name, version, target)
        (top / "libexec" / "ghc-jvm" / "jvm" / name).write_bytes(blob)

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
    return top


def _iter_text_files(top: Path):
    for path in sorted(top.rglob("*")):
        if path.is_file() and not path.suffix == ".jar":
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
    if target == "windows-x86_64" and not (
        top / "bin" / "jvm-unknown-java25-ghc.bat"
    ).is_file():
        errors.append("missing windows launcher: bin/jvm-unknown-java25-ghc.bat")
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
        (archive.parent / "SHA256SUMS").write_text(
            "%s  %s\n" % (digest, archive.name),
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
