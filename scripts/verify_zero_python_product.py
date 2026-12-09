#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Mechanically enforce zero runtime Python in shipped product artifacts.

Implements the ``INV-COMP-006`` product gate: every shipped artifact of the
final toolchain (``unified-ghc``, ``jvm-unknown-java25-ghc``,
``ghc-on-jvm.jar``, release tarballs) must run with no Python runtime
dependency. Build-time Python drivers (``scripts/*.py``) are explicitly
allowed by ``INV-COMP-006`` and are out of scope here; this gate covers
only what ships to users.

Two legs, one verdict:

* Static leg (always): every shipped launcher, binary, jar member, and
  config file under the target is scanned for ``#!/.*python`` shebangs,
  ``python``/``python3`` invocations in live code lines, ``PYTHONPATH``
  lookups, and hardcoded interpreter paths (``/usr/bin/python3``,
  ``/nix/store/*python*``, and the builder's full
  ``FORBIDDEN_PYTHON_PATHS`` denylist, comments included). A shipped
  ``.py`` file is itself a Python dependency and is refused.
* Live leg (``--check`` only): representative installed
  version/help commands run under a ``PATH`` whose first entry holds
  failing ``python``/``python3`` shims (``exit 97`` plus a
  ``ZERO_PYTHON_SENTINEL`` marker on stderr). Every command must exit
  ``0`` with the sentinel absent and the shim hit-log empty, proving
  the shims remained completely uncalled.

Any violation fails closed (nonzero exit, diagnostics on stderr, no
receipt written). ``--dry-run`` runs the static leg only and never
launches a subprocess.

Usage::

    python3 scripts/verify_zero_python_product.py \\
        --install-prefix /opt/ghc-jvm --check --receipt /tmp/receipt.json
    python3 scripts/verify_zero_python_product.py \\
        --bundle dist/ghc-jvm-0.1.0-linux-x86_64.tar.gz --check
    python3 scripts/verify_zero_python_product.py \\
        --binary /opt/ghc-jvm/bin/unified-ghc --dry-run
"""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import zipfile
from pathlib import Path

# Note [Zero-Python product gate]
# The static rules below are an independent second implementation of the
# ``build_relocatable_archive.py`` audit (``FORBIDDEN_PYTHON_PATHS`` /
# launcher checks), not a re-import: the gate must stay meaningful even
# when the builder changes. Live code lines are non-empty lines that are
# not ``#``/``rem`` comments, mirroring the builder audit; ``python`` in
# live code is always an offender, while absolute interpreter markers
# offend anywhere (comments included). Binary payloads that cannot decode
# as UTF-8 fall back to a raw byte match: undecodable bytes naming an
# interpreter embed Python. Jar member names are scanned too, since a
# ``*python*`` entry ships Python by name. See Note [Zero-Python
# product gate].
# See Note [Zero-Python product gate].

ROOT = Path(__file__).resolve().parents[1]

RECEIPT_FORMAT = "zero-python-product-receipt-v1"
VERIFY_TIMEOUT = 60

# Must stay in sync with ``build_relocatable_archive.FORBIDDEN_PYTHON_PATHS``
# (asserted by the w259 triad); drift fails the triad, not this gate.
ABSOLUTE_PYTHON_MARKERS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/opt/homebrew",
    "/library/frameworks/python",
    "/library/python",
)
NIX_STORE = "/nix/store"

_SHEBANG_PYTHON_RE = re.compile(r"^#\s*!\s*.*python", re.IGNORECASE)
_BINARY_PYTHON_RE = re.compile(rb"python", re.IGNORECASE)
_NIX_LINE_RE = re.compile(r"/nix/store/[A-Za-z0-9_.\-+]*python", re.IGNORECASE)

SHIM_NAMES = ("python", "python3")
SHIM_SENTINEL = "ZERO_PYTHON_SENTINEL"

# Launchers probed (in order) under an install prefix or extracted bundle.
# ``--version``/``--help`` are the representative commands: every flag
# reaches the runtime through the same single exec site, so a shim-clean
# version/help run proves the launch path names no interpreter.
PREFIX_LAUNCHERS = (
    "bin/jvm-unknown-java25-ghc",
    "bin/unified-ghc",
    "bin/ghc",
    "bin/ghc-pkg",
)

# Note [Deterministic zero-Python receipt]
# The receipt is canonical JSON (``sort_keys=True``, 2-space indent, LF,
# one trailing newline) with no timestamps and no host paths: file rows
# record prefix-relative paths, sizes, and digests only. Two runs over
# identical target bytes yield byte-identical receipts. The receipt is
# written only on success; a refusal leaves no receipt behind. A receipt
# stored inside the scanned target is excluded from the scan itself.
# See Note [Deterministic zero-Python receipt].


def _is_comment(line: str) -> bool:
    lowered = line.strip().lower()
    return lowered.startswith("#") or lowered.startswith("rem ")


def _code_lines(text: str) -> list[str]:
    return [
        line
        for line in text.splitlines()
        if line.strip() and not _is_comment(line)
    ]


def scan_text(text: str, rel: str) -> list[str]:
    """Static violations for one UTF-8 payload (INV-COMP-006)."""
    # See Note [Zero-Python product gate].
    errors: list[str] = []
    lines = text.splitlines()
    if lines and _SHEBANG_PYTHON_RE.match(lines[0].strip()):
        errors.append(
            "python shebang in %s: %r" % (rel, lines[0].strip())
        )
    lowered_full = text.lower()
    for marker in ABSOLUTE_PYTHON_MARKERS:
        if marker in lowered_full:
            errors.append(
                "absolute Python interpreter path %r in %s "
                "(INV-COMP-006)" % (marker, rel)
            )
    for line in _code_lines(text):
        lowered = line.lower()
        if "python" not in lowered:
            continue
        if "pythonpath" in lowered:
            errors.append(
                "PYTHONPATH lookup in %s: %r (INV-COMP-006)"
                % (rel, line.strip())
            )
        else:
            errors.append(
                "python invocation in %s: %r (INV-COMP-006)"
                % (rel, line.strip())
            )
    for line in _code_lines(text):
        if _NIX_LINE_RE.search(line):
            errors.append(
                "nix-store python path in %s: %r (INV-COMP-006)"
                % (rel, line.strip())
            )
            break
    return errors


def scan_bytes(data: bytes, rel: str) -> list[str]:
    """Static violations for one undecodable binary payload."""
    # See Note [Zero-Python product gate].
    if _BINARY_PYTHON_RE.search(data):
        return ["binary embeds Python reference: %s (INV-COMP-006)" % rel]
    return []


def scan_jar(path: Path, rel: str) -> list[str]:
    """Static violations for one jar archive (names plus raw bytes)."""
    # See Note [Zero-Python product gate].
    errors: list[str] = []
    try:
        with zipfile.ZipFile(path) as jar:
            for name in jar.namelist():
                lowered = name.lower()
                if "python" in lowered or lowered.endswith(".py"):
                    errors.append(
                        "jar ships python member %r in %s (INV-COMP-006)"
                        % (name, rel)
                    )
    except zipfile.BadZipFile as exc:
        return ["unreadable jar %s: %s" % (rel, exc)]
    data = path.read_bytes()
    if _BINARY_PYTHON_RE.search(data):
        errors.append(
            "jar embeds Python reference: %s (INV-COMP-006)" % rel
        )
    return errors


def scan_file(path: Path, rel: str) -> list[str]:
    """Dispatch one shipped file to the matching static rule."""
    if path.suffix == ".py":
        return ["shipped python source: %s (INV-COMP-006)" % rel]
    if path.suffix == ".jar" or zipfile.is_zipfile(path):
        return scan_jar(path, rel)
    try:
        text = path.read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError) as exc:
        if isinstance(exc, UnicodeDecodeError):
            try:
                return scan_bytes(path.read_bytes(), rel)
            except OSError as read_exc:
                return ["unreadable shipped file %s: %s" % (rel, read_exc)]
        return ["unreadable shipped file %s: %s" % (rel, exc)]
    return scan_text(text, rel)


def collect_prefix_files(top: Path) -> list[Path]:
    return sorted(
        (p for p in top.rglob("*") if p.is_file()),
        key=lambda p: p.relative_to(top).as_posix(),
    )


def _safe_extract(tar: tarfile.TarFile, dest: Path) -> None:
    for member in tar.getmembers():
        target = dest / member.name
        try:
            target.resolve().relative_to(dest.resolve())
        except ValueError:
            raise ValueError("tar member escapes bundle: %r" % member.name)
    tar.extractall(dest)


def collect_bundle_files(bundle: Path, work: Path) -> tuple[Path, list[Path]]:
    try:
        with tarfile.open(bundle, "r:*") as tar:
            staged = work / "bundle"
            staged.mkdir()
            _safe_extract(tar, staged)
    except (tarfile.TarError, OSError, ValueError) as exc:
        raise ValueError("unreadable bundle %s: %s" % (bundle, exc))
    tops = [p for p in staged.iterdir() if p.is_dir()]
    top = tops[0] if len(tops) == 1 else staged
    return top, collect_prefix_files(top)


def _write_shims(shimdir: Path, hits: Path) -> None:
    shimdir.mkdir(parents=True, exist_ok=True)
    hits.write_text("", encoding="utf-8")
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n"
            'echo "$0 $@" >> "%s"\n'
            'echo "%s: intercepted $0 $@" >&2\n'
            "exit 97\n" % (hits, SHIM_SENTINEL),
            encoding="utf-8",
        )
        shim.chmod(0o755)


def _java_runs(java: str, env: dict) -> bool:
    """Whether ``java`` can start (a missing/broken stub is a skip)."""
    try:
        proc = subprocess.run(
            [java, "-version"], capture_output=True, text=True,
            timeout=20, env=env,
        )
    except (OSError, subprocess.TimeoutExpired):
        return False
    return proc.returncode == 0


def _hit_count(hits: Path) -> int:
    if not hits.is_file():
        return 0
    return len(
        [line for line in hits.read_text(encoding="utf-8").splitlines()
         if line.strip()]
    )


def run_exec_legs(commands: list[list[str]], env: dict,
                  hits: Path) -> tuple[list[dict], list[str]]:
    """Run representative commands under poisoned shims; fail closed."""
    legs: list[dict] = []
    errors: list[str] = []
    for argv in commands:
        try:
            proc = subprocess.run(
                argv, capture_output=True, text=True,
                timeout=VERIFY_TIMEOUT, env=env,
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            errors.append("exec leg failed to run %r: %s" % (argv, exc))
            legs.append({"argv": argv, "error": str(exc)})
            continue
        leg_hits = _hit_count(hits)
        legs.append({
            "argv": argv,
            "returncode": proc.returncode,
            "shim_hits": leg_hits,
            "sentinel": SHIM_SENTINEL in (proc.stderr or ""),
        })
        label = " ".join(argv)
        if proc.returncode == 97 or SHIM_SENTINEL in (proc.stderr or ""):
            errors.append(
                "shimmed python interpreter invoked by %s "
                "(INV-COMP-006): %s"
                % (label, (proc.stderr or "")[-300:].strip())
            )
        elif proc.returncode != 0:
            errors.append(
                "representative command failed: %s (exit %d): %s"
                % (label, proc.returncode, (proc.stderr or "")[-500:])
            )
    total = _hit_count(hits)
    if total and not errors:
        errors.append(
            "poisoned python shims invoked %d time(s) (INV-COMP-006)"
            % total
        )
    return legs, errors


def _digest(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def verify(target_kind: str, target: Path, mode: str,
           receipt: Path | None) -> int:
    receipt_resolved = receipt.resolve() if receipt else None
    with tempfile.TemporaryDirectory(prefix="zero-python-product-") as tmp:
        work = Path(tmp)
        if target_kind == "bundle":
            if not target.is_file():
                print("zero-python: no such bundle: %s" % target,
                      file=sys.stderr)
                return 1
            try:
                top, files = collect_bundle_files(target, work)
            except ValueError as exc:
                print("zero-python: %s" % exc, file=sys.stderr)
                return 1
            display_root = top
        elif target_kind == "install-prefix":
            if not target.is_dir():
                print("zero-python: no such install prefix: %s" % target,
                      file=sys.stderr)
                return 1
            top = target
            files = collect_prefix_files(top)
            display_root = top
        else:
            if not target.is_file():
                print("zero-python: no such binary: %s" % target,
                      file=sys.stderr)
                return 1
            top = target.parent
            files = [target]
            display_root = top

        if receipt_resolved is not None:
            files = [p for p in files if p.resolve() != receipt_resolved]

        violations: list[str] = []
        rows: list[dict] = []
        for path in files:
            rel = path.relative_to(display_root).as_posix()
            try:
                rows.append({
                    "path": rel,
                    "size": path.stat().st_size,
                    "sha256": _digest(path),
                })
            except OSError as exc:
                violations.append("unreadable shipped file %s: %s"
                                  % (rel, exc))
                continue
            violations.extend(scan_file(path, rel))

        exec_report: dict = {"ran": False, "reason": "dry-run"}
        if mode == "check":
            shimdir = work / "poison-shims"
            hits = work / "python-hits.log"
            _write_shims(shimdir, hits)
            env = dict(os.environ)
            env["PATH"] = str(shimdir) + os.pathsep + env.get("PATH", "")
            env.pop("PYTHONPATH", None)
            env.pop("PYTHONHOME", None)
            commands: list[list[str]] = []
            skips: list[str] = []
            if target_kind in ("install-prefix", "bundle"):
                for rel in PREFIX_LAUNCHERS:
                    launcher = top / rel
                    if launcher.is_file() and os.access(launcher, os.X_OK):
                        commands.append([str(launcher), "--version"])
                        commands.append([str(launcher), "--help"])
                if not commands:
                    violations.append(
                        "no representative launcher found under %s "
                        "(expected one of %s)"
                        % (display_root, ", ".join(PREFIX_LAUNCHERS))
                    )
            else:
                if target.suffix == ".jar":
                    java = shutil.which("java", path=env["PATH"])
                    if java is None or not _java_runs(java, env):
                        skips.append("no working java runtime for jar "
                                     "exec leg")
                    else:
                        commands.append([java, "-jar", str(target),
                                         "--version"])
                elif os.access(target, os.X_OK):
                    commands.append([str(target), "--version"])
                    commands.append([str(target), "--help"])
                else:
                    violations.append(
                        "binary is not executable: %s" % target)
            legs, leg_errors = run_exec_legs(commands, env, hits)
            violations.extend(leg_errors)
            exec_report = {
                "ran": True,
                "commands": legs,
                "shim_hits_total": _hit_count(hits),
                "skips": skips,
            }

        if violations:
            for violation in violations:
                print("zero-python: %s" % violation, file=sys.stderr)
            return 1

        if receipt is not None:
            doc = {
                "format": RECEIPT_FORMAT,
                "mode": mode,
                "target": {"kind": target_kind,
                           "name": Path(target).name},
                "files": sorted(rows, key=lambda row: row["path"]),
                "scan": {"files_scanned": len(rows), "violations": []},
                "exec": exec_report,
                "ok": True,
            }
            receipt.parent.mkdir(parents=True, exist_ok=True)
            receipt.write_text(
                json.dumps(doc, sort_keys=True, indent=2) + "\n",
                encoding="utf-8",
            )
        count = len(rows)
        print("zero-python: ok (%d files, zero python, mode=%s)"
              % (count, mode))
        return 0


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Fail closed on runtime Python in shipped artifacts."
    )
    target = parser.add_mutually_exclusive_group(required=True)
    target.add_argument("--install-prefix", type=Path,
                        help="installed product tree to verify")
    target.add_argument("--bundle", type=Path,
                        help="release tarball to extract and verify")
    target.add_argument("--binary", type=Path,
                        help="single shipped binary/launcher/jar to verify")
    parser.add_argument("--receipt", type=Path, default=None,
                        help="write a deterministic JSON receipt on success")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--check", action="store_true",
                      help="static scan plus live shim exec legs")
    mode.add_argument("--dry-run", action="store_true",
                      help="static scan only; never launches a subprocess")
    args = parser.parse_args(argv)
    if args.install_prefix is not None:
        kind, node = "install-prefix", args.install_prefix
    elif args.bundle is not None:
        kind, node = "bundle", args.bundle
    else:
        kind, node = "binary", args.binary
    return verify(kind, node, "check" if args.check else "dry-run",
                  args.receipt)


if __name__ == "__main__":
    sys.exit(main())
