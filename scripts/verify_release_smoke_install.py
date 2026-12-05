#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""End-to-end smoke-install verification for ghc-jvm release archives.

Takes real ``ghc-jvm-<version>-<target>.tar.gz`` archives built by
``scripts/build_relocatable_archive.py`` and performs a genuine user-side
install into a fresh prefix per target: builder ``--verify``, extraction
into a space-containing path, archive/MANIFEST checksum binding, real
launcher execution (java-free probes plus a fake-``java`` relocation
proof), an ``INV-COMP-006`` zero-Python payload scan, and a codesign leg
over any staged Mach-O payloads.

A passing run emits a deterministic
``smoke-install-receipt-<version>.json`` verification receipt binding
every archive's size and SHA-256 plus each leg's outcome. ``--verify-only``
re-runs the full leg suite read-only against an existing receipt and
fails closed on any tampered byte, forged digest, or missing archive.

Usage::

    python3 scripts/verify_release_smoke_install.py \\
        --dist-dir dist --version 0.1.0 --work-dir /tmp/smoke
    python3 scripts/verify_release_smoke_install.py \\
        --verify-only --receipt /tmp/smoke/smoke-install-receipt-0.1.0.json \\
        --dist-dir dist --version 0.1.0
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
from pathlib import Path

# Note [Smoke-install receipt self-exclusion]
# The receipt binds every shipped archive byte (name, size, SHA-256) plus
# each verification leg's outcome, but it never lists its own digest:
# a digest of the file containing the digest is not representable.
# ``--verify-only`` recomputes every digest from the dist bytes on disk
# and compares them against the receipt rows. See Note [Deterministic
# smoke-install receipt].
# See Note [Smoke-install receipt self-exclusion].

# Note [Deterministic smoke-install receipt]
# The receipt is canonical JSON (``sort_keys=True``, 2-space indent, LF,
# one trailing newline) with no timestamps and no host paths: leg details
# record counts, names, digests, and booleans only, never ``$TMPDIR`` or
# work-dir prefixes. Two runs over identical dist bytes yield
# byte-identical receipts. See Note [Smoke-install receipt
# self-exclusion].
# See Note [Deterministic smoke-install receipt].

ROOT = Path(__file__).resolve().parents[1]
BUILDER = ROOT / "scripts" / "build_relocatable_archive.py"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
RECEIPT_FORMAT = "release-smoke-install-receipt-v1"
VERIFY_TIMEOUT = 300
EXEC_TIMEOUT = 60

_MACHO_MAGICS = (
    b"\xcf\xfa\xed\xfe",
    b"\xce\xfa\xed\xfe",
    b"\xfe\xed\xfa\xcf",
    b"\xfe\xed\xfa\xce",
    b"\xca\xfe\xba\xbe",
    b"\xca\xfe\xba\xbf",
)

# Marker sets mirror ``scripts/build_relocatable_archive.py``
# (``FORBIDDEN_PYTHON_PATHS`` / ``FORBIDDEN_PREFIXES``) so the harness is
# an independent second implementation, not a re-import of the builder's
# own audit. ``tests/foundation/test_release_smoke_install_triad.py``
# cross-checks both tuples stay in sync (INV-COMP-006).
FORBIDDEN_PYTHON_PATHS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/opt/homebrew",
    "/library/frameworks/python",
    "/library/python",
)
FORBIDDEN_PREFIXES = ("/nix/store", "/Users/", "/tmp/", "/home/")

# Note [B3 Python Tooling Perf]
# Linearized hot paths (no CLI, schema, checksum, or refusal change):
# ``recompute_manifest`` builds the on-disk set once (was: a fresh
# ``set(on_disk)`` per manifest row, quadratic); ``scan_zero_python``
# probes each payload with two precompiled alternation regexes (was: a
# per-marker ``in`` scan over both tuples per file); ``sums_entry``
# reads ``SHA256SUMS`` through an mtime/size-keyed cache (was: a full
# file re-read per target); launcher relative paths are a ``frozenset``
# for O(1) membership. Refusal messages and verdicts are byte-identical.
# See Note [B3 Python Tooling Perf].
_FORBIDDEN_PYTHON_RE = re.compile(
    "|".join(re.escape(marker) for marker in FORBIDDEN_PYTHON_PATHS))
_FORBIDDEN_PREFIX_RE = re.compile(
    "|".join(re.escape(prefix) for prefix in FORBIDDEN_PREFIXES))
_LAUNCHER_RELS = frozenset(
    {"bin/jvm-unknown-java25-ghc", "bin/ghc-pkg"})
_SUMS_CACHE: dict[str, tuple[int, int, dict[str, str]]] = {}

FAKE_JAVA = """\
#!/bin/sh
# Fake java standing in for a real JDK: proves the shipped launcher
# resolves GHC_JVM_HOME dynamically and forwards the expected driver.
set -eu
echo "FAKE_JAVA_GHC_JVM_HOME=${GHC_JVM_HOME:-}"
echo "FAKE_JAVA_ARGC=$#"
_i=0
for _a in "$@"; do
  _i=$((_i + 1))
  echo "FAKE_JAVA_ARG_${_i}=${_a}"
done
exit 0
"""


def archive_name(version: str, target: str) -> str:
    """Release archive file name for ``version``/``target``."""
    return "ghc-jvm-%s-%s.tar.gz" % (version, target)


def receipt_name(version: str) -> str:
    """Verification receipt file name for ``version``."""
    return "smoke-install-receipt-%s.json" % version


def sha256_of(path: Path) -> str:
    """SHA-256 hex digest of a file."""
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def magic_of(path: Path) -> bytes:
    """First four bytes of a file (empty for unreadable files)."""
    try:
        with open(path, "rb") as handle:
            return handle.read(4)
    except OSError:
        return b""


def run_builder_verify(archive: Path, target: str) -> tuple[bool, str]:
    """Run the real builder ``--verify`` (argv, no shell)."""
    try:
        proc = subprocess.run(
            [sys.executable, str(BUILDER), "--verify",
             "--archive", str(archive), "--target", target],
            cwd=str(ROOT), capture_output=True, text=True,
            timeout=VERIFY_TIMEOUT,
        )
    except subprocess.TimeoutExpired:
        return False, "builder --verify timed out after %ds" % VERIFY_TIMEOUT
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "")[-500:]
        return False, "builder --verify exited %d: %s" % (
            proc.returncode, " ".join(tail.split()))
    return True, "builder --verify clean"


def extract_archive(archive: Path, dest: Path) -> tuple[Path | None, str]:
    """Extract into ``dest``; return the single top dir or an error."""
    try:
        with tarfile.open(archive, "r:gz") as tar:
            for member in tar.getmembers():
                if member.name.startswith("/") or ".." in Path(
                        member.name).parts:
                    return None, "path-traversal member: " + member.name
            tar.extractall(dest)
    except (tarfile.TarError, OSError, EOFError) as exc:
        return None, "extraction failed: %s" % exc
    tops = [p for p in dest.iterdir() if p.is_dir()]
    if len(tops) != 1:
        return None, "expected single top dir, found %d" % len(tops)
    return tops[0], "extracted %s" % tops[0].name


def recompute_manifest(top: Path) -> tuple[bool, str]:
    """Recompute every MANIFEST.sha256 row from the extracted bytes."""
    manifest = top / "MANIFEST.sha256"
    if not manifest.is_file():
        return False, "missing checksum manifest: MANIFEST.sha256"
    try:
        text = manifest.read_text(encoding="utf-8")
    except UnicodeDecodeError:
        return False, "non-UTF-8 checksum manifest: MANIFEST.sha256"
    entries: dict[str, str] = {}
    for lineno, line in enumerate(text.splitlines(), 1):
        if not line.strip():
            continue
        parts = line.split()
        if len(parts) != 2 or len(parts[0]) != 64:
            return False, "malformed MANIFEST.sha256 line %d" % lineno
        try:
            int(parts[0], 16)
        except ValueError:
            return False, "non-hex digest in MANIFEST.sha256 line %d" % lineno
        if parts[1].startswith("/") or ".." in Path(parts[1]).parts:
            return False, "non-relative path in MANIFEST.sha256 line %d" % lineno
        entries[parts[1]] = parts[0]
    on_disk = sorted(
        path.relative_to(top).as_posix()
        for path in top.rglob("*")
        if path.is_file() and path != manifest
    )
    # See Note [B3 Python Tooling Perf]: one set for the whole pass
    # (was: ``set(on_disk)`` rebuilt per manifest row, quadratic).
    on_disk_set = set(on_disk)
    for rel in on_disk:
        expected = entries.get(rel)
        if expected is None:
            return False, "MANIFEST.sha256 omits staged file: " + rel
        actual = sha256_of(top / rel)
        if actual != expected:
            return False, "MANIFEST.sha256 digest mismatch: " + rel
    for rel in sorted(entries):
        if rel not in on_disk_set:
            return False, "MANIFEST.sha256 lists missing file: " + rel
    return True, "recomputed %d manifest rows from disk" % len(on_disk)


def scan_zero_python(top: Path) -> tuple[bool, str]:
    """Independent INV-COMP-006 scan of the extracted payloads."""
    checked = 0
    for path in sorted(top.rglob("*")):
        if not path.is_file():
            continue
        try:
            text = path.read_bytes().decode("utf-8")
        except UnicodeDecodeError:
            continue
        checked += 1
        rel = path.relative_to(top).as_posix()
        # See Note [B3 Python Tooling Perf]: one precompiled-alternation
        # probe per payload (was: a per-marker ``in`` scan over both
        # tuples). The failing marker/prefix is resolved by the original
        # tuple scan only on the refusal path, so verdicts and messages
        # are byte-identical.
        lowered = text.lower()
        if _FORBIDDEN_PYTHON_RE.search(lowered):
            for marker in FORBIDDEN_PYTHON_PATHS:
                if marker in lowered:
                    return False, (
                        "absolute Python interpreter path %r in %s "
                        "(INV-COMP-006)" % (marker, rel))
        if _FORBIDDEN_PREFIX_RE.search(text):
            for prefix in FORBIDDEN_PREFIXES:
                if prefix in text:
                    return False, (
                        "non-relocatable absolute path %r in %s"
                        % (prefix, rel))
        if rel in _LAUNCHER_RELS:
            code = "\n".join(
                line for line in text.splitlines()
                if line.strip() and not line.strip().startswith("#"))
            if "python" in code.lower() or (
                    text.splitlines() and "python" in text.splitlines()[0]):
                return False, "launcher depends on Python: " + rel
    return True, "scanned %d text payloads, no Python/host leak" % checked


def run_exec(cmd: list[str], env: dict[str, str]) -> tuple[bool, str, str]:
    """Run ``cmd`` with ``env`` (argv, no shell); return ok/err/out."""
    try:
        proc = subprocess.run(
            cmd, env=env, capture_output=True, text=True,
            timeout=EXEC_TIMEOUT,
        )
    except subprocess.TimeoutExpired:
        return False, "timed out after %ds" % EXEC_TIMEOUT, ""
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "")[-300:]
        return False, "exited %d: %s" % (
            proc.returncode, " ".join(tail.split())), proc.stdout
    return True, "", proc.stdout


def exec_legs(top: Path, fakebin: Path,
              base_env: dict[str, str]) -> list[tuple[str, bool, str]]:
    """Execute the shipped launchers inside the extracted prefix."""
    legs: list[tuple[str, bool, str]] = []
    launcher = top / "bin" / "jvm-unknown-java25-ghc"
    pkg_tool = top / "bin" / "ghc-pkg"
    env = dict(base_env)
    env.pop("JAVA_HOME", None)

    ok, err, out = run_exec([str(pkg_tool), "--version"], env)
    if ok and out.startswith("ghc-pkg (ghc-jvm) "):
        legs.append(("exec-pkgtool-version", True,
                     "ghc-pkg --version clean"))
    else:
        legs.append(("exec-pkgtool-version", False,
                     err or "unexpected --version output"))

    ok, err, out = run_exec([str(pkg_tool), "list"], env)
    units = [line for line in out.splitlines() if line.strip()]
    if ok and len(units) >= 3 and all(" " in line for line in units):
        legs.append(("exec-pkgtool-list", True,
                     "ghc-pkg list shows %d units" % len(units)))
    else:
        legs.append(("exec-pkgtool-list", False,
                     err or "ghc-pkg list empty"))

    want = {
        "--print-libdir": "lib",
        "--print-package-db": "lib/package.conf.d",
        "--print-sharedir": "share/ghc-jvm",
    }
    probe_ok = True
    probe_detail = ""
    for flag, suffix in want.items():
        ok, err, out = run_exec([str(launcher), flag], env)
        if not ok or out.strip() != str(top / suffix):
            probe_ok = False
            probe_detail = "%s: %s" % (flag, err or "prefix drift")
            break
    legs.append(("exec-printdirs", probe_ok,
                 "libdir/db/sharedir resolve under prefix"
                 if probe_ok else probe_detail))

    shim_env = dict(env)
    shim_env["PATH"] = str(fakebin) + os.pathsep + env.get("PATH", "")
    ok, err, out = run_exec(
        [str(launcher), "--smoke-probe", "hello world"], shim_env)
    home_line = "FAKE_JAVA_GHC_JVM_HOME=%s" % top
    if ok and home_line in out.splitlines() and any(
            line.endswith("ghcjvm.compiler.SourceDriver")
            for line in out.splitlines()
            if line.startswith("FAKE_JAVA_ARG_")):
        legs.append(("exec-relocation", True,
                     "fake java observed prefix GHC_JVM_HOME + driver args"))
    else:
        legs.append(("exec-relocation", False,
                     err or "fake java did not observe relocated launch"))
    return legs


def codesign_leg(top: Path) -> tuple[str, bool, str]:
    """Verify staged Mach-O payloads (or record an explicit skip)."""
    files = [p for p in sorted(top.rglob("*")) if p.is_file()]
    macho = [p for p in files if magic_of(p) in _MACHO_MAGICS]
    if not macho:
        return ("codesign", True,
                "no Mach-O payloads in %d scanned files" % len(files))
    tool = shutil.which("codesign")
    if tool is None:
        names = ", ".join(
            p.relative_to(top).as_posix() for p in macho)
        return ("codesign", False,
                "codesign not on PATH; %d Mach-O payload(s) unverified: %s"
                % (len(macho), names))
    bad = []
    for path in macho:
        try:
            proc = subprocess.run(
                [tool, "--verify", "--strict", str(path)],
                capture_output=True, text=True, timeout=EXEC_TIMEOUT,
            )
        except subprocess.TimeoutExpired:
            bad.append("%s: timeout" % path.relative_to(top).as_posix())
            continue
        if proc.returncode != 0:
            bad.append("%s: rc=%d" % (
                path.relative_to(top).as_posix(), proc.returncode))
    if bad:
        return ("codesign", False,
                "codesign refused %d payload(s): %s" % (len(bad), "; ".join(bad)))
    return ("codesign", True,
            "codesign clean for %d Mach-O payload(s)" % len(macho))


def _load_sums_map(dist_dir: Path) -> dict[str, str] | None:
    """Parse dist SHA256SUMS once per distinct file content (cached)."""
    # See Note [B3 Python Tooling Perf]: the sums file is parsed once per
    # (mtime, size) content generation instead of once per target lookup.
    sums_file = dist_dir / "SHA256SUMS"
    try:
        st = sums_file.stat()
    except OSError:
        return None
    key = str(dist_dir)
    cached = _SUMS_CACHE.get(key)
    if cached is not None and cached[0] == st.st_mtime_ns and cached[1] == st.st_size:
        return cached[2]
    # Read errors propagate exactly like the historical per-target scan.
    text = sums_file.read_text(encoding="utf-8")
    table: dict[str, str] = {}
    for line in text.splitlines():
        parts = line.split()
        # First row wins, matching the historical line-scan return order.
        if len(parts) >= 2 and parts[-1] not in table:
            table[parts[-1]] = parts[0]
    _SUMS_CACHE[key] = (st.st_mtime_ns, st.st_size, table)
    return table


def sums_entry(dist_dir: Path, name: str) -> str | None:
    """Expected SHA-256 for ``name`` from dist SHA256SUMS, if bound."""
    table = _load_sums_map(dist_dir)
    if table is None:
        return None
    return table.get(name)


def smoke_target(dist_dir: Path, version: str, target: str,
                 work_root: Path, fakebin: Path,
                 base_env: dict[str, str]) -> dict:
    """Run every smoke-install leg for one target; return the row."""
    name = archive_name(version, target)
    archive = dist_dir / name
    legs: list[dict] = []

    def record(leg: str, ok: bool, detail: str) -> None:
        legs.append({"leg": leg, "ok": ok, "detail": detail})

    if not archive.is_file():
        record("archive-present", False, "missing archive: " + name)
        return {"archive": name, "size": 0, "sha256": "",
                "ok": False, "legs": legs}

    size = archive.stat().st_size
    digest = sha256_of(archive)
    record("archive-present", True,
           "present, %d bytes" % size)

    expected = sums_entry(dist_dir, name)
    if expected is None:
        if (dist_dir / "SHA256SUMS").is_file():
            record("archive-checksum", False,
                   "SHA256SUMS has no entry for " + name)
        else:
            record("archive-checksum", True,
                   "unbound: no SHA256SUMS in dist-dir, digest " + digest[:16])
    elif expected != digest:
        record("archive-checksum", False,
               "digest mismatch for " + name)
    else:
        record("archive-checksum", True,
               "SHA256SUMS entry matches " + digest[:16])

    ok, detail = run_builder_verify(archive, target)
    record("builder-verify", ok, detail)

    prefix = work_root / "smoke install" / target
    prefix.mkdir(parents=True, exist_ok=True)
    top, detail = extract_archive(archive, prefix)
    record("extract", top is not None, detail)
    if top is None:
        return {"archive": name, "size": size, "sha256": digest,
                "ok": False, "legs": legs}
    if top.name != "ghc-jvm-%s-%s" % (version, target):
        record("extract", False, "unexpected top dir: " + top.name)
        return {"archive": name, "size": size, "sha256": digest,
                "ok": False, "legs": legs}
    # The top dir name embeds the version; keep the recorded detail stable
    # across identical inputs (no tmp paths) for a deterministic receipt.
    legs[-1]["detail"] = "extracted %s, %d members" % (
        top.name, len(list(top.rglob("*"))))

    ok, detail = recompute_manifest(top)
    record("manifest-checksum", ok, detail)
    ok, detail = scan_zero_python(top)
    record("zero-python-scan", ok, detail)
    for leg, ok, detail in exec_legs(top, fakebin, base_env):
        record(leg, ok, detail)
    leg, ok, detail = codesign_leg(top)
    record(leg, ok, detail)

    row_ok = all(entry["ok"] for entry in legs)
    return {"archive": name, "size": size, "sha256": digest,
            "ok": row_ok, "legs": legs}


def write_receipt(path: Path, payload: dict) -> None:
    """Write the canonical deterministic receipt JSON."""
    path.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(payload, sort_keys=True, indent=2) + "\n"
    path.write_text(text, encoding="utf-8")


def load_receipt(path: Path) -> dict:
    """Load and minimally validate a receipt envelope."""
    try:
        payload = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, UnicodeDecodeError, json.JSONDecodeError) as exc:
        raise ValueError("unreadable receipt %s: %s" % (path, exc))
    if not isinstance(payload, dict):
        raise ValueError("receipt is not a JSON object: %s" % path)
    if payload.get("format") != RECEIPT_FORMAT:
        raise ValueError("receipt format drift: %r" % payload.get("format"))
    if not isinstance(payload.get("targets"), dict):
        raise ValueError("receipt has no targets map: %s" % path)
    if payload.get("result") != "pass":
        raise ValueError("receipt result is not pass: %r" % payload.get("result"))
    return payload


def verify_against_receipt(receipt_path: Path, dist_dir: Path, version: str,
                           targets: list[str], work_root: Path,
                           fakebin: Path,
                           base_env: dict[str, str]) -> list[str]:
    """Re-run every leg read-only and compare against the receipt."""
    errors: list[str] = []
    try:
        payload = load_receipt(receipt_path)
    except ValueError as exc:
        return [str(exc)]
    if payload.get("version") != version:
        errors.append("receipt version %r != --version %r" % (
            payload.get("version"), version))
    recorded = payload["targets"]
    if sorted(recorded) != sorted(targets):
        errors.append("receipt targets %s != requested %s" % (
            sorted(recorded), sorted(targets)))
    for target in targets:
        row = recorded.get(target)
        if not isinstance(row, dict):
            errors.append("receipt lacks target row: " + target)
            continue
        if not row.get("ok") or not all(
                isinstance(entry, dict) and entry.get("ok")
                for entry in row.get("legs", [])):
            errors.append("receipt records failing legs: " + target)
        fresh = smoke_target(dist_dir, version, target, work_root, fakebin,
                             base_env)
        if fresh["sha256"] != row.get("sha256"):
            errors.append("digest drift for %s: dist %s != receipt %s" % (
                target, fresh["sha256"] or "<missing>",
                row.get("sha256") or "<missing>"))
        if fresh["size"] != row.get("size"):
            errors.append("size drift for %s" % target)
        if not fresh["ok"]:
            failed = [entry["leg"] for entry in fresh["legs"]
                      if not entry["ok"]]
            errors.append("re-run legs failed for %s: %s" % (
                target, ", ".join(failed)))
    return errors


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    """Parse command-line arguments."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--dist-dir", required=True,
                        help="directory holding release archives")
    parser.add_argument("--version", default="0.1.0")
    parser.add_argument("--targets", nargs="*", default=list(TARGETS))
    parser.add_argument("--work-dir", default=None,
                        help="kept work directory (default: fresh mkdtemp)")
    parser.add_argument("--receipt", default=None,
                        help="receipt path (default: <work-dir>/...json)")
    parser.add_argument("--verify-only", action="store_true",
                        help="re-run legs read-only against --receipt")
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    """Entry point: run legs, emit or check the receipt."""
    args = parse_args(argv)
    dist_dir = Path(args.dist_dir)
    if not dist_dir.is_dir():
        print("error: dist dir missing: %s" % dist_dir, file=sys.stderr)
        return 2
    for target in args.targets:
        if target not in TARGETS:
            print("error: unknown target: %s" % target, file=sys.stderr)
            return 2

    if args.work_dir is None:
        work_root = Path(tempfile.mkdtemp(prefix="smoke-install-"))
    else:
        work_root = Path(args.work_dir)
        work_root.mkdir(parents=True, exist_ok=True)
    print("smoke-install work dir: %s" % work_root)

    fakebin = work_root / "fakebin"
    fakebin.mkdir(parents=True, exist_ok=True)
    shim = fakebin / "java"
    shim.write_text(FAKE_JAVA, encoding="utf-8")
    shim.chmod(shim.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP
               | stat.S_IXOTH)
    base_env = dict(os.environ)

    if args.verify_only:
        if args.receipt is None:
            print("error: --verify-only requires --receipt", file=sys.stderr)
            return 2
        errors = verify_against_receipt(
            Path(args.receipt), dist_dir, args.version,
            list(args.targets), work_root, fakebin, base_env)
        if errors:
            for error in errors:
                print("verify-only refused: %s" % error, file=sys.stderr)
            return 2
        print("verify-only: %d target(s) clean against %s"
              % (len(args.targets), args.receipt))
        return 0

    rows: dict[str, dict] = {}
    for target in args.targets:
        # One extraction prefix per target; a second smoke-install into the
        # same work dir starts from a removed prefix, never stale bytes.
        shutil.rmtree(work_root / "smoke install" / target,
                      ignore_errors=True)
        rows[target] = smoke_target(dist_dir, args.version, target,
                                    work_root, fakebin, base_env)
    payload = {"format": RECEIPT_FORMAT, "version": args.version,
               "targets": rows,
               "result": "pass" if all(
                   row["ok"] for row in rows.values()) else "fail"}
    receipt_path = (Path(args.receipt) if args.receipt is not None
                    else work_root / receipt_name(args.version))
    if payload["result"] != "pass":
        for target, row in rows.items():
            for entry in row["legs"]:
                if not entry["ok"]:
                    print("smoke-install refused [%s] %s: %s" % (
                        target, entry["leg"], entry["detail"]),
                        file=sys.stderr)
        print("smoke-install: FAIL; no receipt written", file=sys.stderr)
        return 2
    write_receipt(receipt_path, payload)
    print("smoke-install: %d target(s) clean; receipt %s"
          % (len(rows), receipt_path))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
