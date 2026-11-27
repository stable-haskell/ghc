# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the relocatable distribution archives slice.

Covers ``scripts/build_relocatable_archive.py``: deterministic,
self-contained ``ghc-jvm-<version>-<target>/`` archives whose shipped
wrappers resolve ``GHC_JVM_HOME`` dynamically with no Python dependency
and no build-host absolute paths (``INV-COMP-006``).

Regression: two consecutive builds of the same target are byte-identical
(same SHA-256), and a fresh archive unpacked into a space-containing
directory launches with ``GHC_JVM_HOME`` pointing at the new prefix
(fake ``java`` on ``PATH`` proves dynamic relocation end to end).

Positive (+): all four platform triples (``darwin-arm64``,
``linux-x86_64``, ``linux-arm64``, ``windows-x86_64``) stage valid
layouts (``bin/``, ``lib/``, ``libexec/``, ``share/``, ``NOTICE``,
``LICENSE``) and pass the relocation audit plus ``--verify``.

Negative (-): an injected ``/nix/store/...`` path leak, a corrupt
SHA-256, a path-traversal tar member (``../escape``), and a
Python-dependent launcher each fail closed deterministically with a
nonzero exit and zero newly published archive bytes.
"""

from __future__ import annotations

import hashlib
import io
import os
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "build_relocatable_archive.py"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
VERSION = "0.1.0"


def _load_builder():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_relocatable_archive", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_relocatable_archive"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run(*args: str, cwd: Path | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=str(cwd) if cwd else str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with open(path, "rb") as handle:
        for chunk in iter(lambda: handle.read(1 << 20), b""):
            digest.update(chunk)
    return digest.hexdigest()


def _build(tmp: Path, target: str, name: str) -> Path:
    stage = tmp / ("stage-" + name)
    archive = tmp / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
    proc = _run("--target", target, "--archive", str(archive),
                "--stage-dir", str(stage))
    assert proc.returncode == 0, "build failed: " + proc.stderr[-2000:]
    assert archive.is_file(), "archive missing: " + str(archive)
    return archive


class RelocatableRegression(unittest.TestCase):
    def test_two_builds_are_byte_identical(self) -> None:
        """Regression: consecutive builds yield identical SHA-256 bytes."""
        with tempfile.TemporaryDirectory(prefix="reloc-repro-") as tmp:
            first = _build(Path(tmp) / "a", "linux-x86_64", "a")
            second = _build(Path(tmp) / "b", "linux-x86_64", "b")
            self.assertEqual(_sha256(first), _sha256(second),
                             "non-reproducible archive bytes")
            self.assertEqual(first.read_bytes(), second.read_bytes(),
                             "archive bytes differ between builds")

    def test_relocation_smoke_in_spaces_path(self) -> None:
        """Regression: unpacked tree relocates to a space-containing dir."""
        with tempfile.TemporaryDirectory(prefix="reloc-smoke-") as tmp:
            work = Path(tmp)
            archive = _build(work / "build", "linux-x86_64", "smoke")
            prefix = work / "dir with spaces" / "deep nested"
            prefix.mkdir(parents=True)
            with tarfile.open(archive, "r:gz") as tar:
                tar.extractall(prefix)
            top = prefix / ("ghc-jvm-%s-linux-x86_64" % VERSION)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            self.assertTrue(launcher.is_file(), "launcher missing after unpack")
            self.assertTrue(os.access(launcher, os.X_OK),
                            "launcher lost executable bit after unpack")
            # Fake java proves GHC_JVM_HOME resolves to the new prefix.
            bindir = work / "fakebin"
            bindir.mkdir()
            probe = bindir / "java"
            probe.write_text(
                '#!/bin/sh\necho "GHC_JVM_HOME=$GHC_JVM_HOME"\n'
                'echo "CP=$2"\n',
                encoding="utf-8")
            probe.chmod(0o755)
            env = dict(os.environ)
            env["PATH"] = str(bindir) + os.pathsep + env.get("PATH", "")
            env.pop("JAVA_HOME", None)
            proc = subprocess.run(
                [str(launcher), "--version"], capture_output=True, text=True,
                timeout=60, env=env, cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated launcher failed: " + proc.stderr[-1000:])
            self.assertIn("GHC_JVM_HOME=%s" % top, proc.stdout,
                          "launcher did not resolve relocated prefix")


class RelocatablePositive(unittest.TestCase):
    def test_all_targets_stage_valid_layouts_and_pass_audit(self) -> None:
        """Positive (+): every target triple stages a valid audited layout."""
        builder = _load_builder()
        with tempfile.TemporaryDirectory(prefix="reloc-targets-") as tmp:
            for target in TARGETS:
                with self.subTest(target=target):
                    stage = Path(tmp) / ("stage-" + target)
                    stage.mkdir()
                    top = builder.stage_tree(stage, VERSION, target)
                    self.assertTrue((top / "bin").is_dir())
                    self.assertTrue((top / "lib").is_dir())
                    self.assertTrue((top / "libexec").is_dir())
                    self.assertTrue((top / "share").is_dir())
                    self.assertTrue((top / "NOTICE").is_file())
                    self.assertTrue((top / "LICENSE").is_file())
                    errors = builder.audit_tree(top, target)
                    self.assertEqual(errors, [],
                                     "audit errors for %s: %r" % (target, errors))
                    launcher = top / "bin" / "jvm-unknown-java25-ghc"
                    mode = launcher.stat().st_mode
                    self.assertTrue(mode & stat.S_IXUSR,
                                    "launcher not executable for " + target)
                    text = launcher.read_text(encoding="utf-8")
                    self.assertIn('dirname -- "$0"', text,
                                  "launcher not self-locating for " + target)
                    if target == "windows-x86_64":
                        self.assertTrue(
                            (top / "bin" / "jvm-unknown-java25-ghc.bat").is_file(),
                            "windows .bat launcher missing")

    def test_all_targets_verify_end_to_end(self) -> None:
        """Positive (+): every target archive passes ``--verify``."""
        with tempfile.TemporaryDirectory(prefix="reloc-verify-") as tmp:
            work = Path(tmp)
            for target in TARGETS:
                with self.subTest(target=target):
                    archive = _build(work / target, target, target)
                    sums = archive.parent / "SHA256SUMS"
                    manifest = Path(str(archive) + ".relocation.json")
                    self.assertTrue(sums.is_file(), "SHA256SUMS missing")
                    self.assertTrue(manifest.is_file(), "manifest missing")
                    proc = _run("--verify", "--archive", str(archive),
                                "--target", target)
                    self.assertEqual(
                        proc.returncode, 0,
                        "--verify failed for %s: %s" % (target, proc.stderr[-2000:]))


class RelocatableNegative(unittest.TestCase):
    def _pack_tampered(self, work: Path, target: str, tamper) -> Path:
        builder = _load_builder()
        stage = work / "stage"
        stage.mkdir()
        top = builder.stage_tree(stage, VERSION, target)
        tamper(top)
        # Pack without the builder's pre-write audit to exercise --verify.
        archive = work / "tampered.tar.gz"
        buf = io.BytesIO()
        with tarfile.open(fileobj=buf, mode="w",
                           format=tarfile.PAX_FORMAT) as tar:
            for info, data in builder._tar_members(
                    top, builder.DEFAULT_MTIME):
                if data is None:
                    tar.addfile(info)
                else:
                    tar.addfile(info, io.BytesIO(data))
        import gzip as _gzip

        archive.write_bytes(
            _gzip.compress(buf.getvalue(), compresslevel=9,
                           mtime=builder.DEFAULT_MTIME))
        return archive

    def _assert_verify_refuses(self, archive: Path, target: str,
                               hint: str) -> None:
        before = sorted(
            p.name for p in archive.parent.iterdir()
            if p.suffix == ".gz")
        proc = _run("--verify", "--archive", str(archive), "--target", target)
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        after = sorted(
            p.name for p in archive.parent.iterdir()
            if p.suffix == ".gz")
        self.assertEqual(before, after,
                         "verify published archive bytes for " + hint)

    def test_nix_store_leak_fails_closed(self) -> None:
        """Negative (-): an injected /nix/store leak refuses with no output."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-leak-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                conf = top / "libexec" / "ghc-jvm" / "runtime.conf"
                conf.write_text(
                    conf.read_text(encoding="utf-8")
                    + "jdk=/nix/store/abc123-jdk-25\n",
                    encoding="utf-8")

            archive = self._pack_tampered(work, "linux-x86_64", tamper)
            builder = _load_builder()
            with tarfile.open(archive, "r:gz") as tar:
                extract = work / "extracted"
                extract.mkdir()
                tar.extractall(extract)
                top = next(p for p in extract.iterdir() if p.is_dir())
                errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(any("/nix/store" in e or "nix" in e.lower()
                                for e in errors),
                            "audit missed /nix/store leak: %r" % (errors,))
            self._assert_verify_refuses(archive, "linux-x86_64",
                                        "a /nix/store leak")

    def test_corrupt_sha256_fails_closed(self) -> None:
        """Negative (-): a corrupt archive digest refuses with no output."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-sha-") as tmp:
            work = Path(tmp)
            archive = _build(work / "build", "linux-x86_64", "sha")
            raw = bytearray(archive.read_bytes())
            raw[len(raw) // 2] ^= 0xFF
            archive.write_bytes(bytes(raw))
            self._assert_verify_refuses(archive, "linux-x86_64",
                                        "a corrupt SHA-256")

    def test_path_traversal_member_fails_closed(self) -> None:
        """Negative (-): a ../escape tar member refuses without extraction."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-trav-") as tmp:
            work = Path(tmp)
            archive = work / "evil.tar.gz"
            buf = io.BytesIO()
            with tarfile.open(fileobj=buf, mode="w") as tar:
                payload = b"escape\n"
                info = tarfile.TarInfo("../escape")
                info.size = len(payload)
                info.mtime = 1704067200
                tar.addfile(info, io.BytesIO(payload))
            import gzip as _gzip

            archive.write_bytes(
                _gzip.compress(buf.getvalue(), compresslevel=9, mtime=1704067200))
            outside = work / "escape"
            if outside.exists():
                outside.unlink()
            self._assert_verify_refuses(archive, "linux-x86_64",
                                        "a path-traversal member")
            self.assertFalse(outside.exists(),
                             "traversal member escaped the prefix")

    def test_python_dependent_launcher_fails_closed(self) -> None:
        """Negative (-): a Python-bound wrapper refuses with no output."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-py-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                launcher = top / "bin" / "jvm-unknown-java25-ghc"
                launcher.write_text(
                    "#!/usr/bin/env python3\nimport sys\nprint('fake')\n",
                    encoding="utf-8")
                launcher.chmod(0o755)

            archive = self._pack_tampered(work, "linux-x86_64", tamper)
            self._assert_verify_refuses(archive, "linux-x86_64",
                                        "a Python-dependent wrapper")


if __name__ == "__main__":
    unittest.main()
