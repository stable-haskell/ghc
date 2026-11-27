# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the zero-Python installed toolchain (INV-COMP-006).

The final shipped toolchain (relocatable ``ghc-jvm-<version>-<target>/``
prefix plus representative native CLI binaries) must run with no Python
runtime dependency: staging an isolated install prefix while poisoned,
failing ``python`` / ``python3`` / ``python3.9`` interceptors sit first on
``PATH`` still succeeds end to end with ``0`` shim hits, and no shipped
wrapper, config, ``ghcd``/``native-cli`` payload, or ``.relocation.json``
manifest may name a Python interpreter or an absolute
``/usr/bin/python3`` / ``/Library/.../Python...`` path.

Regression: an isolated prefix installed under a poisoned ``PATH``
launches ``bin/jvm-unknown-java25-ghc --version`` and the representative
native CLI (``.build/native-cli/bin/mstg-mmc-check --help``) with ``0``
hits on the poisoned shims, and a static scan of every shipped text
payload, the native CLI binary, and the relocation manifest finds no
Python interpreter reference.

Positive (+): the relocated wrapper forwards each of ``--version``,
``-c``, and ``--prune-metadata`` (plus one combined invocation) to the
launch-time ``java`` with ``GHC_JVM_HOME`` pointing at the relocated
prefix; every platform triple stages an audit-clean tree whose archive
passes ``--verify`` with a clean manifest.

Negative (-): injecting a Python shebang launcher, an absolute
``/usr/bin/python3`` config entry, or a ``/Library/Frameworks/Python...``
helper path each fails closed deterministically (audit error plus
nonzero ``--verify`` exit) with zero newly published archive bytes.
"""

from __future__ import annotations

import io
import os
import stat
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "build_relocatable_archive.py"
NATIVE_CLI = ROOT / ".build" / "native-cli" / "bin" / "mstg-mmc-check"

TARGETS = ("darwin-arm64", "linux-x86_64", "linux-arm64", "windows-x86_64")
VERSION = "0.1.0"

# Absolute interpreter markers that must never appear anywhere in shipped
# payloads (comments included); bare "python" is only an offender in live
# code lines, mirroring the builder audit (comments may name the policy).
ABSOLUTE_PYTHON_MARKERS = (
    "/usr/bin/python",
    "/usr/local/bin/python",
    "/opt/python",
    "/library/frameworks/python",
    "/library/python",
)

SHIM_NAMES = ("python", "python3", "python3.9")


def _load_builder():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_relocatable_archive", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    sys.modules["build_relocatable_archive"] = mod
    spec.loader.exec_module(mod)
    return mod


def _run_builder(*args: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [sys.executable, str(SCRIPT), *args],
        cwd=str(ROOT),
        capture_output=True,
        text=True,
        timeout=300,
    )


def _write_poisoned_shims(shimdir: Path, hits: Path) -> None:
    """Failing python/python3/python3.9 interceptors logging every hit."""
    shimdir.mkdir(parents=True, exist_ok=True)
    for name in SHIM_NAMES:
        shim = shimdir / name
        shim.write_text(
            "#!/bin/sh\n"
            'echo "$0 $@" >> "%s"\n'
            'echo "poisoned python interceptor: $0" >&2\n'
            "exit 1\n" % hits,
            encoding="utf-8",
        )
        shim.chmod(0o755)
    hits.write_text("", encoding="utf-8")


def _write_fake_java(bindir: Path) -> None:
    """Launch-time java stand-in echoing GHC_JVM_HOME and argv lines."""
    bindir.mkdir(parents=True, exist_ok=True)
    probe = bindir / "java"
    probe.write_text(
        "#!/bin/sh\n"
        'echo "GHC_JVM_HOME=$GHC_JVM_HOME"\n'
        'for arg in "$@"; do echo "ARG:$arg"; done\n'
        "exit 0\n",
        encoding="utf-8",
    )
    probe.chmod(0o755)


def _poisoned_env(work: Path) -> tuple[dict, Path]:
    """Env with poisoned shims + fake java first on PATH; no JAVA_HOME."""
    shimdir = work / "poison-shims"
    bindir = work / "fakebin"
    hits = work / "python-hits.log"
    _write_poisoned_shims(shimdir, hits)
    _write_fake_java(bindir)
    env = dict(os.environ)
    env["PATH"] = (
        str(shimdir) + os.pathsep + str(bindir)
        + os.pathsep + "/usr/bin" + os.pathsep + "/bin"
    )
    env.pop("JAVA_HOME", None)
    env["ZERO_PYTHON_HITS"] = str(hits)
    return env, hits


def _build_archive(work: Path, target: str, tag: str) -> Path:
    stage = work / ("stage-" + tag)
    archive = work / ("ghc-jvm-%s-%s.tar.gz" % (VERSION, target))
    proc = _run_builder("--target", target, "--archive", str(archive),
                        "--stage-dir", str(stage))
    assert proc.returncode == 0, "build failed: " + proc.stderr[-2000:]
    assert archive.is_file(), "archive missing: " + str(archive)
    return archive


def _install_prefix(work: Path, archive: Path) -> Path:
    prefix = work / "installed prefix" / "deep nested"
    prefix.mkdir(parents=True)
    with tarfile.open(archive, "r:gz") as tar:
        tar.extractall(prefix)
    tops = [p for p in prefix.iterdir() if p.is_dir()]
    assert len(tops) == 1, "expected single top dir: %r" % (tops,)
    return tops[0]


def _hit_count(hits: Path) -> int:
    if not hits.is_file():
        return 0
    return len([l for l in hits.read_text(encoding="utf-8").splitlines()
                if l.strip()])


def _text_payloads(top: Path):
    for path in sorted(top.rglob("*")):
        if path.is_file() and path.suffix not in (".jar",):
            try:
                yield path, path.read_text(encoding="utf-8").lower()
            except UnicodeDecodeError:
                continue


class ZeroPythonInstalledRegression(unittest.TestCase):
    def test_poisoned_path_install_runs_with_zero_shim_hits(self) -> None:
        """Regression: installed wrapper + native CLI run under poisoned PATH."""
        with tempfile.TemporaryDirectory(prefix="zeropy-reg-") as tmp:
            work = Path(tmp)
            archive = _build_archive(work, "linux-x86_64", "reg")
            top = _install_prefix(work, archive)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            self.assertTrue(launcher.is_file(), "launcher missing")
            env, hits = _poisoned_env(work)
            proc = subprocess.run(
                [str(launcher), "--version"], capture_output=True, text=True,
                timeout=60, env=env, cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "wrapper failed under poisoned PATH: "
                             + proc.stderr[-1000:])
            self.assertIn("GHC_JVM_HOME=%s" % top, proc.stdout,
                          "wrapper did not resolve relocated prefix")
            if NATIVE_CLI.is_file() and os.access(NATIVE_CLI, os.X_OK):
                cli = subprocess.run(
                    [str(NATIVE_CLI), "--help"], capture_output=True,
                    text=True, timeout=60, env=env, cwd=str(work))
                self.assertEqual(cli.returncode, 0,
                                 "native CLI failed under poisoned PATH: "
                                 + cli.stderr[-1000:])
            self.assertEqual(_hit_count(hits), 0,
                             "poisoned python shims were invoked")

    def test_no_python_references_in_shipped_tree_and_manifest(self) -> None:
        """Regression: wrappers, native CLI, and manifest name no interpreter."""
        builder = _load_builder()
        with tempfile.TemporaryDirectory(prefix="zeropy-scan-") as tmp:
            work = Path(tmp)
            archive = _build_archive(work, "linux-x86_64", "scan")
            top = _install_prefix(work, archive)
            offenders = []
            for path, lowered in _text_payloads(top):
                rel = path.relative_to(top).as_posix()
                for marker in ABSOLUTE_PYTHON_MARKERS:
                    if marker in lowered:
                        offenders.append("%s: %r" % (rel, marker))
                for line in lowered.splitlines():
                    stripped = line.strip()
                    if (not stripped or stripped.startswith("#")
                            or stripped.startswith("rem ")):
                        continue
                    if "python" in stripped:
                        offenders.append("%s code: %r" % (rel, stripped))
            self.assertEqual(offenders, [],
                             "python references in shipped tree: %r"
                             % (offenders,))
            manifest = archive.parent / (archive.name + ".relocation.json")
            self.assertTrue(manifest.is_file(), "manifest missing")
            lowered_manifest = manifest.read_text(
                encoding="utf-8").lower()
            self.assertNotIn("python", lowered_manifest,
                             "manifest names a Python interpreter")
            for abs_marker in ("/usr/bin", "/library/"):
                self.assertNotIn(abs_marker, lowered_manifest,
                                 "manifest embeds %r" % abs_marker)
            if NATIVE_CLI.is_file():
                blob = NATIVE_CLI.read_bytes().lower()
                for marker in (b"python", b"/usr/bin/python",
                               b"/library/frameworks/python"):
                    self.assertNotIn(marker, blob,
                                     "native CLI embeds %r" % (marker,))


class ZeroPythonInstalledPositive(unittest.TestCase):
    def _run_flags(self, launcher: Path, env: dict, *flags: str):
        return subprocess.run(
            [str(launcher), *flags], capture_output=True, text=True,
            timeout=60, env=env, cwd=str(launcher.parent))

    def test_wrapper_forwards_version_c_prune_metadata(self) -> None:
        """Positive (+): --version, -c, --prune-metadata reach launch java."""
        with tempfile.TemporaryDirectory(prefix="zeropy-flags-") as tmp:
            work = Path(tmp)
            archive = _build_archive(work, "linux-x86_64", "flags")
            top = _install_prefix(work, archive)
            launcher = top / "bin" / "jvm-unknown-java25-ghc"
            env, hits = _poisoned_env(work)
            for flags in (("--version",), ("-c",), ("--prune-metadata",),
                          ("--version", "-c", "--prune-metadata")):
                with self.subTest(flags=flags):
                    proc = self._run_flags(launcher, env, *flags)
                    self.assertEqual(proc.returncode, 0,
                                     "flags %r failed: %s" % (
                                         flags, proc.stderr[-1000:]))
                    self.assertIn("GHC_JVM_HOME=%s" % top, proc.stdout,
                                  "flags %r lost relocated prefix" % (flags,))
                    for flag in flags:
                        self.assertIn("ARG:%s" % flag, proc.stdout,
                                      "flag %r not forwarded" % (flag,))
            self.assertEqual(_hit_count(hits), 0,
                             "poisoned shims hit during flag checks")

    def test_all_targets_verify_with_clean_manifests(self) -> None:
        """Positive (+): every target verifies; manifests stay Python-free."""
        with tempfile.TemporaryDirectory(prefix="zeropy-targets-") as tmp:
            work = Path(tmp)
            for target in TARGETS:
                with self.subTest(target=target):
                    archive = _build_archive(work, target, target)
                    proc = _run_builder("--verify", "--archive",
                                        str(archive), "--target", target)
                    self.assertEqual(proc.returncode, 0,
                                     "--verify failed for %s: %s"
                                     % (target, proc.stderr[-2000:]))
                    manifest = archive.parent / (
                        archive.name + ".relocation.json")
                    lowered = manifest.read_text(
                        encoding="utf-8").lower()
                    self.assertNotIn("python", lowered,
                                     "manifest names Python for " + target)


class ZeroPythonInstalledNegative(unittest.TestCase):
    def _pack_tampered(self, work: Path, tamper) -> Path:
        builder = _load_builder()
        stage = work / "stage"
        stage.mkdir()
        top = builder.stage_tree(stage, VERSION, "linux-x86_64")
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

    def _assert_verify_refuses(self, archive: Path, hint: str) -> None:
        before = sorted(p.name for p in archive.parent.iterdir()
                        if p.suffix == ".gz")
        proc = _run_builder("--verify", "--archive", str(archive),
                            "--target", "linux-x86_64")
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        self.assertTrue(
            "python" in proc.stderr.lower()
            or "verify:" in proc.stderr,
            "refusal is not loud for " + hint + ": " + proc.stderr[-500:])
        after = sorted(p.name for p in archive.parent.iterdir()
                       if p.suffix == ".gz")
        self.assertEqual(before, after,
                         "verify published archive bytes for " + hint)

    def test_python_shebang_launcher_refused(self) -> None:
        """Negative (-): a Python-bound wrapper refuses with no output."""
        with tempfile.TemporaryDirectory(prefix="zeropy-neg-py-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                launcher = top / "bin" / "jvm-unknown-java25-ghc"
                launcher.write_text(
                    "#!/usr/bin/env python3\nimport sys\nprint('fake')\n",
                    encoding="utf-8")
                launcher.chmod(0o755)

            archive = self._pack_tampered(work, tamper)
            builder = _load_builder()
            with tarfile.open(archive, "r:gz") as tar:
                extract = work / "extracted"
                extract.mkdir()
                tar.extractall(extract)
                top = next(p for p in extract.iterdir() if p.is_dir())
                errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(errors, "audit missed Python shebang launcher")
            self._assert_verify_refuses(archive, "a Python-bound wrapper")

    def test_absolute_usr_bin_python3_in_config_refused(self) -> None:
        """Negative (-): /usr/bin/python3 in runtime.conf refuses loudly."""
        with tempfile.TemporaryDirectory(prefix="zeropy-neg-usr-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                conf = top / "libexec" / "ghc-jvm" / "runtime.conf"
                conf.write_text(
                    conf.read_text(encoding="utf-8")
                    + "interpreter=/usr/bin/python3\n",
                    encoding="utf-8")

            builder = _load_builder()
            stage = work / "audit-stage"
            stage.mkdir()
            top = builder.stage_tree(stage, VERSION, "linux-x86_64")
            tamper(top)
            errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(
                any("INV-COMP-006" in e for e in errors),
                "audit missed /usr/bin/python3 leak: %r" % (errors,))
            archive = self._pack_tampered(work, tamper)
            self._assert_verify_refuses(
                archive, "an absolute /usr/bin/python3 config entry")

    def test_library_python_framework_path_refused(self) -> None:
        """Negative (-): /Library/...Python... helper path refuses loudly."""
        with tempfile.TemporaryDirectory(prefix="zeropy-neg-lib-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                settings = top / "share" / "ghc-jvm" / "settings"
                settings.write_text(
                    settings.read_text(encoding="utf-8")
                    + "helper=/Library/Frameworks/Python.framework"
                      "/Versions/3.9/bin/python3\n",
                    encoding="utf-8")

            builder = _load_builder()
            stage = work / "audit-stage"
            stage.mkdir()
            top = builder.stage_tree(stage, VERSION, "linux-x86_64")
            tamper(top)
            errors = builder.audit_tree(top, "linux-x86_64")
            self.assertTrue(
                any("INV-COMP-006" in e for e in errors),
                "audit missed /Library Python leak: %r" % (errors,))
            archive = self._pack_tampered(work, tamper)
            self._assert_verify_refuses(
                archive, "a /Library Python framework helper path")


if __name__ == "__main__":
    unittest.main()
