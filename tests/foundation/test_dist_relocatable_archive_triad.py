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

Unzip-and-run relocation slice (``dist-relocatable-archives``):

Regression: no staged ``package.conf.d/*.conf`` unit config or
``share/ghc-jvm/bootlib`` / ``installed-resources`` metadata names a
hardcoded checkout path or a non-``${dbroot}`` absolute database path,
and every directory field expands cleanly under two distinct prefixes.

Positive (+): build one archive, extract it to ``reloc-A``, rename the
directory to ``reloc-B`` (no rewrite step), and — with a failing
``python3`` shim first on ``PATH`` (``INV-COMP-006``) — run
``--print-libdir``, ``ghc-pkg list``, and a multi-module Haskell
compile-and-run (``Helper.hs`` + ``Main.hs`` -> ``Prog.jar`` -> expected
stdout) through the relocated launchers. A fake ``java`` standing in
for ``ghcjvm.compiler.SourceDriver`` proves prefix resolution and
argument passthrough end to end; real backend semantics stay the
province of the compiler suites.

Negative (-): a corrupt ``MANIFEST.sha256`` entry, a unit config with
its ``${dbroot}`` token stripped, and a dropped ``lib/`` JAR each fail
``--verify`` closed with a nonzero diagnostic exit.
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


def _pack_custom(work: Path, target: str, tamper) -> Path:
    """Stage, tamper, and pack without the pre-write audit (for --verify)."""
    builder = _load_builder()
    stage = work / "stage"
    stage.mkdir()
    top = builder.stage_tree(stage, VERSION, target)
    tamper(top)
    archive = work / "custom.tar.gz"
    buf = io.BytesIO()
    with tarfile.open(fileobj=buf, mode="w",
                       format=tarfile.PAX_FORMAT) as tar:
        for info, data in builder._tar_members(top, builder.DEFAULT_MTIME):
            if data is None:
                tar.addfile(info)
            else:
                tar.addfile(info, io.BytesIO(data))
    import gzip as _gzip

    archive.write_bytes(
        _gzip.compress(buf.getvalue(), compresslevel=9,
                       mtime=builder.DEFAULT_MTIME))
    return archive


def _write_failing_python3(bindir: Path) -> None:
    bindir.mkdir(parents=True, exist_ok=True)
    shim = bindir / "python3"
    shim.write_text(
        '#!/bin/sh\n'
        'echo "shadowed python3 must not be used" >&2\n'
        'exit 127\n',
        encoding="utf-8")
    shim.chmod(0o755)


FAKE_JAVA = """\
#!/bin/sh
# Fake JVM standing in for ghcjvm.compiler.SourceDriver in the
# unzip-and-run relocation tests: records GHC_JVM_HOME/argv, emulates
# `--version`, `-o OUT.jar` multi-module compiles, and `.jar` runs.
# Real backend semantics are owned by the compiler suites, not this shim.
log="${FAKE_JAVA_LOG:-/dev/null}"
echo "GHC_JVM_HOME=$GHC_JVM_HOME" >> "$log"
echo "ARGS=$*" >> "$log"
while [ $# -gt 0 ]; do
  case "$1" in
    -cp) shift 2;;
    ghcjvm.compiler.SourceDriver) shift; break;;
    *) break;;
  esac
done
if [ "${1:-}" = "--version" ]; then
  echo "ghc-jvm relocatable 0.1.0 (fake JVM)"
  exit 0
fi
_out=""; _prev=""
for _a in "$@"; do
  if [ "$_prev" = "-o" ]; then _out="$_a"; fi
  _prev="$_a"
done
if [ -n "$_out" ]; then
  for _src in "$@"; do
    case "$_src" in
      *.hs)
        [ -f "$_src" ] \\
          || { echo "fake-java: missing source $_src" >&2; exit 1; };;
    esac
  done
  printf 'fake-jar built from: %s\\n' "$*" > "$_out"
  exit 0
fi
for _a in "$@"; do
  case "$_a" in
    *.jar)
      [ -f "$_a" ] \\
        || { echo "fake-java: missing jar $_a" >&2; exit 1; }
      echo "hello-reloc-B"
      exit 0;;
  esac
done
echo "fake-java: nothing to do: $*" >&2
exit 2
"""


def _write_fake_java(bindir: Path) -> None:
    bindir.mkdir(parents=True, exist_ok=True)
    java = bindir / "java"
    java.write_text(FAKE_JAVA, encoding="utf-8")
    java.chmod(0o755)


class RelocatableDbrootConfRegression(unittest.TestCase):
    def test_no_hardcoded_paths_in_conf_and_metadata(self) -> None:
        """Regression: unit store metadata names no checkout/absolute paths."""
        builder = _load_builder()
        checkout = str(ROOT)
        with tempfile.TemporaryDirectory(prefix="reloc-conf-regress-") as tmp:
            stage = Path(tmp) / "stage"
            stage.mkdir()
            top = builder.stage_tree(stage, VERSION, "linux-x86_64")
            conf_dir = top / "lib" / "package.conf.d"
            confs = sorted(conf_dir.glob("*.conf"))
            self.assertTrue(confs, "no unit configs staged")
            for conf in confs:
                text = conf.read_text(encoding="utf-8")
                rel = conf.relative_to(top).as_posix()
                self.assertNotIn(checkout, text,
                                 "checkout path leaks into " + rel)
                self.assertNotIn("/nix/store", text,
                                 "unrewritten store path in " + rel)
                self.assertIn("${dbroot}", text,
                              rel + " is not ${dbroot}-relocatable")
                for key, value in builder._conf_dir_values(text):
                    self.assertTrue(
                        value.startswith("${dbroot}/"),
                        "%s %s=%r is not ${dbroot}-rooted" % (rel, key, value))
                    for prefix in (str(top) + "-A", str(top) + "-B deep"):
                        resolved = builder.expand_dbroot(value, prefix)
                        self.assertNotIn("${dbroot}", resolved,
                                         "unexpanded token: " + resolved)
                        self.assertTrue(
                            os.path.isabs(resolved),
                            "expansion not absolute: " + resolved)
                        self.assertTrue(
                            resolved.startswith(prefix),
                            "expansion escapes prefix: " + resolved)
            for rel in ("share/ghc-jvm/bootlib/bootlib.index.json",
                        "share/ghc-jvm/bootlib/validation-receipt.json",
                        "share/ghc-jvm/installed-resources",
                        "MANIFEST.sha256"):
                text = (top / rel).read_text(encoding="utf-8")
                self.assertNotIn(checkout, text,
                                 "checkout path leaks into " + rel)
                self.assertNotIn("/nix/store", text,
                                 "unrewritten store path in " + rel)


class RelocatableMovePositive(unittest.TestCase):
    def test_reloc_a_to_b_with_failing_python3(self) -> None:
        """Positive (+): reloc-A renamed to reloc-B runs with no Python."""
        with tempfile.TemporaryDirectory(prefix="reloc-move-") as tmp:
            work = Path(tmp)
            archive = _build(work / "build", "linux-x86_64", "move")
            base = work / "reloc-A"
            base.mkdir()
            with tarfile.open(archive, "r:gz") as tar:
                tar.extractall(base)
            moved = work / "reloc-B"
            os.rename(base / ("ghc-jvm-%s-linux-x86_64" % VERSION), moved)
            launcher = moved / "bin" / "jvm-unknown-java25-ghc"
            pkg = moved / "bin" / "ghc-pkg"
            shimdir = work / "shim"
            _write_failing_python3(shimdir)
            env = dict(os.environ)
            env["PATH"] = (str(shimdir) + os.pathsep
                           + env.get("PATH", ""))
            env.pop("JAVA_HOME", None)
            env.pop("PYTHON", None)
            env.pop("PYTHONPATH", None)
            # --print-libdir is answered by the launcher itself: no JVM,
            # no Python on this path.
            proc = subprocess.run(
                [str(launcher), "--print-libdir"],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated --print-libdir failed: "
                             + proc.stderr[-1000:])
            self.assertEqual(proc.stdout.strip(), str(moved / "lib"),
                             "libdir does not track the renamed prefix")
            proc = subprocess.run(
                [str(pkg), "list"],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated ghc-pkg failed: "
                             + proc.stderr[-1000:])
            self.assertIn("base 4.20.0.0", proc.stdout)
            self.assertIn("rts 1.0.0", proc.stdout)
            # Multi-module compile-and-run through the fake JVM.
            fakedir = work / "fakebin"
            _write_fake_java(fakedir)
            log = work / "fake-java.log"
            env["PATH"] = (str(shimdir) + os.pathsep + str(fakedir)
                           + os.pathsep + env.get("PATH", ""))
            env["FAKE_JAVA_LOG"] = str(log)
            (work / "Helper.hs").write_text(
                "module Helper where\nhelper :: String\n"
                "helper = \"hello-reloc-B\"\n",
                encoding="utf-8")
            (work / "Main.hs").write_text(
                "module Main where\nimport Helper\n"
                "main :: IO ()\nmain = putStrLn helper\n",
                encoding="utf-8")
            out_jar = work / "Prog.jar"
            proc = subprocess.run(
                [str(launcher), "--make",
                 str(work / "Helper.hs"), str(work / "Main.hs"),
                 "-o", str(out_jar)],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated multi-module compile failed: "
                             + proc.stderr[-1000:])
            self.assertTrue(out_jar.is_file(), "Prog.jar was not produced")
            proc = subprocess.run(
                [str(launcher), str(out_jar)],
                capture_output=True, text=True, timeout=60, env=env,
                cwd=str(work))
            self.assertEqual(proc.returncode, 0,
                             "relocated run failed: "
                             + proc.stderr[-1000:])
            self.assertIn("hello-reloc-B", proc.stdout,
                          "relocated run printed no program output")
            self.assertIn("GHC_JVM_HOME=%s" % moved,
                          log.read_text(encoding="utf-8"),
                          "fake JVM did not see the renamed prefix")


class RelocatableUnpackNegative(unittest.TestCase):
    def _assert_verify_refuses(self, archive: Path, hint: str,
                               marker: str = "") -> None:
        proc = _run("--verify", "--archive", str(archive),
                    "--target", "linux-x86_64")
        self.assertNotEqual(proc.returncode, 0,
                            "verifier accepted " + hint)
        if marker:
            self.assertIn(marker, proc.stderr,
                          "diagnostic names no cause for " + hint)

    def test_corrupt_manifest_fails_closed(self) -> None:
        """Negative (-): a corrupt MANIFEST.sha256 refuses with diagnostics."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-manifest-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                manifest = top / "MANIFEST.sha256"
                lines = manifest.read_text(encoding="utf-8").splitlines()
                digest, _, rest = lines[0].partition("  ")
                flipped = ("0" if digest[0] != "0" else "1") + digest[1:]
                lines[0] = flipped + "  " + rest
                manifest.write_text("\n".join(lines) + "\n",
                                    encoding="utf-8")

            archive = _pack_custom(work, "linux-x86_64", tamper)
            self._assert_verify_refuses(archive, "a corrupt MANIFEST.sha256",
                                        "MANIFEST.sha256")

    def test_missing_dbroot_token_fails_closed(self) -> None:
        """Negative (-): a unit config without ${dbroot} refuses closed."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-dbroot-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                conf = top / "lib" / "package.conf.d" / "base-4.20.0.0.conf"
                text = conf.read_text(encoding="utf-8")
                self.assertIn("${dbroot}", text)
                conf.write_text(text.replace("${dbroot}", "/opt/leak"),
                                encoding="utf-8")

            archive = _pack_custom(work, "linux-x86_64", tamper)
            self._assert_verify_refuses(archive, "a missing ${dbroot} token",
                                        "base-4.20.0.0.conf")

    def test_missing_lib_jar_fails_closed(self) -> None:
        """Negative (-): a dropped lib/ JAR refuses closed."""
        with tempfile.TemporaryDirectory(prefix="reloc-neg-jar-") as tmp:
            work = Path(tmp)

            def tamper(top: Path) -> None:
                (top / "lib" / "ghc-on-jvm.jar").unlink()

            archive = _pack_custom(work, "linux-x86_64", tamper)
            self._assert_verify_refuses(archive, "a missing lib/ JAR",
                                        "lib/ghc-on-jvm.jar")


if __name__ == "__main__":
    unittest.main()
