# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w263-09: Linux-9 JAR-lane setup/verify.

Owned scope (exactly these two files, nothing else):

    scripts/linux9_jar_lane_setup.py
    tests/foundation/test_perf_w263_linux9_jar_lane_triad.py (this file)

Defect: on ``x86_64-linux-9`` the stratified perf runner
(``scripts/run_linux9_stratified_perf.py --variants
temurin-jar,graal-jar``) cannot pair the JAR lane live because
nothing builds/verifies the lane it needs: the three
``.build/jvm/ghc-jvm-{rts,validator,compiler}.jar`` artifacts, an
executable ghc-style ``jvm-unknown-java25-ghc`` driver (installed or
``.build/native-cli`` build -- never
``canonical-multibackend-compile``, which rejects ``--target jvm``),
and a JDK 25 (Temurin/Graal) runtime. Missing pieces surfaced
downstream as missing-jar failures or spurious ``unknown --target:
jvm`` compile errors instead of one fail-closed ``MISSING_JAR_LANE``
diagnosis naming the exact artifact to build.

Triad layout (INV-QUAL-007):

* regression: without the setup script there is no verified lane
  to hand the runner -- the script must exist, import, and its
  ``--jar-compiler`` recommendation must resolve through the real
  runner's ``discover_jar_compiler`` / ``resolve_jar_cmd`` with no
  ``--target`` ever emitted;
* positive (+): a complete fake lane (real-zip jars, fake
  ``jvm-unknown-java25-ghc`` in-tree, fake Temurin/Graal JDK 25)
  passes ``--check`` with exact SHA-256 digests and a deterministic
  INV-COMP-008 epoch; ``--dry-run`` prints the build plan without
  mutating anything; ``--build`` against a fake ``make`` produces
  the lane end-to-end; the native-cli ``-native`` candidate and a
  Graal-flavoured JDK 25 both resolve;
* negative (-): a missing/empty jar, a missing or non-executable
  jar compiler, a set-but-unresolvable ``LINUX9_JAR_COMPILER``, a
  ``canonical-multibackend-compile`` masquerading as the jar
  compiler, a JDK 21 runtime, a nonexistent ``--repo-root``, and a
  protected ``--json-out`` (``perf-history.json``) all fail closed
  (exit 2, ``MISSING_JAR_LANE`` diagnostics, no recommendations, no
  synthetic runs -- INV-TEST-004).

No Java compilation is needed (fake shell/python drivers), so no
``cached_javac`` use arises; no real ``make``/GHC runs either.
"""

from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import subprocess
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
SETUP = SCRIPTS / "linux9_jar_lane_setup.py"
RUNNER = SCRIPTS / "run_linux9_stratified_perf.py"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

JAR_NAMES = ("ghc-jvm-rts.jar", "ghc-jvm-validator.jar",
             "ghc-jvm-compiler.jar")

FAKE_COMPILER = "#!/bin/sh\necho 'jvm-unknown-java25-ghc (fake)'\n"


def _load_setup():
    spec = importlib.util.spec_from_file_location(
        "linux9_jar_lane_setup", SETUP)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _write_exe(path: Path, text: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    path.chmod(0o755)
    return path


def _write_jar(path: Path, payload: str) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w") as zf:
        zf.writestr("META-INF/MANIFEST.MF", "Manifest-Version: 1.0\n")
        zf.writestr("Payload.class", payload)
    return path


def _fake_jdk(root: Path, version_line: str) -> Path:
    """Fake JDK home whose bin/java prints *version_line* to stderr."""
    java_home = root / "jdk"
    script = (
        "#!/bin/sh\n"
        "if [ \"$1\" = \"-version\" ]; then\n"
        f"  echo '{version_line}' >&2\n"
        "fi\n"
        "exit 0\n"
    )
    _write_exe(java_home / "bin" / "java", script)
    return java_home


TEMURIN_25 = ('openjdk version "25.0.3" 2026-04-21 LTS\n'
              "OpenJDK Runtime Environment Temurin-25.0.3+9 "
              "(build 25.0.3+9-LTS)")
GRAAL_25 = ('openjdk version "25.0.3" 2026-04-21 LTS\n'
            "OpenJDK Runtime Environment GraalVM-25.0.3+9 "
            "(build 25.0.3+9-LTS)")
JDK_21 = ('openjdk version "21.0.5" 2024-10-15 LTS\n'
          "OpenJDK Runtime Environment Temurin-21.0.5+11 "
          "(build 21.0.5+11-LTS)")


def _complete_lane(root: Path, *, version_line: str = TEMURIN_25,
                   compiler_rel: Path | None = None) -> Path:
    """Plant jars + jar compiler + JDK; return the compiler path."""
    for name in JAR_NAMES:
        _write_jar(root / ".build" / "jvm" / name, f"payload-{name}")
    rel = compiler_rel or (Path(".build") / "install" / "bin"
                           / "jvm-unknown-java25-ghc")
    compiler = _write_exe(root / rel, FAKE_COMPILER)
    _fake_jdk(root, version_line)
    return compiler


def _env(root: Path, extra: dict[str, str] | None = None,
         ) -> dict[str, str]:
    env = dict(os.environ)
    env.pop("LINUX9_JAR_COMPILER", None)
    env["JAVA_HOME"] = str(root / "jdk")
    # Keep PATH lookup of `java` from leaking a host JDK into lanes
    # whose fake JAVA_HOME must win or fail.
    env["PATH"] = os.pathsep.join(
        p for p in env.get("PATH", "").split(os.pathsep) if "jdk" not in p)
    if extra:
        env.update(extra)
    return env


def _run_cli(*argv: str, env: dict[str, str]) -> subprocess.CompletedProcess:
    return subprocess.run([sys.executable, str(SETUP), *argv],
                          capture_output=True, text=True, timeout=120,
                          cwd=str(ROOT), env=env)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class RegressionTests(unittest.TestCase):
    def test_setup_script_exists_and_imports(self) -> None:
        """Regression: before this slice the lane had no setup/
        verify entrypoint at all -- importing it failed."""
        self.assertTrue(SETUP.is_file(),
                        "scripts/linux9_jar_lane_setup.py missing")
        module = _load_setup()
        for attr in ("main", "verify_lane", "sha256_file",
                     "parse_java_major", "resolve_jar_compiler"):
            self.assertTrue(hasattr(module, attr), attr)

    def test_recommendation_pairs_through_real_runner(self) -> None:
        """Regression (the live defect): the setup script's exact
        ``--jar-compiler`` recommendation must resolve through the
        real stratified runner and produce a ghc-style argv with
        NO ``--target`` for both jar variants -- never the
        canonical-multibackend ``--target jvm`` trap."""
        import run_linux9_stratified_perf as runner  # noqa: E402
        with tempfile.TemporaryDirectory(prefix="w263-reg-") as tmp:
            root = Path(tmp)
            compiler = _complete_lane(root)
            proc = _run_cli("--check", "--repo-root", str(root),
                            env=_env(root))
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            self.assertIn(f"--jar-compiler {compiler}", proc.stdout)
            self.assertNotIn("canonical-multibackend-compile",
                             proc.stdout)
            resolved = runner.discover_jar_compiler(str(compiler))
            self.assertEqual(resolved, str(compiler))
            for variant in ("temurin-jar", "graal-jar"):
                cmd = runner.resolve_jar_cmd(
                    variant, Path("bench/Main.hs"), Path("prog.jar"),
                    jar_compiler=resolved,
                    harness_dir=Path("benchmarks/harness"))
                assert cmd is not None
                self.assertNotIn("--target", cmd)
                self.assertTrue(cmd[cmd.index("-o") + 1]
                                .endswith(".jar"))


class PositiveTests(unittest.TestCase):
    def test_check_complete_lane_exact_sha_and_epoch(self) -> None:
        """Positive: --check passes; per-jar SHA-256 in the JSON
        report matches independent hashlib digests; the
        INV-COMP-008 epoch is deterministic across runs and binds
        jar bytes (changing a jar changes the epoch)."""
        with tempfile.TemporaryDirectory(prefix="w263-pos-") as tmp:
            root = Path(tmp)
            compiler = _complete_lane(root)
            reports = []
            for run in ("one", "two"):
                out = root / f"lane-{run}.json"
                proc = _run_cli("--check", "--repo-root", str(root),
                                "--json-out", str(out), env=_env(root))
                self.assertEqual(proc.returncode, 0,
                                 f"{proc.stdout}\n{proc.stderr}")
                reports.append(json.loads(out.read_text("utf-8")))
            report = reports[0]
            self.assertTrue(report["ok"])
            self.assertEqual(report["synthetic_runs"], 0)
            self.assertEqual(report["host_label"], "x86_64-linux-9")
            self.assertEqual(report["jdk"]["major"], 25)
            self.assertIn("temurin", report["jdk"]["vendor"])
            by_name = {j["name"]: j for j in report["jars"]}
            self.assertEqual(sorted(by_name), sorted(JAR_NAMES))
            for name in JAR_NAMES:
                jar = root / ".build" / "jvm" / name
                self.assertTrue(by_name[name]["present"], name)
                self.assertEqual(by_name[name]["sha256"], _sha256(jar))
                self.assertEqual(by_name[name]["size_bytes"],
                                 jar.stat().st_size)
            self.assertEqual(report["jar_compiler"]["resolved"],
                             str(compiler))
            rec = report["recommendations"]
            self.assertEqual(rec["jar_compiler_arg"],
                             f"--jar-compiler {compiler}")
            self.assertIn(str(compiler.parent), rec["path_export"])
            self.assertEqual(reports[0]["epoch_sha256"],
                             reports[1]["epoch_sha256"])
            self.assertEqual(len(report["epoch_sha256"]), 64)
            # Stale-byte guard: mutating a jar must move the epoch.
            _write_jar(root / ".build" / "jvm" / "ghc-jvm-rts.jar",
                       "payload-changed")
            out3 = root / "lane-three.json"
            proc = _run_cli("--check", "--repo-root", str(root),
                            "--json-out", str(out3), env=_env(root))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertNotEqual(
                json.loads(out3.read_text("utf-8"))["epoch_sha256"],
                report["epoch_sha256"])

    def test_native_cli_native_candidate_resolves(self) -> None:
        """Positive: a compiler present only as the native-cli
        build (``.build/native-cli/bin/...-native``) resolves."""
        with tempfile.TemporaryDirectory(prefix="w263-pos-") as tmp:
            root = Path(tmp)
            compiler = _complete_lane(
                root,
                compiler_rel=(Path(".build") / "native-cli" / "bin"
                              / "jvm-unknown-java25-ghc-native"))
            proc = _run_cli("--check", "--repo-root", str(root),
                            env=_env(root))
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            self.assertIn(f"--jar-compiler {compiler}", proc.stdout)

    def test_graal_jdk25_detected(self) -> None:
        """Positive: GraalVM JDK 25 is accepted as the jar-lane
        runtime for ``graal-jar`` (vendor reported, major 25)."""
        with tempfile.TemporaryDirectory(prefix="w263-pos-") as tmp:
            root = Path(tmp)
            _complete_lane(root, version_line=GRAAL_25)
            out = root / "lane.json"
            proc = _run_cli("--check", "--repo-root", str(root),
                            "--json-out", str(out), env=_env(root))
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            report = json.loads(out.read_text("utf-8"))
            self.assertEqual(report["jdk"]["major"], 25)
            self.assertIn("graal", report["jdk"]["vendor"])

    def test_dry_run_prints_plan_without_mutating(self) -> None:
        """Positive: --dry-run on an EMPTY repo prints the exact
        build plan (make jvm + jar compiler) and creates nothing."""
        with tempfile.TemporaryDirectory(prefix="w263-pos-") as tmp:
            root = Path(tmp)
            _fake_jdk(root, TEMURIN_25)
            proc = _run_cli("--dry-run", "--repo-root", str(root),
                            env=_env(root))
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            self.assertIn("make", proc.stdout)
            self.assertIn("jvm", proc.stdout)
            self.assertIn("jvm-unknown-java25-ghc", proc.stdout)
            self.assertIn("MISSING_JAR_LANE", proc.stdout + proc.stderr)
            self.assertFalse((root / ".build").exists(),
                             "dry-run must not build anything")

    def test_build_with_fake_make_produces_lane(self) -> None:
        """Positive boundary/end-to-end: --build drives
        ``make jvm`` (fake make plants the jars) then verifies."""
        with tempfile.TemporaryDirectory(prefix="w263-pos-") as tmp:
            root = Path(tmp)
            compiler = _complete_lane(root)
            # Remove jars; the fake make recreates them.
            for name in JAR_NAMES:
                (root / ".build" / "jvm" / name).unlink()
            fake_make = (
                "#!/bin/sh\n"
                "# args: -C <root> jvm\n"
                "root=\"$2\"\n"
                "for n in ghc-jvm-rts.jar ghc-jvm-validator.jar "
                "ghc-jvm-compiler.jar; do\n"
                "  echo \"built-$n\" > \"$root/.build/jvm/$n\"\n"
                "done\n"
            )
            _write_exe(root / "fakebin" / "make", fake_make)
            env = _env(root, {"PATH": str(root / "fakebin")
                              + os.pathsep + os.environ.get("PATH", "")})
            out = root / "lane.json"
            proc = _run_cli("--build", "--repo-root", str(root),
                            "--json-out", str(out), env=env)
            self.assertEqual(proc.returncode, 0,
                             f"{proc.stdout}\n{proc.stderr}")
            report = json.loads(out.read_text("utf-8"))
            self.assertTrue(report["ok"], report["diagnostics"])
            self.assertEqual(report["jar_compiler"]["resolved"],
                             str(compiler))


class NegativeTests(unittest.TestCase):
    def _expect_missing(self, root: Path, *argv: str,
                        env_extra: dict[str, str] | None = None,
                        ) -> dict:
        out = root / "lane.json"
        proc = _run_cli(*argv, "--repo-root", str(root),
                        "--json-out", str(out),
                        env=_env(root, env_extra))
        self.assertEqual(proc.returncode, 2,
                         f"{proc.stdout}\n{proc.stderr}")
        text = proc.stdout + proc.stderr
        self.assertIn("MISSING_JAR_LANE", text)
        report = json.loads(out.read_text("utf-8"))
        self.assertFalse(report["ok"])
        self.assertEqual(report["synthetic_runs"], 0)
        self.assertIsNone(
            report["recommendations"]["jar_compiler_arg"])
        return report

    def test_missing_jar_fails_closed(self) -> None:
        """Negative: one missing jar -> exit 2 naming it; no
        recommendation is emitted for an incomplete lane."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            (root / ".build" / "jvm" / "ghc-jvm-validator.jar").unlink()
            report = self._expect_missing(root, "--check")
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("MISSING_JAR", codes)
            text = json.dumps(report)
            self.assertIn("ghc-jvm-validator.jar", text)

    def test_empty_jar_fails_closed(self) -> None:
        """Negative: a zero-byte jar is refused (present-but-empty
        is not a lane artifact)."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            (root / ".build" / "jvm" / "ghc-jvm-rts.jar").write_bytes(b"")
            report = self._expect_missing(root, "--check")
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("EMPTY_JAR", codes)

    def test_missing_jar_compiler_fails_closed(self) -> None:
        """Negative: jars + JDK fine but no executable
        jvm-unknown-java25-ghc anywhere -> MISSING_JAR_COMPILER."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            (root / ".build" / "install" / "bin"
             / "jvm-unknown-java25-ghc").unlink()
            report = self._expect_missing(root, "--check")
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("MISSING_JAR_COMPILER", codes)

    def test_non_executable_jar_compiler_refused(self) -> None:
        """Negative: a non-executable driver file never resolves
        (mirrors the runner's X_OK gate)."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            compiler = _complete_lane(root)
            compiler.chmod(0o644)
            report = self._expect_missing(root, "--check")
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("MISSING_JAR_COMPILER", codes)

    def test_set_but_unresolvable_env_fails_closed(self) -> None:
        """Negative: LINUX9_JAR_COMPILER set-but-missing refuses
        instead of silently falling through to a valid in-tree
        compiler (runner parity, INV-COMP-008 fail-closed)."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            report = self._expect_missing(
                root, "--check",
                env_extra={"LINUX9_JAR_COMPILER":
                           str(root / "no-such-jvm-ghc")})
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("UNRESOLVABLE_JAR_COMPILER_ENV", codes)

    def test_canonical_multibackend_compile_never_recommended(
            self) -> None:
        """Negative: canonical-multibackend-compile (clr|wasmgc|
        llvm-pb only) named via env is FORBIDDEN as jar compiler --
        recommending it re-creates the ``--target jvm`` defect."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            cmc = _write_exe(
                root / "bin" / "canonical-multibackend-compile",
                FAKE_COMPILER)
            report = self._expect_missing(
                root, "--check",
                env_extra={"LINUX9_JAR_COMPILER": str(cmc)})
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("FORBIDDEN_JAR_COMPILER", codes)
            self.assertNotIn("canonical-multibackend-compile",
                             str(report["recommendations"]))

    def test_jdk21_fails_closed(self) -> None:
        """Negative: a JDK 21 runtime is refused with the found
        major named (want JDK 25 Temurin/Graal)."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root, version_line=JDK_21)
            report = self._expect_missing(root, "--check")
            codes = {d["code"] for d in report["diagnostics"]}
            self.assertIn("MISSING_JDK25", codes)
            self.assertEqual(report["jdk"]["major"], 21)

    def test_nonexistent_repo_root_refused(self) -> None:
        """Negative: --repo-root naming nothing exits 2 and
        writes no build outputs."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _fake_jdk(root, TEMURIN_25)
            missing = root / "no-such-repo"
            proc = _run_cli("--check", "--repo-root", str(missing),
                            env=_env(root))
            self.assertEqual(proc.returncode, 2,
                             f"{proc.stdout}\n{proc.stderr}")
            self.assertIn("MISSING_JAR_LANE",
                          proc.stdout + proc.stderr)
            self.assertFalse(missing.exists())

    def test_protected_json_out_refused(self) -> None:
        """Negative: --json-out perf-history.json is refused
        (exit 2, file not written) -- INV-TEST-004 provenance
        files are never setup-script outputs."""
        with tempfile.TemporaryDirectory(prefix="w263-neg-") as tmp:
            root = Path(tmp)
            _complete_lane(root)
            target = root / "perf-history.json"
            proc = _run_cli("--check", "--repo-root", str(root),
                            "--json-out", str(target), env=_env(root))
            self.assertEqual(proc.returncode, 2,
                             f"{proc.stdout}\n{proc.stderr}")
            self.assertFalse(target.exists())


if __name__ == "__main__":
    unittest.main()
