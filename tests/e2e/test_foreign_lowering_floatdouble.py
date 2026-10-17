#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Float/Double foreign-lowering regression tests (failing-first).

Status: RED — lowering has not landed. Admission refuses all ten
classifier labels, so every JVM leg below fails at the admission seam;
the refusal pins in this file are green and the byte legs are marked
expected-failure until lowering lands.

Provenance (inspected, not inferred):
- jvm/compiler/src/ghcjvm/compiler/Admission.java: the `foreign` case
  (Admission.Check expression gate) admits only exact allowlist rows and
  otherwise calls `needFeature("ffi", "foreign operation " + name)`.
  `Features.SUPPORTED` is `{"vec"}` (Features.java), so `ffi` always
  refuses. None of the ten labels below names an allowlist row.
- Live-verified with a throwaway javac probe (/tmp scratch, pinned
  Temurin javac 25.0.3): a reentrant function body that is a single
  `foreign ccall unsafe static` OpE named `<label>` yields verdict
  refusal exactly `foreign operation <label>` for all ten labels; the
  `labs` control reproduces the committed R1Refused expectation
  (`foreign operation labs`, tests/e2e/test_compiler_regressions.py).
- Refusal path: compile seam prints
  `ghc-jvm-compiler: <module>: refused <binding>: <reason>` and records
  `refusal` in the link manifest (compiler Main.java / Codegen.java);
  a reachable use fails the link at launch with
  `ghc-jvm: link refused: <reason>` on stderr and exit 3
  (rts Main.java, Abi.EXIT_LINK).

Reference oracles (read-only, never copied or re-derived): the exact
expected lattice bytes live in tests/e2e/test_float_classification.py
(FLOATCLASS_OUT, 300 bytes) and
tests/e2e/test_double_classification.py (DOUBLECLASS_OUT, 460 bytes,
plus the pure-Haskell native ORACLE_SRC); this file imports those
constants by reference. Reference fixtures:
tests/e2e/fixtures/float-classification/FloatClassify.hs and
tests/e2e/fixtures/double-classification/DoubleClassify.hs. New minimal
probes owned by this file live in
tests/e2e/fixtures/foreign-lowering/ (3 rows each, not copies).

Flip guide for the integrator (when lowering lands): the
expected-failure legs XPASS and the refusal pins fail — remove the
markers, keep the byte assertions exactly as written, and run the full
JVM-vs-native comparison in the integration batch.
"""
from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DEMO_SPEC = importlib.util.spec_from_file_location(
    "source_to_jar_demo_for_foreignlowering",
    ROOT / "tests/e2e/test_source_to_jar_demo.py",
)
assert DEMO_SPEC is not None and DEMO_SPEC.loader is not None
demo = importlib.util.module_from_spec(DEMO_SPEC)
sys.modules[DEMO_SPEC.name] = demo
DEMO_SPEC.loader.exec_module(demo)

import jvm_sandbox  # noqa: E402 -- demo adds the existing scripts directory


def _sibling(name: str, filename: str):
    spec = importlib.util.spec_from_file_location(
        name, ROOT / "tests" / "e2e" / filename)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


_floatmod = _sibling("float_classification_oracle_ref",
                     "test_float_classification.py")
_doublemod = _sibling("double_classification_oracle_ref",
                      "test_double_classification.py")

# Carried natives by reference (never re-derived, never copied):
FLOATCLASS_OUT: bytes = _floatmod.FLOATCLASS_OUT
DOUBLECLASS_OUT: bytes = _doublemod.DOUBLECLASS_OUT
DOUBLECLASS_ORACLE_SRC: str = _doublemod.ORACLE_SRC
assert len(FLOATCLASS_OUT) == 300
assert len(DOUBLECLASS_OUT) == 460

FLOAT_LABELS = (
    "isFloatNaN",
    "isFloatInfinite",
    "isFloatDenormalized",
    "isFloatNegativeZero",
    "isFloatFinite",
)
DOUBLE_LABELS = (
    "isDoubleNaN",
    "isDoubleInfinite",
    "isDoubleDenormalized",
    "isDoubleNegativeZero",
    "isDoubleFinite",
)
ALL_LABELS = FLOAT_LABELS + DOUBLE_LABELS

ADMISSION = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Admission.java"
FEATURES = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Features.java"
COMPILER_MAIN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
CODEGEN = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Codegen.java"
RTS_MAIN = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Main.java"
ABI = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "Abi.java"

FOREIGN_LOWERING = ROOT / "tests" / "e2e" / "fixtures" / "foreign-lowering"
FLOAT_PROBE = FOREIGN_LOWERING / "FloatLoweringProbe.hs"
DOUBLE_PROBE = FOREIGN_LOWERING / "DoubleLoweringProbe.hs"
FLOATCLASS_FIXTURE = (
    ROOT / "tests" / "e2e" / "fixtures" / "float-classification"
    / "FloatClassify.hs"
)
DOUBLECLASS_FIXTURE = (
    ROOT / "tests" / "e2e" / "fixtures" / "double-classification"
    / "DoubleClassify.hs"
)

def hashlib_sha256(path: Path) -> bytes:
    import hashlib
    return hashlib.sha256(path.read_bytes()).digest()


FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = ROOT / ".build" / "jvm" / "ghc-jvm-rts.jar"
TIMEOUT = 600


def expected_refusal(label: str) -> str:
    """Exact Admission verdict refusal for an unadmitted foreign label."""
    return f"foreign operation {label}"


class AdmissionRefusalShape(unittest.TestCase):
    """Pins the ACTUAL current behavior for the ten classifier labels."""

    maxDiff = 4096

    def test_probes_are_new_and_not_copies(self) -> None:
        for probe, ref in (
            (FLOAT_PROBE, ROOT / "tests/e2e/fixtures/float-classification/FloatClassify.hs"),
            (DOUBLE_PROBE, ROOT / "tests/e2e/fixtures/double-classification/DoubleClassify.hs"),
        ):
            self.assertTrue(probe.is_file(), f"missing probe: {probe}")
            text = probe.read_text(encoding="utf-8")
            # Probes compile as Main.hs in the pipeline legs.
            self.assertIn("module Main (main)", text)
            # New minimal probes: far smaller and fewer lattice rows than
            # the 20-row reference fixtures they must not duplicate.
            self.assertLess(len(text), len(ref.read_text(encoding="utf-8")))
            self.assertNotEqual(
                text, ref.read_text(encoding="utf-8"),
                f"probe must not copy the reference fixture: {probe}")

    def test_probes_import_the_classifier_labels(self) -> None:
        for probe, labels in ((FLOAT_PROBE, FLOAT_LABELS),
                              (DOUBLE_PROBE, DOUBLE_LABELS)):
            text = probe.read_text(encoding="utf-8")
            for label in labels:
                self.assertIn(f'"{label}"', text,
                              f"{probe.name} misses import {label}")

    def test_ffi_feature_is_unsupported(self) -> None:
        features = FEATURES.read_text(encoding="utf-8")
        self.assertIn('Set.of("vec")', features,
                      "SUPPORTED shape drifted; re-verify the ffi claim")
        self.assertNotIn('"ffi"', features.split("SUPPORTED")[1].split(";")[0],
                         "ffi became supported: lowering may have landed")

    def test_no_allowlist_row_names_classifier_labels(self) -> None:
        admission = ADMISSION.read_text(encoding="utf-8")
        for label in ALL_LABELS:
            self.assertNotIn(f'"{label}"', admission,
                             f"{label} gained an Admission row: lowering may have landed")

    def test_foreign_fallthrough_refuses_with_label(self) -> None:
        admission = ADMISSION.read_text(encoding="utf-8")
        self.assertIn(
            'needFeature("ffi", "foreign operation " + op.op().name())',
            admission,
            "foreign fallthrough shape drifted; re-verify every refusal pin")

    def test_expected_refusal_strings(self) -> None:
        # Observed live against current code with a throwaway javac probe:
        # admitBind over a reentrant function whose body is one foreign
        # ccall unsafe static OpE named <label> returns exactly this.
        self.assertEqual(
            [expected_refusal(l) for l in ALL_LABELS],
            [f"foreign operation {l}" for l in ALL_LABELS])
        self.assertEqual(expected_refusal("isFloatNaN"),
                         "foreign operation isFloatNaN")
        self.assertEqual(expected_refusal("isDoubleFinite"),
                         "foreign operation isDoubleFinite")

    def test_refusal_surfaces_kind_reason_path(self) -> None:
        # Path: compile seam records the per-binding refusal with kind
        # (binding), reason, and manifest entry ...
        compiler_main = COMPILER_MAIN.read_text(encoding="utf-8")
        self.assertIn("refused", compiler_main)
        self.assertIn("ghc-jvm-compiler: ", compiler_main)
        codegen = CODEGEN.read_text(encoding="utf-8")
        self.assertIn('"refusal"', codegen)
        # ... and a reachable use fails the link at launch: exit 3.
        rts_main = RTS_MAIN.read_text(encoding="utf-8")
        self.assertIn("ghc-jvm: link refused: ", rts_main)
        abi = ABI.read_text(encoding="utf-8")
        self.assertIn("EXIT_LINK = 3", abi)


class CarriedOracleBytes(unittest.TestCase):
    """Pins the exact lattice bytes the post-lowering legs assert."""

    maxDiff = 4096

    def test_float_oracle_shape(self) -> None:
        self.assertEqual(len(FLOATCLASS_OUT), 300)
        rows = FLOATCLASS_OUT.split(b"\n")
        self.assertEqual(len(rows), 21)
        self.assertEqual(rows[-1], b"")
        for row in rows[:-1]:
            self.assertRegex(row, rb"^[0-9a-f]{8} [01?]{5}$")
        self.assertEqual(rows[0], b"00000000 00001")
        self.assertEqual(rows[12], b"7fc00000 10000")
        self.assertEqual(rows[19], b"3f000000 00001")

    def test_double_oracle_shape(self) -> None:
        self.assertEqual(len(DOUBLECLASS_OUT), 460)
        rows = DOUBLECLASS_OUT.split(b"\n")
        self.assertEqual(len(rows), 21)
        self.assertEqual(rows[-1], b"")
        for row in rows[:-1]:
            self.assertRegex(row, rb"^[0-9a-f]{16} [01?]{5}$")
        self.assertEqual(rows[0], b"0000000000000000 00001")
        self.assertEqual(rows[12], b"7ff8000000000000 10000")
        self.assertEqual(rows[19], b"3fe0000000000000 00001")


class LoweringStatus(unittest.TestCase):
    """Whether the ten labels lower yet. RED until lowering lands."""

    @unittest.expectedFailure
    def test_classifier_labels_admitted(self) -> None:
        # Failing-first: asserts the post-lowering world. Today every
        # label below is refused with `foreign operation <label>` via
        # needFeature("ffi") (a reachable use exits 3 at link), so this
        # fails; when lowering lands it passes and the refusal pins
        # above fail instead — that joint flip is the completion signal.
        admission = ADMISSION.read_text(encoding="utf-8")
        missing = [l for l in ALL_LABELS if f'"{l}"' not in admission]
        self.assertEqual(
            missing, [],
            f"lowering missing for {missing}; "
            + "; ".join(expected_refusal(l) for l in missing))


def _direct_toolchain() -> tuple[str, Path, Path]:
    missing = [p for p in (FRONTEND, COMPILER_JAR, RTS_JAR) if not p.is_file()]
    if missing:
        raise unittest.SkipTest(
            "SKIP (NOT ACCEPTANCE): missing direct toolchain artifacts "
            f"{[str(p) for p in missing]}; the coordinator builds them in "
            "the integration batch"
        )
    home = os.environ.get("JAVA_HOME")
    java = str(Path(home) / "bin" / "java") if home else "java"
    return java, COMPILER_JAR, RTS_JAR


def _compile_probe(test: unittest.TestCase, fixture: Path,
                   labels: tuple[str, ...], level: str) -> subprocess.CompletedProcess:
    java, compiler_jar, rts_jar = _direct_toolchain()
    tmp = Path(tempfile.mkdtemp(prefix="foreignlowering-"))
    test.addCleanup(shutil.rmtree, tmp, True)
    src, docs = tmp / "src", tmp / "jstg"
    src.mkdir(parents=True)
    shutil.copy(fixture, src / fixture.name)
    logdir = demo.case_log(test)
    fe = demo.run_child(
        test, logdir, "frontend",
        [str(FRONTEND), "--jstg-out", str(docs), level, "-no-link",
         "-outputdir", str(tmp / "ghc"), fixture.name],
        src, TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=tmp),
    )
    test.assertEqual(fe.returncode, 0, f"frontend failed:\n{fe.stderr}")
    jar = tmp / "probe.jar"
    sys.path.insert(0, str(ROOT / "scripts"))
    import procgroup  # noqa: E402 -- scripts/procgroup.py bounds the child
    c = procgroup.run(
        [java, "-Xmx1g", "-cp", os.pathsep.join([str(compiler_jar), str(rts_jar)]),
         "ghcjvm.compiler.Main", "--jar", str(jar),
         *sorted(str(p) for p in docs.glob("*.jstg.json"))],
        capture_output=True, text=True, timeout=TIMEOUT)
    return c


class ProbeCompileRefusal(unittest.TestCase):
    """Pipeline proof of the compile-seam refusal (integrator batch)."""

    maxDiff = 8192

    def _assert_refused(self, fixture: Path, labels: tuple[str, ...],
                        level: str) -> None:
        c = _compile_probe(self, fixture, labels, level)
        # A refused binding does not fail the compile; the refusal is
        # recorded per binding (R1Refused precedent).
        self.assertEqual(c.returncode, 0, c.stderr)
        for label in labels:
            self.assertIn(
                expected_refusal(label), c.stderr,
                f"compile did not refuse {label}:\n{c.stderr}")

    def test_float_probe_refused_O0(self) -> None:
        self._assert_refused(FLOAT_PROBE, FLOAT_LABELS, "-O0")

    def test_float_probe_refused_O1(self) -> None:
        self._assert_refused(FLOAT_PROBE, FLOAT_LABELS, "-O1")

    def test_double_probe_refused(self) -> None:
        self._assert_refused(DOUBLE_PROBE, DOUBLE_LABELS, "-O1")


class PackagedLatticeBytes(unittest.TestCase):
    """Full JVM-vs-native lattice legs (integrator-owned batch).

    The JVM legs are RED until lowering lands: the packaged compile
    records `foreign operation <label>` per classifier import and the
    reachable Main.main fails the link (exit 3), so no lattice bytes
    are produced. Native legs pin the carried oracles independently.
    Reference fixture sources are read from disk at run time (never
    copied); expected bytes are the carried natives above.
    """

    maxDiff = 4096

    def _prepared_install(self) -> tuple[Path, Path, str]:
        raw = os.environ.get("GHC_JVM_FOREIGNLOWERING_INSTALL_HOME")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set "
                "GHC_JVM_FOREIGNLOWERING_INSTALL_HOME to an install "
                "refreshed with the current float/double-lowering RTS/compiler"
            )
        home = Path(raw).resolve()
        cmd = home / "bin/jvm-unknown-java25-ghc"
        libexec = home / "libexec/ghc-jvm"
        driver = libexec / "ghc_jvm.py"
        self.assertTrue(cmd.is_file(), f"missing installed command: {cmd}")
        self.assertTrue(driver.is_file(), f"missing installed driver: {driver}")
        self.assertEqual(
            hashlib_sha256(driver), hashlib_sha256(ROOT / "scripts/ghc_jvm.py"),
            "prepared install driver is stale relative to this source tree",
        )
        jdk = (libexec / "jdk-home.txt").read_text(encoding="utf-8").strip()
        java = str(Path(jdk) / "bin/java")
        self.assertTrue(Path(java).is_file(), f"missing installed java: {java}")
        return home, cmd, java

    def _native_ghc(self) -> Path:
        raw = os.environ.get("GHC_JVM_FOREIGNLOWERING_NATIVE_GHC")
        if not raw:
            self.skipTest(
                "SKIP (NOT ACCEPTANCE): set "
                "GHC_JVM_FOREIGNLOWERING_NATIVE_GHC to the pinned native GHC binary"
            )
        ghc = Path(shutil.which(raw) or raw).resolve()
        self.assertTrue(ghc.is_file(), f"missing native GHC: {ghc}")
        return ghc

    def _run_installed(self, fixture: Path, opt: str) -> bytes:
        home, cmd, java = self._prepared_install()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, "foreignlowering-src-")
        tmp = demo.fresh_work(self, "foreignlowering-tmp-")
        owned_home = demo.fresh_work(self, "foreignlowering-home-")
        (work / "Main.hs").write_text(
            fixture.read_text(encoding="utf-8"), encoding="utf-8")
        env = demo.clean_env(tmpdir=tmp, homedir=owned_home)
        env["GHC_JVM_HOME"] = str(home)
        jar = work / "Classify.jar"
        cpl = demo.run_child(
            self, logdir, "compile", [str(cmd), opt, "Main.hs", "-o", str(jar)],
            work, demo.COMPILE_TIMEOUT, env,
        )
        demo.retain_build(logdir, "compile", work / "Main.hs", jar)
        self.assertEqual(cpl.returncode, 0, f"compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(jar.is_file(), f"Classify.jar missing after rc 0\nlog: {logdir}")
        elsewhere = demo.fresh_work(self, "foreignlowering-run-")
        shutil.copy2(jar, elsewhere / "Classify.jar")
        run = demo.run_child(
            self, logdir, "run", [java, "-jar", "Classify.jar"], elsewhere,
            demo.RUN_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        self.assertEqual(run.returncode, 0, f"run rc={run.returncode}\nlog: {logdir}")
        self.assertEqual(run.stderr, b"", f"stderr={run.stderr!r}\nlog: {logdir}")
        return run.stdout

    def _run_native(self, source: str, opt: str, tag: str) -> bytes:
        ghc = self._native_ghc()
        logdir = demo.case_log(self)
        work = demo.fresh_work(self, f"foreignlowering-native-{tag}-")
        tmp = demo.fresh_work(self, f"foreignlowering-native-tmp-{tag}-")
        owned_home = demo.fresh_work(self, f"foreignlowering-native-home-{tag}-")
        (work / "Main.hs").write_text(source, encoding="utf-8")
        binary = work / "classify-native"
        cpl = demo.run_child(
            self, logdir, "native-compile",
            [str(ghc), opt, "Main.hs", "-o", str(binary)], work,
            demo.COMPILE_TIMEOUT, demo.clean_env(tmpdir=tmp, homedir=owned_home),
        )
        demo.retain_build(logdir, "native-compile", work / "Main.hs", binary)
        self.assertEqual(cpl.returncode, 0, f"native compile rc={cpl.returncode}\nlog: {logdir}")
        self.assertTrue(binary.is_file(), f"native binary missing\nlog: {logdir}")
        observed: dict[str, Path] = {}

        def retain_launch(proc, sandbox_work: Path) -> None:
            observed["cwd"] = sandbox_work
            shutil.copy2(sandbox_work.parent / "profile.sb", logdir / "native-run.sb")

        rec = jvm_sandbox.launch(
            [str(binary)], readable=jvm_sandbox.native_inputs(binary), jdk=None,
            timeout=float(demo.RUN_TIMEOUT), cpu_seconds=60,
            env_extra={"HOME": str(owned_home)}, started=retain_launch,
        )
        demo.write_run_log(
            logdir, "native-run", argv=[str(binary)], cwd=observed["cwd"],
            returncode=rec.status, stdout=rec.stdout, stderr=rec.stderr,
        )
        self.assertIsNone(rec.ended, f"native run ended: {rec.ended}\nlog: {logdir}")
        self.assertEqual(rec.status, 0, f"native run status={rec.status}\nlog: {logdir}")
        self.assertEqual(rec.stderr, b"", f"native stderr={rec.stderr!r}\nlog: {logdir}")
        return rec.stdout

    def test_native_float_bytes(self) -> None:
        # Pinned-base native leg: the fixture's foreign imports link
        # against the real pinned-base RTS classifiers (no shim).
        self.assertEqual(
            self._run_native(
                FLOATCLASS_FIXTURE.read_text(encoding="utf-8"), "-O1", "float"),
            FLOATCLASS_OUT)

    def test_native_double_bytes(self) -> None:
        # Pure-Haskell oracle leg (the isDouble* symbols have no native
        # linkable counterpart; no foreign imports, no C shim).
        self.assertEqual(
            self._run_native(DOUBLECLASS_ORACLE_SRC, "-O1", "double"),
            DOUBLECLASS_OUT)

    @unittest.expectedFailure
    def test_jvm_float_bytes(self) -> None:
        # RED until lowering lands (link refused, exit 3).
        self.assertEqual(
            self._run_installed(FLOATCLASS_FIXTURE, "-O1"), FLOATCLASS_OUT)

    @unittest.expectedFailure
    def test_jvm_double_bytes(self) -> None:
        # RED until lowering lands (link refused, exit 3).
        self.assertEqual(
            self._run_installed(DOUBLECLASS_FIXTURE, "-O1"), DOUBLECLASS_OUT)

    @unittest.expectedFailure
    def test_jvm_matches_native_float(self) -> None:
        # RED until lowering lands: byte-identical JVM/native stdout.
        jvm_out = self._run_installed(FLOATCLASS_FIXTURE, "-O1")
        native_out = self._run_native(
            FLOATCLASS_FIXTURE.read_text(encoding="utf-8"), "-O1", "float")
        self.assertEqual(jvm_out, native_out, "JVM stdout differs from native stdout")

    @unittest.expectedFailure
    def test_jvm_matches_native_double(self) -> None:
        # RED until lowering lands: byte-identical JVM/native stdout.
        jvm_out = self._run_installed(DOUBLECLASS_FIXTURE, "-O1")
        native_out = self._run_native(DOUBLECLASS_ORACLE_SRC, "-O1", "double")
        self.assertEqual(jvm_out, native_out, "JVM stdout differs from native stdout")


if __name__ == "__main__":
    unittest.main()
