# SPDX-License-Identifier: Apache-2.0
"""Floor tests for scripts/audit_jar_fastpaths.py.

Positive (+): the pure-Python classfile parser recovers every fast-path
method family and bootstrap reference from real Temurin-``javac`` output
— including two-slot ``long``/``double`` constant-pool entries — and the
``--require`` CLI passes/fails with the documented exit codes.

Negative (-): malformed jars and violated floors fail closed (exit 2)
with a stderr diagnostic; the real ``boot-archive.jar`` test skips only
when the artifact is absent.
"""
from __future__ import annotations

import contextlib
import io
import json
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import audit_jar_fastpaths as audit

BOOT_ARCHIVE_JAR = Path(
    "/Users/angerman/Projects/zw3rk/jvm-ghc/.build/boot-archive/"
    "boot-archive.jar"
)
TEMURIN_JAVACS = (
    Path("/nix/store/3v5vyawwnn1s0bh8162skqcjdhspkcak-temurin-bin-25.0.4/bin/javac"),
    Path("/nix/store/p0fy6lv6h3f4sbax86n6mh08fpzw34hf-temurin-bin-25.0.3/bin/javac"),
)

# Conservative non-zero floors matching the current boot-archive build
# (207 guest classes, 191 with $direct / 12973 $direct methods, 30 with
# $pure / 68 $pure methods, 124 referencing ApplyBootstrap). Floors sit
# at roughly half the observed values so legitimate compiler drift has
# headroom while silent fast-path loss still fails closed.
REAL_JAR_FLOORS = {
    "module_classes": 100,
    "classes_with_direct": 100,
    "methods_direct": 5000,
    "classes_with_pure": 10,
    "methods_pure": 20,
    "classes_with_apply_bootstrap": 50,
}

EXPECTED_KEYS = (
    "module_classes",
    "classes_with_direct", "methods_direct",
    "classes_with_pure", "methods_pure",
    "classes_with_pure_rec", "methods_pure_rec",
    "classes_with_unboxed", "methods_unboxed",
    "classes_with_jvm_direct", "methods_jvm_direct",
    "classes_with_sdirect", "methods_sdirect",
    "classes_with_import_bootstrap",
    "classes_with_apply_bootstrap",
    "classes_with_linker_condy_bootstrap",
)

PROBE_SOURCE = """\
package hs.probe;

public class FastPaths {
  // Two-slot constant-pool entries (CONSTANT_Long tag 5,
  // CONSTANT_Double tag 6): CP indices after these must not misalign.
  static final long BIG = 0x123456789ABCDEF0L;
  static final double EULER = 2.718281828459045;
  static final String IMPORT_BOOT = "ghcjvm/rts/ImportBootstrap";
  static final String APPLY_BOOT = "ghcjvm/rts/ApplyBootstrap";
  static final String LINKER_BOOT = "ghcjvm/rts/LinkerCondyBootstrap";
  // JVMS §4.4.7 Modified UTF-8: U+0000 (0xC0 0x80) + supplementary pair.
  static final String PACKED_INFO = "packed\\u0000info\\u0000\\ud83d\\ude80";

  public int b0$direct() { return 1; }
  public int b1$pure() { return 2; }
  public int b2$pureRec() { return 3; }
  public int b3$unboxed() { return 4; }
  public int b4$jvmDirect() { return 5; }
  public int b5$sdirect() { return 6; }
  public int plain() { return 7; }
}
"""


def _javac() -> str | None:
    """Temurin javac path, falling back to PATH."""
    for candidate in TEMURIN_JAVACS:
        if candidate.is_file():
            return str(candidate)
    return shutil.which("javac")


class SyntheticJarTests(unittest.TestCase):
    """Parser accuracy on real Temurin-compiled classfiles."""

    @classmethod
    def setUpClass(cls) -> None:
        javac = _javac()
        if javac is None:
            raise unittest.SkipTest("no javac available")
        cls._tmp = tempfile.TemporaryDirectory()
        tmp = Path(cls._tmp.name)
        src_dir = tmp / "src" / "hs" / "probe"
        src_dir.mkdir(parents=True)
        (src_dir / "FastPaths.java").write_text(
            PROBE_SOURCE, encoding="utf-8")
        out_dir = tmp / "classes"
        out_dir.mkdir()
        proc = subprocess.run(
            [javac, "-d", str(out_dir), str(src_dir / "FastPaths.java")],
            capture_output=True, text=True, timeout=120.0,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                f"javac probe compilation failed: {proc.stderr[-500:]}")
        jar_path = tmp / "probe.jar"
        with zipfile.ZipFile(jar_path, "w",
                             zipfile.ZIP_DEFLATED) as archive:
            for classfile in sorted(out_dir.rglob("*.class")):
                archive.write(classfile,
                              classfile.relative_to(out_dir).as_posix())
        cls.jar_path = jar_path

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_all_fastpath_families_detected(self) -> None:
        report = audit.audit_jar(self.jar_path)
        for key in EXPECTED_KEYS:
            self.assertIn(key, report)
        self.assertEqual(report["module_classes"],
                         ["hs/probe/FastPaths.class"])
        for family in ("direct", "pure", "pure_rec", "unboxed",
                       "jvm_direct", "sdirect"):
            self.assertEqual(len(report[f"classes_with_{family}"]), 1,
                             family)
            self.assertEqual(len(report[f"methods_{family}"]), 1, family)
            method = report[f"methods_{family}"][0]
            self.assertTrue(
                method.startswith("hs/probe/FastPaths.class#b"),
                method)
        self.assertNotIn("hs/probe/FastPaths.class#plain",
                         report["methods_direct"])

    def test_two_slot_cp_entries_do_not_misalign(self) -> None:
        # The probe class carries CONSTANT_Long + CONSTANT_Double
        # entries; a parser that treats them as one slot each would
        # misalign every later index and either raise or drop the
        # trailing $sdirect / $pureRec methods.
        _class_name, methods, _utf8s = audit.parse_classfile(
            zipfile.ZipFile(self.jar_path).read(
                "hs/probe/FastPaths.class"))
        for expected in ("b0$direct", "b1$pure", "b2$pureRec",
                         "b3$unboxed", "b4$jvmDirect", "b5$sdirect"):
            self.assertIn(expected, methods)

    def test_bootstrap_references_detected(self) -> None:
        report = audit.audit_jar(self.jar_path)
        for key in ("classes_with_import_bootstrap",
                    "classes_with_apply_bootstrap",
                    "classes_with_linker_condy_bootstrap"):
            self.assertEqual(report[key], ["hs/probe/FastPaths.class"],
                             key)

    def test_require_pass_and_fail_exit_codes(self) -> None:
        rc = audit.main([
            "--jar", str(self.jar_path),
            "--require", "methods_direct>=1",
            "--require", "classes_with_import_bootstrap>=1",
        ])
        self.assertEqual(rc, 0)
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = audit.main([
                "--jar", str(self.jar_path),
                "--require", "methods_direct>=999",
            ])
        self.assertEqual(rc, 2)
        self.assertIn("methods_direct", err.getvalue())

    def test_require_unknown_key_and_malformed_jar_fail(self) -> None:
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            rc = audit.main([
                "--jar", str(self.jar_path),
                "--require", "bogus>=1",
            ])
        self.assertEqual(rc, 2)
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.jar"
            bad.write_bytes(b"not a jar at all")
            err = io.StringIO()
            with contextlib.redirect_stderr(err):
                rc = audit.main(["--jar", str(bad)])
            self.assertEqual(rc, 2)
            self.assertIn("audit_jar_fastpaths", err.getvalue())

    def test_json_output_is_deterministic(self) -> None:
        first = io.StringIO()
        with contextlib.redirect_stdout(first):
            rc = audit.main(
                ["--jar", str(self.jar_path), "--json"])
        self.assertEqual(rc, 0)
        second = io.StringIO()
        with contextlib.redirect_stdout(second):
            audit.main(["--jar", str(self.jar_path), "--json"])
        self.assertEqual(first.getvalue(), second.getvalue())
        report = json.loads(first.getvalue())
        self.assertEqual(len(report["methods_direct"]), 1)

    def test_non_hs_jar_uses_fallback_filter(self) -> None:
        # Without any hs/ entry, every .class counts except
        # ghcjvm/rts/ and META-INF/ passengers.
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            jar_path = tmp_path / "plain.jar"
            with zipfile.ZipFile(jar_path, "w") as archive:
                raw = zipfile.ZipFile(self.jar_path).read(
                    "hs/probe/FastPaths.class")
                archive.writestr("TopLevel.class", raw)
                archive.writestr("ghcjvm/rts/Decoy.class", raw)
            report = audit.audit_jar(jar_path)
            self.assertEqual(report["module_classes"], ["TopLevel.class"])
            self.assertEqual(len(report["methods_direct"]), 1)

    def test_modified_utf8_nul_and_invalid_sequences(self) -> None:
        _class_name, _methods, utf8s = audit.parse_classfile(
            zipfile.ZipFile(self.jar_path).read(
                "hs/probe/FastPaths.class"))
        self.assertTrue(
            any("packed\x00info\x00" in entry for entry in utf8s),
            "Modified UTF-8 0xC0 0x80 NUL entry must decode cleanly")
        for bad in (b"raw\x00nul", b"\xc0\x81", b"\xf0\x9f\x9a\x80", b"\xff"):
            with self.assertRaises(audit.ClassfileError):
                audit._decode_modified_utf8(bad)


class BootArchiveFloorTests(unittest.TestCase):
    """Conservative non-zero floors on the real boot archive."""

    def test_boot_archive_fastpath_floors(self) -> None:
        if not BOOT_ARCHIVE_JAR.is_file():
            self.skipTest(f"absent: {BOOT_ARCHIVE_JAR}")
        start = time.perf_counter()
        report = audit.audit_jar(BOOT_ARCHIVE_JAR)
        elapsed = time.perf_counter() - start
        self.assertLess(
            elapsed, 0.5,
            f"boot-archive scan took {elapsed:.3f}s (budget 0.5s)")
        for key in EXPECTED_KEYS:
            self.assertIn(key, report)
        for key, minimum in REAL_JAR_FLOORS.items():
            self.assertGreaterEqual(
                len(report[key]), minimum,
                f"{key}: {len(report[key])} < floor {minimum}")


if __name__ == "__main__":
    unittest.main()
