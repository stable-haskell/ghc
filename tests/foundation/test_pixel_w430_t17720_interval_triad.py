#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""INV-QUAL-007 triad (w430): T17720a/b/c invalid numeric -i/-C/-V parity.

Regression: upstream T17720a/b/c pass ``+RTS -ibogus`` / ``-Cv`` /
``-V3b`` and expect exit 1 with ``bad value for -i`` / ``-C`` /
``-V`` (pinned ``rts/RtsFlags.c`` ``parseDouble`` + ``errorUsage``
= ``EXIT_FAILURE``). Pixel died rc=2: the wrapper classified every
``-C<junk>`` (and fall-through ``-i``/``-V``) as generic exit-2
UNSUPPORTED, and the Java parser refused with a non-pinned
``bad interval`` message mapped to EXIT_LOAD (5).
Positive: valid attached/bare intervals keep prior policy (wrapper
exit-2 UNSUPPORTED; Java records the pinned values).
Negative: trailing junk, underscore/NaN spellings, negatives and
overflow-to-infinity are pinned usage errors, never accepted.
W433 follow-up: Java ``Double.parseDouble`` alone accepted Java
suffixes (``-V3f``/``-C1D``) that C ``strtod`` flags as trailing junk,
and silently underflowed ``-i1e-999`` to 0 instead of ``ERANGE``;
the wrapper conversely rejected valid C hex intervals and leading
ASCII space, and accepted underflow. Both parsers now share one
defined intersection grammar (see wrapper/RtsFlags notes), keeping
the product finite-non-negative restriction that ``strtod`` lacks.
"""
import io, os, shutil, subprocess, sys, tempfile, unittest, zipfile
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_target_wrapper as w  # noqa: E402

MANIFEST = (b"Manifest-Version: 1.0\r\nMain-Class: ghcjvm.rts.JarMain\r\n"
            b"Enable-Native-Access: ALL-UNNAMED\r\n\r\n")
RTS_CLASSES = REPO / ".build" / "jvm" / "rts"

class ExecSentinel(RuntimeError):
    pass

class Harness:
    def __init__(self, root_name="T17720a"):
        self.td = tempfile.TemporaryDirectory(); self.root = Path(self.td.name)
        for rel, data, exe in (
            ("bin/jvm-unknown-java25-ghc", b"\x7fELF\x02" + b"\0" * 32, True),
            ("jdk/bin/java", b"", True),
            ("jdk/release", b'JAVA_VERSION="25.0.3"\n', False),
            ("runtime.sb", b"(version 1)\n", False),
        ):
            p = self.root / rel; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_bytes(data)
            if exe: p.chmod(0o755)
        (self.root / "libexec/ghc-jvm").mkdir(parents=True)
        (self.root / "libexec/ghc-jvm/jdk-home.txt").write_text(str(self.root / "jdk"))
        self.target = self.root / root_name
        with zipfile.ZipFile(self.target, "w") as z:
            z.writestr("META-INF/MANIFEST.MF", MANIFEST)
        self.env = {w.COMPILER_ENV: str(self.root / "bin/jvm-unknown-java25-ghc"),
                    w.PROFILE_ENV: str(self.root / "runtime.sb"),
                    "PATH": "/usr/bin:/bin", "LANG": "C.UTF-8"}
    def cleanup(self): self.td.cleanup()
    def run_main(self, args, env_extra=None):
        seen = {}
        def fake_execve(path, argv, env):
            seen.update(path=path, argv=list(argv), env=dict(env))
            raise ExecSentinel
        env = {**self.env, **(env_extra or {})}
        err = io.StringIO()
        with mock.patch.object(w.os, "execve", fake_execve), \
             mock.patch.object(w, "restore_python_signals", lambda: None), \
             redirect_stderr(err):
            try:
                rc = w.main([str(self.target), *args], env)
            except ExecSentinel:
                rc = "exec"
        return rc, err.getvalue(), seen

PROBE = r"""
package ghcjvm.rts;
import java.util.List;
public final class W430Probe {
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg); if (!ok) failures++;
  }
  private static String badIntervalDiagnostic(String tok) {
    try { RtsFlags.parse(List.of("+RTS", tok, "-RTS")); return null; }
    catch (RtsFlags.BadInterval e) { return e.diagnostic; }
    catch (Throwable e) { return "wrong-type:" + e.getMessage(); }
  }
  private static String badIntervalDiagnosticEof() {
    try { RtsFlags.parse(List.of("+RTS", "-ibogus")); return null; }
    catch (RtsFlags.BadInterval e) { return e.diagnostic; }
    catch (Throwable e) { return "wrong-type:" + e.getMessage(); }
  }
  private static boolean parsesTo(String tok, double heap, double ctxt) {
    try {
      RtsFlags.parse(List.of("+RTS", tok, "-RTS"));
      return RtsFlags.heapSampleSecs() == heap && RtsFlags.ctxtSwitchSecs() == ctxt;
    } catch (Throwable e) { return false; }
  }
  public static void main(String[] a) {
    RtsFlags.resetForTest();
    check("reg-i", "bad value for -i".equals(badIntervalDiagnostic("-ibogus")));
    check("reg-C", "bad value for -C".equals(badIntervalDiagnostic("-Cv")));
    check("reg-V", "bad value for -V".equals(badIntervalDiagnostic("-V3b")));
    check("reg-eof-no-rts", "bad value for -i".equals(
        badIntervalDiagnosticEof()));
    RtsFlags.resetForTest();
    boolean valid = true;
    try {
      RtsFlags.parse(List.of("+RTS", "-C0.01", "-V", "-i0.5", "-RTS"));
      valid = RtsFlags.ctxtSwitchSecs() == 0.01 && RtsFlags.heapSampleSecs() == 0.5;
    } catch (Throwable e) { valid = false; }
    check("pos-intervals", valid);
    check("neg-underscore", "bad value for -i".equals(badIntervalDiagnostic("-i1_0")));
    check("neg-negative", "bad value for -C".equals(badIntervalDiagnostic("-C-1")));
    check("neg-overflow", "bad value for -V".equals(badIntervalDiagnostic("-V1e999")));
    check("neg-suffix-f", "bad value for -V".equals(badIntervalDiagnostic("-V3f")));
    check("neg-suffix-D", "bad value for -C".equals(badIntervalDiagnostic("-C1D")));
    check("neg-underflow-zero", "bad value for -i".equals(badIntervalDiagnostic("-i1e-999")));
    check("neg-underflow-subnormal", "bad value for -i".equals(badIntervalDiagnostic("-i1e-320")));
    check("neg-hex-malformed", "bad value for -i".equals(badIntervalDiagnostic("-i0x1p")));
    check("neg-dec-malformed", "bad value for -i".equals(badIntervalDiagnostic("-i1e")));
    // State proof BEFORE any resetForTest: every failed option above
    // (and the EOF failure) must leave the valid baseline untouched.
    check("neg-state-intact", RtsFlags.ctxtSwitchSecs() == 0.01 && RtsFlags.heapSampleSecs() == 0.5);
    check("pos-hex", parsesTo("-i0x1p-2", 0.25, 0.01)
        && parsesTo("-C0x10", 0.25, 16.0));
    check("pos-space-sign-sci", parsesTo("-i  .5e1 ", 5.0, 16.0)
        && parsesTo("-i+0.5", 0.5, 16.0));
    check("pos-zero-mantissa", parsesTo("-i0e-999", 0.0, 16.0));
    RtsFlags.resetForTest();
    check("neg-state-after-reset", RtsFlags.ctxtSwitchSecs() == -1 && RtsFlags.heapSampleSecs() == -1);
    System.out.println(failures == 0 ? "w430-probe PASS" : "w430-probe FAIL " + failures);
    if (failures != 0) System.exit(1);
  }
}
"""

class W430T17720Triad(unittest.TestCase):
    def setUp(self):
        self.h = Harness(); self.addCleanup(self.h.cleanup)

    def test_regression_t17720a_b_c_exit1_banner(self):
        cases = (("T17720a", "-ibogus", "bad value for -i"),
                 ("T17720b", "-Cv", "bad value for -C"),
                 ("T17720c", "-V3b", "bad value for -V"))
        for name, tok, banner in cases:
            with self.subTest(tok=tok):
                h = Harness(name); self.addCleanup(h.cleanup)
                rc, err, seen = h.run_main(["+RTS", tok, "-RTS"])
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"{name}: {banner}\n")
                self.assertEqual(seen, {})

    def test_regression_eof_without_rts_exit1(self):
        # Pinned EOF ends a bracket implicitly; the bad token is
        # still consumed and diagnosed (no -RTS terminator needed).
        for tok, banner in (("-ibogus", "-i"), ("-V3f", "-V")):
            with self.subTest(tok=tok):
                rc, err, seen = self.h.run_main(["+RTS", tok])
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"T17720a: bad value for {banner}\n")
                self.assertEqual(seen, {})

    def test_negative_suffix_underflow_malformed_exit1(self):
        for tok, banner in (("-V3f", "-V"), ("-C1D", "-C"), ("-i1d", "-i"),
                            ("-i1e-999", "-i"), ("-C1e-320", "-C"),
                            ("-i0x1p-9999", "-i"), ("-i1e", "-i"),
                            ("-i.", "-i"), ("-i0x", "-i"), ("-i0x1p", "-i"),
                            ("-iinf", "-i"), ("-iInfinity", "-i"),
                            ("-i0x1p9999", "-i")):
            with self.subTest(tok=tok):
                rc, err, seen = self.h.run_main(["+RTS", tok, "-RTS"])
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"T17720a: bad value for {banner}\n")
                self.assertEqual(seen, {})

    def test_positive_hex_space_sign_scientific_keep_policy(self):
        # Valid C hex / surrounded-space / signed / scientific shapes
        # are well-formed: wrapper keeps exit-2 UNSUPPORTED policy.
        for tok in ("-i0x1p-2", "-C0x10", "-V0x1.8", "-i0x1.", "-i0x.8",
                    "-C0X1P4", "-i 0.5 ", "-i+0.5", "-i.5e1",
                    "-i0e-999", "-i-0.0"):
            with self.subTest(tok=tok):
                rc, err, seen = self.h.run_main(["+RTS", tok, "-RTS"])
                self.assertEqual(rc, 2); self.assertIn("UNSUPPORTED", err)
                self.assertEqual(seen, {})

    def test_positive_valid_intervals_keep_wrapper_policy(self):
        # Valid shapes are still unsupported controls for the wrapper
        # (exit 2, never exec, never silently dropped).
        for tok in ("-i0.5", "-C0.01", "-V2", "-i", "-C", "-V"):
            with self.subTest(tok=tok):
                rc, err, seen = self.h.run_main(["+RTS", tok, "-RTS"])
                self.assertEqual(rc, 2); self.assertIn("UNSUPPORTED", err)
                self.assertEqual(seen, {})

    def test_negative_more_invalid_spellings_exit1(self):
        for tok, banner in (("-i1_0", "-i"), ("-C0.5x", "-C"),
                            ("-VNaN", "-V"), ("-i-1", "-i"),
                            ("-V1e999", "-V")):
            with self.subTest(tok=tok):
                rc, err, seen = self.h.run_main(["+RTS", tok, "-RTS"])
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"T17720a: bad value for {banner}\n")
                self.assertEqual(seen, {})
        rc, err, seen = self.h.run_main([], {"GHCRTS": "-ibogus"})
        self.assertEqual(rc, 1)
        self.assertEqual(err, "T17720a: bad value for -i\n")
        self.assertEqual(seen, {})

    def test_java_parser_badinterval_diagnostic(self):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "RtsFlags.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        from tests.foundation._jvm_test_cache import cached_javac
        with tempfile.TemporaryDirectory() as td:
            wdir = Path(td)
            (wdir / "W430Probe.java").write_text(PROBE, encoding="utf-8")
            probe_dir = cached_javac([wdir / "W430Probe.java"],
                                     classpath=[RTS_CLASSES], cache_root=wdir / "cache")
            java = shutil.which("java")
            if java is None:
                raise unittest.SkipTest("no java on PATH for RTS probe")
            # Filtered environment only: never inherit the caller's
            # full environment (or JAVA_TOOL_OPTIONS) into the probe.
            env = {"PATH": os.environ.get("PATH", "/usr/bin:/bin")}
            p = subprocess.run(
                [java, "--enable-native-access=ALL-UNNAMED", "-Xmx512m",
                 "-cp", f"{probe_dir}{os.pathsep}{RTS_CLASSES}",
                 "ghcjvm.rts.W430Probe"],
                cwd=str(REPO), capture_output=True, text=True, timeout=120, env=env)
            self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
            self.assertIn("w430-probe PASS", p.stdout)

if __name__ == "__main__":
    unittest.main()
