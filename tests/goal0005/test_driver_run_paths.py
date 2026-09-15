# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 periodic review (review-1222..3217a684), findings M1, L2 and L3: how
`ghc_jvm.py run` handles paths and exit statuses.

- M1: a relative JAR path works. P07TwoArgs, built at -O1, runs from its output
  directory's parent as `run OUT/program.jar …` and prints its oracle output.
  Before the repair this exited 5 ("load failed"), because the JVM runs in its
  own work directory. The absolute path gives the same output.
- L2: `jvm_sandbox.profile` refuses a path containing a double quote, a
  backslash or a line break (`UnsafePath`), and `run` given such a JAR path
  exits 2 with that refusal. An ordinary path renders.
- L3: a status from a signal becomes 128 + the signal number (SIGKILL 137,
  SIGABRT 134), and other statuses pass through.

Not covered: every launcher option combined with a relative path, and a JVM
really ended by a signal through `run` (the sandbox crash tests cover the
signal cases through `launch`).

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import signal
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import jvm_sandbox  # noqa: E402
import procgroup  # noqa: E402

_spec = importlib.util.spec_from_file_location("ghc_jvm", ROOT / "scripts" / "ghc_jvm.py")
driver = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(driver)

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
PROGRAM = "P07TwoArgs"
CORPUS = ROOT / "oracle" / "0005" / "corpus" / PROGRAM
EXPECTED = ROOT / "oracle" / "0005" / "expected" / f"{PROGRAM}-O1.out"
TIMEOUT = 900


class RelativeJarPath(unittest.TestCase):
    def test_a_relative_jar_path_runs(self) -> None:
        arg = (CORPUS / "ARGS").read_text(encoding="utf-8").strip()
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            b = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(base / "out"), "--entry",
                               f"{PROGRAM}.entry", "-O1", str(CORPUS / f"{PROGRAM}.hs")], timeout=TIMEOUT)
            self.assertEqual(b.returncode, 0, b.stderr[-2000:])
            relative = procgroup.run([sys.executable, str(DRIVER), "run", "out/program.jar", f"{PROGRAM}.entry", arg],
                                     cwd=base, timeout=TIMEOUT)
            absolute = procgroup.run([sys.executable, str(DRIVER), "run", str(base / "out" / "program.jar"),
                                      f"{PROGRAM}.entry", arg], timeout=TIMEOUT)
            self.assertEqual((relative.returncode, relative.stdout), (0, EXPECTED.read_text()), relative.stderr[-2000:])
            self.assertEqual((absolute.returncode, absolute.stdout), (0, EXPECTED.read_text()), absolute.stderr[-2000:])


class ProfilePaths(unittest.TestCase):
    def test_a_path_that_could_inject_rules_is_refused(self) -> None:
        for bad in ('/tmp/a"b', "/tmp/a\\b", "/tmp/a\nb"):
            with self.subTest(path=bad), self.assertRaises(jvm_sandbox.UnsafePath):
                jvm_sandbox.profile(Path("/w/work"), Path("/j/bin/java"), [Path(bad)], Path("/j"))

    def test_run_reports_such_a_path_as_a_usage_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            jar = Path(tmp) / 'a"b' / "program.jar"
            r = procgroup.run([sys.executable, str(DRIVER), "run", str(jar), f"{PROGRAM}.entry", "1"], timeout=TIMEOUT)
            self.assertEqual(r.returncode, 2, r.stderr[-2000:])
            self.assertIn("a sandbox path may not contain a quote, a backslash or a line break", r.stderr)

    def test_an_ordinary_path_renders(self) -> None:
        """Control."""
        text = jvm_sandbox.profile(Path("/w/work"), Path("/j/bin/java"), [Path("/r/rts.jar")], Path("/j"))
        self.assertIn('(allow file-read* (literal "/r/rts.jar"))', text)


class ExitStatus(unittest.TestCase):
    def test_signal_statuses_become_128_plus_the_signal(self) -> None:
        self.assertEqual(driver.exit_status(-signal.SIGKILL), 137)
        self.assertEqual(driver.exit_status(-signal.SIGABRT), 134)

    def test_other_statuses_pass_through(self) -> None:
        """Control."""
        for status in (0, 3, 4, 5, 6, 7):
            self.assertEqual(driver.exit_status(status), status)


if __name__ == "__main__":
    unittest.main()
