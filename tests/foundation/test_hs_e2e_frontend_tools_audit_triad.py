# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``#if``-number
error-coordinate defect in ``native-hs/frontend-tools/NativeHsCpp.hs``.

Defect (regression leg): ``parseIfNumber`` and ``splitArgs`` built their
refusals as ``CppError "" 0`` -- an empty filename and line zero -- so a
malformed ``#if`` number (``#if 0x``, ``#if 1.5``, ``#if 0b``, ``#if 09``,
``#if 1llll``) pointed at a file that does not exist. Every other refusal
path in the module already threads its ``LineCtx`` coordinates; these five
sites (three in ``parseIfNumber``, two in ``splitArgs``) were the only
ones that dropped them. The fix threads the ``LineCtx`` available at each
single call site (``tokenizeIf`` / ``takeCallArgs``) into both functions.
Failing-first evidence: the same probe binary built against the pre-change
``HEAD`` source reports ``CppError "" 0`` while the fixed source reports
the true display path and directive line.

Positive (+) leg: every valid integer-literal shape the reference tool
accepts -- decimal, octal, ``0x``/``0X`` hex, ``0b`` binary, ``uUlL``
suffixes, character constants, and compound expressions -- still
evaluates and selects the correct ``#if`` branch byte-for-byte.

Negative (-) leg: every malformed shape still refuses (``Left``) with
the message intact and now-real coordinates, and a static assertion pins
that no ``CppError "" 0`` marker can re-enter the module. The two
``splitArgs`` refusals are defensive-only (``takeCallArgs`` splits at the
first depth-zero close itself, so unbalanced input cannot reach them);
they are pinned by the same static marker assertion rather than a
runtime fixture.
"""

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TOOLS = REPO / "native-hs" / "frontend-tools"
NATIVE_HSCPP = TOOLS / "NativeHsCpp.hs"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

COORD_PROBE = """\
module Main (main) where

import NativeHsCpp (CppError (..), cppPreprocess, defaultCppConfig)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [display, path] -> do
      content <- readFile path
      result <- cppPreprocess defaultCppConfig display content
      case result of
        Left err ->
          putStrLn ("LEFT " ++ cppErrorFile err ++ " "
            ++ show (cppErrorLine err) ++ " " ++ cppErrorMessage err)
        Right out -> do
          putStrLn "RIGHT"
          putStr out
    _ -> do
      hPutStrLn stderr "usage: CoordProbe <display> <path>"
      exitFailure
"""

# (display, content, expected file, expected line, expected message).
MALFORMED = [
    ("case-hex.hs", "#if 0x\nx = 1\n#endif\n",
     "case-hex.hs", 1, "invalid integer constant"),
    ("case-bin.hs", "#if 0b\nx = 1\n#endif\n",
     "case-bin.hs", 1, "invalid integer constant"),
    ("case-oct.hs", "#if 09\nx = 1\n#endif\n",
     "case-oct.hs", 1, "invalid integer constant"),
    ("case-suffix.hs", "#if 1llll\nx = 1\n#endif\n",
     "case-suffix.hs", 1, "invalid suffix on integer constant"),
    ("case-float.hs", "#if 1.5\nx = 1\n#endif\n",
     "case-float.hs", 1,
     "floating point literal in preprocessor expression"),
    ("case-late.hs", "x = 1\ny = 2\n#if 0x\n",
     "case-late.hs", 3, "invalid integer constant"),
]

# (tag, #if expression) -- each must select the YES branch.
VALID_LITERALS = [
    ("HEX", "0x10 == 16"),
    ("HEXU", "0XFF == 255"),
    ("OCT", "010 == 8"),
    ("BIN", "0b101 == 5"),
    ("SUFU", "1UL == 1"),
    ("SUFL", "2LL == 2"),
    ("SUFUL", "3ULL == 3"),
    ("CHAR", "'A' == 65"),
    ("EXPR", "(1 + 2 * 3 == 7)"),
    ("SHIFT", "(1 << 4) == 16"),
]


def _branch_fixture(tag: str, expr: str) -> str:
    return "#if %s\nYES_%s\n#else\nNO_%s\n#endif\n" % (expr, tag, tag)


class HsE2EFrontendToolsAuditTriadTest(unittest.TestCase):
    """Coordinate triad for ``#if``-number refusals in ``NativeHsCpp``."""

    work: Path

    @classmethod
    def setUpClass(cls) -> None:
        assert TOOLS.is_dir(), "frontend-tools dir missing: %s" % TOOLS
        assert NATIVE_HSCPP.is_file(), "NativeHsCpp.hs missing"
        assert shutil.which("ghc") is not None, "ghc not on PATH"
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-hs-e2e-frontend-tools-audit-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        probe = cls.work / "CoordProbe.hs"
        probe.write_text(COORD_PROBE, encoding="utf-8")
        argv = ["ghc", "--make", "-j2", *STRICT_FLAGS, str(probe),
                "-o", str(cls.work / "bin" / "CoordProbe"),
                "-i" + str(TOOLS),
                "-outputdir", str(cls.work / "obj")]
        proc = subprocess.run(
            argv, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=600)
        assert proc.returncode == 0, (
            "strict CoordProbe build failed:\n%s" % proc.stdout)

    def _probe(self, display: str, content: str) -> list[str]:
        case = self.work / display
        case.write_text(content, encoding="utf-8")
        proc = subprocess.run(
            [str(self.work / "bin" / "CoordProbe"), display, str(case)],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stdout)
        return proc.stdout.splitlines()

    def test_error_coordinates_regression(self) -> None:
        """Regression: refusals name the true file and directive line.

        Before the fix every row below reported an empty filename and
        line ``0``; the coordinates must now match the directive.
        """
        for display, content, want_file, want_line, want_msg in MALFORMED:
            with self.subTest(display=display):
                out = self._probe(display, content)
                self.assertTrue(out, "probe printed nothing")
                head = out[0].split(" ", 3)
                self.assertEqual("LEFT", head[0], out[0])
                self.assertEqual(want_file, head[1], out[0])
                self.assertEqual(str(want_line), head[2], out[0])
                self.assertEqual(want_msg, head[3], out[0])

    def test_no_empty_coordinates_marker(self) -> None:
        """Regression (static): no ``CppError "" 0`` may re-enter the module.

        The pre-change source carried five such sites; the fix removed
        all of them by threading ``LineCtx`` through ``parseIfNumber``
        and ``splitArgs``.
        """
        text = NATIVE_HSCPP.read_text(encoding="utf-8")
        self.assertNotIn('CppError "" 0', text,
                         "empty-coordinate refusal reintroduced")

    def test_valid_literals_positive(self) -> None:
        """Positive (+): valid literal shapes evaluate and branch correctly."""
        for tag, expr in VALID_LITERALS:
            with self.subTest(tag=tag):
                display = "case-%s.hs" % tag.lower()
                out = self._probe(display, _branch_fixture(tag, expr))
                self.assertTrue(out and out[0] == "RIGHT", out)
                body = "\n".join(out[1:])
                self.assertIn("YES_%s" % tag, body)
                self.assertNotIn("NO_%s" % tag, body)

    def test_malformed_still_refuses_negative(self) -> None:
        """Negative (-): malformed shapes refuse with real coordinates."""
        for display, content, want_file, want_line, _ in MALFORMED:
            with self.subTest(display=display):
                out = self._probe(display, content)
                self.assertTrue(out and out[0].startswith("LEFT"), out)
                head = out[0].split(" ", 3)
                self.assertTrue(head[1], "refusal must name a file")
                self.assertGreaterEqual(int(head[2]), 1,
                                        "refusal must name a real line")
        out = self._probe("case-unterm.hs", "#if 1\nx = 1\n")
        self.assertTrue(out and out[0].startswith("LEFT"), out)
        self.assertIn("unterminated conditional directive", out[0])
        self.assertIn("case-unterm.hs", out[0])


if __name__ == "__main__":
    unittest.main()
