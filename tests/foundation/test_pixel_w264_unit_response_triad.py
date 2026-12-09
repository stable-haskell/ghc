# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad: ``-unit @<unitfile>`` must survive response-file expansion.

Live ``temurin-jar/O2`` failed ``multipleHomeUnits_*`` with
``unsupported -unit value "-i"`` because ``JarMain.expandResponseFiles``
expanded ``@u1`` inline before ``parseArgs`` saw the ``-unit`` pair.
The unit file (read by the real GHC frontend, not by this CLI) carries
``-i``/``-working-dir`` words that are not top-level CLI flags.

Probe imports the shipped ``Main`` (JarMain) and prints
``OK <coGhcArgs>`` / ``ERR <diagnostic>`` after expand+parse, so the
implementation under test is the real Haskell, never a reimplementation.
"""
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PROBE_SRC = """
module ProbeMain (main) where
import Main (JarCliOpts (..), expandResponseFiles, parseArgs)
import System.Environment (getArgs)
main :: IO ()
main = do
  argv <- getArgs
  expanded <- expandResponseFiles argv
  case expanded of
    Left why -> putStrLn ("ERR " ++ why)
    Right argv' -> case parseArgs argv' of
      Left why -> putStrLn ("ERR " ++ why)
      Right opts -> putStrLn ("OK " ++ show (coGhcArgs opts))
"""
UNIT = "-i/path -working-dir /elsewhere\n"


class UnitResponseTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.ghc = shutil.which("ghc")
        assert cls.ghc, "ghc required (run under nix develop)"
        cls.root = Path(tempfile.mkdtemp(prefix="w264-probe-"))
        src = cls.root / "ProbeMain.hs"
        src.write_text(PROBE_SRC)
        includes = ["native-hs/native-cli", "native-hs/driver",
                    "native-hs/frontend-tools", "native-hs/jstg",
                    "native-hs/plan", "native-hs/ghcd"]
        cmd = [cls.ghc, "--make", "-Wall", "-Werror", "-threaded",
               "-rtsopts", "-hide-all-packages",
               "-package", "base", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "unix", "-package", "bytestring",
               "-package", "text"]
        cmd += [f"-i{p}" for p in includes]
        cmd += [f"-i{cls.root}", "-main-is", "ProbeMain", str(src),
                "native-hs/native-cli/JarMain.hs",
                "-outputdir", str(cls.root / "obj"),
                "-o", str(cls.root / "probe")]
        r = subprocess.run(cmd, cwd=REPO, capture_output=True, text=True,
                           timeout=900)
        assert r.returncode == 0, r.stdout[-4000:] + r.stderr[-4000:]
        cls.probe = cls.root / "probe"

    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(cls.root, ignore_errors=True)

    def run_probe(self, args, files):
        work = Path(tempfile.mkdtemp(prefix="w264-case-"))
        self.addCleanup(shutil.rmtree, work, True)
        for rel, body in files.items():
            p = work / rel
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(body)
        r = subprocess.run([str(self.probe), *args], cwd=work,
                           capture_output=True, text=True, timeout=60)
        return r.stdout.strip()

    def test_positive_unit_at_file_preserved(self):
        out = self.run_probe(["Main.hs", "--make", "-unit", "@u1"],
                             {"u1": UNIT})
        self.assertTrue(out.startswith("OK "), out)
        self.assertIn('"-unit","@u1"', out)
        self.assertNotIn("-working-dir", out)
        self.assertNotIn("-i/path", out)

    def test_positive_unit_eq_form(self):
        out = self.run_probe(["Main.hs", "-unit=@u1"], {"u1": UNIT})
        self.assertTrue(out.startswith("OK "), out)
        self.assertIn('"-unit","@u1"', out)

    def test_positive_normal_response_file_still_expands(self):
        out = self.run_probe(["Main.hs", "@args.rsp"],
                             {"args.rsp": "-v1 -unit @u1\n", "u1": UNIT})
        self.assertTrue(out.startswith("OK "), out)
        self.assertIn('"-v1"', out)
        self.assertIn('"-unit","@u1"', out)

    def test_regression_multipleHomeUnits_single1(self):
        out = self.run_probe(
            ["multipleHomeUnits_single1.hs", "--make",
             "-unit", "@t25139/u1", "-unit", "@t25139/u2"],
            {"t25139/u1": UNIT, "t25139/u2": "-working-dir /x\n"})
        self.assertTrue(out.startswith("OK "), out)
        self.assertIn('"-unit","@t25139/u1"', out)
        self.assertIn('"-unit","@t25139/u2"', out)
        self.assertNotIn("-working-dir", out)
        self.assertNotIn("-i/path", out)

    def test_negative_bare_unit_flag_refused(self):
        out = self.run_probe(["Main.hs", "-unit", "-i"], {})
        self.assertTrue(out.startswith("ERR "), out)
        self.assertIn("unsupported -unit value", out)

    def test_negative_missing_unit_file_refused(self):
        out = self.run_probe(["Main.hs", "-unit", "@missing"], {})
        self.assertTrue(out.startswith("ERR "), out)
        self.assertIn("not found", out)

    def test_negative_unit_cycle_refused(self):
        out = self.run_probe(["Main.hs", "@self.rsp"],
                             {"self.rsp": "-unit @self.rsp\n"})
        self.assertTrue(out.startswith("ERR "), out)
        self.assertIn("cycle", out)
        out = self.run_probe(["Main.hs", "@a.rsp"],
                             {"a.rsp": "@b.rsp\n", "b.rsp": "@a.rsp\n"})
        self.assertIn("cycle", out)


if __name__ == "__main__":
    unittest.main()
