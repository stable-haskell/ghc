# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 periodic review (review-1222..3217a684), finding M2: build-time code
does not see credential-shaped environment variables.

A Template Haskell splice in the module below reads GHC_JVM_PROBE_SECRET_TOKEN
at compile time and turns its presence into a literal: `entry n = n +# 1#` if
the splice saw it, `n +# 0#` if not. The test sets the variable in its own
environment.
- Built through `ghc_jvm.py build` (the frontend runs the splice), the program
  prints the argument unchanged at -O0 and -O1: the splice did not see the
  variable.
- Control: the oracle `ghc --make`, run with the inherited environment, builds
  a harness that prints the argument plus one, so the splice can see the
  variable when nothing strips it.
- The capture path (`goal0005_expected.native_run` on a copy of the module as
  a positive program) prints the argument unchanged: its oracle build gets the
  stripped environment too.

Not covered: build steps still run outside the sandbox (freeze §8 bounds it to
runs), so a splice keeps filesystem and network access at build time; only
names matching scripts/agent_env.py's deny patterns are stripped.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import importlib.util
import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
SECRET = "GHC_JVM_PROBE_SECRET_TOKEN"
TIMEOUT = 900
MODULE = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash, NoImplicitPrelude, TemplateHaskell #-}
module SecretProbe (entry) where
import GHC.Exts
import Prelude ((>>=), maybe, const)
import Language.Haskell.TH (litE, intPrimL, runIO)
import System.Environment (lookupEnv)

-- 1 when the compile-time environment holds the probe variable, 0 otherwise.
entry :: Int# -> Int#
entry n = n +# $(runIO (lookupEnv "GHC_JVM_PROBE_SECRET_TOKEN") >>= \\v -> litE (intPrimL (maybe 0 (const 1) v)))
"""
HARNESS = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import SecretProbe (entry)
main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
"""


def oracle_ghc() -> Path:
    manifest = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


class BuildEnvironment(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        cls.base = Path(cls.tmp.name)
        cls.src = cls.base / "SecretProbe"
        cls.src.mkdir()
        (cls.src / "SecretProbe.hs").write_text(MODULE, encoding="utf-8")
        (cls.src / "Main.hs").write_text(HARNESS, encoding="utf-8")
        os.environ[SECRET] = "planted"

    @classmethod
    def tearDownClass(cls) -> None:
        os.environ.pop(SECRET, None)
        cls.tmp.cleanup()

    def test_the_driver_build_does_not_see_the_variable(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level):
                out = self.base / f"out{level}"
                b = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", "SecretProbe.entry",
                                   level, str(self.src / "SecretProbe.hs")], timeout=TIMEOUT)
                self.assertEqual(b.returncode, 0, b.stderr[-2000:])
                r = procgroup.run([sys.executable, str(DRIVER), "run", str(out / "program.jar"), "SecretProbe.entry", "41"],
                                  timeout=TIMEOUT)
                self.assertEqual((r.returncode, r.stdout), (0, "41\n"), r.stderr[-2000:])

    def test_an_inherited_environment_lets_the_splice_see_it(self) -> None:
        """Control."""
        work = self.base / "native-inherited"
        shutil.copytree(self.src, work)
        b = procgroup.run([str(oracle_ghc()), "--make", "-O0", "-threaded", "-outputdir", "o", "-o", "prog", "Main.hs"], cwd=work,
                          timeout=TIMEOUT)
        self.assertEqual(b.returncode, 0, b.stderr[-2000:])
        r = procgroup.run([str(work / "prog"), "41"], cwd=work, timeout=TIMEOUT)
        self.assertEqual(r.stdout, "42\n")

    def test_the_capture_build_does_not_see_the_variable(self) -> None:
        spec = importlib.util.spec_from_file_location("goal0005_expected", ROOT / "scripts" / "goal0005_expected.py")
        capture = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(capture)
        program = self.base / "capture" / "SecretProbe"
        shutil.copytree(self.src, program)
        (program / "ARGS").write_text("41\n", encoding="utf-8")
        run = capture.native_run(program, "-O0")
        self.assertEqual((run.returncode, run.stdout), (0, b"41\n"), run.stderr)


if __name__ == "__main__":
    unittest.main()
