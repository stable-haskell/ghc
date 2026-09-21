# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A2, findings 1 and 2: a well-formed program that calls
a function whose result type has no fixed representation builds and matches
native output.

Round A finding 9's repair (3217a684) compares a known callee's result
representations with its caller's continuation. Two programs, each with a
diverging NOINLINE function, were broken by it:
* RepPolyUsed: `loop :: forall (r :: RuntimeRep) (a :: TYPE r). Int# -> a`. Its
  document has no `type_reps`, and the compiler threw a NullPointerException
  (build exit 4) at -O0 and -O1.
* LevPolyUsed: `pick :: forall (l :: Levity) (a :: TYPE ('BoxedRep l)). Int# -> a`,
  whose result is `boxed`, used where `T` (lifted) and, after -O1's
  worker/wrapper, `Int#` are expected. The compiler refused the program as a
  stale document at both levels.

At -O0 and -O1 each program builds through `ghc_jvm.py build`, and its run with
the argument 5 prints the oracle harness's output (6).

Not covered: a callee with a polymorphic result that returns a value (through
`unsafeCoerce#`); the result check skips such callees, so a stale caller of one
is not refused.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
import shutil
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
TIMEOUT = 900
ARG = "5"
HEADER = ("-- SPDX-License-Identifier: Apache-2.0\n"
          "{-# LANGUAGE MagicHash, NoImplicitPrelude, PolyKinds, DataKinds, RankNTypes, KindSignatures #-}\n")
PROGRAMS = {
    "RepPolyUsed": HEADER + """module RepPolyUsed (entry) where
import GHC.Exts
loop :: forall (r :: RuntimeRep) (a :: TYPE r). Int# -> a
loop x = case x of
  0# -> loop 1#
  _ -> loop (x -# 1#)
{-# NOINLINE loop #-}
entry :: Int# -> Int#
entry n = case n <# 0# of
  1# -> loop n
  _ -> n +# 1#
""",
    "LevPolyUsed": HEADER + """module LevPolyUsed (entry) where
import GHC.Exts
data T = A Int# | B
pick :: forall (l :: Levity) (a :: TYPE ('BoxedRep l)). Int# -> a
pick x = case x of
  0# -> pick 1#
  _ -> pick (x -# 1#)
{-# NOINLINE pick #-}
get :: Int# -> T
get k = case k <# 0# of
  1# -> pick k
  _ -> A k
{-# NOINLINE get #-}
entry :: Int# -> Int#
entry n = case get n of
  A x -> x +# 1#
  B -> 0#
""",
}
HARNESS = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import MODULE (entry)
main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
"""


def oracle_ghc() -> Path:
    manifest = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


class PolymorphicResult(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        cls.base = Path(cls.tmp.name)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def native(self, src: Path, level: str) -> bytes:
        work = self.base / f"native-{src.name}{level}"
        shutil.copytree(src, work)
        b = procgroup.run([str(oracle_ghc()), "--make", level, "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"], cwd=work,
                          timeout=TIMEOUT)
        self.assertEqual(b.returncode, 0, b.stderr[-2000:])
        r = procgroup.run([str(work / "prog"), ARG], cwd=work, timeout=TIMEOUT, text=False)
        self.assertEqual(r.returncode, 0)
        return r.stdout

    def test_a_call_of_a_function_without_a_fixed_result_representation_builds_and_runs(self) -> None:
        for name, source in PROGRAMS.items():
            src = self.base / name
            src.mkdir()
            (src / f"{name}.hs").write_text(source, encoding="utf-8")
            (src / "Main.hs").write_text(HARNESS.replace("MODULE", name), encoding="utf-8")
            for level in ("-O0", "-O1"):
                with self.subTest(program=name, level=level):
                    out = self.base / f"out-{name}{level}"
                    b = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", f"{name}.entry",
                                       level, str(src / f"{name}.hs")], timeout=TIMEOUT)
                    self.assertEqual(b.returncode, 0, b.stderr[-2000:])
                    r = procgroup.run([sys.executable, str(DRIVER), "run", str(out / "program.jar"), f"{name}.entry", ARG],
                                      timeout=TIMEOUT)
                    self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                    self.assertEqual(r.stdout.encode(), self.native(src, level))


if __name__ == "__main__":
    unittest.main()
