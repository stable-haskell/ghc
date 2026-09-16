# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A, finding 9 (Goal 0022 F2, result side): a caller's
document built against an older version of its callee's module is refused by
the compiler (exit 3) when the callee now returns representations the caller's
continuation does not take.

* Case continuation: `Lib.scale` returns an Int#. The stale Lib's returned a
  lifted Int, and the stale caller matches `I# x` on the result. Compiling the
  stale caller's document with the current Lib's is refused, naming the call and
  both representations. The stale `scale` is OPAQUE: at -O1 worker/wrapper would
  otherwise give the stale caller a call of `Lib.$wscale`, an identity the
  current Lib does not have, which is a different refusal (next item).
* Worker/wrapper boundary: with NOINLINE instead of OPAQUE, the stale caller at
  -O1 calls `Lib.$wscale`. The compiler refuses that binding ("program binding
  Lib.$wscale not found"). Since the interface hashes (spec V2.7; Goal 0005
  review round A2, finding 3) it also refuses the program, exit 3, because the
  caller was compiled against another version of Lib; no JAR is written.
* Tail call: `Lib.bump` returns an Int#. The stale Lib's returned a Word#, and
  the stale caller's NOINLINE `twice` returns bump's result as its own Word#.
  This is refused the same way.
* Control: the current pair compiles.

Before this repair, the first stale pair compiled and failed at run time
instead (round A: exit 4, a Java exception reading an empty reference
register).

Not covered: calls through a local function or a join point to a program
function are checked by the same pass but are not exercised here; externals
of other units carry no result representations in this ABI version.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import os
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group
from agent_env import sanitize_env  # noqa: E402  -- no credential reaches a frontend build

FRONTEND = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
CLASSPATH = os.pathsep.join(str(ROOT / ".build" / "jvm" / j) for j in ("ghc-jvm-compiler.jar", "ghc-jvm-rts.jar"))
TIMEOUT = 600
HEADER = "-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"
LIB = (HEADER + "module Lib (scale, bump) where\nimport GHC.Exts\n"
       "scale :: Int# -> Int#\nscale k = k *# 7# +# 1#\n{-# NOINLINE scale #-}\n"
       "bump :: Int# -> Int#\nbump k = k +# 3#\n{-# NOINLINE bump #-}\n")
STALE_LIB_WRAPPED = (HEADER + "module Lib (scale, bump) where\nimport GHC.Exts\n"
                     "scale :: Int# -> Int\nscale k = I# (k *# 7# +# 1#)\n{-# NOINLINE scale #-}\n"
                     "bump :: Int# -> Word#\nbump k = int2Word# (k +# 3#)\n{-# NOINLINE bump #-}\n")
STALE_LIB = STALE_LIB_WRAPPED.replace("{-# NOINLINE scale #-}", "{-# OPAQUE scale #-}")
USE = (HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\n"
       "entry :: Int# -> Int#\nentry n = scale n +# bump n\n")
STALE_CASE_USE = (HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\n"
                  "entry :: Int# -> Int#\nentry n = case scale n of I# x -> x\n")
STALE_TAIL_USE = (HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\n"
                  "twice :: Int# -> Word#\ntwice n = bump n\n{-# NOINLINE twice #-}\n"
                  "entry :: Int# -> Int#\nentry n = word2Int# (twice n)\n")


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def export(work: Path, sources: dict[str, str], level: str) -> dict[str, Path]:
    src = work / "src"
    src.mkdir(parents=True)
    for name, text in sources.items():
        (src / f"{name}.hs").write_text(text, encoding="utf-8")
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[f"{n}.hs" for n in sources]], cwd=src, timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"frontend failed at {level}:\n{r.stderr[-2000:]}")
    return {n: work / "jstg" / f"{n}.jstg.json" for n in sources}


class StaleResult(unittest.TestCase):
    def compile(self, work: Path, docs: list[Path]):
        return procgroup.run([java(), "-cp", CLASSPATH, "ghcjvm.compiler.Main", "--jar", str(work / "out.jar"),
                              *map(str, docs)], timeout=TIMEOUT)

    def refused(self, stale_use: str, callee: str, have: str, want: str, what: str) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                current = export(t / "current", {"Lib": LIB}, level)
                stale = export(t / "stale", {"Lib": STALE_LIB, "Use": stale_use}, level)
                r = self.compile(t, [stale["Use"], current["Lib"]])
                self.assertEqual(r.returncode, 3, r.stderr[-2000:])
                self.assertIn(f"call of Lib.{callee}", r.stderr)
                self.assertIn(f"returns representations [{have}], and {what} [{want}]", r.stderr)
                self.assertFalse((t / "out.jar").exists())

    def test_a_case_continuation_that_takes_another_representation_is_refused(self) -> None:
        self.refused(STALE_CASE_USE, "scale", "int", "lifted", "its case continuation takes")

    def test_a_tail_call_whose_caller_returns_another_representation_is_refused(self) -> None:
        self.refused(STALE_TAIL_USE, "bump", "int", "word", "its caller returns")

    def test_a_worker_wrapper_stale_caller_is_refused_as_a_missing_worker(self) -> None:
        """Boundary: at -O1 the NOINLINE stale Lib is split into `$wscale`, which the current Lib lacks."""
        with tempfile.TemporaryDirectory() as tmp:
            t = Path(tmp)
            current = export(t / "current", {"Lib": LIB}, "-O1")
            stale = export(t / "stale", {"Lib": STALE_LIB_WRAPPED, "Use": STALE_CASE_USE}, "-O1")
            r = self.compile(t, [stale["Use"], current["Lib"]])
            self.assertEqual(r.returncode, 3, r.stderr[-2000:])
            self.assertIn("refused Use.entry: program binding Lib.$wscale not found", r.stderr)
            self.assertIn("Use: compiled against another version of module Lib", r.stderr)
            self.assertFalse((t / "out.jar").exists())

    def test_the_current_pair_compiles(self) -> None:
        """Control."""
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                t = Path(tmp)
                docs = export(t, {"Lib": LIB, "Use": USE}, level)
                r = self.compile(t, [docs["Use"], docs["Lib"]])
                self.assertEqual(r.returncode, 0, r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
