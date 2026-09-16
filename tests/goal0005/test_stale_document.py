# SPDX-License-Identifier: Apache-2.0
"""Goal 0022 finding F2, Goal 0005 freeze §11 and N10: a caller's document built
against an older version of its callee's module is refused by the compiler
(exit 3), naming the call and both representations.

`Lib.scale` takes an Int#; the stale Lib's took a Word#, and the stale caller
passes one. Compiling the stale caller's document with the current Lib's is
refused; the current pair compiles (control). Before the fix the compiler
accepted the stale pair and wrote a JAR.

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
LIB = HEADER + "module Lib (scale) where\nimport GHC.Exts\nscale :: Int# -> Int#\nscale k = k *# 7# +# 1#\n{-# NOINLINE scale #-}\n"
STALE_LIB = (HEADER + "module Lib (scale) where\nimport GHC.Exts\nscale :: Word# -> Word#\n"
             "scale k = plusWord# (timesWord# k 7##) 1##\n{-# NOINLINE scale #-}\n")
USE = HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\nentry n = scale n\n"
STALE_USE = (HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\n"
             "entry n = word2Int# (scale (int2Word# n))\n")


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


class StaleDocument(unittest.TestCase):
    def compile(self, work: Path, docs: list[Path]):
        return procgroup.run([java(), "-cp", CLASSPATH, "ghcjvm.compiler.Main", "--jar", str(work / "out.jar"),
                              *map(str, docs)], timeout=TIMEOUT)

    def test_a_stale_callers_document_is_refused_naming_the_call_and_both_representations(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                current = export(Path(tmp) / "current", {"Lib": LIB, "Use": USE}, level)
                stale = export(Path(tmp) / "stale", {"Lib": STALE_LIB, "Use": STALE_USE}, level)
                r = self.compile(Path(tmp), [current["Lib"], stale["Use"]])
                self.assertEqual(r.returncode, 3, r.stderr[-2000:])
                self.assertIn("Use.entry: call of Lib.scale passes representations [word], and the binding takes [int]",
                              r.stderr)
                self.assertFalse((Path(tmp) / "out.jar").exists())

    def test_the_current_documents_compile(self) -> None:
        """Control."""
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                current = export(Path(tmp) / "current", {"Lib": LIB, "Use": USE}, level)
                r = self.compile(Path(tmp), [current["Lib"], current["Use"]])
                self.assertEqual(r.returncode, 0, r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
