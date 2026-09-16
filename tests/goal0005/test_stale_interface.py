# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A2, finding 3: a caller's document compiled against
another version of a module it imports is refused by the compiler (exit 3),
through the interface hashes of JSTG v2 V2.7.

Two stale pairs that no representation or constructor check could see. Before
the repair, each compiled with the current library's document and ran:
* E3b: `get`'s parameter changed from `T` to `U` (both one `Int#` field); the
  stale `Use` passes an `A`;
* E5b: the static `x` changed from `T` (`B 5#`) to `U` (`U 100#`); the stale `Use`
  matches it with `T`'s alternatives, and printed 1000100 where the current pair
  prints 107.

At -O0 and -O1, the stale `Use` document compiled with the current `Lib`
document is refused, naming `Lib`, and writes no JAR. Control: the current pair
compiles.

Not covered, as freeze §2 requires stating: a change that GHC's ABI hash does
not record (spec V2.7, bound); a stale document whose imported module is not
among the inputs; documents of other units.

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
LIB_HEAD = "module Lib (T (..), U (..), {exports}) where\nimport GHC.Exts\ndata T = A Int# | B Int#\ndata U = U Int#\n"


def lib(exports: str, body: str) -> str:
    return HEADER + LIB_HEAD.format(exports=exports) + body


def use(body: str) -> str:
    return HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\nentry n = " + body + "\n"


# name: (stale Lib, stale Use, current Lib, current Use)
CASES = {
    "E3b": (lib("get", "get :: T -> Int#\nget (A x) = x +# 1000#\nget (B x) = x +# 2000#\n{-# NOINLINE get #-}\n"), use("get (A n)"),
            lib("get", "get :: U -> Int#\nget (U x) = x\n{-# NOINLINE get #-}\n"), use("get (U n)")),
    "E5b": (lib("x", "x :: T\nx = B 5#\n{-# NOINLINE x #-}\n"), use("case x of\n  A a -> a +# 1000000#\n  B b -> b +# n"),
            lib("x", "x :: U\nx = U 100#\n{-# NOINLINE x #-}\n"), use("case x of U a -> a +# n")),
}
DIAGNOSTIC = "Use: compiled against another version of module Lib"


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


def compile_jar(jar: Path, docs: list[Path]):
    return procgroup.run([java(), "-cp", CLASSPATH, "ghcjvm.compiler.Main", "--jar", str(jar), *map(str, docs)],
                         timeout=TIMEOUT)


class StaleInterface(unittest.TestCase):
    def test_a_document_compiled_against_another_version_is_refused(self) -> None:
        for name, (stale_lib, stale_use, current_lib, current_use) in CASES.items():
            for level in ("-O0", "-O1"):
                with self.subTest(case=name, level=level), tempfile.TemporaryDirectory() as tmp:
                    current = export(Path(tmp) / "current", {"Lib": current_lib, "Use": current_use}, level)
                    stale = export(Path(tmp) / "stale", {"Lib": stale_lib, "Use": stale_use}, level)
                    jar = Path(tmp) / "out.jar"
                    r = compile_jar(jar, [current["Lib"], stale["Use"]])
                    self.assertEqual(r.returncode, 3, r.stderr[-2000:])
                    self.assertIn(DIAGNOSTIC, r.stderr)
                    self.assertFalse(jar.exists())

    def test_the_current_documents_compile(self) -> None:
        """Control."""
        for name, (_, _, current_lib, current_use) in CASES.items():
            for level in ("-O0", "-O1"):
                with self.subTest(case=name, level=level), tempfile.TemporaryDirectory() as tmp:
                    current = export(Path(tmp) / "current", {"Lib": current_lib, "Use": current_use}, level)
                    r = compile_jar(Path(tmp) / "out.jar", [current["Lib"], current["Use"]])
                    self.assertEqual(r.returncode, 0, r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
