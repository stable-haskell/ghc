# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 governor finding G2 (periodic review question Q1): a caller's
document built against an older version of a module whose constructors changed
is refused by the compiler (exit 3), naming the constructor and what differs.

F2 and round A finding 9 check the representations of known calls. A stale
caller could still build or match a constructor that the current module no
longer describes the same way. Before the repair, compiling a stale `Use`
document with the current `Lib` document wrote a JAR. When the current `Lib`
had given the stale constructor's tag to another constructor, the program
printed that constructor's result (1000005 for 5) and exited 0.

For each change, at -O0 and -O1, the stale `Use` document compiled with the
current `Lib` document is refused, and no JAR is written:
* `B` removed and its tag given to `C`: `B` is not a constructor of `Lib`;
* `A` and `B` swapped: `A` has another tag;
* `B`'s field changed from `Word#` to `Int#`: other field representations;
* `C` added after `A` and `B`: `T` has other constructors.
Control: each current `Use` document compiles with the current `Lib` document.

Not covered: constructors of other units (they have no document in the
program); a stale document whose module is missing from the program.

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


def lib(decl: str, cases: str) -> str:
    return (HEADER + "module Lib (T (..), get) where\nimport GHC.Exts\n" + decl + "\nget :: T -> Int#\n" + cases
            + "{-# NOINLINE get #-}\n")


def use(body: str) -> str:
    return HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib\nentry :: Int# -> Int#\nentry n = " + body + "\n"


# name: (stale Lib, stale Use, current Lib, current Use, diagnostic)
CHANGES = {
    "removed": (lib("data T = A Int# | B Int#", "get (A x) = x +# 1#\nget (B x) = x +# 1000#\n"), use("get (B n)"),
                lib("data T = A Int# | C Int#", "get (A x) = x +# 1#\nget (C x) = x +# 1000000#\n"), use("get (A n)"),
                "constructor Lib.B is not a constructor of module Lib"),
    "retagged": (lib("data T = B Int# | A Int#", "get (A x) = x +# 1#\nget (B x) = x +# 1000#\n"), use("get (A n)"),
                 lib("data T = A Int# | B Int#", "get (A x) = x +# 1#\nget (B x) = x +# 1000#\n"), use("get (A n)"),
                 "constructor Lib.A has tag 2 and field representations [int] in this document, "
                 "and tag 1 and field representations [int] in module Lib"),
    "field": (lib("data T = A Int# | B Word#", "get (A x) = x +# 1#\nget (B x) = word2Int# x\n"),
              use("get (B (int2Word# n))"),
              lib("data T = A Int# | B Int#", "get (A x) = x +# 1#\nget (B x) = x\n"), use("get (B n)"),
              "constructor Lib.B has tag 2 and field representations [word] in this document, "
              "and tag 2 and field representations [int] in module Lib"),
    "sibling": (lib("data T = A Int# | B Int#", "get (A x) = x +# 1#\nget (B x) = x\n"), use("get (B n)"),
                lib("data T = A Int# | B Int# | C Int#", "get (A x) = x +# 1#\nget (B x) = x\nget (C x) = x\n"),
                use("get (B n)"),
                "constructor Lib.B belongs to Lib.T, whose constructors are [Lib.A, Lib.B] in this document "
                "and [Lib.A, Lib.B, Lib.C] in module Lib"),
}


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


class StaleConstructor(unittest.TestCase):
    def test_a_stale_callers_constructor_is_refused_naming_what_differs(self) -> None:
        for name, (stale_lib, stale_use, current_lib, current_use, diagnostic) in CHANGES.items():
            for level in ("-O0", "-O1"):
                with self.subTest(change=name, level=level), tempfile.TemporaryDirectory() as tmp:
                    current = export(Path(tmp) / "current", {"Lib": current_lib, "Use": current_use}, level)
                    stale = export(Path(tmp) / "stale", {"Lib": stale_lib, "Use": stale_use}, level)
                    jar = Path(tmp) / "out.jar"
                    r = compile_jar(jar, [current["Lib"], stale["Use"]])
                    self.assertEqual(r.returncode, 3, r.stderr[-2000:])
                    self.assertIn(diagnostic, r.stderr)
                    self.assertFalse(jar.exists())

    def test_the_current_documents_compile(self) -> None:
        """Control."""
        for name, (_, _, current_lib, current_use, _) in CHANGES.items():
            for level in ("-O0", "-O1"):
                with self.subTest(change=name, level=level), tempfile.TemporaryDirectory() as tmp:
                    current = export(Path(tmp) / "current", {"Lib": current_lib, "Use": current_use}, level)
                    r = compile_jar(Path(tmp) / "out.jar", [current["Lib"], current["Use"]])
                    self.assertEqual(r.returncode, 0, r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
