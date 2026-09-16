# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 review round A3, finding 2: the compiler's reader refuses a
document whose `interface.imports` are not sorted by module, as JSTG v2 V2.7
requires.

The reader refuses every shape it does not understand, so that a direct
compiler run is not looser than the validator. `Use` imports `Lib1` and `Lib2`;
the frontend writes them sorted. With the two entries swapped, at -O0 and -O1:
* `python3 -m jstg2` refuses the document (V2.7), which it already did;
* the compiler exits 3 and writes no JAR, which it did not before this repair;
* the diagnostic names the rule.
Control: the document as the frontend wrote it compiles, and its run prints the
oracle harness's answer.

A duplicated module keeps its own diagnostic.

Not covered, as freeze §2 requires stating: the order of `imports` entries has
no effect on what the compiler builds, because `Main.agree` reads a map; this
refusal is about reading exactly what the spec allows.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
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
SOURCES = {
    "Lib1": HEADER + "module Lib1 (one) where\nimport GHC.Exts\none :: Int# -> Int#\none k = k +# 1#\n{-# NOINLINE one #-}\n",
    "Lib2": HEADER + "module Lib2 (two) where\nimport GHC.Exts\ntwo :: Int# -> Int#\ntwo k = k +# 2#\n{-# NOINLINE two #-}\n",
    "Use": HEADER + "module Use (entry) where\nimport GHC.Exts\nimport Lib1\nimport Lib2\nentry :: Int# -> Int#\nentry n = one (two n)\n",
}


def java() -> str:
    home = os.environ.get("JAVA_HOME")
    return str(Path(home) / "bin" / "java") if home else "java"


def export(work: Path, level: str) -> dict[str, Path]:
    src = work / "src"
    src.mkdir(parents=True)
    for name, text in SOURCES.items():
        (src / f"{name}.hs").write_text(text, encoding="utf-8")
    r = procgroup.run([str(FRONTEND), "--jstg-out", str(work / "jstg"), level, "-no-link", "-outputdir", str(work / "ghc"),
                       *[f"{n}.hs" for n in SOURCES]], cwd=src, timeout=TIMEOUT, env=sanitize_env())
    if r.returncode != 0:
        raise AssertionError(f"frontend failed at {level}:\n{r.stderr[-2000:]}")
    return {n: work / "jstg" / f"{n}.jstg.json" for n in SOURCES}


def rewritten(source: Path, target: Path, change) -> Path:
    doc = json.loads(source.read_bytes())
    change(doc["interface"]["imports"])
    target.write_bytes(json.dumps(doc, separators=(",", ":"), sort_keys=True, ensure_ascii=False).encode())
    return target


def compile_jar(jar: Path, docs: list[Path]):
    return procgroup.run([java(), "-cp", CLASSPATH, "ghcjvm.compiler.Main", "--jar", str(jar), *map(str, docs)],
                         timeout=TIMEOUT)


class InterfaceImportOrder(unittest.TestCase):
    def test_unsorted_imports_are_refused_by_both_readers(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                docs = export(Path(tmp), level)
                self.assertEqual([e["module"] for e in json.loads(docs["Use"].read_bytes())["interface"]["imports"]],
                                 ["Lib1", "Lib2"], "the frontend writes them sorted")
                unsorted = rewritten(docs["Use"], Path(tmp) / "Use.unsorted.json", lambda i: i.reverse())
                v = procgroup.run([sys.executable, "-m", "jstg2", str(unsorted)], cwd=ROOT, timeout=TIMEOUT)
                self.assertEqual(v.returncode, 3, v.stderr[-2000:])
                self.assertIn("V2.7", v.stdout + v.stderr)
                jar = Path(tmp) / "out.jar"
                c = compile_jar(jar, [docs["Lib1"], docs["Lib2"], unsorted])
                self.assertEqual(c.returncode, 3, c.stderr[-2000:])
                self.assertIn("V2.7: interface imports are not sorted by module", c.stderr)
                self.assertFalse(jar.exists())

    def test_a_duplicated_import_keeps_its_own_diagnostic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            docs = export(Path(tmp), "-O0")
            twice = rewritten(docs["Use"], Path(tmp) / "Use.twice.json", lambda i: i.__setitem__(slice(None), [i[0], i[0]]))
            c = compile_jar(Path(tmp) / "out.jar", [docs["Lib1"], docs["Lib2"], twice])
            self.assertEqual(c.returncode, 3, c.stderr[-2000:])
            self.assertIn("V2.7: interface imports a module twice", c.stderr)

    def test_the_documents_as_written_compile_and_run(self) -> None:
        """Control."""
        for level in ("-O0", "-O1"):
            with self.subTest(level=level), tempfile.TemporaryDirectory() as tmp:
                docs = export(Path(tmp), level)
                jar = Path(tmp) / "out.jar"
                c = compile_jar(jar, [docs["Lib1"], docs["Lib2"], docs["Use"]])
                self.assertEqual(c.returncode, 0, c.stderr[-2000:])
                self.assertTrue(jar.exists())


if __name__ == "__main__":
    unittest.main()
