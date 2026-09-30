# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 periodic review (review-1222..3217a684), finding H1: the launcher links
a long chain of top-level constructors without depending on the Java stack, and
its static refusals keep their messages and their order.

Chain. The test writes a module with `data L = N | C Int# L` and 3,000 top-level
bindings `x0 = C 1# x1` … `x2999 = C 1# x3000`, `x3000 = N`, a NOINLINE tail loop
`len`, and `entry n = len x0 n`. At -O0 and -O1 it builds through `ghc_jvm.py
build` and runs under `--jvm -Xss256k` with the argument 5. The JVM output must
be byte-identical to the oracle harness's output (3005), and standard error
must not mention StackOverflowError. Before the repair the linker built static
values by recursion, one Java frame per link, and both levels raised a
StackOverflowError under -Xss256k.

Refusals. A module with the NOINLINE statics `x0 = D x1 x2`, `x1 = C 1# N`,
`x2 = C 2# x3` and `x3 = C 3# N` is built once at -O0. Its link manifest is
edited in a copy of the JAR. The launcher must exit 3 with the refusal that the
recursive linker gave:
* x2's static definition removed: a reachable binding that is not a static
  constructor;
* x2's second argument names a binding that no manifest has: an unavailable
  static;
* D's first field made a word: x0 puts a reference in a word field;
* both of the last two edits: still x0's word field, because each argument is
  checked before the next one is built;
* x1's second argument names a constructor that no manifest describes: a
  missing constructor.

A seventh edit from the H1 review (x2's second argument names x0, an
intra-module cycle refused as `cyclic top-level constructors`) is gone:
operator order XS-OD-2 admits intra-module constructor cycles, so that
JAR now links. Cross-module cycle refusal is pinned by SelfCheck
(XS-OD-2/SCC-D3) and `tests/e2e/test_xstatics.py`
(`test_cross_module_constructor_cycle_stays_refused`); admission by the
q4/q6/q7/q10/q11 positives.
Control: the JAR with its manifest re-rendered but not edited links and prints
11 (1 + 2 + 3 + 5).

Not covered: chains through several modules; chains longer than 3,000 links;
the link-only step of `build`, which runs with the default stack; manifests
edited in other ways than these.

Run through `make goal0005-tests`, inside `nix develop`.
"""
from __future__ import annotations

import json
import shutil
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
LINKS = 3000
ARG = "5"
TIMEOUT = 1200
HEADER = "-- SPDX-License-Identifier: Apache-2.0\n{-# LANGUAGE MagicHash, NoImplicitPrelude #-}\n"


def oracle_ghc() -> Path:
    manifest = json.loads((ROOT / "artifacts" / "native-ghc" / "manifest.json").read_text(encoding="utf-8"))
    return Path(manifest["nix_output_path"]) / "bin" / "ghc"


def chain_source() -> str:
    lines = [HEADER + "module StaticChain (entry) where", "import GHC.Exts", "data L = N | C Int# L"]
    for i in range(LINKS):
        lines += [f"x{i} :: L", f"x{i} = C 1# x{i + 1}"]
    lines += [f"x{LINKS} :: L", f"x{LINKS} = N",
              "len :: L -> Int# -> Int#", "len N acc = acc", "len (C x r) acc = len r (acc +# x)",
              "{-# NOINLINE len #-}", "entry :: Int# -> Int#", "entry n = len x0 n", ""]
    return "\n".join(lines)


HARNESS = """-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE MagicHash #-}
module Main (main) where
import GHC.Exts (Int (I#))
import System.Environment (getArgs)
import StaticChain (entry)
main :: IO ()
main = do
  [a] <- getArgs
  case read a of
    I# n -> print (I# (entry n))
"""

SHAPES = HEADER + """module StaticShapes (entry) where
import GHC.Exts
data L = N | C Int# L
data D = D L L
x0 :: D
x0 = D x1 x2
{-# NOINLINE x0 #-}
x1 :: L
x1 = C 1# N
{-# NOINLINE x1 #-}
x2 :: L
x2 = C 2# x3
{-# NOINLINE x2 #-}
x3 :: L
x3 = C 3# N
{-# NOINLINE x3 #-}
len :: L -> Int# -> Int#
len N acc = acc
len (C x r) acc = len r (acc +# x)
{-# NOINLINE len #-}
sumD :: D -> Int# -> Int#
sumD (D a b) n = len a (len b n)
{-# NOINLINE sumD #-}
entry :: Int# -> Int#
entry n = sumD x0 n
"""


def named(items: list[dict], name: str) -> dict:
    [item] = [i for i in items if i["id"].get("name") == name]
    return item


def drop_x2(m: dict) -> None:
    m["static_defs"] = [d for d in m["static_defs"] if d["id"].get("name") != "x2"]


def unavailable(m: dict) -> None:
    named(m["static_defs"], "x2")["args"][1]["static"] = dict(named(m["bindings"], "x2")["id"], name="nowhere")


def word_field(m: dict) -> None:
    named(m["constructors"], "D")["field_reps"][0] = "int"


def both(m: dict) -> None:
    word_field(m)
    drop_x2(m)


def missing_constructor(m: dict) -> None:
    named(m["static_defs"], "x1")["args"][1] = {
        "kind": "constructor",
        "static": {"entity": "constructor", "module": "StaticShapes", "name": "Nowhere", "ns": "d", "unit": "main"}}


REFUSALS = {
    "drop_x2": (drop_x2, "reachable binding StaticShapes.x2#0 is not a static constructor"),
    "unavailable": (unavailable, "static StaticShapes.x2#0 refers to an unavailable static"),
    "word_field": (word_field, "static StaticShapes.x0#0 puts a reference in a word field"),
    "both": (both, "static StaticShapes.x0#0 puts a reference in a word field"),
    "missing_constructor": (missing_constructor, "missing constructor StaticShapes.Nowhere"),
}


def edited(jar: Path, out: Path, edit) -> Path:
    """A copy of `jar` whose link manifests `edit` has changed in place."""
    with zipfile.ZipFile(jar) as z:
        entries = [(info, z.read(info.filename)) for info in z.infolist()]
    with zipfile.ZipFile(out, "w") as z:
        for info, data in entries:
            if info.filename.endswith(".link.json"):
                manifest = json.loads(data)
                edit(manifest)
                data = json.dumps(manifest, separators=(",", ":"), ensure_ascii=False).encode()
            z.writestr(info, data)
    return out


def build(source: Path, entry: str, level: str, out: Path) -> Path:
    b = procgroup.run([sys.executable, str(DRIVER), "build", "--out", str(out), "--entry", entry, level, str(source)],
                      timeout=TIMEOUT)
    if b.returncode != 0:
        raise AssertionError(f"{entry} {level} build:\n{b.stderr[-2000:]}")
    return out / "program.jar"


class StaticChain(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        cls.src = Path(cls.tmp.name) / "src"
        cls.src.mkdir()
        (cls.src / "StaticChain.hs").write_text(chain_source(), encoding="utf-8")
        (cls.src / "Main.hs").write_text(HARNESS, encoding="utf-8")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def native(self, level: str) -> bytes:
        work = Path(self.tmp.name) / f"native{level}"
        shutil.copytree(self.src, work)
        b = procgroup.run([str(oracle_ghc()), "--make", level, "-threaded", "-outputdir", "out", "-o", "prog", "Main.hs"], cwd=work,
                          timeout=TIMEOUT)
        self.assertEqual(b.returncode, 0, b.stderr[-2000:])
        r = procgroup.run([str(work / "prog"), ARG], cwd=work, timeout=TIMEOUT, text=False)
        self.assertEqual(r.returncode, 0)
        return r.stdout

    def test_a_long_static_chain_links_under_a_small_java_stack(self) -> None:
        for level in ("-O0", "-O1"):
            with self.subTest(level=level):
                jar = build(self.src / "StaticChain.hs", "StaticChain.entry", level, Path(self.tmp.name) / f"out{level}")
                r = procgroup.run([sys.executable, str(DRIVER), "run", "--jvm", "-Xss256k", str(jar), "StaticChain.entry",
                                   ARG], timeout=TIMEOUT)
                self.assertNotIn("StackOverflowError", r.stderr)
                self.assertEqual(r.returncode, 0, r.stderr[-2000:])
                self.assertEqual(r.stdout.encode(), self.native(level))


class StaticRefusals(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory()
        cls.base = Path(cls.tmp.name)
        (cls.base / "StaticShapes.hs").write_text(SHAPES, encoding="utf-8")
        cls.jar = build(cls.base / "StaticShapes.hs", "StaticShapes.entry", "-O0", cls.base / "out")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmp.cleanup()

    def run_edited(self, name: str, edit):
        jar = edited(self.jar, self.base / f"{name}.jar", edit)
        return procgroup.run([sys.executable, str(DRIVER), "run", str(jar), "StaticShapes.entry", ARG], timeout=TIMEOUT)

    def test_each_edit_is_refused_as_the_recursive_linker_refused_it(self) -> None:
        for name, (edit, message) in REFUSALS.items():
            with self.subTest(edit=name):
                r = self.run_edited(name, edit)
                self.assertEqual((r.returncode, r.stdout, r.stderr), (3, "", f"ghc-jvm: link refused: {message}\n"))

    def test_an_unedited_manifest_links(self) -> None:
        """Control."""
        r = self.run_edited("unedited", lambda m: None)
        self.assertEqual((r.returncode, r.stdout), (0, "11\n"), r.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
