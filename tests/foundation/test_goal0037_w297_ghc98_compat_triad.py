#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W297-g04 triad (INV-QUAL-007): GHC 9.8.4 vs 9.14.1 `foldl'` compat.

Regression: MstgToLlvm.hs (x2) and MstgDriverPipeline.hs used bare
`foldl'`, absent from Prelude in GHC 9.8.4 (present in 9.14), so
`make -f mk/goal0037-stage12.mk stage1` under default `nix develop`
failed "Variable not in scope: foldl'". Fix: qualified
`Data.Foldable.foldl'` at every site — used on both compilers, so no
unused-import warning under -Wall -Werror on 9.14 either.
Positive: qualified snippet compiles -Wall -Werror and runs (42) on
each discovered GHC 9.8.4 / 9.14.1; cached_javac Java probe compiles.
Negative: bare-`foldl'` snippet is refused by GHC 9.8.4 with
"Variable not in scope"; no bare site remains in either source.
"""
from __future__ import annotations
import glob, os, re, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]
FILES = [ROOT / "native-hs/llvm/MstgToLlvm.hs", ROOT / "native-hs/mstg/MstgDriverPipeline.hs"]
BARE = re.compile(r"(?<![\w.])foldl'")
QUAL = 'module Main where\nimport qualified Data.Foldable as Foldable\nmain :: IO ()\nmain = print (Foldable.foldl\' (+) 0 [40, 2] :: Int)\n'
BARE_SNIPPET = "module Main where\nmain :: IO ()\nmain = print (foldl' (+) 0 [40, 2] :: Int)\n"


def ghc_version(ghc: str) -> str:
    r = subprocess.run([ghc, "--version"], capture_output=True, text=True, timeout=60)
    m = re.search(r"version ([0-9.]+)", r.stdout)
    return m.group(1) if m else ""


def find_ghcs() -> dict[str, str]:
    cands: list[str] = []
    for env in ("PINNED_GHC98", "PINNED_GHC", "GHC"):
        if os.environ.get(env):
            cands.append(os.environ[env])
    cands += sorted(glob.glob("/nix/store/*-ghc-9.8.4/bin/ghc"))
    cands += sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc"))
    if shutil.which("ghc"):
        cands.append(shutil.which("ghc"))
    out: dict[str, str] = {}
    for c in cands:
        if not (c and Path(c).is_file() and os.access(c, os.X_OK)):
            continue
        v = ghc_version(c)
        if v.startswith("9.8.") and "9.8" not in out:
            out["9.8"] = c
        elif v.startswith("9.14.") and "9.14" not in out:
            out["9.14"] = c
    return out


def compile_snip(ghc: str, src_text: str, d: Path) -> subprocess.CompletedProcess:
    src = d / "Main.hs"
    src.write_text(src_text, encoding="utf-8")
    return subprocess.run([ghc, "-Wall", "-Werror", "-o", str(d / "probe"), str(src)],
                          capture_output=True, text=True, timeout=300, cwd=str(d))


class Ghc98CompatTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.ghcs = find_ghcs()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w297-tri07-"))

    def test_regression_no_bare_foldl(self) -> None:
        for f in FILES:
            t = f.read_text(encoding="utf-8")
            self.assertIn("import qualified Data.Foldable as Foldable", t, f.name)
            self.assertNotRegex(t, BARE, f.name)
        self.assertEqual(FILES[0].read_text(encoding="utf-8").count("Foldable.foldl'"), 2)
        self.assertEqual(FILES[1].read_text(encoding="utf-8").count("Foldable.foldl'"), 1)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_qualified_foldl_both_ghcs(self) -> None:
        if not self.ghcs:
            self.skipTest("no GHC 9.8/9.14 discovered")
        for label, ghc in sorted(self.ghcs.items()):
            d = self.tmp / label.replace(".", "_")
            d.mkdir(parents=True, exist_ok=True)
            r = compile_snip(ghc, QUAL, d)
            self.assertEqual(r.returncode, 0, f"{label} {ghc}: {r.stderr[-1500:]}")
            run = subprocess.run([str(d / "probe")], capture_output=True, text=True, timeout=60)
            self.assertEqual(run.stdout.strip(), "42", label)
        try:
            javac = resolve_javac()
        except FileNotFoundError:
            self.skipTest("javac unavailable for Java probe")
        src = self.tmp / "Probe.java"
        src.write_text("public class Probe { static int answer() { return 42; } }\n", encoding="utf-8")
        out = cached_javac([src], javac_bin=javac)
        self.assertTrue((out / "Probe.class").is_file())

    def test_negative_bare_foldl_refused_on_ghc98(self) -> None:
        ghc = self.ghcs.get("9.8")
        if not ghc:
            self.skipTest("GHC 9.8.4 unavailable")
        d = self.tmp / "neg98"
        d.mkdir(parents=True, exist_ok=True)
        r = compile_snip(ghc, BARE_SNIPPET, d)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("Variable not in scope", r.stderr)
        self.assertIn("foldl'", r.stderr)
        self.assertFalse((d / "probe").exists())


if __name__ == "__main__":
    unittest.main()
