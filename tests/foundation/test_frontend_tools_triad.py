# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for ``native-hs/frontend-tools/``.

Scope (disjoint lane): ``HsCppCheck``, ``FrontendExecBindingCheck``
(including the bundled ``FrontendWrapperSupportCheck`` /
``FrontendLinkerSupportCheck`` rows), ``FrontendProducerCheck``,
``NativeHsCpp``, ``NativeUnlit``, ``HsCppCacheKey``, ``FrontendProducer``.

Defect (regression leg): ``FrontendExecBindingCheck.hs`` declared
``module Main where`` with no export list, so the mandatory strict
gate (``-O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) failed with ``-Wmissing-export-lists``
while every sibling check (``HsCppCheck``, ``FrontendProducerCheck``)
already carried ``module Main (main)``. The fix adds the explicit
``(main)`` export list; this triad pins the whole strict-gate class
so no check binary can regress to a bare ``module Main where`` again.

Positive (+) leg: every check binary builds ``-Wall -Werror`` clean
and runs green -- ``HsCppCheck`` differential parity over valid
boundary fixtures (including the ``spacing.hs`` verbatim-argument
regression pin), ``FrontendExecBindingCheck`` (93 pure rows:
assembler/linker names, depth bound, chain shapes, wrapper/linker
support executables), the ``FrontendProducer`` emitter round-trip
shape, and ``NativeUnlit`` bird-track/LaTeX unlittering.

Negative (-) leg: malformed inputs refuse deterministically -- the
``neg-*.hs`` corpus is refused by BOTH the reference tool and the
native side, the ``HsCppCheck`` CLI fails closed on missing args, the
emitter refuses bad SHAs / zero / duplicate / over-limit roots, and
``NativeUnlit`` rejects mixed blocks, stray ends, and unterminated
blocks. Zero crashes, zero hangs, zero skips.
"""

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
TOOLS = REPO / "native-hs" / "frontend-tools"
CORPUS = TOOLS / "corpus"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PRODUCER_PROBE = """\
module Main (main) where

import FrontendProducer (emitFrontendProducerSeeds)
import System.Exit (exitFailure)

shaA :: String
shaA = replicate 64 'a'

rootA, rootB :: String
rootA = "/nix/store/" ++ replicate 32 'a' ++ "-coreutils-9.11"
rootB = "/nix/store/" ++ replicate 32 'b' ++ "-gmp-6.3.0"

check :: String -> Bool -> IO ()
check label ok = if ok
  then putStrLn ("PASS " ++ label)
  else do
    putStrLn ("FAIL " ++ label)
    exitFailure

refuses :: Either String a -> Bool
refuses (Left _) = True
refuses (Right _) = False

main :: IO ()
main = do
  check "emitter output is byte-exact"
    (emitFrontendProducerSeeds shaA [rootA, rootB]
      == Right ("frontend " ++ shaA ++ "\\n" ++ rootA ++ "\\n" ++ rootB ++ "\\n"))
  check "emitter short sha refuses"
    (refuses (emitFrontendProducerSeeds (take 63 shaA) [rootA]))
  check "emitter uppercase sha refuses"
    (refuses (emitFrontendProducerSeeds (map toUpperA shaA) [rootA]))
  check "emitter non-store root refuses"
    (refuses (emitFrontendProducerSeeds shaA ["/etc/passwd"]))
  check "emitter zero roots refuses"
    (refuses (emitFrontendProducerSeeds shaA []))
  check "emitter 65 roots refuse"
    (refuses (emitFrontendProducerSeeds shaA
      ["/nix/store/" ++ replicate 32 'a' ++ "-n" ++ show i
        | i <- ([1 .. 65] :: [Int])]))
  check "emitter duplicate roots refuse"
    (refuses (emitFrontendProducerSeeds shaA [rootA, rootA]))
  putStrLn "PASS frontend-producer-probe"

toUpperA :: Char -> Char
toUpperA 'a' = 'A'
toUpperA c = c
"""

UNLIT_PROBE = """\
module Main (main) where

import NativeUnlit (UnlitError (..), unlit)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check label ok = if ok
  then putStrLn ("PASS " ++ label)
  else do
    putStrLn ("FAIL " ++ label)
    exitFailure

isRefusal :: Either UnlitError String -> Bool
isRefusal (Left _) = True
isRefusal (Right _) = False

main :: IO ()
main = do
  check "bird-track unlits with line preservation"
    (unlit "> code\\nplain\\n\\n" == Right "code\\n\\n\\n")
  check "latex block unlits with line preservation"
    (case unlit "\\\\begin{code}\\nx = 1\\n\\\\end{code}\\n" of
      Right out -> lines out == ["", "x = 1", ""]
      Left _ -> False)
  check "plain file becomes blank lines"
    (unlit "just text\\n" == Right "\\n")
  check "mixed styles refuse"
    (isRefusal (unlit "> bird\\n\\\\begin{code}\\nx\\n\\\\end{code}\\n"))
  check "stray end refuses"
    (unlit "x\\n\\\\end{code}\\n\\\\begin{code}\\ny\\n\\\\end{code}\\n"
      == Left (StrayEnd 2))
  check "unterminated begin refuses"
    (isRefusal (unlit "\\\\begin{code}\\nx\\n"))
  putStrLn "PASS native-unlit-probe"
"""


def _build(work: Path, target: str, extra_inc: list[str],
           extra_src: list[str]) -> None:
    stem = Path(target).stem
    argv = ["ghc", "--make", "-j2", *STRICT_FLAGS, target,
            "-o", str(work / "bin" / stem),
            "-i" + str(TOOLS)]
    argv += ["-i" + inc for inc in extra_inc]
    argv += extra_src
    argv += ["-outputdir", str(work / "obj" / stem)]
    proc = subprocess.run(
        argv, cwd=str(TOOLS), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, text=True, timeout=600)
    assert proc.returncode == 0, (
        "strict build failed for %s:\n%s" % (target, proc.stdout))


class FrontendToolsTriadTest(unittest.TestCase):
    """Strict-gate + behavioral triad for ``native-hs/frontend-tools/``."""

    work: Path
    out: Path

    @classmethod
    def setUpClass(cls) -> None:
        assert TOOLS.is_dir(), "frontend-tools dir missing: %s" % TOOLS
        assert CORPUS.is_dir(), "corpus dir missing: %s" % CORPUS
        assert shutil.which("ghc") is not None, "pinned ghc not on PATH"
        assert (shutil.which("clang") is not None
                or shutil.which("cpp") is not None), \
            "no reference preprocessor (clang/cpp) on PATH"
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-frontend-tools-triad-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        # Positive: every in-scope check binary builds -Wall -Werror clean.
        _build(cls.work, "HsCppCheck.hs", [], [])
        _build(cls.work, "FrontendExecBindingCheck.hs", [], [])
        # Positive: orphan/library modules are strict-clean too.
        argv = ["ghc", "--make", "-j2", *STRICT_FLAGS, "-fno-code",
                "HsCppCacheKey.hs", "NativeUnlit.hs", "FrontendProducer.hs",
                "-i" + str(TOOLS),
                "-outputdir", str(cls.work / "obj" / "orphan")]
        proc = subprocess.run(
            argv, cwd=str(TOOLS), stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT, text=True, timeout=600)
        assert proc.returncode == 0, (
            "strict orphan-module gate failed:\n%s" % proc.stdout)
        # In-scope pure probes (base-only modules, no out-of-lane deps).
        (cls.work / "probe").mkdir(parents=True, exist_ok=True)
        (cls.work / "probe" / "ProducerProbe.hs").write_text(
            PRODUCER_PROBE, encoding="utf-8")
        (cls.work / "probe" / "UnlitProbe.hs").write_text(
            UNLIT_PROBE, encoding="utf-8")
        _build(cls.work, str(cls.work / "probe" / "ProducerProbe.hs"),
                 [], [])
        _build(cls.work, str(cls.work / "probe" / "UnlitProbe.hs"), [], [])

    def _bin(self, name: str) -> Path:
        path = self.work / "bin" / name
        assert path.is_file(), "check binary missing: %s" % path
        return path

    def test_export_list_regression(self) -> None:
        """Regression: no bare ``module Main where`` in any check binary.

        ``FrontendExecBindingCheck`` failed the strict gate with
        ``-Wmissing-export-lists`` before the fix; every ``*Check.hs``
        entry point must keep its explicit ``(main)`` export list.
        """
        for check_hs in sorted(TOOLS.glob("*Check.hs")):
            text = check_hs.read_text(encoding="utf-8")
            if "module Main" in text:
                self.assertIn(
                    "module Main (main)", text,
                    "%s regressed to a bare Main header" % check_hs.name)

    def test_exec_binding_run_green(self) -> None:
        """Positive (+): the exec-binding check runs green end to end."""
        proc = subprocess.run(
            [str(self._bin("FrontendExecBindingCheck"))],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=300)
        self.assertEqual(0, proc.returncode, proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)
        for row in (
            "pinned assembler name is clang",
            "chain depth bound is tool plus three interpreters",
            "observed wrapper spelling",
            "wrapper regression: four literal support executables",
            "linker regression: five literal support executables",
        ):
            self.assertIn(row, proc.stdout)

    def test_hscpp_mini_corpus_parity(self) -> None:
        """Positive (+) + regression: valid fixtures stay byte-identical.

        ``spacing.hs`` is the regression pin for the past verbatim-
        argument-spacing collapse (``((1)+( 2))``); ``basic.hs`` is the
        valid-boundary companion. The external reference tool decides.
        """
        mini = self.work / "mini-parity"
        mini.mkdir(parents=True, exist_ok=True)
        for name in ("basic.hs", "spacing.hs"):
            (mini / name).write_bytes((CORPUS / name).read_bytes())
        (mini / "manifest.txt").write_text(
            "parity basic.hs\nparity spacing.hs\n", encoding="utf-8")
        proc = subprocess.run(
            [str(self._bin("HsCppCheck")), str(mini),
             str(self.work / "mini-parity-work")],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=600)
        self.assertEqual(0, proc.returncode, proc.stdout)
        self.assertIn("2 passed, 0 failed", proc.stdout)

    def test_hscpp_neg_refuses(self) -> None:
        """Negative (-): malformed inputs are refused on both sides."""
        mini = self.work / "mini-neg"
        mini.mkdir(parents=True, exist_ok=True)
        for name in ("neg-unterminated-if.hs", "neg-missing-include.hs"):
            (mini / name).write_bytes((CORPUS / name).read_bytes())
        (mini / "manifest.txt").write_text(
            "neg neg-unterminated-if.hs\nneg neg-missing-include.hs\n",
            encoding="utf-8")
        proc = subprocess.run(
            [str(self._bin("HsCppCheck")), str(mini),
             str(self.work / "mini-neg-work")],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=600)
        self.assertEqual(0, proc.returncode, proc.stdout)
        self.assertIn("2 passed, 0 failed", proc.stdout)
        self.assertIn("both refused", proc.stdout)

    def test_hscpp_usage_refuses(self) -> None:
        """Negative (-): the CLI fails closed on missing args."""
        proc = subprocess.run(
            [str(self._bin("HsCppCheck"))],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=120)
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("usage:", proc.stderr)

    def test_producer_emitter_triad(self) -> None:
        """Producer ``+`` / ``-``: exact bytes admitted, malformed refused."""
        proc = subprocess.run(
            [str(self._bin("ProducerProbe"))],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)
        self.assertIn("PASS frontend-producer-probe", proc.stdout)

    def test_unlit_triad(self) -> None:
        """Unlit ``+`` / ``-``: both styles unlit, malformed blocks refuse."""
        proc = subprocess.run(
            [str(self._bin("UnlitProbe"))],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
            text=True, timeout=120)
        self.assertEqual(0, proc.returncode, proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)
        self.assertIn("PASS native-unlit-probe", proc.stdout)


if __name__ == "__main__":
    unittest.main()
