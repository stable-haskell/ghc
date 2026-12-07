# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Wave 180 frontend-tools.

Owned scope: ``native-hs/frontend-tools/`` (P0 #3 slice) and this triad
module. No other lane files are touched.

Defect (regression leg): ``NativeHsCpp.resolveInclude`` reported a missing
include as ``CppError includerDisp 0`` -- line ``0``, a line that does not
exist -- while every sibling refusal on the same path (``parseIncludeName``,
the ``readCanonFile`` failure, the include-cycle check) already names the
directive line. The fix threads the ``#include`` logical line number into
``resolveInclude`` so the refusal carries the directive coordinates
(``file=missing.hs line=4`` for an include on line 4). The pre-fix oracle is
resolved mechanically: the parent of the commit introducing ``includerLine``,
falling back to ``HEAD`` while the repair is still uncommitted.

Positive (+) leg: every in-scope library module builds ``-Wall -Werror``
clean under the full strict flag set (including ``-Wmissing-export-lists``);
the ``HsCppCheck`` differential oracle stays byte-for-byte green over the
full valid corpus (10 parity cases); ``FrontendExecBindingCheck`` and
``PerfNativeFrontendToolsB3Check`` run green end to end.

Negative (-) leg: malformed inputs refuse deterministically -- the ``neg``
corpus is refused by BOTH the reference tool and the native side, the
``HsCppCheck`` CLI fails closed on bad arity, an unknown manifest kind
refuses naming the kind and line, and the missing-include probe refuses
instead of accepting.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs" / "frontend-tools"
CORPUS = TOOLS / "corpus"

MARKER = "includerLine"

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

ORPHAN_MODULES = [
    "NativeHsCpp.hs",
    "NativeUnlit.hs",
    "HsCppCacheKey.hs",
    "FrontendProducer.hs",
    "FrontendExecBinding.hs",
    "FrontendWrapperSupport.hs",
    "FrontendLinkerSupport.hs",
]

PROBE_SRC = """\
module Main (main) where

import NativeHsCpp (CppError (..), cppPreprocess, defaultCppConfig)

main :: IO ()
main = do
  result <- cppPreprocess defaultCppConfig "missing.hs" inputBytes
  case result of
    Left (CppError file line msg) ->
      putStrLn ("REFUSED file=" ++ file ++ " line=" ++ show line
        ++ " msg=" ++ msg)
    Right _ -> putStrLn "ACCEPTED"

inputBytes :: String
inputBytes =
  "#define A 1\\n\\n\\n#include \\"does-not-exist-zz.h\\"\\nx = 1\\n"
"""


def _find_ghc() -> str:
    found = shutil.which("ghc")
    if found:
        return found
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).is_file():
        return pinned
    raise unittest.SkipTest("no GHC 9.14 oracle on PATH")


def _run(cmd, *, cwd, timeout, extra_env=None):
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    return subprocess.run(
        cmd,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
        env=env,
    )


def _pre_fix_rev() -> str:
    """Resolve the pre-fix commit for the regression oracle.

    The parent of the commit introducing the lane marker; ``HEAD``
    while the repair is still uncommitted.
    """
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "log", "--reverse",
         "--format=%P", "-S", MARKER, "--",
         "native-hs/frontend-tools/NativeHsCpp.hs"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    parents = proc.stdout.decode("utf-8", "replace").strip().split()
    if parents and parents[0]:
        return parents[0].split()[0]
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "rev-parse", "HEAD"],
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
    )
    head = proc.stdout.decode("utf-8", "replace").strip()
    if not head:
        raise unittest.SkipTest("no git HEAD for regression oracle")
    return head


class UnifiedW180FrontendToolsTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert TOOLS.is_dir(), "frontend-tools dir missing: %s" % TOOLS
        assert CORPUS.is_dir(), "corpus dir missing: %s" % CORPUS
        cls.ghc = _find_ghc()
        if shutil.which("clang") is None and shutil.which("cpp") is None:
            raise unittest.SkipTest("no reference preprocessor (clang/cpp)")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-unified-w180-frontend-tools-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        # Positive: every in-scope library module is strict-clean.
        orphan_obj = cls.work / "obj-orphan"
        orphan_obj.mkdir(parents=True, exist_ok=True)
        proc = _run(
            [cls.ghc, "--make", "-j4", *STRICT_FLAGS, "-fno-code",
             *ORPHAN_MODULES,
             "-i" + str(TOOLS), "-outputdir", str(orphan_obj)],
            cwd=TOOLS, timeout=600)
        assert proc.returncode == 0, (
            "strict orphan-module gate failed:\n"
            + proc.stdout.decode("utf-8", "replace")[-4000:])
        # Positive: every check binary builds strict-clean.
        cls.probe_new_src = cls.work / "probe-new-src"
        cls.probe_new_src.mkdir(parents=True, exist_ok=True)
        for target in ("HsCppCheck", "FrontendExecBindingCheck",
                       "PerfNativeFrontendToolsB3Check"):
            objdir = cls.work / ("obj-" + target)
            objdir.mkdir(parents=True, exist_ok=True)
            proc = _run(
                [cls.ghc, "--make", "-j4", *STRICT_FLAGS,
                 "-threaded", "-rtsopts", "-hide-all-packages",
                 "-package", "base", "-package", "directory",
                 "-package", "filepath", "-package", "process",
                 "-package", "time", "-package", "bytestring",
                 "-package", "unix",
                 "native-hs/frontend-tools/%s.hs" % target,
                 "-inative-hs/frontend-tools",
                 "-outputdir", str(objdir),
                 "-o", str(cls.work / "bin" / target)],
                cwd=ROOT, timeout=900)
            assert proc.returncode == 0, (
                "strict %s build failed:\n%s" % (
                    target,
                    proc.stdout.decode("utf-8", "replace")[-4000:]))
        # Regression oracle: pre-fix vs fixed probe binaries.
        old_src = cls.work / "oldsrc"
        old_src.mkdir(parents=True, exist_ok=True)
        pre_rev = _pre_fix_rev()
        proc = subprocess.run(
            ["git", "-C", str(ROOT), "show",
             "%s:native-hs/frontend-tools/NativeHsCpp.hs" % pre_rev],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
        )
        assert proc.returncode == 0, "git show of pre-fix source failed"
        (old_src / "NativeHsCpp.hs").write_bytes(proc.stdout)
        new_src = cls.work / "newsrc"
        new_src.mkdir(parents=True, exist_ok=True)
        (new_src / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        (old_src / "Probe.hs").write_text(PROBE_SRC, encoding="utf-8")
        # NOTE [Probe build cwd]: both probe builds run with a neutral cwd
        # holding no Haskell sources. ``ghc --make`` searches the current
        # directory for modules, so building the pre-fix probe with
        # ``cwd=TOOLS`` silently resolved ``NativeHsCpp`` to the fixed
        # working-tree copy instead of the pre-fix ``oldsrc`` snapshot and
        # masked the line-0 defect the regression leg must reproduce.
        probe_cwd = cls.work / "probe-cwd"
        probe_cwd.mkdir(parents=True, exist_ok=True)
        for label, srcdir in (("old", old_src), ("new", new_src)):
            objdir = cls.work / ("obj-probe-" + label)
            objdir.mkdir(parents=True, exist_ok=True)
            inc = str(TOOLS) if label == "new" else str(old_src)
            proc = _run(
                [cls.ghc, "--make", "-j4", *STRICT_FLAGS, "-i-",
                 str(srcdir / "Probe.hs"),
                 "-i" + inc,
                 "-outputdir", str(objdir),
                 "-o", str(cls.work / "bin" / ("probe-" + label))],
                cwd=probe_cwd, timeout=600)
            assert proc.returncode == 0, (
                "strict probe-%s build failed:\n%s" % (
                    label, proc.stdout.decode("utf-8", "replace")[-4000:]))
        cls.empty = cls.work / "empty"
        cls.empty.mkdir(parents=True, exist_ok=True)

    def _bin(self, name: str) -> Path:
        path = self.work / "bin" / name
        assert path.is_file(), "check binary missing: %s" % path
        return path

    def _probe_out(self, label: str) -> str:
        proc = _run([str(self._bin("probe-" + label))],
                    cwd=self.empty, timeout=120)
        assert proc.returncode == 0, proc.stdout.decode("utf-8", "replace")
        return proc.stdout.decode("utf-8", "replace").strip()

    # -- regression leg -------------------------------------------------

    def test_regression_missing_include_names_directive_line(self) -> None:
        """Pre-fix the missing-include refusal pointed at line 0; now it
        names the ``#include`` directive line (line 4, file ``missing.hs``).
        Both sides still refuse -- only the coordinates changed."""
        old_out = self._probe_out("old")
        self.assertIn("REFUSED", old_out,
                      msg="oracle must refuse, not accept")
        self.assertIn("line=0", old_out,
                      msg="oracle must show the line-0 defect")
        new_out = self._probe_out("new")
        self.assertIn(
            "REFUSED file=missing.hs line=4 "
            "msg=file not found: does-not-exist-zz.h", new_out)

    # -- positive (+) leg ------------------------------------------------

    def test_positive_full_corpus_parity(self) -> None:
        """The real differential corpus still passes end to end."""
        workdir = self.work / "full-work"
        if workdir.exists():
            shutil.rmtree(workdir)
        proc = _run(
            [str(self._bin("HsCppCheck")), str(CORPUS), str(workdir)],
            cwd=TOOLS, timeout=900)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0, msg=out[-3000:])
        self.assertIn("21 passed, 0 failed", out)

    def test_positive_exec_binding_green(self) -> None:
        """The exec-binding check (with wrapper/linker rows) runs green."""
        proc = _run([str(self._bin("FrontendExecBindingCheck"))],
                    cwd=TOOLS, timeout=300)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(0, proc.returncode, out)
        self.assertNotIn("FAIL", out)
        self.assertIn("four literal support executables", out)
        self.assertIn("five literal support executables", out)

    def test_positive_b3_check_green(self) -> None:
        """The B3 performance-slice checker runs green end to end."""
        proc = _run([str(self._bin("PerfNativeFrontendToolsB3Check"))],
                    cwd=TOOLS, timeout=300)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(0, proc.returncode, out)
        self.assertNotIn("FAIL", out)
        self.assertIn("checks passed", out)

    # -- negative (-) leg ------------------------------------------------

    def test_negative_corpus_refuses_both_sides(self) -> None:
        """Malformed inputs are refused by BOTH sides, without hanging."""
        mini = self.work / "mini-neg"
        if mini.exists():
            shutil.rmtree(mini)
        mini.mkdir(parents=True)
        for name in ("neg-unterminated-if.hs", "neg-missing-include.hs"):
            (mini / name).write_bytes((CORPUS / name).read_bytes())
        (mini / "manifest.txt").write_text(
            "neg neg-unterminated-if.hs\nneg neg-missing-include.hs\n",
            encoding="utf-8")
        proc = _run(
            [str(self._bin("HsCppCheck")), str(mini),
             str(self.work / "mini-neg-work")],
            cwd=TOOLS, timeout=600)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertEqual(0, proc.returncode, out)
        self.assertIn("2 passed, 0 failed", out)
        self.assertIn("both refused", out)

    def test_negative_cli_and_manifest_fail_closed(self) -> None:
        """Bad CLI arity and an unknown manifest kind refuse cleanly."""
        proc = _run([str(self._bin("HsCppCheck"))], cwd=TOOLS, timeout=120)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertNotEqual(0, proc.returncode)
        self.assertIn("usage:", out)
        mini = self.work / "mini-bogus"
        if mini.exists():
            shutil.rmtree(mini)
        mini.mkdir(parents=True)
        (mini / "ok.hs").write_text("x = 1\n", encoding="utf-8")
        (mini / "manifest.txt").write_text(
            "parity ok.hs\nbogus ok.hs\n", encoding="utf-8")
        proc = _run(
            [str(self._bin("HsCppCheck")), str(mini),
             str(self.work / "mini-bogus-work")],
            cwd=TOOLS, timeout=600)
        out = proc.stdout.decode("utf-8", "replace")
        self.assertNotEqual(0, proc.returncode, out)
        self.assertIn("unknown case kind", out)


if __name__ == "__main__":
    unittest.main()
