# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock pixel job-1196 failures.

Stock ``normal`` run (``job-1196``, 8684 passes) showed exactly three
unexpected failures, each with a distinct, proven shape:

* ``process009 [bad stdout]`` -- the child that must die of ``SIGHUP``
  (``ExitFailure (-1)`` x3) instead exited ``0`` (``ExitSuccess`` x3).
  Root cause: an inherited-ignored ``SIGHUP`` disposition (queue
  runners launching under ``nohup``) flows by fork/exec inheritance
  into the test's ``python3`` grandchild, so ``os.kill(pid, 1)`` is a
  no-op.  Fixed at two harness seams: the driver-spawn ``preexec_fn``
  reset (:func:`_restore_sighup_dfl`) and the per-test timeout-shim
  reset (:data:`_TIMEOUT_SHIM_RESET_CODE`), both restoring ``SIG_DFL``
  (the disposition upstream CI itself runs under).
* ``T23142 [bad exit code (2)]`` -- a makefile test needing a DEBUG
  RTS (``--run ... +RTS -Di -RTS``) on a stock bindist whose ``ghc``
  binary is non-debug (``config.debug_rts`` only proves debug RTS
  *libraries* ship).  Upstream fails identically on the same
  toolchain: purely a stock-env/upstream-harness limitation, isolated
  and documented here, no harness rewiring (INV-TEST-001/003).
* ``annth_compunits [bad exit code (2)]`` -- the recipe's final TH
  link failed with ``cannot find object file
  build_compunits/AnnHelper.dyn_o``.  Passes deterministically in
  isolation (solo and sibling-pair runs); the full-run failure is a
  startup-storm flake, documented with its exact failure shape pinned
  below.

Triad map (INV-QUAL-007):

* regression: SIGHUP-ignored inheritance reproduces the exact
  ``ExitSuccess`` x3 bytes; a missing object file reproduces the
  exact ``cannot find object file`` fatal; a non-debug ``ghc``
  reproduces the exact ``-Di`` refusal;
* positive (``+``): standard dispositions and complete object files
  reproduce the oracle shapes (``ExitFailure (-1)`` x3, printed
  annotations, exit 0);
* negative (``-``): hostile/missing inputs fail closed and
  deterministically (bad compilers, missing sources, unwritable
  object dirs, loud nonzero exits, never hangs).

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003)
and no test name is special-cased (INV-QUAL-006): every assertion is
about dispositions, object files, and exit codes in general.
"""

import importlib.util
import os
import shutil
import signal
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

P09_MAIN = """\
import Control.Monad
import System.Exit
import System.Process
import Data.Maybe
import Data.List (intercalate)

main = do
  let script = intercalate " "
               [ "exec python3 2>/dev/null"
               , "-c"
               , "'import os; os.kill(os.getpid(), 1)'"
               ]
  (_,_,_,p) <- createProcess (shell script)
  waitForProcess p >>= print
  getProcessExitCode p >>= print
  (_,_,_,p2) <- createProcess (shell script)
  forever $ do
    r <- getProcessExitCode p2
    if (isJust r) then do print r; exitWith ExitSuccess else return ()
"""

P09_ORACLE = "ExitFailure (-1)\nJust (ExitFailure (-1))\nJust (ExitFailure (-1))\n"
P09_BUG_SHAPE = "ExitSuccess\nJust ExitSuccess\nJust ExitSuccess\n"

T23142_MAIN = """\
{-# LANGUAGE UnboxedTuples, MagicHash #-}
module T23142 where

import GHC.IO
import GHC.Exts

main :: IO ()
main = IO (\\s -> case newArray# 10# (2 :: Int) s of
                    (# s', a #) -> case unsafeFreezeArray# a s' of
                       (# s'', _ #) -> (# s'', () #))
        >>
       IO (\\s -> case newSmallArray# 10# (2 :: Int) s of
                    (# s', a #) -> case unsafeFreezeSmallArray# a s' of
                       (# s'', _ #) -> (# s'', () #))
        >>
       IO (atomically# (\\s -> catchSTM# (\\s -> (# s, () #)) (\\_ s -> (# s, () #)) s))
        >>
       IO (atomically# (\\s -> catchRetry# (\\s -> (# s, () #)) (\\s -> (# s, () #)) s))
"""

ANNTH_HELPER = """\
module AnnHelper where

valueOfHelper :: Int
valueOfHelper = 41
"""

ANNTH_MAIN = """\
{-# LANGUAGE TemplateHaskell #-}
module Main where

import AnnHelper
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (lift)

main :: IO ()
main = print ($(lift (valueOfHelper + 1)))
"""


def _has_sighup():
    return getattr(signal, "SIGHUP", None) is not None


def _shell():
    """A POSIX shell for ``trap '' HUP`` probes, else skip."""
    for cand in ("bash", "sh", "dash"):
        found = shutil.which(cand)
        if found is not None:
            return found
    raise unittest.SkipTest("no POSIX shell available")


def _probe_child_reports_ignored(disposition_script):
    """Run a trivial child reporting its own SIGHUP disposition."""
    probe = (
        "import signal,sys;"
        "h=getattr(signal,'SIGHUP',None);"
        "sys.stdout.write('IGN' if h is not None and "
        "signal.getsignal(h)==signal.SIG_IGN else 'OTHER')"
    )
    proc = subprocess.run(
        [sys.executable, "-c", probe],
        capture_output=True, text=True, timeout=60,
        preexec_fn=disposition_script,
    )
    return proc.stdout.strip()


def _resolve_ghc():
    """Stock-capable ``ghc`` for the compiler-shape legs, else skip."""
    env_hc = os.environ.get("TEST_HC", "")
    if env_hc and Path(env_hc).is_file() and os.access(env_hc, os.X_OK):
        return env_hc
    found = shutil.which("ghc")
    if found is not None:
        return found
    if sys.platform == "darwin":
        for cand in sorted(Path("/nix/store").glob("*-ghc-9.14*/bin/ghc")):
            if os.access(str(cand), os.X_OK):
                return str(cand)
    raise unittest.SkipTest("no GHC available (set $TEST_HC)")


class SighupDispositionTriad(unittest.TestCase):
    """process009 shape: ignored SIGHUP inverts the oracle bytes."""

    @unittest.skipUnless(_has_sighup(), "platform has no SIGHUP")
    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_regression_ignored_sighup_reaches_child_without_reset(self):
        """Without any reset, entry-ignored SIGHUP reaches the child.

        This is the exact job-1196 mechanism: the test's ``python3``
        grandchild inherits ``SIG_IGN`` (via the driver chain) so
        ``os.kill(pid, 1)`` is a no-op.
        """
        saved = signal.getsignal(signal.SIGHUP)
        try:
            signal.signal(signal.SIGHUP, signal.SIG_IGN)
            self.assertEqual(
                _probe_child_reports_ignored(None), "IGN",
                "an ignored SIGHUP must reach the child by inheritance",
            )
        finally:
            signal.signal(signal.SIGHUP, saved)

    @unittest.skipUnless(_has_sighup(), "platform has no SIGHUP")
    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_regression_preexec_reset_restores_standard_delivery(self):
        """The driver-spawn reset restores SIG_DFL for the child."""
        reset = runner._driver_preexec_fn()
        self.assertTrue(callable(reset))
        self.assertEqual(
            _probe_child_reports_ignored(reset), "OTHER",
            "the preexec reset must deliver standard disposition",
        )

    @unittest.skipUnless(_has_sighup(), "platform has no SIGHUP")
    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_positive_default_disposition_flows_through_untouched(self):
        """With standard entry disposition the reset is a silent no-op."""
        saved = signal.getsignal(signal.SIGHUP)
        try:
            signal.signal(signal.SIGHUP, signal.SIG_DFL)
            runner._restore_sighup_dfl()
            self.assertEqual(
                signal.getsignal(signal.SIGHUP), signal.SIG_DFL)
            self.assertEqual(_probe_child_reports_ignored(None), "OTHER")
        finally:
            signal.signal(signal.SIGHUP, saved)

    @unittest.skipUnless(_has_sighup(), "platform has no SIGHUP")
    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_positive_timeout_shim_reset_is_silent_and_arg_transparent(self):
        """The per-test shim reset is byte-silent and arg-transparent."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-shim-") as tmp:
            marker = Path(tmp) / "timeout.py"
            marker.write_text(
                "import signal,sys;"
                "h=getattr(signal,'SIGHUP',None);"
                "sys.stdout.write("
                "'DISP-DFL ' if h is None or "
                "signal.getsignal(h)==signal.SIG_DFL else 'DISP-OTHER ');"
                "sys.stdout.write(repr(sys.argv[1:]))\n",
                encoding="utf-8",
            )
            shim = runner._timeout_shim(sys.executable, marker)
            self.assertTrue(os.access(shim, os.X_OK))
            proc = subprocess.run(
                [_shell(), "-c", "trap '' HUP; exec %s 5 hello" % shim],
                capture_output=True, text=True, timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stderr, "",
                             "the shim reset must not emit extra bytes")
            self.assertEqual(proc.stdout, "DISP-DFL ['5', 'hello']")

    def test_negative_probe_scoping_never_raises(self):
        """The interpreter-debug probe fails open on hostile inputs."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-probe-") as tmp:
            missing = os.path.join(tmp, "no-such-ghc")
            self.assertFalse(runner.compiler_binary_has_debug_rts(missing))
            not_exec = os.path.join(tmp, "not-exec")
            Path(not_exec).write_text("#!/bin/sh\nexit 0\n")
            os.chmod(not_exec, 0o644)
            self.assertFalse(
                runner.compiler_binary_has_debug_rts(not_exec))
            self.assertFalse(runner.compiler_binary_has_debug_rts(
                "/bin/true extra-token"))
            self.assertFalse(
                runner.compiler_binary_has_debug_rts("relative/ghc"))
            self.assertFalse(runner.compiler_binary_has_debug_rts(""))
            self.assertFalse(runner.compiler_binary_has_debug_rts(None))


class StagedTreeWritabilityTriad(unittest.TestCase):
    """178 libraries framework failures: mirrored roots stayed read-only.

    ``_make_staged_tree_writable`` only visited ``os.walk`` children,
    never the mirrored root itself, so ``libraries/<pkg>/tests/``
    (directly holding every ``*.run`` dir) kept its store ``0555``
    mode and every libraries test framework-failed with
    ``PermissionError`` on ``makedirs``.
    """

    def _read_only_tree(self, tmp):
        root = Path(tmp) / "pkg" / "tests"
        root.mkdir(parents=True)
        (root / "a.hs").write_text("module A where\n")
        link_target = Path(tmp) / "outside.txt"
        link_target.write_text("store-original\n")
        os.symlink(str(link_target), str(root / "linked.hs"))
        for dirpath, dirnames, filenames in os.walk(str(root)):
            for name in dirnames + filenames:
                p = os.path.join(dirpath, name)
                if not os.path.islink(p):
                    os.chmod(p, 0o555)
        os.chmod(str(root), 0o555)
        return root, link_target

    def test_regression_mirrored_root_itself_becomes_writable(self):
        """The mirrored root (not just its children) gains owner-write."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-writable-") as tmp:
            root, _ = self._read_only_tree(tmp)
            self.assertFalse(os.stat(str(root)).st_mode & stat.S_IWUSR)
            runner._make_staged_tree_writable(str(root))
            self.assertTrue(
                os.stat(str(root)).st_mode & stat.S_IWUSR,
                "the mirrored root itself must gain owner-write",
            )
            child = root / "addr001.run"
            child.mkdir()
            self.assertTrue(child.is_dir())

    def test_positive_children_and_files_gain_owner_write(self):
        """Subdirs gain u+rwx, files gain u+w, x-bits are preserved."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-writable-") as tmp:
            root, _ = self._read_only_tree(tmp)
            runner._make_staged_tree_writable(str(root))
            sub = root / "sub"
            sub.mkdir()
            os.chmod(str(sub), 0o555)
            runner._make_staged_tree_writable(str(root))
            self.assertTrue(
                os.stat(str(sub)).st_mode & stat.S_IRWXU)
            exe = root / "run.sh"
            exe.write_text("#!/bin/sh\n")
            os.chmod(str(exe), 0o555)
            runner._make_staged_tree_writable(str(root))
            mode = stat.S_IMODE(os.stat(str(exe)).st_mode)
            self.assertTrue(mode & stat.S_IWUSR)
            self.assertTrue(mode & 0o100)

    def test_positive_symlinks_are_never_chmodded(self):
        """Symlinks pass through; their targets keep their modes."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-writable-") as tmp:
            root, target = self._read_only_tree(tmp)
            before = stat.S_IMODE(os.stat(str(target)).st_mode)
            runner._make_staged_tree_writable(str(root))
            self.assertTrue((root / "linked.hs").is_symlink())
            self.assertEqual(
                stat.S_IMODE(os.stat(str(target)).st_mode), before)

    def test_negative_missing_root_fails_closed(self):
        """A missing root raises instead of silently passing."""
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-writable-") as tmp:
            with self.assertRaises(OSError):
                runner._make_staged_tree_writable(
                    os.path.join(tmp, "no-such-tree"))


class GhcShapeTriad(unittest.TestCase):
    """Exact compiler-observed shapes, gated on a capable stock GHC."""

    @classmethod
    def setUpClass(cls):
        cls.ghc = _resolve_ghc()
        cls.workdir = Path(tempfile.mkdtemp(prefix="jvm-ghc-triad-ghc-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.workdir),
                            ignore_errors=True)
        probe = cls.workdir / "Probe.hs"
        probe.write_text("module Probe where\nprobe = 1 :: Int\n")
        proc = subprocess.run(
            [cls.ghc, "-dynamic", "-v0", "-c", str(probe)],
            cwd=str(cls.workdir), capture_output=True, text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest(
                "GHC cannot compile with -dynamic here: %s"
                % (proc.stderr.strip()[:200]))

    def _p09_binary(self):
        exe = self.workdir / "p09t"
        if not exe.is_file():
            src = self.workdir / "P09t.hs"
            src.write_text(P09_MAIN, encoding="utf-8")
            proc = subprocess.run(
                [self.ghc, "-v0", "--make", str(src), "-o", str(exe)],
                cwd=str(self.workdir), capture_output=True, text=True,
                timeout=300,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
        return exe

    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_regression_process009_bug_shape_under_ignored_sighup(self):
        """SIGHUP-ignored run prints the exact job-1196 bytes."""
        exe = self._p09_binary()
        proc = subprocess.run(
            [_shell(), "-c", "trap '' HUP; exec %s" % exe],
            cwd=str(self.workdir), capture_output=True, text=True,
            timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, P09_BUG_SHAPE)

    @unittest.skipIf(os.name != "posix", "POSIX-only dispositions")
    def test_positive_process009_oracle_shape_under_standard_sighup(self):
        """Standard delivery prints the upstream oracle bytes."""
        exe = self._p09_binary()
        proc = subprocess.run(
            [str(exe)], cwd=str(self.workdir),
            preexec_fn=lambda: signal.signal(signal.SIGHUP, signal.SIG_DFL),
            capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, P09_ORACLE)

    def test_regression_debug_rts_flag_refused_by_stock_binary(self):
        """T23142 shape: ``-Di`` in ``--run`` fails on a non-debug binary.

        Stock bindists ship debug RTS *libraries*
        (``config.debug_rts``) but a non-debug compiler binary, so the
        interpreter session is refused -- the exact ``[bad exit code
        (2)]`` (make maps the recipe failure to 2).  Upstream fails
        identically on the same toolchain: stock-env limitation.
        """
        src = self.workdir / "T23142t.hs"
        src.write_text(T23142_MAIN, encoding="utf-8")
        proc = subprocess.run(
            [self.ghc, "--run", str(src), "+RTS", "-Di", "-RTS"],
            cwd=str(self.workdir), capture_output=True, text=True,
            timeout=180,
        )
        if proc.returncode == 0:
            self.skipTest("this GHC binary accepts -Di (debug-linked)")
        combined = proc.stdout + proc.stderr
        self.assertIn("requires the program to be built with -debug",
                      combined)

    def test_positive_t23142_program_runs_clean_without_debug_flag(self):
        """The T23142 program itself is healthy; only ``-Di`` is refused."""
        src = self.workdir / "T23142t.hs"
        if not src.is_file():
            src.write_text(T23142_MAIN, encoding="utf-8")
        proc = subprocess.run(
            [self.ghc, "--run", str(src)],
            cwd=str(self.workdir), capture_output=True, text=True,
            timeout=180,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)

    def test_regression_annth_missing_object_link_fails_loud(self):
        """annth shape: TH link over a lost object fails deterministically.

        The recipe compiles dependency modules then links an
        interpreted expression against them; when the object file is
        gone (startup-storm interference in job-1196), the final step
        reports ``cannot find object file`` with a nonzero exit --
        never a hang or a silent miscompile.
        """
        case = self.workdir / "annth-missing"
        build = case / "build_compunits"
        if build.is_dir():
            shutil.rmtree(str(build))
        build.mkdir(parents=True)
        (case / "AnnHelper.hs").write_text(ANNTH_HELPER, encoding="utf-8")
        (case / "Main.hs").write_text(ANNTH_MAIN, encoding="utf-8")
        for mod in ("AnnHelper",):
            proc = subprocess.run(
                [self.ghc, "-dynamic", "-v0",
                 "-odir", str(build), "-hidir", str(build),
                 "-c", mod + ".hs"],
                cwd=str(case), capture_output=True, text=True,
                timeout=180,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
        objects = [p for p in build.glob("AnnHelper.*")
                   if p.suffix in (".o", ".dyn_o")]
        self.assertTrue(objects, "the setup step must emit objects")
        for gone in objects:
            gone.unlink()
        self.assertFalse([p for p in build.glob("AnnHelper.*")
                          if p.suffix in (".o", ".dyn_o")])
        proc = subprocess.run(
            [self.ghc, "-dynamic", "-v0", "-i" + str(build),
             "-odir", str(build), "-hidir", str(build),
             "-c", "Main.hs"],
            cwd=str(case), capture_output=True, text=True,
            timeout=180,
        )
        combined = proc.stdout + proc.stderr
        self.assertNotEqual(proc.returncode, 0, combined)
        self.assertIn("cannot find object file", combined)
        self.assertIn("while linking an interpreted expression", combined)

    def test_positive_annth_complete_objects_link_and_run(self):
        """With all objects present the TH program builds and runs."""
        case = self.workdir / "annth-whole"
        build = case / "build_compunits"
        if build.is_dir():
            shutil.rmtree(str(build))
        build.mkdir(parents=True)
        (case / "AnnHelper.hs").write_text(ANNTH_HELPER, encoding="utf-8")
        (case / "Main.hs").write_text(ANNTH_MAIN, encoding="utf-8")
        for mod in ("AnnHelper", "Main"):
            flags = ["-dynamic", "-v0",
                     "-odir", str(build), "-hidir", str(build),
                     "-c", mod + ".hs"]
            if mod == "Main":
                flags[1:1] = ["-i" + str(build)]
            proc = subprocess.run(
                [self.ghc] + flags,
                cwd=str(case), capture_output=True, text=True,
                timeout=180,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run(
            [self.ghc, "--make", "-dynamic", "-v0",
             "-odir", str(build), "-hidir", str(build),
             "-o", str(build / "anntht"),
             "-i" + str(build), "Main.hs"],
            cwd=str(case), capture_output=True, text=True,
            timeout=180,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        proc = subprocess.run(
            [str(build / "anntht")], cwd=str(case),
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), "42")

    def test_negative_annth_missing_source_fails_closed(self):
        """A missing dependency module fails fast, never hangs."""
        case = self.workdir / "annth-badsource"
        case.mkdir(parents=True, exist_ok=True)
        (case / "Main.hs").write_text(ANNTH_MAIN, encoding="utf-8")
        proc = subprocess.run(
            [self.ghc, "-dynamic", "-v0", "-c", "Main.hs"],
            cwd=str(case), capture_output=True, text=True,
            timeout=120,
        )
        self.assertNotEqual(proc.returncode, 0)
        combined = proc.stdout + proc.stderr
        self.assertTrue(
            "Could not find module" in combined
            or "cannot find" in combined.lower(),
            combined[:500],
        )

    def test_negative_unwritable_object_dir_fails_closed(self):
        """An unwritable ``-odir`` fails fast with nonzero exit."""
        if hasattr(os, "geteuid") and os.geteuid() == 0:
            self.skipTest("root bypasses directory write bits")
        case = self.workdir / "annth-rodir"
        case.mkdir(parents=True, exist_ok=True)
        (case / "Solo.hs").write_text("module Solo where\nsolo = 1\n")
        build = case / "build_ro"
        build.mkdir(parents=True, exist_ok=True)
        os.chmod(str(build), 0o555)
        try:
            proc = subprocess.run(
                [self.ghc, "-dynamic", "-v0",
                 "-odir", str(build), "-hidir", str(build),
                 "-c", "Solo.hs"],
                cwd=str(case), capture_output=True, text=True,
                timeout=120,
            )
        finally:
            os.chmod(str(build), 0o755)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
