# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: SIP-safe MAKE/SHELL, scoped argv guard, store staging.

Covers Supervisor Directive Task (1) in
``scripts/run_upstream_runtests.py``:

* regression: ``resolve_make``/``resolve_shell`` skipped Apple
  ``/usr/bin/make``/``/bin/sh`` (SIP strips ``DYLD_LIBRARY_PATH`` and
  breaks ``plugins``/``ghcilink``), ``build_argv`` rejected an
  ``--only bkpcabal01`` test name as a Cabal tool, and a read-only
  ``/nix/store`` ``--ghc-src`` crashed on ``*.run`` outputs instead of
  staging a writable top;
* positive (``+``): explicit non-SIP ``$MAKE``/``$SHELL`` still win,
  Nix ``gmake``/``bash`` are preferred in order, a read-only store
  stages to a writable copy (symlinks and exec bits preserved,
  writable trees untouched), and relative outputs redirect beside the
  staged top when the cwd is read-only too;
* negative (``-``): explicit SIP-gated ``$MAKE`` fails closed on
  macOS, genuine Cabal/Hadrian tool paths and traversal ``--only``
  names stay refused, and a missing top stages nothing (the driver
  fails closed on that itself).
"""

import importlib.util
import io
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": False, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}

_TOOLS = {"ghc_pkg": "/tmp/fake-ghc-pkg", "timeout_prog": "/tmp/fake-timeout",
          "cross": False, "target_wrapper": "", "haddock": "",
          "hp2ps": "", "hpc": "", "gs": "", "have_gdb": False,
          "have_readelf": False, "have_fast_bignum": False}


def _fake_tree(root, name="ghc-src"):
    """Minimal ``--ghc-src`` tree (driver + config + one test dir)."""
    src = root / name
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests").mkdir(parents=True)
    return src


def _args(src, root, extra=()):
    args = runner.parse_args(
        ["--ghc-src", str(src), "--hc", "/tmp/fake-hc",
         "--ghc-pkg", "/tmp/fake-ghc-pkg",
         "--junit", str(root / "j.xml"),
         "--summary-file", str(root / "s.txt")] + list(extra))
    args.always_flags = "FLAGS"
    args.config_file = str(src / "testsuite" / "config" / "ghc")
    return args


def _exe(path):
    path.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _read_only(tree):
    """Strip write bits only (store-like ``0755`` -> ``0555``).

    Executable bits survive, exactly like a real ``/nix/store`` tree,
    so staging can prove it restores owner-write without inventing
    executability.
    """
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in filenames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode & ~0o222)
        for name in dirnames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode & ~0o222)
    os.chmod(tree, os.stat(tree).st_mode & ~0o222)


def _writable(tree):
    """Restore owner-write so ``TemporaryDirectory`` can clean up."""
    if not os.path.lexists(tree):
        return
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in filenames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode | 0o200)
        for name in dirnames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode | 0o700)
    os.chmod(tree, os.stat(tree).st_mode | 0o700)


class SipStagingRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first reproducers now pass."""

    def test_make_skips_apple_make_for_nix_gmake(self):
        # Before: PATH ``/usr/bin:/bin`` + a Nix gmake later on PATH
        # resolved ``/usr/bin/make`` (SIP-gated).  Now the Nix gmake
        # wins even though the Apple path comes first.
        with tempfile.TemporaryDirectory() as tmp:
            nixbin = Path(tmp) / "bin"
            nixbin.mkdir()
            gmake = nixbin / "gmake"
            _exe(gmake)
            with mock.patch.object(sys, "platform", "darwin"):
                with mock.patch.dict(
                        os.environ, {"PATH": "/usr/bin:/bin:%s" % nixbin}):
                    with mock.patch.dict(os.environ, {}, clear=False):
                        os.environ.pop("MAKE", None)
                        self.assertEqual(runner.resolve_make(), str(gmake))

    def test_shell_skips_apple_bin_sh_for_nix_bash(self):
        # Before: ``SHELL=/bin/sh`` propagated the SIP-gated Apple
        # shell into make recipes.  Now a Nix bash wins.
        with tempfile.TemporaryDirectory() as tmp:
            nixbin = Path(tmp) / "bin"
            nixbin.mkdir()
            bash = nixbin / "bash"
            _exe(bash)
            with mock.patch.object(sys, "platform", "darwin"):
                env = {"PATH": "/usr/bin:/bin:%s" % nixbin,
                       "SHELL": "/bin/sh"}
                with mock.patch.dict(os.environ, env, clear=False):
                    self.assertEqual(runner.resolve_shell(), str(bash))

    def test_only_bkpcabal01_passes_guard(self):
        # Before: ``build_argv`` joined the whole argv and refused the
        # ``--only bkpcabal01`` test name as a Cabal tool.  Now
        # ``--only`` values are excluded positionally.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            args = _args(src, root, ["--only", "bkpcabal01"])
            argv = runner.build_argv(args, dict(_FACTS), dict(_TOOLS))
            self.assertIn("bkpcabal01", argv)

    def test_readonly_store_stages_writable_top(self):
        # Before: a read-only ``--ghc-src`` crashed writing ``*.run``
        # outputs under it.  Now it stages a writable copy.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root, name="store-ghc-src")
            (src / "testsuite" / "tests" / "T1.run").write_text(
                "x\n", encoding="utf-8")
            _read_only(src / "testsuite")
            try:
                staged = runner.stage_writable_top(str(src), None)
                self.assertIsNotNone(staged)
                probe = Path(staged) / "tests" / "new.run"
                probe.write_text("writable\n", encoding="utf-8")
                self.assertEqual(probe.read_text(encoding="utf-8"),
                                 "writable\n")
            finally:
                _writable(src / "testsuite")


class SipStagingPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary and real-corpus behavior."""

    def test_explicit_make_wins_when_not_gated(self):
        with mock.patch.dict(os.environ, {"MAKE": "/custom/make"}):
            self.assertEqual(runner.resolve_make(), "/custom/make")

    def test_explicit_make_honored_off_darwin(self):
        # Boundary: outside macOS there is no SIP gating, so even the
        # Apple path spellings stay honored explicit choices.
        with mock.patch.object(sys, "platform", "linux"):
            with mock.patch.dict(os.environ,
                                  {"MAKE": "/usr/bin/make"}):
                self.assertEqual(runner.resolve_make(), "/usr/bin/make")

    def test_explicit_shell_wins_when_not_gated(self):
        with tempfile.TemporaryDirectory() as tmp:
            bash = Path(tmp) / "bash"
            _exe(bash)
            with mock.patch.dict(os.environ, {"SHELL": str(bash)}):
                self.assertEqual(runner.resolve_shell(), str(bash))

    def test_gmake_preferred_over_make(self):
        # Boundary: both Nix spellings present — ``gmake`` first.
        with tempfile.TemporaryDirectory() as tmp:
            nixbin = Path(tmp) / "bin"
            nixbin.mkdir()
            _exe(nixbin / "make")
            _exe(nixbin / "gmake")
            with mock.patch.dict(os.environ,
                                  {"PATH": str(nixbin)}):
                with mock.patch.dict(os.environ, {}, clear=False):
                    os.environ.pop("MAKE", None)
                    self.assertEqual(runner.resolve_make(),
                                     str(nixbin / "gmake"))

    def test_staging_preserves_symlinks_and_exec_bits(self):
        # Boundary: symlinks stay symlinks, executables stay
        # executable, plain files gain owner-write.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            target = src / "testsuite" / "real-tool"
            _exe(target)
            link = src / "testsuite" / "link-tool"
            link.symlink_to("real-tool")
            _read_only(src / "testsuite")
            try:
                staged = runner.stage_writable_top(str(src), None)
                self.assertIsNotNone(staged)
                staged_link = Path(staged) / "link-tool"
                self.assertTrue(staged_link.is_symlink())
                staged_tool = Path(staged) / "real-tool"
                self.assertTrue(os.access(staged_tool, os.X_OK))
                self.assertTrue(os.access(staged_tool, os.W_OK))
            finally:
                _writable(src / "testsuite")

    def test_writable_top_stages_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            self.assertIsNone(runner.stage_writable_top(str(src), None))

    def test_dry_run_stages_readonly_store_end_to_end(self):
        # End to end through ``main --dry-run`` with ``--only
        # bkpcabal01``: the read-only store stages, ``--top`` points
        # at the copy, and the argv carries no SIP-gated tool.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root, name="store-ghc-src")
            _read_only(src / "testsuite")
            old = (runner.probe_compiler, runner.resolve_timeout_prog,
                   runner.resolve_ghc_pkg, runner.have_fast_bignum,
                   runner.have_gdb_readelf)
            runner.probe_compiler = lambda hc: dict(_FACTS)
            runner.resolve_ghc_pkg = (
                lambda hc, explicit, target=None,
                libdir="": "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--way", "normal", "--only", "bkpcabal01",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                (runner.probe_compiler, runner.resolve_timeout_prog,
                 runner.resolve_ghc_pkg, runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
                _writable(src / "testsuite")
            out = buf.getvalue()
            self.assertIn("staged-top:", out)
            self.assertNotIn("/usr/bin/make", out)
            self.assertNotIn("/bin/sh", out)

    def test_relative_outputs_redirect_when_cwd_readonly(self):
        # Boundary: read-only store plus a read-only cwd — relative
        # ``--junit``/``--summary-file`` land beside the staged top
        # instead of crashing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root, name="store-ghc-src")
            _read_only(src / "testsuite")
            ro_cwd = root / "ro-cwd"
            ro_cwd.mkdir()
            os.chmod(ro_cwd, 0o555)
            old = (runner.probe_compiler, runner.resolve_timeout_prog,
                   runner.resolve_ghc_pkg, runner.have_fast_bignum,
                   runner.have_gdb_readelf)
            runner.probe_compiler = lambda hc: dict(_FACTS)
            runner.resolve_ghc_pkg = (
                lambda hc, explicit, target=None,
                libdir="": "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            prev_cwd = os.getcwd()
            os.chdir(ro_cwd)
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--way", "normal",
                        "--junit", "j.xml", "--summary-file", "s.txt",
                        "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                os.chdir(prev_cwd)
                (runner.probe_compiler, runner.resolve_timeout_prog,
                 runner.resolve_ghc_pkg, runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
                _writable(src / "testsuite")
                os.chmod(ro_cwd, 0o755)
            printed = buf.getvalue().strip().split()
            junit = printed[printed.index("--junit") + 1]
            summary = printed[printed.index("--summary-file") + 1]
            self.assertTrue(os.path.isabs(junit), junit)
            self.assertTrue(os.path.isabs(summary), summary)
            self.assertNotIn(str(ro_cwd), junit)


class SipStagingNegativeTest(unittest.TestCase):
    """Negative (``-``): refusal and fail-closed behavior."""

    def test_explicit_sip_make_fails_closed(self):
        # Refusal: an explicit SIP-gated $MAKE fails closed on macOS
        # instead of silently breaking plugins/ghcilink.
        with mock.patch.object(sys, "platform", "darwin"):
            with mock.patch.dict(os.environ,
                                  {"MAKE": "/usr/bin/make"}):
                with self.assertRaises(SystemExit) as ctx:
                    runner.resolve_make()
            self.assertIn("SIP", str(ctx.exception))

    def test_genuine_cabal_tool_argv_still_refused(self):
        # Refusal: a real Cabal tool path in the argv still fails
        # closed even though --only names are exempt.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            args = _args(src, root, ["--only", "bkpcabal01"])
            tools = dict(_TOOLS, test_hc="/opt/cabal/bin/ghc")
            with self.assertRaises(ValueError) as ctx:
                runner.build_argv(args, dict(_FACTS), tools)
            self.assertIn("Hadrian/Cabal", str(ctx.exception))

    def test_genuine_hadrian_tool_argv_still_refused(self):
        # Refusal: a Hadrian tool path in --config values fails closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            args = _args(src, root)
            tools = dict(_TOOLS,
                         timeout_prog="/tmp/hadrian-wrapper/timeout")
            with self.assertRaises(ValueError) as ctx:
                runner.build_argv(args, dict(_FACTS), tools)
            self.assertIn("Hadrian/Cabal", str(ctx.exception))

    def test_traversal_only_name_still_refused(self):
        # Refusal: path traversal stays refused even for a
        # cabal-adjacent name.
        with self.assertRaises(SystemExit) as ctx:
            runner.validate_only_names(["../cabal"])
        self.assertIn("path-traversal", str(ctx.exception))

    def test_gated_shell_without_nix_falls_back_quietly(self):
        # Boundary: SIP-gated $SHELL with no Nix shell anywhere leaves
        # SHELL unset (historical default) instead of crashing.
        with mock.patch.object(sys, "platform", "darwin"):
            with mock.patch.dict(os.environ,
                                  {"PATH": "/usr/bin:/bin",
                                   "SHELL": "/bin/sh"}):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(runner.resolve_shell(), "")

    def test_missing_top_stages_nothing(self):
        # A missing tree stages nothing: the driver fails closed on
        # that itself.
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "no-such-src"
            self.assertIsNone(
                runner.stage_writable_top(str(missing), None))


if __name__ == "__main__":
    unittest.main()
