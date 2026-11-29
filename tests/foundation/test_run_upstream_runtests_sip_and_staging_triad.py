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

INV-QUAL-007 triad: GHC_PKG / tool sibling-first resolution
(RCA ``docs/reports/STOCK-GHC-TESTSUITE-RCA.md`` section 4.4).

* regression: a stale ``$GHC_PKG`` pointing at the oracle bindist
  (``ghc-jvm-native-oracle-9.14/bin`` ships only ``ghc`` -- no
  ``ghc-pkg``) no longer misroutes the run (driver exit 127) and no
  longer overrides ``--hc``'s sibling ``ghc-pkg``; an invalid
  ``$GHC_PKG`` with no sibling now falls back to a compatible pinned
  Nix ``ghc-pkg`` instead of failing closed;
* positive (``+``): an explicit valid ``--ghc-pkg`` still wins, the
  sibling wins over a divergent ``$GHC_PKG`` (with a deterministic
  warning), a valid ``$GHC_PKG`` is honored when no sibling exists,
  the Nix fallback requires a ``9.14`` ``--version`` match, and
  ``unlit``/``hp2ps``/``hsc2hs`` resolve sibling-first too;
* negative (``-``): an explicit invalid ``--ghc-pkg`` is refused at
  selection time (never passed to the driver to die as exit 127), a
  version-skewed (non-``9.14``) Nix ``ghc-pkg`` is skipped, and a
  barren environment fails closed deterministically.
"""

import importlib.util
import io
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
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


def _mk_bindist(root, name="dist", with_pkg=True, version="9.14.1"):
    """Fake ``<root>/bin/{ghc,ghc-pkg,unlit,hp2ps,hsc2hs}`` install tree.

    ``with_pkg=False`` mimics the oracle bindist (only ``ghc``).
    The fake ``ghc-pkg`` answers ``--version`` so the pinned-Nix
    compatibility gate can vet it.
    """
    bindir = root / name / "bin"
    bindir.mkdir(parents=True)
    _exe(bindir / "ghc")
    for tool in ("unlit", "hp2ps", "hsc2hs"):
        _exe(bindir / tool)
    if with_pkg:
        (bindir / "ghc-pkg").write_text(
            "#!/bin/sh\necho 'GHC package manager version %s'\n"
            % version, encoding="utf-8")
        (bindir / "ghc-pkg").chmod(0o755)
    return bindir


def _clear_tool_env():
    """Empty ``PATH``/tool env so resolution is fully test-controlled."""
    return {"PATH": "", "GHC_PKG": "", "HSC2HS": "", "MAKE": "", "SHELL": "",
            "TIMEOUT_PROG": ""}


class GhcPkgSiblingRegressionTest(unittest.TestCase):
    """Regression: the exact RCA 4.4 misroutings now resolve cleanly."""

    def test_stale_env_oracle_path_no_longer_overrides_sibling(self):
        # Before: ``$GHC_PKG=.../ghc-jvm-native-oracle-9.14/bin/ghc-pkg``
        # (a path whose bindist ships no ``ghc-pkg``) was trusted
        # verbatim and the driver died with exit 127.  Now the
        # ``--hc`` sibling wins and the stale env is only warned about.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            oracle_pkg = ("/nix/store/deadbeef-ghc-jvm-native-oracle-9.14"
                          "/bin/ghc-pkg")
            env = _clear_tool_env()
            env["GHC_PKG"] = oracle_pkg
            with mock.patch.dict(os.environ, env, clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_ghc_pkg(str(bindir / "ghc"), None)
                self.assertEqual(got, str(bindir / "ghc-pkg"))
                self.assertIn("GHC_PKG", err.getvalue())
                self.assertIn(oracle_pkg, err.getvalue())

    def test_missing_env_path_falls_back_to_sibling(self):
        # Before: any set-but-missing ``$GHC_PKG`` failed closed even
        # when a good sibling sat beside ``--hc``.  Now it warns and
        # uses the sibling.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            env = _clear_tool_env()
            env["GHC_PKG"] = str(root / "no-such-dir" / "ghc-pkg")
            with mock.patch.dict(os.environ, env, clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_ghc_pkg(str(bindir / "ghc"), None)
                self.assertEqual(got, str(bindir / "ghc-pkg"))
                self.assertIn("GHC_PKG", err.getvalue())

    def test_invalid_env_falls_back_to_compatible_nix_ghc_pkg(self):
        # Before: set-but-invalid ``$GHC_PKG`` with no sibling failed
        # closed.  Now a version-compatible (``9.14``) Nix ``ghc-pkg``
        # on ``PATH`` is used instead of dying.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            nixbin = root / "nixbin"
            nixbin.mkdir()
            nixpkg = nixbin / "ghc-pkg"
            nixpkg.write_text(
                "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n",
                encoding="utf-8")
            nixpkg.chmod(0o755)
            hc = root / "hc"
            _exe(hc)
            env = _clear_tool_env()
            env["PATH"] = str(nixbin)
            env["GHC_PKG"] = "/nix/store/deadbeef-bad/bin/ghc-pkg"
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    err = io.StringIO()
                    with redirect_stderr(err):
                        got = runner.resolve_ghc_pkg(str(hc), None)
                    self.assertEqual(got, str(nixpkg))
                    self.assertIn("GHC_PKG", err.getvalue())


class GhcPkgSiblingPositiveTest(unittest.TestCase):
    """Positive (``+``): valid selections keep working, sibling-first."""

    def test_explicit_flag_wins_over_sibling(self):
        # Boundary: a deliberate ``--ghc-pkg`` still overrides the
        # sibling (only stale *env* loses to it).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            other = root / "other"
            other.mkdir()
            otherpkg = other / "ghc-pkg"
            otherpkg.write_text(
                "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n",
                encoding="utf-8")
            otherpkg.chmod(0o755)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                got = runner.resolve_ghc_pkg(str(bindir / "ghc"),
                                             str(otherpkg))
                self.assertEqual(got, str(otherpkg))

    def test_sibling_returned_quietly_without_env(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_ghc_pkg(str(bindir / "ghc"), None)
                self.assertEqual(got, str(bindir / "ghc-pkg"))
                self.assertNotIn("GHC_PKG", err.getvalue())

    def test_valid_env_honored_when_no_sibling(self):
        # Real-corpus shape: ``--hc`` without a sibling (bare wrapper)
        # plus a good ``$GHC_PKG`` keeps working.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root, name="elsewhere")
            hc = root / "hc"
            _exe(hc)
            env = _clear_tool_env()
            env["GHC_PKG"] = str(bindir / "ghc-pkg")
            with mock.patch.dict(os.environ, env, clear=True):
                got = runner.resolve_ghc_pkg(str(hc), None)
                self.assertEqual(got, str(bindir / "ghc-pkg"))

    def test_oracle_host_bindir_still_resolves(self):
        # Boundary: the relocatable-oracle split layout
        # (``<root>/bin/ghc`` + ``<root>/e4-host-ghc/bin/ghc-pkg``)
        # keeps resolving with no env at all.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            oroot = root / "oracle"
            obin = oroot / "bin"
            obin.mkdir(parents=True)
            _exe(obin / "ghc")
            hostbin = oroot / "e4-host-ghc" / "bin"
            hostbin.mkdir(parents=True)
            hostpkg = hostbin / "ghc-pkg"
            hostpkg.write_text(
                "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n",
                encoding="utf-8")
            hostpkg.chmod(0o755)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    got = runner.resolve_ghc_pkg(str(obin / "ghc"), None)
                self.assertEqual(got, str(hostpkg))

    def test_unlit_resolves_sibling_first(self):
        # ``unlit`` (``$topdir/../bin/unlit`` per the install
        # ``settings`` file) comes from beside ``--hc``, not a stale
        # ``PATH`` entry.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            shadow = root / "shadow"
            shadow.mkdir()
            _exe(shadow / "unlit")
            env = _clear_tool_env()
            env["PATH"] = str(shadow)
            with mock.patch.dict(os.environ, env, clear=True):
                got = runner.resolve_tool("unlit", str(bindir / "ghc"),
                                          str(bindir / "ghc-pkg"), None)
                self.assertEqual(got, str(bindir / "unlit"))

    def test_hsc2hs_sibling_beats_stale_env(self):
        # ``resolve_hsc2hs`` used to trust ``$HSC2HS`` blindly ahead of
        # the sibling; now the sibling wins and stale env warns.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            env = _clear_tool_env()
            env["HSC2HS"] = "/nix/store/deadbeef-oracle/bin/hsc2hs"
            with mock.patch.dict(os.environ, env, clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_hsc2hs(str(bindir / "ghc"),
                                                str(bindir / "ghc-pkg"),
                                                None)
                self.assertEqual(got, str(bindir / "hsc2hs"))
                self.assertIn("HSC2HS", err.getvalue())


class GhcPkgSiblingNegativeTest(unittest.TestCase):
    """Negative (``-``): invalid selections fail closed deterministically."""

    def test_explicit_invalid_flag_refused(self):
        # Refusal: a missing explicit ``--ghc-pkg`` is refused at
        # selection time -- never passed to the driver to die as the
        # RCA exit-127 ``field array library-dirs`` failure.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            bad = str(root / "no-such" / "ghc-pkg")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with self.assertRaises(SystemExit) as ctx:
                    runner.resolve_ghc_pkg(str(bindir / "ghc"), bad)
                self.assertIn(bad, str(ctx.exception))

    def test_barren_environment_fails_closed(self):
        # Refusal: no flag, no sibling, no env, no oracle, empty
        # ``PATH``/Nix dirs, native target -- deterministic guidance,
        # not a downstream 127.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    with self.assertRaises(SystemExit) as ctx:
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "stock-ghc-oracle",
                                               str(root / "libdir"))
                    self.assertIn("ghc-pkg", str(ctx.exception))

    def test_skewed_nix_ghc_pkg_skipped(self):
        # Refusal: a version-skewed (non-``9.14``) ``ghc-pkg`` on
        # ``PATH`` is skipped, not trusted -- with nothing else
        # available the resolution fails closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            skewbin = root / "skewbin"
            skewbin.mkdir()
            skew = skewbin / "ghc-pkg"
            skew.write_text(
                "#!/bin/sh\necho 'GHC package manager version 9.8.4'\n",
                encoding="utf-8")
            skew.chmod(0o755)
            hc = root / "hc"
            _exe(hc)
            env = _clear_tool_env()
            env["PATH"] = str(skewbin)
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    err = io.StringIO()
                    with redirect_stderr(err):
                        with self.assertRaises(SystemExit) as ctx:
                            runner.resolve_ghc_pkg(str(hc), None)
                    self.assertIn("ghc-pkg", str(ctx.exception))
                    self.assertIn("9.8.4", err.getvalue())

    def test_stale_env_named_when_nothing_resolves(self):
        # Boundary: a stale ``$GHC_PKG`` with zero fallbacks fails
        # closed naming the stale value (actionable, not opaque).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            stale = "/nix/store/deadbeef-ghc-jvm-native-oracle-9.14/bin/ghc-pkg"
            env = _clear_tool_env()
            env["GHC_PKG"] = stale
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    err = io.StringIO()
                    with redirect_stderr(err):
                        with self.assertRaises(SystemExit) as ctx:
                            runner.resolve_ghc_pkg(str(hc), None,
                                                   "stock-ghc-oracle",
                                                   str(root / "libdir"))
                    self.assertIn(stale, str(ctx.exception))

    def test_jar_adapter_without_db_stays_empty(self):
        # Boundary: jar-backend adapter runs (no package db) honestly
        # resolve to ``""`` instead of failing closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "temurin-jar", ""), "")


if __name__ == "__main__":
    unittest.main()
