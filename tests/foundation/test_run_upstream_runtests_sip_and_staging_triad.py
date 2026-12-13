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

INV-QUAL-007 triad: RUNGHC companion resolution, staged ``--rootdir``
redirect, and the settings-baked ``unlit`` gap (d3-stock-normal,
62 remaining failures on macOS ``stock normal``).

* regression: with an oracle-shaped ``bin/`` (only ``ghc``) the
  stage2 same-version ``runghc`` resolves and reaches the driver env
  (``T7859``/``T8601``/``T17171a/b`` failed on the missing
  ``<hc-dir>/runghc``); a read-only ``--ghc-src`` now redirects the
  default ``--rootdir`` under the staged top (every test had
  framework-failed with ``PermissionError`` on ``*.run``); a missing
  settings-baked ``../bin/unlit`` warns once up front naming both
  paths and -- when a companion resolves -- is closed with ``-pgmL``
  (13 opaque ``.lhs`` failures: GHC 9.14 defaults to its settings
  file, whose ``-pgmL`` per-invocation override also drives
  ``runUnlit``);
* positive (``+``): explicit ``--runghc`` wins, the sibling beats a
  stale ``$RUNGHC`` (warns), a good ``$RUNGHC`` is honored, a present
  baked ``unlit`` stays quiet, out-of-tree ``--rootdir`` passes
  through, and ``$GHC_SRC`` defaults ``--ghc-src`` (explicit wins);
* negative (``-``): an unresolvable ``runghc`` stays ``""`` (loud
  downstream failure, never a silent substitute), the ``PATH``
  fallback is skipped under isolation, no ``RUNGHC`` is exported
  when nothing resolved, and a missing ``--ghc-src``/``$GHC_SRC``
  fails closed.

Genuine (non-runner) d3 failures are deliberately NOT papered over:
backtrace/stderr goldens (``DsDoExprFailMsg`` et al., ``plugins02``
module rename, ``T10529`` hpc build identity, ``T10279`` unit-id
wording, ``T8761`` uniques, rule-firing diffs), macOS ``dlopen``
bare-dylib plugin loading (compiler-side absolute-path fix per the
RCA), and tests whose ``.run`` evidence is gone (``uniques``,
``recompPkgLink``) keep failing loudly for separate RCA.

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
    # Compiler version identity for the Lane 113 foreign-testsuite
    # guard (stock 9.14.1, matching the configure.ac below).
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
}

_TOOLS = {"ghc_pkg": "/tmp/fake-ghc-pkg", "timeout_prog": "/tmp/fake-timeout",
          "cross": False, "target_wrapper": "", "haddock": "",
          "hp2ps": "", "hpc": "", "gs": "", "have_gdb": False,
          "have_readelf": False, "have_fast_bignum": False}


def _write_driver_outputs(argv):
    """A successful mocked upstream invocation produces both reports."""
    if "--junit" in argv and "--summary-file" in argv:
        Path(argv[argv.index("--junit") + 1]).write_text("<testsuite/>", encoding="utf-8")
        Path(argv[argv.index("--summary-file") + 1]).write_text(
            "0 unexpected failures\n", encoding="utf-8")


def _fake_tree(root, name="ghc-src"):
    """Minimal ``--ghc-src`` tree (driver + config + one test dir)."""
    src = root / name
    # Release identity for the Lane 113 foreign-testsuite guard
    # (stock 9.14.1, matching _FACTS above).
    (src / "configure.ac").parent.mkdir(parents=True, exist_ok=True)
    (src / "configure.ac").write_text(
        "AC_INIT([The Glorious Glasgow Haskell Compilation System], [9.14.1],\n"
        "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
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
            try:
                os.chdir(ro_cwd)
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
    return {"PATH": "", "GHC_PKG": "", "HSC2HS": "", "RUNGHC": "",
            "MAKE": "", "SHELL": "", "TIMEOUT_PROG": ""}


def _mk_oracle_tree(root, name="oracle", with_stage2_runghc=True):
    """Fake relocatable oracle: ``bin/`` ships only ``ghc``.

    Same-version ``ghc-pkg``/``hsc2hs``/``unlit`` live in
    ``e4-host-ghc/bin/`` (never beside ``--hc``), there is no
    ``bin/runghc`` (the d3-stock-normal ``.../bin/runghc: No such
    file`` reproducer), and -- unless disabled -- an executable
    stage2 ``runghc`` mimics the real oracle's
    ``stage2/build/host/.../runghc-9.14-runghc/build/runghc/runghc``.
    Returns ``(hc, libdir)`` with an oracle-shaped ``libdir`` whose
    ``../bin/unlit`` is missing (the settings-baked unlit gap).
    """
    oroot = root / name
    obin = oroot / "bin"
    obin.mkdir(parents=True)
    _exe(obin / "ghc")
    hostbin = oroot / "e4-host-ghc" / "bin"
    hostbin.mkdir(parents=True)
    for tool in ("ghc-pkg", "hsc2hs", "unlit"):
        _exe(hostbin / tool)
    libdir = oroot / "lib"
    libdir.mkdir(parents=True)
    if with_stage2_runghc:
        stage2 = (oroot / "stage2" / "build" / "host" / "fake-arch"
                  / "runghc-9.14-runghc" / "build" / "runghc")
        stage2.mkdir(parents=True)
        _exe(stage2 / "runghc")
    return str(obin / "ghc"), str(libdir)


def _mock_probe_fns():
    """Save runner probe/subprocess hooks replaced by main-level tests."""
    return (runner.probe_compiler, runner.resolve_ghc_pkg,
            runner.resolve_timeout_prog, runner.have_fast_bignum,
            runner.have_gdb_readelf, runner.subprocess.run)


def _install_mock_main(ghc_pkg="/tmp/fake-ghc-pkg"):
    """Install deterministic probe/timeout/ghc-pkg answers for main()."""
    runner.probe_compiler = lambda h: dict(_FACTS)
    runner.resolve_ghc_pkg = (
        lambda h, explicit, target=None, libdir="": ghc_pkg)
    runner.resolve_timeout_prog = (
        lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
    runner.have_fast_bignum = lambda ghc_pkg, libdir: False
    runner.have_gdb_readelf = lambda: (False, False)


def _restore_mock_main(saved):
    (runner.probe_compiler, runner.resolve_ghc_pkg,
     runner.resolve_timeout_prog, runner.have_fast_bignum,
     runner.have_gdb_readelf, runner.subprocess.run) = saved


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

    def test_jar_adapter_without_db_fails_closed_not_empty(self):
        # Regression (job-0074 ``s2/3``): jar-backend adapter runs
        # (no package db) must NOT resolve to ``""``: the driver shells
        # out to ``ghc-pkg field <pkg> library-dirs`` anyway, and an
        # empty executable dies as ``Command ' field array
        # library-dirs' ... exit status 127``.  A barren environment
        # (no fallback anywhere) now fails closed here with guidance
        # instead of dying opaquely downstream.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    with self.assertRaises(SystemExit) as ctx:
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "temurin-jar", "")
                    self.assertIn("ghc-pkg", str(ctx.exception))

    def test_jar_adapter_without_db_uses_compatible_nix_ghc_pkg(self):
        # Positive: a version-compatible (``9.14``) Nix ``ghc-pkg`` is
        # resolved for jar-backend runs too, so driver ``field ...
        # library-dirs`` queries run against a real companion tool.
        # The target's own ``libdir`` stays ``""`` (no invented target
        # package db; see ``probe_adapter_info``), so no fake package
        # DB claim leaks -- only the tool mechanics are shared.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            nixbin = root / "nixbin"
            nixbin.mkdir()
            nixpkg = nixbin / "ghc-pkg"
            nixpkg.write_text(
                "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n",
                encoding="utf-8")
            nixpkg.chmod(0o755)
            env = _clear_tool_env()
            env["PATH"] = str(nixbin)
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "temurin-jar", ""),
                        str(nixpkg))


class RunghcRootdirRegressionTest(unittest.TestCase):
    """Regression: the exact d3-stock-normal reproducers now resolve/run.

    * ``.../bin/runghc: No such file`` (``T7859``/``T8601``/``T17171a/b``):
      ``RUNGHC`` was never exported, so boilerplate.mk derived the
      missing ``<hc-dir>/runghc``.  Now the oracle's same-version
      stage2 ``runghc`` resolves and reaches the driver environment.
    * every test framework-failing with ``PermissionError`` on
      ``*.run`` under a read-only ``--ghc-src``: staging redirected
      ``--top`` but left the default ``--rootdir`` in the store.  Now
      the default selection runs from the staged copy.
    * 13 opaque ``.lhs`` failures (``barton-mangler-bug``,
      ``cabal01/03/04`` via ``Setup.lhs``, ...): GHC defaults to its
      settings-baked ``../bin/unlit`` (no env/``PATH`` override
      exists in pinned 9.14), but ``-pgmL`` overrides it per
      invocation (``Session.hs`` ``pgmL`` flag -> ``toolSettings_pgm_L``,
      ``SysTools/Tasks.runUnlit`` execs ``pgm_L``), so the runner now
      warns once up front AND injects ``-pgmL`` when a companion
      resolves -- fail-open, the tests still run and fail loudly when
      none does.
    """

class UnlitPgmLRegressionTest(unittest.TestCase):
    """Regression: the oracle-shaped ``.lhs`` gap now closes via ``-pgmL``.

    Before: an oracle-shaped ``bin/`` (only ``ghc``) left the
    settings-baked ``../bin/unlit`` missing, and the runner only
    warned -- every ``.lhs`` test (``cabal01/03/04`` via
    ``Setup.lhs``, ``barton-mangler-bug``, ...) still died with
    ``could not execute: .../bin/unlit`` even when a same-toolchain
    companion sat in the oracle host bindir.  Now the resolved
    companion reaches both the driver (``always_flags``) and make
    recipes (``$EXTRA_HC_OPTS``).
    """

    def test_gap_with_host_companion_yields_attached_flag(self):
        # The exact failing-first layout: ``bin/`` ships only
        # ``ghc`` (baked ``../bin/unlit`` missing) while the oracle
        # host bindir carries the same-toolchain companion.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir = _mk_oracle_tree(root)
            companion = str(root / "oracle" / "e4-host-ghc"
                            / "bin" / "unlit")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                resolved = runner.resolve_tool(
                    "unlit", hc,
                    str(root / "oracle" / "e4-host-ghc" / "bin"
                        / "ghc-pkg"), None)
                self.assertEqual(resolved, companion)
                self.assertEqual(runner.unlit_pgm_flag(libdir, resolved),
                                 "-pgmL" + companion)

    def test_dry_run_argv_carries_pgml_override(self):
        # End to end through ``main --dry-run``: the driver ``-e``
        # channel carries the override.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, libdir = _mk_oracle_tree(root)
            companion = str(root / "oracle" / "e4-host-ghc"
                            / "bin" / "unlit")
            saved = _mock_probe_fns()
            runner.probe_compiler = (
                lambda h: dict(_FACTS, libdir=libdir))
            runner.resolve_ghc_pkg = (
                lambda h, explicit, target=None, libdir="": str(
                    root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            try:
                with mock.patch.dict(os.environ, _clear_tool_env(),
                                     clear=True):
                    buf = io.StringIO()
                    with redirect_stdout(buf):
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", hc,
                            "--way", "normal", "--only", "cabal01",
                            "--junit", str(root / "j.xml"),
                            "--summary-file", str(root / "s.txt"),
                            "--dry-run"])
                    self.assertEqual(rc, 0)
            finally:
                _restore_mock_main(saved)
            self.assertIn("-pgmL" + companion, buf.getvalue())

    def test_main_child_env_pins_nonsip_make_shell_and_extra_opts(self):
        # The stale ``stock normal`` run (pre-SIP-fix runner) drove
        # every makefile test (``cabal01/03/04``,
        # ``plugins-external``, ``test-late-plugin``, ``recompPkgLink``)
        # under Apple ``/usr/bin/make`` + ``/bin/sh`` with no
        # ``EXTRA_HC_OPTS``.  Now the driver child env carries the
        # non-SIP tools and the ``-pgmL`` override together.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, libdir = _mk_oracle_tree(root)
            companion = str(root / "oracle" / "e4-host-ghc"
                            / "bin" / "unlit")
            nixbin = root / "nixbin"
            nixbin.mkdir()
            _exe(nixbin / "gmake")
            _exe(nixbin / "bash")
            saved = _mock_probe_fns()
            runner.probe_compiler = (
                lambda h: dict(_FACTS, libdir=libdir))
            runner.resolve_ghc_pkg = (
                lambda h, explicit, target=None, libdir="": str(
                    root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            seen = {}

            def _fake_run(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                _write_driver_outputs(argv)
                seen["env"] = dict(env or {})
                seen["argv"] = list(argv)

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()

            runner.subprocess.run = _fake_run
            try:
                env = _clear_tool_env()
                env["PATH"] = "/usr/bin:/bin:%s" % nixbin
                with mock.patch.object(sys, "platform", "darwin"):
                    with mock.patch.dict(os.environ, env, clear=True):
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", hc,
                            "--way", "normal", "--only", "cabal01",
                            "--junit", str(root / "j.xml"),
                            "--summary-file", str(root / "s.txt")])
                self.assertEqual(rc, 0)
            finally:
                _restore_mock_main(saved)
            self.assertEqual(seen["env"].get("MAKE"), str(nixbin / "gmake"))
            self.assertEqual(seen["env"].get("SHELL"), str(nixbin / "bash"))
            self.assertIn("-pgmL" + companion,
                          seen["env"].get("EXTRA_HC_OPTS", ""))


class UnlitPgmLPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary behavior keeps working."""

    def test_baked_unlit_present_stays_quiet(self):
        # No gap: a compiler shipping its own ``../bin/unlit``
        # needs no override.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            libdir = root / "lib"
            libdir.mkdir(parents=True)
            (root / "bin").mkdir(parents=True)
            _exe(root / "bin" / "unlit")
            companion = root / "other-unlit"
            _exe(companion)
            self.assertEqual(
                runner.unlit_pgm_flag(str(libdir), str(companion)), "")

    def test_no_libdir_stays_empty(self):
        # Jar-backend adapter runs carry no libdir: no baked path,
        # no gap, no flag.
        self.assertEqual(runner.unlit_pgm_flag("", "/tmp/unlit"), "")

    def test_launcher_extra_opts_preserved_and_extended(self):
        # A launcher-provided ``$EXTRA_HC_OPTS`` survives and gains
        # the override appended (driver ``always_flags`` and sub-make
        # ``TEST_HC_OPTS`` stay consistent).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, libdir = _mk_oracle_tree(root)
            companion = str(root / "oracle" / "e4-host-ghc"
                            / "bin" / "unlit")
            saved = _mock_probe_fns()
            runner.probe_compiler = (
                lambda h: dict(_FACTS, libdir=libdir))
            runner.resolve_ghc_pkg = (
                lambda h, explicit, target=None, libdir="": str(
                    root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            seen = {}

            def _fake_run(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                _write_driver_outputs(argv)
                seen["env"] = dict(env or {})

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()

            runner.subprocess.run = _fake_run
            try:
                env = _clear_tool_env()
                env["EXTRA_HC_OPTS"] = "-foo"
                with mock.patch.dict(os.environ, env, clear=True):
                    rc = runner.main([
                        "--ghc-src", str(src), "--hc", hc,
                        "--way", "normal", "--only", "cabal01",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt")])
                self.assertEqual(rc, 0)
            finally:
                _restore_mock_main(saved)
            extra = seen["env"].get("EXTRA_HC_OPTS", "")
            self.assertTrue(extra.startswith("-foo"), extra)
            self.assertIn("-pgmL" + companion, extra)


class UnlitPgmLNegativeTest(unittest.TestCase):
    """Negative (``-``): open gaps fail open, never miscompiled."""

    def test_gap_without_companion_stays_empty(self):
        # Refusal by omission: gap open and nothing resolved -- the
        # ``.lhs`` tests run and fail loudly, never under a
        # substituted preprocessor.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _, libdir = _mk_oracle_tree(root)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(runner.unlit_pgm_flag(libdir, ""), "")
                    self.assertTrue(
                        runner.maybe_warn_unlit_gap(
                            "/tmp/fake-hc", libdir, ""))

    def test_whitespace_path_refused_fail_open(self):
        # A spaced companion path cannot survive the driver ``-e``
        # split or make word-splitting: warn and emit nothing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            _, libdir = _mk_oracle_tree(root)
            spaced = str(root / "has space" / "unlit")
            err = io.StringIO()
            with redirect_stderr(err):
                got = runner.unlit_pgm_flag(libdir, spaced)
            self.assertEqual(got, "")
            self.assertIn("-pgmL", err.getvalue())

    def test_main_without_companion_exports_no_extra_opts(self):
        # End to end: no companion, no ``EXTRA_HC_OPTS`` override
        # (and the gap warning still fires exactly once).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, _ = _mk_oracle_tree(root, with_stage2_runghc=False)
            # No companion anywhere: drop the host-bindir unlit too.
            (root / "oracle" / "e4-host-ghc" / "bin"
             / "unlit").unlink()
            saved = _mock_probe_fns()
            _install_mock_main(ghc_pkg=str(
                root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            seen = {}

            def _fake_run(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                _write_driver_outputs(argv)
                seen["env"] = dict(env or {})
                seen["argv"] = list(argv)

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()

            runner.subprocess.run = _fake_run
            try:
                with mock.patch.dict(os.environ, _clear_tool_env(),
                                     clear=True):
                    with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                        err = io.StringIO()
                        with redirect_stderr(err):
                            rc = runner.main([
                                "--ghc-src", str(src), "--hc", hc,
                                "--way", "normal", "--only", "cabal01",
                                "--junit", str(root / "j.xml"),
                                "--summary-file", str(root / "s.txt")])
                        self.assertEqual(rc, 0)
            finally:
                _restore_mock_main(saved)
            self.assertNotIn("-pgmL", " ".join(seen["argv"]))
            self.assertNotIn("-pgmL",
                             seen["env"].get("EXTRA_HC_OPTS", ""))
            self.assertIn("unlit", err.getvalue())

    def test_runghc_resolves_from_oracle_stage2(self):
        # Before: no ``resolve_runghc`` existed and ``RUNGHC`` never
        # reached the driver env.  Now the stage2 same-version
        # interpreter resolves quietly (no stale-env warning).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, _ = _mk_oracle_tree(root)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_runghc(
                        hc, str(root / "oracle" / "e4-host-ghc"
                                / "bin" / "ghc-pkg"), None)
                self.assertEqual(
                    got, str(root / "oracle" / "stage2" / "build" / "host"
                             / "fake-arch" / "runghc-9.14-runghc" / "build"
                             / "runghc" / "runghc"))
                self.assertNotIn("RUNGHC", err.getvalue())

    def test_main_exports_resolved_runghc(self):
        # End to end: the resolved interpreter lands in the driver
        # environment (what boilerplate.mk reads when its own
        # ``RUNGHC`` is empty).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, _ = _mk_oracle_tree(root)
            saved = _mock_probe_fns()
            _install_mock_main(ghc_pkg=str(
                root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            seen = {}

            def _fake_run(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                _write_driver_outputs(argv)
                seen["env"] = dict(env or {})
                seen["argv"] = list(argv)

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()

            runner.subprocess.run = _fake_run
            try:
                with mock.patch.dict(os.environ, _clear_tool_env(),
                                     clear=True):
                    rc = runner.main(
                        ["--ghc-src", str(src), "--hc", hc,
                         "--junit", str(root / "j.xml"),
                         "--summary-file", str(root / "s.txt"),
                         "--only", "T7859"])
                self.assertEqual(rc, 0)
                self.assertEqual(
                    seen["env"].get("RUNGHC"),
                    str(root / "oracle" / "stage2" / "build" / "host"
                         / "fake-arch" / "runghc-9.14-runghc" / "build"
                         / "runghc" / "runghc"))
            finally:
                _restore_mock_main(saved)

    def test_staged_rootdir_redirects_default_selection(self):
        # Before: ``--top`` staged but ``--rootdir`` stayed in the
        # read-only store, so the driver died creating ``*.run``.
        # Now the default selection is rewritten under the staged top.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root, name="store-ghc-src")
            _read_only(src / "testsuite")
            saved = _mock_probe_fns()
            _install_mock_main()
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main(
                        ["--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                         "--ghc-pkg", "/tmp/fake-ghc-pkg",
                         "--way", "normal", "--only", "T1789",
                         "--junit", str(root / "j.xml"),
                         "--summary-file", str(root / "s.txt"),
                         "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                _restore_mock_main(saved)
                _writable(src / "testsuite")
            printed = buf.getvalue().strip().split()
            staged = None
            for i, tok in enumerate(printed):
                if tok == "--top" and i + 1 < len(printed):
                    staged = printed[i + 1]
            self.assertIsNotNone(staged)
            self.assertIn("--rootdir", printed)
            idx = printed.index("--rootdir")
            self.assertTrue(printed[idx + 1].startswith(staged),
                            printed[idx + 1])
            self.assertNotIn(str(src / "testsuite" / "tests"),
                             " ".join(printed))

    def test_unlit_gap_warns_fail_open(self):
        # The oracle layout carries no settings-baked ``../bin/unlit``:
        # the helper reports the gap (``True``) naming both paths, and
        # a dry run still exits 0 (fail-open, never skipped).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, libdir = _mk_oracle_tree(root, with_stage2_runghc=False)
            resolved = str(root / "oracle" / "e4-host-ghc" / "bin"
                           / "unlit")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    warned = runner.maybe_warn_unlit_gap(
                        hc, libdir, resolved)
                self.assertTrue(warned)
                self.assertIn(os.path.join("bin", "unlit"), err.getvalue())
                self.assertIn(resolved, err.getvalue())


class RunghcRootdirPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary and real-corpus behavior."""

    def test_explicit_runghc_flag_wins(self):
        # Boundary: a deliberate ``--runghc`` still overrides every
        # fallback, trusted verbatim like ``--hsc2hs``.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, _ = _mk_oracle_tree(root)
            other = root / "other"
            other.mkdir()
            _exe(other / "runghc")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                got = runner.resolve_runghc(hc, None, str(other / "runghc"))
                self.assertEqual(got, str(other / "runghc"))

    def test_runghc_sibling_beats_stale_env(self):
        # Boundary: a sibling beside ``--hc`` wins over a divergent
        # ``$RUNGHC`` with a deterministic warning.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bindir = _mk_bindist(root)
            _exe(bindir / "runghc")
            env = _clear_tool_env()
            env["RUNGHC"] = "/nix/store/deadbeef-oracle/bin/runghc"
            with mock.patch.dict(os.environ, env, clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    got = runner.resolve_runghc(str(bindir / "ghc"), None,
                                                None)
                self.assertEqual(got, str(bindir / "runghc"))
                self.assertIn("RUNGHC", err.getvalue())

    def test_valid_runghc_env_honored_without_sibling(self):
        # A good ``$RUNGHC`` is honored when no sibling exists.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            interp = root / "interp"
            _exe(interp)
            env = _clear_tool_env()
            env["RUNGHC"] = str(interp)
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    got = runner.resolve_runghc(str(hc), "", None)
                    self.assertEqual(got, str(interp))

    def test_unlit_present_stays_quiet(self):
        # Boundary: a compiler shipping its own ``../bin/unlit`` warns
        # nothing and reports no gap.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            libdir = root / "lib"
            libdir.mkdir(parents=True)
            (root / "bin").mkdir(parents=True)
            _exe(root / "bin" / "unlit")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                err = io.StringIO()
                with redirect_stderr(err):
                    warned = runner.maybe_warn_unlit_gap(
                        str(root / "ghc"), str(libdir), "")
                self.assertFalse(warned)
                self.assertEqual(err.getvalue(), "")

    def test_explicit_rootdir_outside_tree_passes_through(self):
        # Boundary: a ``--rootdir`` outside the staged tree is kept
        # verbatim (only in-tree selections are rewritten).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            outside = root / "elsewhere"
            outside.mkdir()
            got = runner._redirect_rootdirs_into_staged(
                [str(outside)], str(root / "src"), str(root / "src"
                                                        / "testsuite"),
                str(root / "staged"))
            self.assertEqual(got, [str(outside)])

    def test_ghc_src_env_default_and_explicit_win(self):
        # ``$GHC_SRC`` flows into ``--ghc-src`` like ``$TEST_HC`` flows
        # into ``--hc``; an explicit flag still wins.
        env = _clear_tool_env()
        env["GHC_SRC"] = "/env/ghc-src"
        with mock.patch.dict(os.environ, env, clear=True):
            self.assertEqual(runner.parse_args([]).ghc_src, "/env/ghc-src")
            self.assertEqual(
                runner.parse_args(["--ghc-src", "/x"]).ghc_src, "/x")


class RunghcRootdirNegativeTest(unittest.TestCase):
    """Negative (``-``): refusal and fail-closed behavior."""

    def test_runghc_missing_everywhere_stays_empty(self):
        # Refusal by omission: with no flag, sibling, env, oracle, or
        # ``PATH`` interpreter the resolution stays ``""`` -- the
        # recipes then fail exactly as before (loudly), never under a
        # silently substituted interpreter.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc, _ = _mk_oracle_tree(root, with_stage2_runghc=False)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(
                        runner.resolve_runghc(hc, "", None), "")

    def test_isolated_tools_skips_path_runghc(self):
        # A ``PATH``-only interpreter never leaks in under
        # ``JVM_GHC_ISOLATED_TOOLS=1`` (same seam as the other tools).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            pathbin = root / "pathbin"
            pathbin.mkdir()
            _exe(pathbin / "runghc")
            hc = root / "hc"
            _exe(hc)
            env = _clear_tool_env()
            env["PATH"] = str(pathbin)
            env["JVM_GHC_ISOLATED_TOOLS"] = "1"
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    self.assertEqual(
                        runner.resolve_runghc(str(hc), "", None), "")

    def test_main_without_runghc_exports_nothing(self):
        # The driver env gains no ``RUNGHC`` when nothing resolved
        # (boilerplate.mk then derives the historical missing bindir
        # path instead of a skewed interpreter).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc, _ = _mk_oracle_tree(root, with_stage2_runghc=False)
            saved = _mock_probe_fns()
            _install_mock_main(ghc_pkg=str(
                root / "oracle" / "e4-host-ghc" / "bin" / "ghc-pkg"))
            seen = {}

            def _fake_run(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                _write_driver_outputs(argv)
                seen["env"] = dict(env or {})

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()

            runner.subprocess.run = _fake_run
            try:
                with mock.patch.dict(os.environ, _clear_tool_env(),
                                     clear=True):
                    with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                        rc = runner.main(
                            ["--ghc-src", str(src), "--hc", hc,
                             "--junit", str(root / "j.xml"),
                             "--summary-file", str(root / "s.txt"),
                             "--only", "T7859"])
                self.assertEqual(rc, 0)
                self.assertFalse(seen["env"].get("RUNGHC"))
            finally:
                _restore_mock_main(saved)

    def test_missing_ghc_src_fails_closed(self):
        # No flag and no ``$GHC_SRC`` fails closed naming the knob
        # (mirrors the ``--hc``/``$TEST_HC`` check).
        env = _clear_tool_env()
        with mock.patch.dict(os.environ, env, clear=True):
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--hc", "/tmp/fake-hc"])
            self.assertIn("GHC_SRC", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
