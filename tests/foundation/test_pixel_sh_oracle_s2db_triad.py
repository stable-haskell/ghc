# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel.sh oracle-split ghc-pkg + @file archiver.

Owned scope: the ``pixel.sh``/``_entrypoint_common.sh`` ghc-pkg
auto-resolution chain and ``run_upstream_runtests.py``'s
oracle-split package-db pin plus ``@file``-capable archiver
resolution (``testsuite-pixel`` P0, job-1280/job-1282).

* regression: a pixel.sh-mediated oracle-split run (validated
  auto-resolution forwarded via ``--ghc-pkg`` *and* exported as
  ``$GHC_PKG``) used to defeat :func:`ghc_pkg_wrapper` — bare
  ``field`` queries then died with ``cannot find package
  ghc-bignum`` — because the wrap decision was provenance-only
  (``args.ghc_pkg is None and no $GHC_PKG``); the entrypoint
  auto-chain did not inspect ``<root>/e4-host-ghc/bin/ghc-pkg`` at
  all; and a writable-tree ``stock-stable-ghc`` dry run crashed
  with ``UnboundLocalError: src_top`` before any of it ran.
* positive (``+``): explicit ``--ghc-pkg`` selections of ordinary
  tools stay trusted verbatim and unwrapped; standard sibling
  layouts never pin; the wrapper shim pins
  ``--global-package-db <libdir>/package.conf.d`` and forwards the
  remaining args; a settings-mandated ``@file`` archiver resolves
  to ``llvm-ar``/non-system ``ar``, leads the child ``PATH``, and
  still lands in ``$AR``.
* negative (``-``): corrupt/missing settings never crash
  resolution; an Apple-only ``ar`` with a ``@file`` mandate warns
  loudly and fails open (never silently); invalid explicit
  ``--ghc-pkg`` selections fail closed in both the wrapper and the
  runner; layouts without ``package.conf.d`` never pin.
"""

from __future__ import annotations

import importlib.util
import io
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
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

DARWIN = sys.platform == "darwin"

INFO_BODY = """\
 ("Target platform","aarch64-apple-darwin")
 ("target os string","darwin")
 ("target arch string","aarch64")
 ("target word size in bits","64")
 ("RTS ways","thr")
 ("Have native code generator","YES")
 ("Have interpreter","YES")
 ("Unregisterised","NO")
 ("target has RTS linker","YES")
 ("GHC Dynamic","YES")
 ("GHC Profiled","NO")
 ("Debug on","NO")
 ("Support SMP","YES")
 ("Tables next to code","NO")
 ("Leading underscore","YES")
 ("LibDir","__LIBDIR__")
 ("Stage","2")
 ("Project version","9.14.1")
 ("Project Git commit id","")
"""

STUB_GHC = """#!/bin/sh
case "$1" in
  --info) printf '%s\\n' '__INFO__' ;;
  --numeric-version) echo "9.14.1" ;;
  --print-libdir) echo "__LIBDIR__" ;;
  *) echo "stub-ghc: unexpected $*" >&2; exit 1 ;;
esac
"""

# Emulates the oracle host package tool: bare `field` queries answer
# from the (wrong) host db and fail exactly like job-1282 (`cannot
# find package ...`); queries carrying the pinned
# `--global-package-db <libdir>/package.conf.d` succeed.
STUB_ORACLE_GHC_PKG = """#!/bin/sh
if [ "$1" = "--version" ]; then
  echo "GHC package manager version 9.14.1"
  exit 0
fi
prev=""
for arg in "$@"; do
  if [ "${prev}" = "--global-package-db" ] && [ "${arg}" = "__PKGDB__" ]; then
    echo "__LIBDIR__"
    exit 0
  fi
  prev="${arg}"
done
echo "ghc-pkg: cannot find package $2" >&2
exit 1
"""

STUB_PLAIN_GHC_PKG = """#!/bin/sh
if [ "$1" = "--version" ]; then
  echo "GHC package manager version __VERSION__"
  exit 0
fi
exit 0
"""


class OracleLayout:
    """Hermetic relocatable oracle-split checkout.

    ``<root>/bin/ghc`` (no sibling ``ghc-pkg``) plus
    ``<root>/e4-host-ghc/bin/ghc-pkg`` plus a libdir carrying both a
    ``package.conf.d`` and a ``settings`` file.
    """

    def __init__(self, atfile="YES"):
        self.tmp = Path(tempfile.mkdtemp(prefix="pixel-oracle-s2db-"))
        self.root = self.tmp / "oracle"
        self.bindir = self.root / "bin"
        self.hostbindir = self.root / "e4-host-ghc" / "bin"
        self.bindir.mkdir(parents=True)
        self.hostbindir.mkdir(parents=True)
        self.libdir = self.root / "lib" / "ghc-9.14"
        self.pkgdb = self.libdir / "package.conf.d"
        self.pkgdb.mkdir(parents=True)
        (self.pkgdb / "ghc-bignum-1.0.conf").write_text(
            "seed\n", encoding="utf-8")
        (self.libdir / "settings").write_text(
            '("C compiler command","cc")\n'
            '("ar supports at file","%s")\n' % atfile,
            encoding="utf-8")
        self.ghc = self._write(
            self.bindir / "ghc",
            STUB_GHC.replace("__INFO__", INFO_BODY.replace(
                "__LIBDIR__", str(self.libdir))).replace(
                    "__LIBDIR__", str(self.libdir)))
        self.host_ghc_pkg = self._write(
            self.hostbindir / "ghc-pkg",
            STUB_ORACLE_GHC_PKG.replace("__PKGDB__", str(self.pkgdb)).replace(
                "__LIBDIR__", str(self.libdir)))
        self.auxbin = self.tmp / "auxbin"
        self.auxbin.mkdir(parents=True)
        self.timeout_prog = self._write(
            self.auxbin / "timeout-prog", "#!/bin/sh\nexit 0\n")
        self.make_prog = self._write(
            self.auxbin / "make", "#!/bin/sh\nexit 0\n")

    def _write(self, path, body):
        path.write_text(body, encoding="utf-8")
        path.chmod(0o755)
        return path

    def cleanup(self):
        shutil.rmtree(self.tmp, ignore_errors=True)


class RegressionTest(unittest.TestCase):
    """The job-1280/job-1282 root causes stay fixed."""

    def setUp(self):
        self.layout = OracleLayout()

    def tearDown(self):
        self.layout.cleanup()

    def test_pixel_mediated_oracle_tool_is_pinned(self):
        """pixel.sh-style mediation (flag + env) still pins the db.

        The old provenance-only rule (``args.ghc_pkg is None and no
        $GHC_PKG``) is False for exactly what pixel.sh sends — the
        validated auto-resolution forwarded via ``--ghc-pkg`` *and*
        exported — so the wrapper was defeated and every bare
        ``field`` query died with ``cannot find package``.  The new
        content rule pins regardless of provenance.
        """
        lay = self.layout
        explicit = str(lay.host_ghc_pkg)
        with mock.patch.dict(os.environ, {"GHC_PKG": explicit}):
            legacy = (explicit is None and not os.environ.get("GHC_PKG"))
            self.assertFalse(legacy, "legacy rule must miss pixel mediation")
            self.assertTrue(
                runner.should_pin_ghc_pkg_db(
                    explicit, str(lay.ghc), explicit, str(lay.libdir)),
                "oracle host tool must pin however it arrived")

    def test_wrapped_shim_repairs_bare_field(self):
        """End to end: bare queries fail, the pinned shim answers."""
        lay = self.layout
        bare = subprocess.run(
            [str(lay.host_ghc_pkg), "field", "ghc-bignum", "library-dirs"],
            capture_output=True, text=True, timeout=60, check=False)
        self.assertNotEqual(bare.returncode, 0)
        self.assertIn("cannot find package ghc-bignum", bare.stderr)
        shim = runner.ghc_pkg_wrapper(str(lay.host_ghc_pkg), str(lay.libdir))
        pinned = subprocess.run(
            [shim, "field", "ghc-bignum", "library-dirs"],
            capture_output=True, text=True, timeout=60, check=False)
        self.assertEqual(pinned.returncode, 0, pinned.stderr)
        self.assertIn(str(lay.libdir), pinned.stdout)

    def test_entrypoint_auto_chain_finds_oracle_host_tool(self):
        """entry_check_ghc_pkg resolves e4-host-ghc without siblings."""
        lay = self.layout
        env = dict(os.environ)
        env.pop("GHC_PKG", None)
        env["PATH"] = os.pathsep.join(
            [p for p in env.get("PATH", "").split(os.pathsep)
             if "ghc-pkg" not in p and p not in
             (str(lay.bindir), str(lay.hostbindir))])
        script = (
            'source "%s"; entry_check_ghc_pkg "%s" ""'
            % (SCRIPTS / "_entrypoint_common.sh", lay.ghc))
        proc = subprocess.run(
            ["bash", "-c", script], capture_output=True, text=True,
            timeout=60, check=False, env=env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout.strip(), str(lay.host_ghc_pkg))

    def test_stock_stable_ghc_writable_tree_dry_run(self):
        """Writable-tree stock-stable-ghc no longer crashes on src_top."""
        lay = self.layout
        src = Path(tempfile.mkdtemp(prefix="pixel-src-"))
        self.addCleanup(shutil.rmtree, str(src), True)
        driver = src / "testsuite" / "driver"
        driver.mkdir(parents=True)
        (driver / "runtests.py").write_text("# stub driver\n",
                                            encoding="utf-8")
        (src / "testsuite" / "config").mkdir(parents=True)
        (src / "testsuite" / "config" / "ghc").write_text(
            "# stub config\n", encoding="utf-8")
        (src / "configure.ac").write_text(
            "AC_INIT([The Glorious Haskell Compilation System], "
            "[9.14.1], [ghc-devs@haskell.org])\n", encoding="utf-8")
        (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        out = Path(tempfile.mkdtemp(prefix="pixel-out-"))
        self.addCleanup(shutil.rmtree, str(out), True)
        env = dict(os.environ)
        env.pop("GHC_PKG", None)
        env["TIMEOUT_PROG"] = str(lay.timeout_prog)
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "run_upstream_runtests.py"),
             "--ghc-src", str(src), "--hc", str(lay.ghc),
             "--ghc-pkg", str(lay.host_ghc_pkg),
             "--target", "stock-stable-ghc", "--way", "normal",
             "--junit", str(out / "junit.xml"),
             "--summary-file", str(out / "summary.txt"),
             "--only", "arith001", "--dry-run"],
            capture_output=True, text=True, timeout=300, check=False,
            env=env, cwd=str(src))
        self.assertEqual(proc.returncode, 0,
                         proc.stdout + proc.stderr)
        self.assertIn("staged-top:", proc.stdout + proc.stderr)


class PositiveTest(unittest.TestCase):
    """Valid selections behave exactly as contracted."""

    def setUp(self):
        self.layout = OracleLayout()

    def tearDown(self):
        self.layout.cleanup()

    def _standard_layout(self):
        """Sibling-layout checkout: no oracle split, 9.14 everywhere."""
        tmp = Path(tempfile.mkdtemp(prefix="pixel-standard-"))
        self.addCleanup(shutil.rmtree, str(tmp), True)
        bindir = tmp / "bin"
        bindir.mkdir(parents=True)
        libdir = tmp / "lib"
        libdir.mkdir()
        pkgdb = libdir / "package.conf.d"
        pkgdb.mkdir()
        (libdir / "settings").write_text(
            '("ar supports at file","NO")\n', encoding="utf-8")
        ghc = bindir / "ghc"
        ghc.write_text(
            STUB_GHC.replace("__INFO__", INFO_BODY.replace(
                "__LIBDIR__", str(libdir))).replace(
                    "__LIBDIR__", str(libdir)),
            encoding="utf-8")
        ghc.chmod(0o755)
        pkg = bindir / "ghc-pkg"
        pkg.write_text(
            STUB_PLAIN_GHC_PKG.replace("__VERSION__", "9.14.1"),
            encoding="utf-8")
        pkg.chmod(0o755)
        return tmp, ghc, pkg, libdir

    def test_explicit_ordinary_tool_trusted_verbatim_unwrapped(self):
        """An explicit non-oracle selection is never pinned."""
        _tmp, ghc, pkg, libdir = self._standard_layout()
        env = dict(os.environ)
        env.pop("GHC_PKG", None)
        with mock.patch.dict(os.environ, env, clear=True):
            resolved = runner.resolve_ghc_pkg(
                str(ghc), str(pkg), "stock", str(libdir))
        self.assertEqual(resolved, str(pkg))
        self.assertFalse(runner.should_pin_ghc_pkg_db(
            str(pkg), str(ghc), str(pkg), str(libdir)))

    def test_standard_sibling_layout_never_pins(self):
        """Sibling beside --hc keeps the historical untouched tool."""
        _tmp, ghc, pkg, libdir = self._standard_layout()
        self.assertFalse(runner.is_oracle_host_ghc_pkg(str(ghc), str(pkg)))
        with mock.patch.dict(os.environ, {}, clear=True):
            resolved = runner.resolve_ghc_pkg(
                str(ghc), None, "stock", str(libdir))
            self.assertEqual(resolved, str(pkg))
            self.assertFalse(runner.should_pin_ghc_pkg_db(
                None, str(ghc), resolved, str(libdir)))

    def test_jar_run_without_libdir_never_pins(self):
        """Adapter runs (libdir == "") carry no db to pin."""
        lay = self.layout
        self.assertFalse(runner.should_pin_ghc_pkg_db(
            str(lay.host_ghc_pkg), str(lay.ghc),
            str(lay.host_ghc_pkg), ""))

    def test_wrapper_shim_pins_db_and_forwards_args(self):
        """The shim text pins the db and passes everything through."""
        lay = self.layout
        shim = runner.ghc_pkg_wrapper(str(lay.host_ghc_pkg), str(lay.libdir))
        body = Path(shim).read_text(encoding="utf-8")
        self.assertIn("--global-package-db %s" % lay.pkgdb, body)
        self.assertIn(str(lay.host_ghc_pkg), body)

    def test_settings_no_keeps_historical_ar(self):
        """A "NO" settings keeps plain PATH `ar` (byte-identical)."""
        _tmp, _ghc, _pkg, libdir = self._standard_layout()
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertFalse(runner.ar_supports_atfile(str(libdir)))
            self.assertEqual(runner.resolve_ar(str(libdir)),
                             shutil.which("ar") or "")

    def test_missing_settings_keeps_historical_ar(self):
        """No libdir (jar runs) keeps plain PATH `ar`, no crash."""
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertFalse(runner.ar_supports_atfile(""))
            self.assertEqual(runner.resolve_ar(""),
                             shutil.which("ar") or "")

    def test_explicit_ar_trusted_verbatim(self):
        """An explicit $AR is honored exactly (no settings)."""
        lay = self.layout
        (lay.libdir / "settings").write_text(
            '("ar supports at file","NO")\n', encoding="utf-8")
        marker = lay.tmp / "my-ar"
        marker.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        marker.chmod(0o755)
        with mock.patch.dict(os.environ, {"AR": str(marker)}, clear=False):
            self.assertEqual(runner.resolve_ar(str(lay.libdir)),
                             str(marker))

    def test_capable_ar_preferred_and_leads_child_path(self):
        """llvm-ar wins under a @file mandate and heads child PATH."""
        lay = self.layout
        tools = lay.tmp / "tools"
        tools.mkdir()
        llvm_ar = tools / "llvm-ar"
        llvm_ar.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
        llvm_ar.chmod(0o755)
        env = {"PATH": str(tools) + os.pathsep + "/usr/bin:/bin"}
        with mock.patch.dict(os.environ, env, clear=True):
            with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                resolved = runner.resolve_ar(str(lay.libdir))
        self.assertEqual(resolved, str(llvm_ar))
        dirs = runner.child_path_bindirs(
            hc=str(lay.ghc), ghc_pkg=str(lay.host_ghc_pkg),
            timeout_prog="/t/timeout", hsc2hs="", unlit="", runghc="",
            ar_prog=resolved)
        self.assertGreater(len(dirs), 1)
        self.assertEqual(dirs[0], str(tools))
        self.assertIn(str(lay.bindir), dirs)
        self.assertNotIn("", dirs)

    def test_pixel_dry_run_keeps_ghc_pkg_contract(self):
        """pixel.sh still forwards --ghc-pkg; provenance is explicit."""
        lay = self.layout
        repo = Path(tempfile.mkdtemp(prefix="pixel-repo-"))
        self.addCleanup(shutil.rmtree, str(repo), True)
        (repo / "scripts").symlink_to(SCRIPTS, target_is_directory=True)
        git_env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1",
                       GIT_AUTHOR_NAME="t", GIT_AUTHOR_EMAIL="t@t",
                       GIT_COMMITTER_NAME="t", GIT_COMMITTER_EMAIL="t@t")
        subprocess.run(["git", "init", "-q"], cwd=str(repo), env=git_env,
                       check=True, timeout=120)
        (repo / "README").write_text("harness\n", encoding="utf-8")
        subprocess.run(["git", "add", "-A"], cwd=str(repo), env=git_env,
                       check=True, timeout=120)
        subprocess.run(
            ["git", "-c", "user.name=t", "-c", "user.email=t@t",
             "commit", "-qm", "init"],
            cwd=str(repo), env=git_env, check=True, timeout=120)
        head = subprocess.run(
            ["git", "rev-parse", "HEAD"], cwd=str(repo), env=git_env,
            capture_output=True, text=True, check=True,
            timeout=120).stdout.strip()
        src = Path(tempfile.mkdtemp(prefix="pixel-gsrc-"))
        self.addCleanup(shutil.rmtree, str(src), True)
        driver = src / "testsuite" / "driver"
        driver.mkdir(parents=True)
        (driver / "runtests.py").write_text("# stub driver\n",
                                            encoding="utf-8")
        (src / "testsuite" / "config").mkdir(parents=True)
        (src / "testsuite" / "config" / "ghc").write_text(
            "# stub config\n", encoding="utf-8")
        (src / "configure.ac").write_text(
            "AC_INIT([The Glorious Haskell Compilation System], "
            "[9.14.1], [ghc-devs@haskell.org])\n", encoding="utf-8")
        (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
        build = Path(tempfile.mkdtemp(prefix="pixel-build-"))
        self.addCleanup(shutil.rmtree, str(build), True)
        (build / "boot-archive").mkdir(parents=True)
        (build / "boot-archive" / "validation-receipt.json").write_text(
            '{"commit": "pending"}\n', encoding="utf-8")
        env = dict(os.environ)
        env["PATH"] = (str(lay.bindir) + os.pathsep
                       + str(lay.hostbindir) + os.pathsep
                       + env.get("PATH", ""))
        env["GHC_SRC"] = str(src)
        env["TEST_HC"] = str(lay.ghc)
        env.pop("GHC_PKG", None)
        env["ENTRYPOINT_BUILD_ROOT"] = str(build)
        env["TIMEOUT_PROG"] = str(lay.timeout_prog)
        env["MAKE"] = str(lay.make_prog)
        env["PATH"] = (str(lay.auxbin) + os.pathsep + env["PATH"])
        for profile_key in ("GHC_JVM_TEST_COMPILER_PROFILE",
                            "GHC_JVM_TEST_RUNTIME_PROFILE",
                            "GHC_JVM_DEMO_CMD"):
            env.pop(profile_key, None)

        def dry_run(*extra):
            return subprocess.run(
                [str(repo / "scripts" / "pixel.sh"),
                 "stock-stable-ghc@%s" % head, "normal", "--dry-run",
                 *extra],
                cwd=str(repo), env=env, capture_output=True, text=True,
                timeout=300, check=False)

        auto = dry_run()
        self.assertEqual(auto.returncode, 0, auto.stderr)
        self.assertIn("--ghc-pkg %s" % lay.host_ghc_pkg, auto.stdout)
        self.assertIn("not exported", auto.stdout)
        explicit = dry_run("--ghc-pkg", str(lay.host_ghc_pkg))
        self.assertEqual(explicit.returncode, 0, explicit.stderr)
        self.assertIn("--ghc-pkg %s" % lay.host_ghc_pkg, explicit.stdout)
        self.assertIn("explicit flag (exported)", explicit.stdout)


class NegativeTest(unittest.TestCase):
    """Malformed and adversarial inputs fail closed (or loudly open)."""

    def setUp(self):
        self.layout = OracleLayout()

    def tearDown(self):
        self.layout.cleanup()

    def test_corrupt_settings_never_crashes_ar(self):
        """Garbage settings fall back to historical `ar`, no raise."""
        lay = self.layout
        (lay.libdir / "settings").write_bytes(b"\x00\xff not (pairs at all")
        with mock.patch.dict(os.environ, {}, clear=True):
            self.assertFalse(runner.ar_supports_atfile(str(lay.libdir)))
            self.assertEqual(runner.resolve_ar(str(lay.libdir)),
                             shutil.which("ar") or "")

    def test_missing_package_db_never_pins(self):
        """An oracle tool without package.conf.d stays untouched."""
        lay = self.layout
        shutil.rmtree(lay.pkgdb)
        self.assertTrue(runner.is_oracle_host_ghc_pkg(
            str(lay.ghc), str(lay.host_ghc_pkg)))
        self.assertFalse(runner.should_pin_ghc_pkg_db(
            str(lay.host_ghc_pkg), str(lay.ghc),
            str(lay.host_ghc_pkg), str(lay.libdir)))

    def test_empty_tool_never_pins(self):
        """An empty resolution never pins (no crash on missing tool)."""
        lay = self.layout
        self.assertFalse(runner.is_oracle_host_ghc_pkg(str(lay.ghc), ""))
        self.assertFalse(runner.should_pin_ghc_pkg_db(
            None, str(lay.ghc), "", str(lay.libdir)))

    def test_explicit_missing_ghc_pkg_fails_closed(self):
        """A missing explicit --ghc-pkg is refused, never wrapped."""
        lay = self.layout
        missing = str(lay.tmp / "no-such-ghc-pkg")
        with self.assertRaises(SystemExit):
            runner.resolve_ghc_pkg(str(lay.ghc), missing,
                                   "stock-stable-ghc", str(lay.libdir))

    def test_entrypoint_skewed_ghc_pkg_refused(self):
        """entry_check_ghc_pkg refuses an explicit skewed reporter."""
        lay = self.layout
        bad = lay.tmp / "ghc-pkg-bad"
        bad.write_text(
            STUB_PLAIN_GHC_PKG.replace("__VERSION__", "9.8.4"),
            encoding="utf-8")
        bad.chmod(0o755)
        script = ('source "%s"; entry_check_ghc_pkg "%s" "%s"'
                  % (SCRIPTS / "_entrypoint_common.sh", lay.ghc, bad))
        proc = subprocess.run(
            ["bash", "-c", script], capture_output=True, text=True,
            timeout=60, check=False, env=dict(os.environ))
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("9.8.4", proc.stdout + proc.stderr)
        self.assertIn("9.14", proc.stdout + proc.stderr)

    @unittest.skipUnless(DARWIN, "Apple system ar exists only on macOS")
    def test_apple_ar_with_atfile_mandate_warns_loudly(self):
        """Apple-only `ar` + @file mandate: loud warning, fail open."""
        lay = self.layout
        apple_ar = shutil.which("ar")
        self.assertTrue(apple_ar, "expected an `ar` on PATH")
        self.assertTrue(runner.ar_supports_atfile(str(lay.libdir)))
        env = {"PATH": "/usr/bin:/bin"}
        with mock.patch.dict(os.environ, env, clear=True):
            with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                with mock.patch.object(runner.shutil, "which",
                                        return_value=apple_ar):
                    buf = io.StringIO()
                    with redirect_stderr(buf):
                        resolved = runner.resolve_ar(str(lay.libdir))
        self.assertEqual(resolved, apple_ar)
        self.assertIn("@file", buf.getvalue())
        self.assertIn(apple_ar, buf.getvalue())

    @unittest.skipUnless(DARWIN, "SIP gating is a macOS property")
    def test_explicit_system_ar_trusted_but_warned(self):
        """An explicit system $AR is honored, with a loud warning."""
        lay = self.layout
        self.assertTrue(runner.ar_supports_atfile(str(lay.libdir)))
        with mock.patch.dict(os.environ, {"AR": "/usr/bin/ar"},
                             clear=False):
            buf = io.StringIO()
            with redirect_stderr(buf):
                resolved = runner.resolve_ar(str(lay.libdir))
        self.assertEqual(resolved, "/usr/bin/ar")
        self.assertIn("@file", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
