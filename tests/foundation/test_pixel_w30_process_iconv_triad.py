#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (wave30): native C companion links get the Nix -L.

Regression: on temurin-jar lanes the recipe shim routes pure-C
pre_cmd helpers (upstream process T4198 ``exitminus1.c`` and
process011 ``process011_c.c``) to the native companion GHC, which
emits ``-liconv`` (ghc-internal extra-libraries) but neither the
oracle settings nor the sanitized coordinator env supplies the
pinned Nix libiconv dir -- ``ld: library not found for -liconv``.
``_prewarm_iconv_flags`` already resolved that dir for the
ghc-config prewarm build only; the shim's native dispatch did not.

* regression: pure-C *link* argv reaches the native companion with
  exactly the resolved ``-L`` word prepended, cache rekeyed by it;
* positive (+): ``-shared`` links too; the otool resolver feeds the
  shim unchanged; the optional installed-oracle leg (opt-in env,
  coordinator-run) executes the exact upstream T4198/process011
  pre_cmd recipes through the shim;
* negative (-): Haskell argv is never altered (legacy and exe-route
  ``-c``, exe-route setup ``-c``), pure-C compile-only ``-c`` gets
  no ``-L``, mixed ``.hs``+``.c`` setup/FFI argv keeps riding the
  refusing adapter, and an unresolved iconv (non-store native, no
  flag) falls back to today's loud link error -- never a guessed
  or system ``-L``, never a global env edit.
"""
import importlib.util
import os
import shlex
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


R = _load("run_upstream_runtests")
EXE = {R.BACKEND_DRIVER_ENV: "exe-ghc"}
FLAG = "-L/nix/store/pinned-libiconv/lib"
ORACLE_ENV = "PINNED_GHC"


def _stubs(root):
    (root / "ad.py").write_text(
        "import sys\nprint('ADAPTER',*sys.argv[1:]);sys.exit(2)\n")
    nat = root / "nat.sh"
    nat.write_text("#!/bin/sh\necho NATIVE \"$@\"\n")
    nat.chmod(0o755)
    return shlex.join([sys.executable, "-B", str(root / "ad.py")]), str(nat)


def _upstream_process_dir():
    for key in ("GHC_SRC", "GHC_PINNED_SRC"):
        if not os.environ.get(key):
            continue
        base = Path(os.environ[key])
        d = base / "testsuite" / "tests" / "process"
        if (d / "all.T").is_file():
            return d
    return None


class ShimIconvTriad(unittest.TestCase):
    def _run(self, shim, cwd, *a, env=None):
        e = dict(os.environ)
        e.update(env or {})
        return subprocess.run([shim, *a], cwd=cwd, capture_output=True,
                              text=True, timeout=60, env=e)

    def _shim_with_flag(self, root, exe_route=True):
        cmd, nat = _stubs(Path(root))
        patcher = mock.patch.object(R, "_prewarm_iconv_flags",
                                    return_value=[FLAG])
        patcher.start()
        self.addCleanup(patcher.stop)
        ctx = mock.patch.dict(os.environ, EXE) if exe_route else \
            mock.patch.dict(os.environ, {})
        if not exe_route:
            os.environ.pop(R.BACKEND_DRIVER_ENV, None)
        ctx.start()
        self.addCleanup(ctx.stop)
        return R.test_hc_shim_for_make(cmd, nat), nat

    def test_regression_pure_c_link_gets_iconv_L_and_cache_rekeyed(self):
        with tempfile.TemporaryDirectory() as t:
            shim, nat = self._shim_with_flag(t)
            # Exact upstream recipes (process/all.T): T4198 and
            # process011 pre_cmds with {compiler} == this shim.
            for argv in (["exitminus1.c", "-no-hs-main", "-o", "exitminus1"],
                         ["-no-hs-main", "-o", "process011_c", "process011_c.c"]):
                p = self._run(shim, t, *argv)
                self.assertEqual(p.returncode, 0, (argv, p.stdout, p.stderr))
                self.assertEqual(p.stdout.strip(),
                                 "NATIVE %s %s" % (FLAG, " ".join(argv)), argv)
            # Cache rekeyed by the resolved flags: a different flag
            # set must not reuse the stale cached body.
            with mock.patch.object(R, "_prewarm_iconv_flags", return_value=[]):
                shim_noflag = R.test_hc_shim_for_make(
                    shlex.join([sys.executable, "-B", str(Path(t) / "ad.py")]), nat)
            self.assertNotEqual(shim_noflag, shim)
            self.assertNotIn(FLAG, Path(shim_noflag).read_text())
            self.assertIn(FLAG, Path(shim).read_text())

    def test_positive_shared_link_and_resolver(self):
        with tempfile.TemporaryDirectory() as t:
            shim, _nat = self._shim_with_flag(t)
            p = self._run(shim, t, "-shared", "x.o", "-o", "x.so")
            self.assertEqual(p.stdout.strip(),
                             "NATIVE %s -shared x.o -o x.so" % FLAG)
        # The resolver itself (otool over the actual native binary)
        # yields exactly the pinned-store dir -- the shim reuses it
        # verbatim via _prewarm_iconv_flags(native).
        compiler = "/nix/store/example-oracle/bin/ghc"
        lib = "/nix/store/pinned-libiconv/lib"
        with mock.patch.object(R.sys, "platform", "darwin"), \
             mock.patch.object(R.subprocess, "check_output") as otool, \
             mock.patch.object(Path, "is_file", return_value=True):
            otool.return_value = "%s:\n  %s/libiconv.2.dylib (v)\n" % (compiler, lib)
            self.assertEqual(R._prewarm_iconv_flags(compiler), ["-L" + lib])

    def test_negative_haskell_mixed_and_compile_only_never_altered(self):
        with tempfile.TemporaryDirectory() as t:
            root = Path(t)
            shim, nat = self._shim_with_flag(t)  # exe route
            # Haskell evidence compile stays on the refusing adapter,
            # byte-identical argv, no -L.
            p = self._run(shim, t, "-c", "Foo.hs")
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (2, "ADAPTER -c Foo.hs"))
            # Mixed .hs+.c FFI compile: adapter by design, no -L.
            p = self._run(shim, t, "Main.hs", "helper.c", "-o", "Main")
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (2, "ADAPTER Main.hs helper.c -o Main"))
            # Mixed setup-shaped -c under the marker: still adapter
            # (native setup rejection preserved), no -L.
            p = self._run(shim, t, "-c", "Foo.hs", "helper.c",
                          env={R.PRE_CMD_SETUP_ENV: "1"})
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (2, "ADAPTER -c Foo.hs helper.c"))
            for source in ("Foo.lhs", "Foo.hs-boot", "Foo.hsc", "Foo.hsig"):
                with self.subTest(source=source):
                    p = self._run(shim, t, source, "helper.c")
                    self.assertEqual((p.returncode, p.stdout.strip()),
                                     (2, f"ADAPTER {source} helper.c"))
            # Pure-C compile-only is not a link: native, but no -L.
            p = self._run(shim, t, "-c", "hello.c")
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (0, "NATIVE -c hello.c"))
            for phase in ("-E", "-S", "-M", "-no-link", "-fno-code"):
                with self.subTest(phase=phase):
                    p = self._run(shim, t, phase, "hello.c")
                    self.assertEqual((p.returncode, p.stdout.strip()),
                                     (0, f"NATIVE {phase} hello.c"))
            # Exe-route setup -c (marker + matching stub companion):
            # native, Haskell argv unaltered.
            (root / "ffi023.hs").write_text("module ffi023 where\n")
            (root / "ffi023_c.c").write_text('#include "ffi023_stub.h"\n')
            p = self._run(shim, t, "-c", "ffi023.hs",
                          env={R.PRE_CMD_SETUP_ENV: "1"})
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (0, "NATIVE -c ffi023.hs"))
            # Legacy route Haskell -c: native, argv unaltered.
            cmd, nat2 = _stubs(root)
            with mock.patch.object(R, "_prewarm_iconv_flags",
                                   return_value=[FLAG]), \
                 mock.patch.dict(os.environ, {}, clear=False):
                os.environ.pop(R.BACKEND_DRIVER_ENV, None)
                legacy = R.test_hc_shim_for_make(cmd, nat2)
            p = self._run(legacy, t, "-c", "Foo.hs")
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (0, "NATIVE -c Foo.hs"))

    def test_negative_unresolved_iconv_falls_back_without_L(self):
        with tempfile.TemporaryDirectory() as t:
            cmd, nat = _stubs(Path(t))
            # Real resolver on a non-store native: no flags, no
            # system fallback -- link argv byte-identical to today.
            self.assertEqual(R._prewarm_iconv_flags(nat), [])
            with mock.patch.dict(os.environ, EXE):
                shim = R.test_hc_shim_for_make(cmd, nat)
            p = self._run(shim, t, "exitminus1.c", "-o", "exitminus1")
            self.assertEqual((p.returncode, p.stdout.strip()),
                             (0, "NATIVE exitminus1.c -o exitminus1"))
            self.assertNotIn("-liconv", Path(shim).read_text())
            self.assertNotIn("NIX_LDFLAGS", Path(shim).read_text())


@unittest.skipUnless(sys.platform == "darwin" and os.environ.get(ORACLE_ENV),
                     "requires the pinned Darwin compiler in PINNED_GHC")
class OracleUpstreamExerciseTest(unittest.TestCase):
    """Installed-oracle (+): exact upstream T4198/process011 pre_cmds
    through the shim link in a scratch copy of the upstream dir.
    No JVM target program runs; process011_c (self-SIGINT) is only
    asserted produced, never executed."""

    def test_upstream_pre_cmds_link_via_shim(self):
        oracle = Path(os.environ[ORACLE_ENV])
        src = _upstream_process_dir()
        if not (oracle.is_file() and os.access(str(oracle), os.X_OK)):
            self.skipTest("installed oracle ghc missing: %s" % oracle)
        if src is None:
            self.skipTest("pinned upstream testsuite missing")
        all_t = (src / "all.T").read_text()
        self.assertIn("pre_cmd('{compiler} exitminus1.c -no-hs-main -o exitminus1')", all_t)
        self.assertIn("pre_cmd('{compiler} -no-hs-main -o process011_c process011_c.c')", all_t)
        with tempfile.TemporaryDirectory() as t:
            root = Path(t)
            for name in ("exitminus1.c", "process011_c.c"):
                shutil.copy2(src / name, root / name)
            cmd, _nat = _stubs(root)
            with mock.patch.dict(os.environ, EXE):
                shim = R.test_hc_shim_for_make(cmd, str(oracle))
            env = {k: v for k, v in os.environ.items()
                   if not k.startswith("NIX_LDFLAGS")
                   and not k.startswith("NIX_CC_WRAPPER_TARGET")}
            for argv, out in ((["exitminus1.c", "-no-hs-main", "-o", "exitminus1"],
                               "exitminus1"),
                              (["-no-hs-main", "-o", "process011_c", "process011_c.c"],
                               "process011_c")):
                p = subprocess.run([shim, *argv], cwd=str(root), env=env,
                                   capture_output=True, text=True, timeout=180)
                self.assertEqual(p.returncode, 0, (argv, p.stdout, p.stderr))
                self.assertTrue((root / out).is_file(), out)
            ran = subprocess.run([str(root / "exitminus1")],
                                 capture_output=True, text=True, timeout=30)
            self.assertEqual(ran.returncode, 255)


if __name__ == "__main__":
    unittest.main()
