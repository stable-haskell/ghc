#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Installed signed Int adjustor callbacks run as fresh bound incalls.

Regression: a copied parent mask / unbound callback reports the
caller's masking and ``bound=False``. GHC 9.14.1 creates the incall
TSO fresh (``createThread`` zeroes flags, ``rts/Threads.c``; binds
it in ``scheduleWaitThread``, ``rts/Schedule.c``), starting
``Unmasked``/bound while the parent keeps its mask. Callback:
``10*x + maskCode + (bound ? 100 : 0)`` (Unmasked=0, MI=1, MUI=2).

Positive (+): repeated ``uninterruptibleMask_`` invocations fresh.
Negative (-): ``exitWith (ExitFailure 7)`` exits 7, uncatchable.

Bare ``isCurrentThreadBound`` needs archive proof (``baiFuns``);
ordinary 207 jar lacks ``GHC.Internal.Conc.Bound``: combined jar
via ``GHC_JVM_PRODUCTION_BOOT_JAR`` required. Unset skips;
set-but-incomplete fails preflight naming Bound. Negatives: cap175.
"""
import json, os, subprocess, unittest, zipfile
from pathlib import Path
from tests.foundation.test_goal0037_production_installedcold78_triad import InstalledCompilerFixture
from tests.foundation.test_goal0037_production_createcheck115_triad import PROBE

HEADER = """{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Control.Concurrent (isCurrentThreadBound)
import Control.Exception (MaskingState(..), SomeException, getMaskingState,
  mask_, try, uninterruptibleMask_)
import Foreign
import System.Exit (ExitCode(..), exitWith)
type Cb = Int -> IO Int
foreign import ccall "wrapper" wrap_cb :: Cb -> IO (FunPtr Cb)
foreign import ccall safe "dynamic" dyn_cb :: FunPtr Cb -> Cb
"""
PROBE_INC = """maskCode :: MaskingState -> Int
maskCode Unmasked = 0
maskCode MaskedInterruptible = 1
maskCode MaskedUninterruptible = 2
probe :: Cb
probe x = do
  ms <- getMaskingState
  bound <- isCurrentThreadBound
  return (x * 10 + maskCode ms + if bound then 100 else 0)
"""
REGRESSION = HEADER + PROBE_INC + """main :: IO ()
main = do
  fp <- wrap_cb probe
  mask_ $ do
    r <- dyn_cb fp 4
    print r
    getMaskingState >>= print
"""
POSITIVE = HEADER + PROBE_INC + """main :: IO ()
main = do
  fp <- wrap_cb probe
  uninterruptibleMask_ $ do
    r1 <- dyn_cb fp 5
    r2 <- dyn_cb fp (-3)
    print r1
    print r2
    getMaskingState >>= print
"""
HOSTILE = HEADER + """boom :: Cb
boom _ = exitWith (ExitFailure 7)
main = do
  fp <- wrap_cb boom
  r <- (try (dyn_cb fp 1) :: IO (Either SomeException Int))
  case r of { Left _ -> putStrLn "caught"; Right v -> print v }
  putStrLn "after"
"""
BOOT_ENV = "GHC_JVM_PRODUCTION_BOOT_JAR"
BOUND_MODULE = "GHC.Internal.Conc.Bound"
BOUND_STEM = "hs/ghc-internal/GHC/Internal/Conc/Bound"
BOUND_NAME = "isCurrentThreadBound"


def require_bound_boot_jar(path):
    """One zip open proves Bound.class plus its function row, else fail."""
    path = Path(path)
    try:
        with zipfile.ZipFile(path) as z:
            names = z.namelist()
            if BOUND_STEM + ".class" not in names or BOUND_STEM + ".link.json" not in names:
                raise AssertionError(f"{path} ordinary/incomplete boot jar missing {BOUND_MODULE}; use combined production boot jar via {BOOT_ENV}")
            link = json.loads(z.read(BOUND_STEM + ".link.json"))
    except (OSError, zipfile.BadZipFile, ValueError) as e:
        raise AssertionError(f"{path} not a readable boot jar naming {BOUND_MODULE}: {e}; use combined production boot jar via {BOOT_ENV}") from e
    row = {"unit": "ghc-internal", "module": BOUND_MODULE, "ns": "v", "name": BOUND_NAME}
    if not any(b.get("kind") == "function" and all(b.get("id", {}).get(k) == v for k, v in row.items()) for b in link.get("bindings", [])):
        raise AssertionError(f"{path} lacks the {BOUND_MODULE}.{BOUND_NAME} function row; use combined production boot jar via {BOOT_ENV}")
    return path


class BoundHelpers:
    """Shared build/run helpers; not a TestCase, carries no tests."""
    @classmethod
    def setUpClass(cls):
        if not os.environ.get(BOOT_ENV, "").strip():
            raise unittest.SkipTest(f"{BOOT_ENV} unset: requires combined production boot jar containing {BOUND_MODULE}")
        super().setUpClass()  # fixture install already used the BOOT_ENV jar
        require_bound_boot_jar(cls.libexec / "boot.jar")  # one check, no copies/re-reads
    def build(self, name, src, boot=None):
        land = self.workdir(name); (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(boot or self.libexec / "boot.jar"), "--entry", "main", "-o", "app.jar", "Main.hs"]
        res = self.compile(self.ghc, args, "app.jar", land)
        self.assertNotIn(b"unknown import", res.stderr); self.assertNotIn(b"captures unknown", res.stderr)
        jar = land / "app.jar"
        with zipfile.ZipFile(jar) as z:
            self.assertIn("hs/main/Main.class", z.namelist()); self.assertIn(b"requestAdjustor", z.read("hs/main/Main.class"))
        (land / "LoaderProbe.java").write_text(PROBE); rts = self.libexec / "rts-classes"
        subprocess.run([self.jdk / "javac", "-cp", rts, "LoaderProbe.java"], cwd=land, timeout=120, check=True)
        probe = self.run_program([self.jdk / "java", "-Xmx256m", "-XX:-UsePerfData", "-cp", f"{rts}:{land}:{jar}", "LoaderProbe", jar, "hs/main/Main"])
        self.assertEqual(probe.returncode, 0, probe.stderr); self.assertIn(b"LOADER-OK hs/main/Main", probe.stdout)
        return jar
    def app(self, name, src):
        result = self.run_jar(self.build(name, src)); self.assertEqual(result.returncode, 0, result.stderr[-1500:]); return result.stdout
    def refused(self, name, src, boot):
        land = self.workdir(name); (land / "Main.hs").write_text(src)
        args = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar", str(boot), "--entry", "main", "-o", "app.jar", "Main.hs"]
        return self.compile(self.ghc, args, "app.jar", land, ok=False)


class Bound133TriadTest(BoundHelpers, InstalledCompilerFixture):
    def test_regression_masked_parent_callback_unmasked_bound(self):
        # 4*10 + Unmasked(0) + bound(100) = 140; parent keeps its mask.
        self.assertEqual(self.app("regression", REGRESSION),
                         b"140\nMaskedInterruptible\n")

    def test_positive_repeated_uninterruptible_independent_invocations(self):
        # 5*10+100=150, -3*10+100=70; parent keeps MaskedUninterruptible.
        self.assertEqual(self.app("positive", POSITIVE),
                         b"150\n70\nMaskedUninterruptible\n")

    def test_negative_callback_exit_not_catchable_by_caller(self):
        result = self.run_jar(self.build("hostile", HOSTILE))
        self.assertEqual(result.returncode, 7, result.stderr[-1500:])
        self.assertEqual(result.stdout, b"")
        self.assertNotIn(b"caught", result.stdout + result.stderr)
        self.assertNotIn(b"after", result.stdout)
