#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w218 CLR bench Collatz binder shadowing (v:t1:5) +
unboxedQuotRem .ctor field-init failure (job-1634 RCA).

Owned modules only (never CilBlobSig.hs, CilDllWriter.hs, JstgToCil.hs,
CilSimOracle.hs):

* ``ClrBenchCorpus.hs``, ``ClrBenchCheck.hs``, ``ClrBenchMain.hs``.

Defects (both live in ``ClrBenchCorpus.hs``; the lowering/oracle legs are
read-only and unchanged):

1. ``collatzModule`` bound the odd-step accumulator twice as ``t1:5``:
   the outer ``2*n`` thunk and the inner ``a+1`` thunk in the ``collA``
   / ``collB`` else-branches share binder ``(v, t1, 5)``, so ``MstgLint``
   rejects the module (``[input:.let] binder shadows enclosing binder:
   v:t1:5``) and ``opt0`` / ``opt6`` / both profiles fail closed.
   Fix: the inner accumulator is a fresh binder ``a1:10``.
2. ``qrModule`` built a two-lane unboxed pair (``UnboxedLayout
   "tuple"``) whose construction canonicalizes onto the ``Vt2II``
   value-type carrier, but ``qrSub`` declared no result reps (planned
   return ``TObject``) and the entry suspended the pair in a lifted
   ``MThunk`` cased as an object. Projection therefore read the boxed
   ``ValueTuple2`` field tokens off a ``Vt2II``-allocated object and the
   oracle failed ``runQuotRem`` with ``uninitialized instance field``
   inside the allocating ``.ctor``. Fix: ``qrSub`` declares
   ``rhsTypeReps = Just [intR, intR]`` (planned ``Vt2II`` return) and
   the entry cases directly on the ``MApp`` (struct scrutinee, struct
   projection), keeping one forced scalar thunk so the generic
   ``forces0 >= 1`` accounting still holds.

Triad layout:

* regression: the exact failing-first shapes (lint-clean Collatz at
  0-pass/6-pass, oracle value parity 111/42 at both levels) that fail
  on the pre-fix tree, plus a strict ``-Wall -Werror`` build of the
  probe with tempdir ``-outputdir`` and zero ``.hi``/``.o`` under
  ``native-hs/``;
* positive (+): corpus-wide lint cleanliness, boundary value parity on
  fib/tak/tailsum/mutual/collatz/quotrem, preserved unboxed-return
  telemetry and force accounting;
* negative (-): fail-closed refusal of a deliberately shadowed module,
  missing/ambiguous entry resolution, and a machine-slice module that
  must never lower.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "ClrBenchCorpus.hs",
    "ClrBenchCheck.hs",
    "ClrBenchMain.hs",
]


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


def find_ghc() -> str:
    """Pinned GHC if present, else any matching nix store GHC, else PATH."""
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
        return env
    default = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(default).is_file():
        return default
    store = Path("/nix/store")
    if store.is_dir():
        cands = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        for cand in cands:
            if cand.is_file():
                return str(cand)
    return "ghc"


NIX_GHC = find_ghc()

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
INCLUDES = [
    "-inative-hs/clr",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

EXPECTED = [
    "r-collatz-lint",
    "r-collatz-opt0",
    "r-collatz-opt6",
    "r-collatz-profile0",
    "r-collatz-profile6",
    "r-collatz-eval0",
    "r-collatz-oracle0",
    "r-collatz-eval6",
    "r-collatz-oracle6",
    "r-qr-opt0",
    "r-qr-opt6",
    "r-qr-profile0",
    "r-qr-profile6",
    "r-qr-eval0",
    "r-qr-oracle0",
    "r-qr-eval6",
    "r-qr-oracle6",
    "r-qr-unboxed6",
    "r-qr-direct-oracle",
    "r-corpus-size",
    "p-all-lint",
    "p-fib-opt0",
    "p-fib-opt6",
    "p-fib-profile0",
    "p-fib-profile6",
    "p-fib-eval0",
    "p-fib-oracle0",
    "p-fib-eval6",
    "p-fib-oracle6",
    "p-tak-opt0",
    "p-tak-opt6",
    "p-tak-profile0",
    "p-tak-profile6",
    "p-tak-eval0",
    "p-tak-oracle0",
    "p-tak-eval6",
    "p-tak-oracle6",
    "p-tailsum-opt0",
    "p-tailsum-opt6",
    "p-tailsum-profile0",
    "p-tailsum-profile6",
    "p-tailsum-eval0",
    "p-tailsum-oracle0",
    "p-tailsum-eval6",
    "p-tailsum-oracle6",
    "p-mutual-opt0",
    "p-mutual-opt6",
    "p-mutual-profile0",
    "p-mutual-profile6",
    "p-mutual-eval0",
    "p-mutual-oracle0",
    "p-mutual-eval6",
    "p-mutual-oracle6",
    "p-qr-profile0",
    "p-qr-profile6",
    "p-qr-forces",
    "p-qr-charges",
    "p-qr-unboxed",
    "p-collatz-no-purerec",
    "n-shadow-refused",
    "n-missing-entry",
    "n-ambiguous-entry",
    "n-slice-refused",
]


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(NIX_GHC).parent)
    if Path(ghc_dir).is_dir():
        env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import ClrBenchCorpus
  ( KernelSpec (..)
  , allKernels
  , kernelEntry
  , lookupKernel
  )
import ClrTelemetryProfiler
  ( KernelTelemetry (..)
  , NodeCounts (..)
  , PassLevel (..)
  , compileKernel
  , countNodes
  , optimizeKernel
  , oracleKernelValue
  , profileKernel
  , resolveEntryB3
  )
import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Word (Word32)
import MstgAst
import MstgLint (lintErrors)
import MstgToCilDll (mstgToDll)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W218 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectRight :: IORef Int -> String -> Either String a -> IO (Maybe a)
expectRight ref name got = case got of
  Right x -> do
    report ref name True "ok"
    return (Just x)
  Left err -> do
    report ref name False (take 120 err)
    return Nothing

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

-- | A deliberately shadowed module: the inner @x:0@ let shadows the
-- outer @x:0@, so the linter must still refuse it after the fix.
shadowModule :: MstgModule
shadowModule =
  MstgModule "t" "Shadow" "clr10" "2.2-draft" [] [] [] [] [] items
  where
    xB = MstgBinder (localIdent "x" 0) [MstgRep "int"] Nothing
    body =
      MLet False [MstgBind xB (MThunk (MLit (NumberLit "int" "1")))]
        (MLet False [MstgBind xB (MThunk (MLit (NumberLit "int" "2")))]
          (MVar (binderIdent xB)))
    entry = MstgBind
      (MstgBinder
        (MstgIdent (Just "t") (Just "Shadow") "v" "runShadow"
          Nothing Nothing)
        [MstgRep "int"] (Just False))
      (MClosure "reentrant" "current" [] [] body Nothing Nothing)
    items = [MBindGroup False [entry]]

-- | A machine-slice module that must fail closed at lowering: managed
-- slices need machine memory, which the Day-1 lowerer never provides.
sliceModule :: MstgModule
sliceModule =
  MstgModule "t" "SliceRefusal" "clr10" "2.2-draft" [] [] [] [] [] items
  where
    sB = MstgBinder (localIdent "s" 1) [MstgRep "addr"] Nothing
    entry = MstgBind
      (MstgBinder
        (MstgIdent (Just "t") (Just "SliceRefusal") "v" "runSlice"
          Nothing Nothing)
        [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "current" [] []
        (MLet False
          [MstgBind sB (MThunk (MManagedSlice (MLitArg NullAddrLit)
            (MLitArg (NumberLit "int" "0"))
            (MLitArg (NumberLit "int" "8"))))]
          (MVar (binderIdent sB)))
        Nothing Nothing)
    items = [MBindGroup False [entry]]

profBoth
  :: IORef Int -> String -> KernelSpec -> Integer -> IO (Maybe KernelTelemetry)
profBoth ref tag ks want = do
  _ <- expectRight ref (tag ++ "-opt0")
    (optimizeKernel (kernelEntry ks) Opt0)
  _ <- expectRight ref (tag ++ "-opt6")
    (optimizeKernel (kernelEntry ks) Opt6)
  t0 <- expectRight ref (tag ++ "-profile0")
    (profileKernel (kernelEntry ks) (ksEntry ks) Opt0)
  t6 <- expectRight ref (tag ++ "-profile6")
    (profileKernel (kernelEntry ks) (ksEntry ks) Opt6)
  case (t0, t6) of
    (Just a, Just b) -> do
      expectEq ref (tag ++ "-eval0") want (fst (ktEval a))
      expectEq ref (tag ++ "-oracle0") want (ktOracle a)
      expectEq ref (tag ++ "-eval6") want (fst (ktEval b))
      expectEq ref (tag ++ "-oracle6") want (ktOracle b)
      return (Just b)
    _ -> return Nothing

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact failing-first shapes -------------------
  case lookupKernel "collatz27" of
    Nothing -> report ref "r-collatz-lint" False "collatz27 missing"
    Just coll -> do
      report ref "r-collatz-lint" (null (lintErrors (kernelEntry coll)))
        (show (length (lintErrors (kernelEntry coll))) ++ " lint errors")
      _ <- profBoth ref "r-collatz" coll 111
      return ()
  case lookupKernel "unboxedQuotRem" of
    Nothing -> report ref "r-qr-oracle0" False "unboxedQuotRem missing"
    Just qr -> do
      mQr <- profBoth ref "r-qr" qr 42
      case mQr of
        Nothing -> return ()
        Just t6 -> do
          report ref "r-qr-unboxed6" (ncUnboxedRet (ktNodes t6) >= 1)
            ("unboxedRet=" ++ show (ncUnboxedRet (ktNodes t6)))
          case compileKernel (kernelEntry qr) Opt0 of
            Left err -> report ref "r-qr-dll0" False err
            Right (_, dll) ->
              case oracleKernelValue dll "runQuotRem" of
                Right 42 -> report ref "r-qr-direct-oracle" True "42"
                Right v ->
                  report ref "r-qr-direct-oracle" False ("got " ++ show v)
                Left err -> report ref "r-qr-direct-oracle" False err
  expectEq ref "r-corpus-size" 12 (length allKernels)
  -- -- positive -----------------------------------------------
  report ref "p-all-lint"
    (all (null . lintErrors . kernelEntry) allKernels)
    "12 kernels lint-clean"
  case lookupKernel "fib20" of
    Nothing -> report ref "p-fib-value" False "fib20 missing"
    Just ks -> do
      _ <- profBoth ref "p-fib" ks 6765
      return ()
  case lookupKernel "tak" of
    Nothing -> report ref "p-tak-value" False "tak missing"
    Just ks -> do
      _ <- profBoth ref "p-tak" ks 7
      return ()
  case lookupKernel "tailsum" of
    Nothing -> report ref "p-tailsum-value" False "tailsum missing"
    Just ks -> do
      _ <- profBoth ref "p-tailsum" ks 50005000
      return ()
  case lookupKernel "mutualEvenOdd" of
    Nothing -> report ref "p-mutual-value" False "mutualEvenOdd missing"
    Just ks -> do
      _ <- profBoth ref "p-mutual" ks 1
      return ()
  case lookupKernel "unboxedQuotRem" of
    Nothing -> report ref "p-qr-forces" False "unboxedQuotRem missing"
    Just qr -> do
      t0 <- expectRight ref "p-qr-profile0"
        (profileKernel (kernelEntry qr) (ksEntry qr) Opt0)
      case t0 of
        Nothing -> return ()
        Just a -> do
          report ref "p-qr-forces" (snd (ktEval a) >= 1)
            ("forces0=" ++ show (snd (ktEval a)))
          m6 <- expectRight ref "p-qr-profile6"
            (profileKernel (kernelEntry qr) (ksEntry qr) Opt6)
          case m6 of
            Nothing -> return ()
            Just b -> do
              report ref "p-qr-charges"
                (ncCharge (ktNodes b) > ncCharge (ktNodes a))
                ("charges " ++ show (ncCharge (ktNodes a))
                  ++ "->" ++ show (ncCharge (ktNodes b)))
              report ref "p-qr-unboxed"
                (ncUnboxedRet (ktNodes b) >= 1)
                ("unboxedRet6=" ++ show (ncUnboxedRet (ktNodes b)))
  case lookupKernel "collatz27" of
    Nothing -> report ref "p-collatz-no-purerec" False "collatz27 missing"
    Just coll -> case optimizeKernel (kernelEntry coll) Opt6 of
      Left err -> report ref "p-collatz-no-purerec" False err
      Right opt6 ->
        report ref "p-collatz-no-purerec"
          (ncPureRec (countNodes opt6) == 0)
          ("pureRec6=" ++ show (ncPureRec (countNodes opt6)))
  -- -- negative -----------------------------------------------
  case lintErrors shadowModule of
    [] -> report ref "n-shadow-refused" False "shadow module lint-clean"
    (e : _) ->
      report ref "n-shadow-refused"
        ("shadows enclosing binder" `isInfixOf` show e)
        (take 120 (show e))
  case lookupKernel "unboxedQuotRem" of
    Nothing -> report ref "n-missing-entry" False "unboxedQuotRem missing"
    Just qr -> case compileKernel (kernelEntry qr) Opt0 of
      Left err -> report ref "n-missing-entry" False err
      Right (_, dll) -> do
        report ref "n-missing-entry"
          (isLeft (oracleKernelValue dll "noSuchKernel"))
          "unknown entry refused"
        _ <- expectLeftSub ref "n-ambiguous-entry" "ambiguous"
          (resolveEntryB3
            ([("runQuotRem", 0x06000001), ("runQuotRem2", 0x06000002)] ::
              [(String, Word32)])
            "nquotrem" :: Either String String)
        return ()
  expectLeftSub ref "n-slice-refused" "unknown primop" (mstgToDll sliceModule)
  fails <- readIORef ref
  putStrLn ("W218 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w218-clr-bench-collatz-probe: FAILURES"
      >> exitFailure
    else return ()
"""


class SourcePinsTest(unittest.TestCase):
    """Regression: the exact pre-fix shapes are gone from owned code."""

    def test_collatz_inner_accumulator_renamed(self) -> None:
        text = owned_text("ClrBenchCorpus.hs")
        # The pre-fix defect rebound t1:5 as the odd-step accumulator,
        # feeding (MApp coll[A|B]I [t3, t1]). Other `t1B (a+1)` lets
        # (halveA/halveB, collA/collB even branches) bind t1:5 with no
        # enclosing t1:5 and are lint-clean, so the pin targets the exact
        # shadowing call shapes rather than the shared let text.
        self.assertNotIn(
            "(MApp collBI [varA t3B, varA t1B])",
            text,
            "collA odd-step accumulator still shadows t1:5",
        )
        self.assertNotIn(
            "(MApp collAI [varA t3B, varA t1B])",
            text,
            "collB odd-step accumulator still shadows t1:5",
        )
        self.assertIn(
            "(MApp collBI [varA t3B, varA a1B])",
            text,
            "fixed collA odd-step call through a1:10 missing",
        )
        self.assertIn(
            "(MApp collAI [varA t3B, varA a1B])",
            text,
            "fixed collB odd-step call through a1:10 missing",
        )
        self.assertIn(
            'intB "a1" 10',
            text,
            "fresh collatz accumulator binder a1:10 missing",
        )

    def test_qr_result_reps_declared(self) -> None:
        text = owned_text("ClrBenchCorpus.hs")
        self.assertIn(
            "Just [intR, intR]",
            text,
            "qrSub closure must declare its two int result reps",
        )

    def test_qr_entry_cases_on_call(self) -> None:
        text = owned_text("ClrBenchCorpus.hs")
        self.assertIn(
            "MCase (MApp qrI",
            text,
            "quotrem entry must case directly on the struct-typed call",
        )
        self.assertNotIn(
            "thunkLet pB",
            text,
            "lifted pair thunk still suspends the unboxed result",
        )


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w218-clr-bench-collatz-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W218ClrBenchCollatzProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        cls.probe_bin = tmp / "bin" / "w218-clr-bench-collatz-probe"
        obj = str(tmp / "obj")
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-hidir", obj, "-odir", obj, "-outputdir", obj,
             "-o", str(cls.probe_bin)],
            env,
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w218 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every repaired shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w218 clr-bench-collatz probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W218 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W218 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W218 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir hidir/odir/outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W218 {name} PASS", self.probe_output)

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W218 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    main = unittest.main
    main()
