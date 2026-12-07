#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `mstg-multibackend` ADR 0032 3-target Host-VM FFI
signature lowering + capability-gate refusals.

`native-hs/codegen/MstgToJvmHostFfi.hs`, `MstgToCilHostFfi.hs` and
`MstgToWasmGcHostFfi.hs` lower target-neutral `HostSig` declarations to
JVM method descriptors, ECMA-335 call-site types and JS host bindings
through one fail-closed front door per target: the default-closed
capability flag (`-fallow-java-ffi` / `-fallow-clr-ffi` /
`-fallow-js-ffi`), the owner allowlist scope, and the unconditional
`INV-HEAP-005` raw-closure refusal. This triad pins:

* regression: the exact pre-fix failing shapes (nested `Async`,
  `Void` in parameter position, default-closed gates, exact
  descriptor spellings) plus a strict `-Wall -Werror` build of all
  three modules;
* positive: valid signatures lowering on every target, including
  constructor/field/async/handle shapes and allowlist globs;
* negative: fail-closed refusal of closed gates, wrong targets, raw
  closures, closure-private owners/members, out-of-allowlist owners
  and malformed signatures.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SELF = Path("tests/foundation/test_mb_w188_host_ffi_3target_triad.py")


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
    # Scoped carve-out: -Widentities fires at out-of-scope
    # native-hs/clr/PeCliVerifier.hs:398 (Neon's CLR area, must not
    # modify), so it stays a warning there. Every other flag above
    # remains an error everywhere, including all HostFfi* files.
    "-Wno-error=identities",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact failing-first shapes -------------------
    "r-jvm-descriptor",
    "r-clr-sig",
    "r-js-snippet",
    "r-nested-async-jvm",
    "r-nested-async-clr",
    "r-nested-async-js",
    "r-void-param-jvm",
    "r-void-param-clr",
    "r-void-param-js",
    "r-closed-jvm",
    "r-closed-clr",
    "r-closed-js",
    # -- positive: valid lowering on all three targets ------------
    "p-jvm-static",
    "p-jvm-dot-owner",
    "p-jvm-ctor",
    "p-jvm-async",
    "p-jvm-handle",
    "p-jvm-allowlist-glob",
    "p-clr-call",
    "p-clr-task",
    "p-clr-task-void",
    "p-clr-ctor",
    "p-clr-handle",
    "p-js-static",
    "p-js-virtual",
    "p-js-getfield",
    "p-js-setfield",
    "p-js-async",
    "p-js-export-shell",
    "p-js-allowlist-glob",
    # -- negative: fail-closed refusals ----------------------------
    "n-closed-export-jvm",
    "n-closed-export-clr",
    "n-closed-export-js",
    "n-wrong-target-jvm",
    "n-wrong-target-clr",
    "n-wrong-target-js",
    "n-rawclosure-jvm",
    "n-rawclosure-clr",
    "n-rawclosure-js",
    "n-closure-owner-jvm",
    "n-closure-owner-clr",
    "n-closure-owner-js",
    "n-allowlist-scope-jvm",
    "n-allowlist-scope-clr",
    "n-allowlist-scope-js",
    "n-jvm-bad-owner",
    "n-jvm-empty-owner",
    "n-jvm-empty-member",
    "n-jvm-ctor-nonvoid",
    "n-jvm-getfield-void",
    "n-clr-noasm-owner",
    "n-clr-ctor-nonvoid",
    "n-js-field-params",
    "n-js-setfield-void",
    "n-js-getfield-void",
    "n-js-empty-owner",
    "n-js-empty-member",
    "n-export-closure-method",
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

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import CilAst (CilType (..), CilTypeRef (..))
import HostVmFfiAst
import MstgToCilHostFfi
import MstgToJvmHostFfi
import MstgToWasmGcHostFfi
import WasmGcJsFfiAst
  (JsExportDecl (..), JsImportDecl (..), JsSafety (..), JsType (..))

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W188 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectRight
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> Either String a -> IO ()
expectRight ref name want got = case got of
  Right actual
    | actual == want -> report ref name True (show actual)
    | otherwise ->
        report ref name False ("want " ++ show want ++ " got " ++ show actual)
  Left err -> report ref name False ("want Right, got Left: " ++ err)

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

polClosed :: HostFfiPolicy
polClosed = defaultHostFfiPolicy

polJava :: HostFfiPolicy
polJava = allowJavaFfi [] defaultHostFfiPolicy

polJavaGlob :: HostFfiPolicy
polJavaGlob = allowJavaFfi ["java.lang.*"] defaultHostFfiPolicy

polClr :: HostFfiPolicy
polClr = allowClrFfi [] defaultHostFfiPolicy

polClrScoped :: HostFfiPolicy
polClrScoped = allowClrFfi ["System.Console"] defaultHostFfiPolicy

polJs :: HostFfiPolicy
polJs = allowJsFfi [] defaultHostFfiPolicy

polJsScoped :: HostFfiPolicy
polJsScoped = allowJsFfi ["Math"] defaultHostFfiPolicy

jvmMath :: HostImportDecl
jvmMath = HostImportDecl HostJvm HostUnsafe "java/lang/Math"
  (HMKStaticMethod "multiplyExact") (HostSig [HTInt32, HTInt32] HTInt32)
  "hsMul" "Int -> Int -> Int" 1

clrAppend :: HostImportDecl
clrAppend = HostImportDecl HostClr HostUnsafe
  "[System.Text]System.Text.StringBuilder" (HMKStaticMethod "Append")
  (HostSig [HTString] HTString) "hsAppend" "T" 1

jsStatic :: HostMemberKind -> HostSig -> HostImportDecl
jsStatic member sig =
  HostImportDecl HostJs HostUnsafe "Array" member sig "hsX" "T" 1

main :: IO ()
main = do
  ref <- newIORef (0 :: Int)
  -- -- regression: exact failing-first shapes ---------------------
  expectRight ref "r-jvm-descriptor"
    "(ILjava/lang/String;)Ljava/lang/StringBuilder;"
    (hostSigToJvmDesc
      (HostSig [HTInt32, HTString] (HTObject "java/lang/StringBuilder")))
  expectRight ref "r-clr-sig" ([TInt32], TInt32)
    (hostSigToCil (HostSig [HTInt32] HTInt32))
  expectRight ref "r-js-snippet"
    (JsImportDecl "hsX" "Array.of($1)" JsUnsafe [JT_Int32] (JT_IO JT_JSVal))
    (hostImportToJs (jsStatic (HMKStaticMethod "of")
      (HostSig [HTInt32] HTJSVal)))
  expectLeftSub ref "r-nested-async-jvm" "not shippable"
    (hostTypeToJvmDesc (HTAsync (HTAsync HTInt32)))
  expectLeftSub ref "r-nested-async-clr" "not shippable"
    (hostTypeToCil (HTAsync (HTAsync HTInt32)))
  expectLeftSub ref "r-nested-async-js" "not shippable"
    (hostTypeToJs (HTAsync (HTAsync HTInt32)))
  expectLeftSub ref "r-void-param-jvm" "return position"
    (hostSigToJvmDesc (HostSig [HTVoid] HTVoid))
  expectLeftSub ref "r-void-param-clr" "return position"
    (hostSigToCil (HostSig [HTVoid] HTVoid))
  expectLeftSub ref "r-void-param-js" "parameter position"
    (hostImportToJs (jsStatic (HMKStaticMethod "m")
      (HostSig [HTVoid] HTInt32)))
  expectLeftSub ref "r-closed-jvm" "-fallow-java-ffi"
    (checkJvmHostImport polClosed jvmMath)
  expectLeftSub ref "r-closed-clr" "-fallow-clr-ffi"
    (checkClrHostImport polClosed clrAppend)
  expectLeftSub ref "r-closed-js" "-fallow-js-ffi"
    (checkJsHostImport polClosed
      (jsStatic (HMKStaticMethod "of") (HostSig [HTInt32] HTJSVal)))
  -- -- positive: valid lowering on all three targets --------------
  expectRight ref "p-jvm-static"
    ("java/lang/Math", "multiplyExact", "(II)I")
    (lowerJvmHostImport polJava jvmMath)
  expectRight ref "p-jvm-dot-owner"
    ("java/lang/StringBuilder", "append",
      "(Ljava/lang/String;)Ljava/lang/StringBuilder;")
    (lowerJvmHostImport polJavaGlob (HostImportDecl HostJvm HostUnsafe
      "java.lang.StringBuilder" (HMKStaticMethod "append")
      (HostSig [HTString] (HTObject "java/lang/StringBuilder"))
      "hsAppend" "T" 1))
  expectRight ref "p-jvm-ctor"
    ("java/lang/StringBuilder", "<init>", "()V")
    (lowerJvmHostImport polJava (HostImportDecl HostJvm HostUnsafe
      "java/lang/StringBuilder" HMKConstructor (HostSig [] HTVoid)
      "hsNew" "T" 1))
  expectRight ref "p-jvm-async"
    ("java/util/concurrent/CompletableFuture", "supplyAsync",
      "(Ljava/util/function/Supplier;)Ljava/util/concurrent/CompletableFuture;")
    (lowerJvmHostImport polJava (HostImportDecl HostJvm HostAsync
      "java/util/concurrent/CompletableFuture" (HMKStaticMethod "supplyAsync")
      (HostSig [HTObject "java/util/function/Supplier"]
        (HTAsync (HTObject "java/lang/Long")))
      "hsSupply" "T" 1))
  expectRight ref "p-jvm-handle" "Lghcjvm/hostffi/HsHandle;"
    (hostTypeToJvmDesc (HTHsHandle "cb"))
  expectRight ref "p-jvm-allowlist-glob"
    (jvmMath { hidOwner = "java/lang/StringBuilder" })
    (checkJvmHostImport polJavaGlob (jvmMath
      { hidOwner = "java/lang/StringBuilder" }))
  expectRight ref "p-clr-call"
    ( CilTypeRef (Just "System.Text") "System.Text" "StringBuilder"
    , "Append", [TString], TString )
    (lowerClrHostImport polClr clrAppend)
  expectRight ref "p-clr-task"
    (TGenericInst
      (TClass (CilTypeRef (Just "System.Runtime") "System.Threading.Tasks"
        "Task`1"))
      [TInt32])
    (hostTypeToCil (HTAsync HTInt32))
  expectRight ref "p-clr-task-void"
    (TClass (CilTypeRef (Just "System.Runtime") "System.Threading.Tasks"
      "Task"))
    (hostTypeToCil (HTAsync HTVoid))
  expectRight ref "p-clr-ctor"
    ( CilTypeRef (Just "System.Text") "System.Text" "StringBuilder"
    , ".ctor", [], TVoid )
    (lowerClrHostImport polClr (HostImportDecl HostClr HostUnsafe
      "[System.Text]System.Text.StringBuilder" HMKConstructor
      (HostSig [] HTVoid) "hsNew" "T" 1))
  expectRight ref "p-clr-handle"
    (TClass (CilTypeRef Nothing "GhcClr.HostFfi" "ClrHsHandle"))
    (hostTypeToCil (HTHsHandle "cb"))
  expectRight ref "p-js-static"
    (JsImportDecl "hsX" "Array.of($1)" JsUnsafe [JT_Int32] (JT_IO JT_JSVal))
    (lowerHostImportJs polJs (jsStatic (HMKStaticMethod "of")
      (HostSig [HTInt32] HTJSVal)))
  expectRight ref "p-js-virtual"
    (JsImportDecl "hsX" "$1.at($2)" JsUnsafe [JT_JSVal, JT_Int32]
      (JT_IO JT_JSVal))
    (lowerHostImportJs polJs (jsStatic (HMKVirtualMethod "at")
      (HostSig [HTInt32] HTJSVal)))
  expectRight ref "p-js-getfield"
    (JsImportDecl "hsX" "$1.length" JsUnsafe [JT_JSVal] (JT_IO JT_Int32))
    (lowerHostImportJs polJs
      (jsStatic (HMKGetField "length") (HostSig [] HTInt32)))
  expectRight ref "p-js-setfield"
    (JsImportDecl "hsX" "($1.closed = $2)" JsUnsafe [JT_JSVal, JT_Int32]
      (JT_IO JT_Int32))
    (lowerHostImportJs polJs
      (jsStatic (HMKSetField "closed") (HostSig [] HTInt32)))
  expectRight ref "p-js-async"
    (JsImportDecl "hsX" "Promise.resolve($1)" JsSafe [JT_Int32]
      (JT_IO JT_Int32))
    (lowerHostImportJs polJs (HostImportDecl HostJs HostAsync "Promise"
      (HMKStaticMethod "resolve") (HostSig [HTInt32] (HTAsync HTInt32))
      "hsX" "T" 1))
  expectRight ref "p-js-export-shell"
    (JsExportDecl "onClick" "hsClick" [JT_JSVal] (JT_IO JT_Unit))
    (hostExportShell
      (HostExportDecl HostJs "H" "onClick" "hsClick" "T" 1) [JT_JSVal] JT_Unit)
  expectRight ref "p-js-allowlist-glob"
    (JsImportDecl "hsLog" "console.log($1)" JsUnsafe [JT_JSVal]
      (JT_IO JT_Unit))
    (lowerHostImportJs (allowJsFfi ["console"] defaultHostFfiPolicy)
      (HostImportDecl HostJs HostUnsafe "console"
        (HMKStaticMethod "log") (HostSig [HTJSVal] HTVoid) "hsLog" "T" 1))
  -- -- negative: fail-closed refusals ------------------------------
  expectLeftSub ref "n-closed-export-jvm" "-fallow-java-ffi"
    (checkJvmHostExport polClosed
      (HostExportDecl HostJvm "C" "m" "hsM" "T" 1))
  expectLeftSub ref "n-closed-export-clr" "-fallow-clr-ffi"
    (checkClrHostExport polClosed
      (HostExportDecl HostClr "C" "m" "hsM" "T" 1))
  expectLeftSub ref "n-closed-export-js" "-fallow-js-ffi"
    (checkJsHostExport polClosed
      (HostExportDecl HostJs "H" "m" "hsM" "T" 1))
  expectLeftSub ref "n-wrong-target-jvm" "needs HostJvm"
    (checkJvmHostImport polJava
      (clrAppend { hidTarget = HostClr, hidHsName = "hsX" }))
  expectLeftSub ref "n-wrong-target-clr" "needs HostClr"
    (checkClrHostImport polClr (jvmMath { hidHsName = "hsY" }))
  expectLeftSub ref "n-wrong-target-js" "needs HostJs"
    (checkJsHostImport polJs jvmMath)
  expectLeftSub ref "n-rawclosure-jvm" "INV-HEAP-005"
    (lowerJvmHostImport polJava
      (jvmMath { hidSig = HostSig [HTRawClosureForbidden "X"] HTVoid }))
  expectLeftSub ref "n-rawclosure-clr" "INV-HEAP-005"
    (lowerClrHostImport polClr
      (clrAppend { hidSig = HostSig [HTRawClosureForbidden "X"] HTVoid }))
  expectLeftSub ref "n-rawclosure-js" "INV-HEAP-005"
    (lowerHostImportJs polJs (jsStatic (HMKStaticMethod "get")
      (HostSig [HTRawClosureForbidden "X"] HTVoid)))
  expectLeftSub ref "n-closure-owner-jvm" "INV-HEAP-005"
    (lowerJvmHostImport polJava
      (jvmMath { hidOwner = "ghcjvm/rts/Closure" }))
  expectLeftSub ref "n-closure-owner-clr" "INV-HEAP-005"
    (lowerClrHostImport polClr
      (clrAppend { hidOwner = "[System.Runtime]GhcClr.Rts.Closure" }))
  expectLeftSub ref "n-closure-owner-js" "INV-HEAP-005"
    (lowerHostImportJs polJs (HostImportDecl HostJs HostUnsafe
      "ghcjvm/rts/Closure" (HMKStaticMethod "of")
      (HostSig [HTInt32] HTJSVal) "hsX" "T" 1))
  expectLeftSub ref "n-allowlist-scope-jvm" "outside --java-allowlist"
    (lowerJvmHostImport polJavaGlob
      (HostImportDecl HostJvm HostUnsafe "java/util/ArrayList"
        (HMKStaticMethod "size") (HostSig [] HTInt32) "hsSize" "T" 1))
  expectLeftSub ref "n-allowlist-scope-clr" "outside --clr-allowlist"
    (lowerClrHostImport polClrScoped
      (HostImportDecl HostClr HostUnsafe "[System.Runtime]System.Object"
        (HMKStaticMethod "ToString") (HostSig [] HTString) "hsS" "T" 1))
  expectLeftSub ref "n-allowlist-scope-js" "outside --js-allowlist"
    (lowerHostImportJs polJsScoped
      (HostImportDecl HostJs HostUnsafe "console"
        (HMKStaticMethod "log") (HostSig [HTJSVal] HTVoid) "hsLog" "T" 1))
  expectLeftSub ref "n-jvm-bad-owner" "not a JVM internal class name"
    (checkJvmHostImport polJava (jvmMath { hidOwner = "a;b" }))
  expectLeftSub ref "n-jvm-empty-owner" "empty host class owner"
    (checkJvmHostImport polJava (jvmMath { hidOwner = "" }))
  expectLeftSub ref "n-jvm-empty-member" "empty host member"
    (checkJvmHostImport polJava
      (jvmMath { hidMember = HMKStaticMethod "" }))
  expectLeftSub ref "n-jvm-ctor-nonvoid" "must declare Void return"
    (checkJvmHostImport polJava (HostImportDecl HostJvm HostUnsafe
      "java/lang/StringBuilder" HMKConstructor
      (HostSig [] (HTObject "java/lang/StringBuilder")) "hsNew" "T" 1))
  expectLeftSub ref "n-jvm-getfield-void" "cannot load Void"
    (checkJvmHostImport polJava (HostImportDecl HostJvm HostUnsafe
      "java/lang/StringBuilder" (HMKGetField "len")
      (HostSig [] HTVoid) "hsLen" "T" 1))
  expectLeftSub ref "n-clr-noasm-owner" "must use '[Assembly]"
    (checkClrHostImport polClr (clrAppend { hidOwner = "System.String" }))
  expectLeftSub ref "n-clr-ctor-nonvoid" "must declare Void return"
    (checkClrHostImport polClr (HostImportDecl HostClr HostUnsafe
      "[System.Text]System.Text.StringBuilder" HMKConstructor
      (HostSig [] HTString) "hsNew" "T" 1))
  expectLeftSub ref "n-js-field-params" "no parameters"
    (hostImportToJs
      (jsStatic (HMKGetField "length") (HostSig [HTInt32] HTInt32)))
  expectLeftSub ref "n-js-setfield-void" "cannot store Void"
    (hostImportToJs
      (jsStatic (HMKSetField "closed") (HostSig [] HTVoid)))
  expectLeftSub ref "n-js-getfield-void" "cannot load Void"
    (hostImportToJs
      (jsStatic (HMKGetField "length") (HostSig [] HTVoid)))
  expectLeftSub ref "n-js-empty-owner" "empty host owner"
    (hostImportToJs (HostImportDecl HostJs HostUnsafe ""
      (HMKStaticMethod "of") (HostSig [HTInt32] HTJSVal) "hsX" "T" 1))
  expectLeftSub ref "n-js-empty-member" "empty host member"
    (hostImportToJs (jsStatic (HMKStaticMethod "")
      (HostSig [HTInt32] HTJSVal)))
  expectLeftSub ref "n-export-closure-method" "INV-HEAP-005"
    (checkJsHostExport polJs
      (HostExportDecl HostJs "H" "ghcjvm/rts/Closure.invoke" "hsM" "T" 1))
  fails <- readIORef ref
  putStrLn ("W188 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w188-host-ffi-probe: FAILURES" >> exitFailure
    else return ()
"""


class HostFfi3TargetTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w188-host-ffi-3target-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W188HostFfiProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        cls.probe_bin = tmp / "bin" / "w188-host-ffi-probe"
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *(["-optl-lcrypto"] if os.uname().sysname == "Linux" else []),
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact failing-first shapes ----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the 3-target probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every lowered shape must match."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w188 host-ffi probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W188 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W188 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    # -- positive: valid lowering on all three targets ---------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W188 {name} PASS", self.probe_output)

    def test_positive_exact_descriptor_spellings(self) -> None:
        """Spot-check the exact target spellings in PASS detail lines."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertIn("(II)I", self.probe_output)
        self.assertIn("Ljava/util/concurrent/CompletableFuture;",
                      self.probe_output)
        self.assertIn("Array.of($1)", self.probe_output)
        self.assertIn("Task`1", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W188 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
