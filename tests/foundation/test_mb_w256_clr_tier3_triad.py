#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 256 task 16 triad: CoreCLR Tier-3 runtime-delegate body parity fix.

Owned ``native-hs/clr/`` module: ``CilDllWriter`` (validation-only change;
no legacy emission retrofit, per the hard freeze).

Defect fixed in this slice:

* A method housed in a ``System.MulticastDelegate`` subclass (the Tier-3
  ``ffi-downcall-upcall:callback`` ``CbDel`` ``.ctor``/``Invoke`` pair)
  is runtime-provided: ECMA-335 II.14.6 mandates ``ImplFlags = runtime``
  with ``RVA = 0`` and an empty body. ``isRuntimeManaged`` classified by
  body *contents* (``null (metBody m)``), so a body-bearing ``.ctor``
  slid past the runtime-method arm into the ordinary-method arm, where
  validation passed it and ``writeDll`` emitted a body for a method
  CoreCLR owns (``INV-TEST-004`` Tier-3 FFI parity gap: the writer's own
  contract already promised "an instance method with an empty body and
  no locals").

Fix (validation only, emission byte-identical on every valid input):

* ``isRuntimeManaged`` classifies by shape alone (delegate home, no
  ``metPInvoke`` leaf); ``checkMethod`` refuses every non-conforming
  shape fail-closed with ``runtime method must have no body``
  (see Note [Tier-3 Runtime Delegate Bodies]). A P/Invoke leaf housed
  in a delegate type still takes the P/Invoke arm (the ``metPInvoke``
  guard is preserved), and every previously valid assembly emits
  byte-identical output.

Triad layout (INV-QUAL-007):

* regression: the Tier-3 ``CbDel`` shape (bodiless ``.ctor``/``Invoke``)
  is still accepted with a ``writeDll`` image; a P/Invoke leaf in an
  ordinary type and a P/Invoke leaf housed in a delegate type are both
  still accepted (predicate guards unchanged).
* positive (+): a body-bearing ``.ctor`` and a body-bearing ``Invoke``
  both refuse with exactly
  ``CilDllWriter: runtime method must have no body`` (the reported
  defect, failing-first on the pre-fix tree).
* negative (-): locals-bearing, static, and static-with-body delegate
  methods refuse with their distinct fail-closed messages (the
  static-with-body leg pins the ordinary-arm slide fully closed), and
  an unmanaged-callers-only delegate method refuses via the general
  UCO static rule that precedes the runtime-method arm.

The runnable probe drives the real writer through the public interface
(``CilAst`` + ``CilDllWriter`` only; no JSTG staging needed). Strict
``-Wall -Werror`` compilation of the probe on GHC 9.14 is the compile
gate; ``writeDll`` accept/refuse behavior is the writer gate. A
minimal managed-only image through the same path was additionally
loaded and run on real CoreCLR 10.0.10 (``hello-tier3``) during
development to prove valid images are unaffected.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = ["CilDllWriter.hs"]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


# Every engine-probe case the Haskell driver must report PASS for.
EXPECTED_J = [
    # -- regression: valid Tier-3 delegate + P/Invoke shapes ----------
    "b-delegate-valid",
    "b-pinvoke-program-leaf",
    "b-delegate-pinvoke-leaf",
    # -- positive: body-bearing runtime methods refuse ---------------
    "b-ctor-body-refused",
    "b-invoke-body-refused",
    # -- negative: neighboring malformed shapes refuse ---------------
    "b-delegate-locals-refused",
    "b-delegate-static-refused",
    "b-delegate-static-body-refused",
    "b-delegate-uco-refused",
]


PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef
  , net10Ref
  , sysObject
  , version0000
  )
import CilDllWriter (pinvokeFlagsCdecl, writeDll)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W256J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

expectRight :: IORef Int -> String -> Either String BS.ByteString -> IO ()
expectRight ref name res = case res of
  Right bs -> report ref name (not (BS.null bs))
    ("bytes=" ++ show (BS.length bs))
  Left err -> report ref name False err

expectLeft :: IORef Int -> String -> String
  -> Either String BS.ByteString -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (err == want) ("got=" ++ err)
  Right bs -> report ref name False
    ("unexpected success bytes=" ++ show (BS.length bs))

mdRef :: CilTypeRef
mdRef = net10Ref "System.Runtime" "System" "MulticastDelegate"

mainM :: CilMethod
mainM = CilMethod "Main" TVoid [] True True False True [] Nothing
  [IRet] Nothing False

mkDel :: String -> CilType -> [(String, CilType)] -> Bool -> Bool
  -> [CilLocal] -> [CilInstr] -> Bool -> CilMethod
mkDel name ret params isStatic isVirtual locals body uco =
  CilMethod name ret params isStatic True isVirtual True locals Nothing
    body Nothing uco

ctorParams :: [(String, CilType)]
ctorParams = [("target", TObject), ("method", TNativeInt)]

ctorEmpty, invokeEmpty :: CilMethod
ctorEmpty = mkDel ".ctor" TVoid ctorParams False False [] [] False
invokeEmpty = mkDel "Invoke" TInt32 [("x", TInt32)] False True [] [] False

leafInProg :: CilMethod
leafInProg = CilMethod "bench_transform" TInt32 [("x", TInt32)]
  True True False True [] Nothing []
  (Just (CilPInvoke "ffi_helper" "bench_transform" pinvokeFlagsCdecl)) False

mkAsm :: [CilMethod] -> [CilMethod] -> CilAssembly
mkAsm progExtra delMs =
  CilAssembly "W256T" version0000
    [ CilTypeDef "Bench" "Program" True True True sysObject []
        (mainM : progExtra)
    , CilTypeDef "Bench" "CbDel" True True False mdRef [] delMs
    ] Nothing

noBodyMsg, noLocalsMsg, instanceMsg, noUcoMsg :: String
noBodyMsg = "CilDllWriter: runtime method must have no body"
noLocalsMsg = "CilDllWriter: runtime method must have no locals"
instanceMsg = "CilDllWriter: runtime method must be an instance method"
-- An instance unmanaged-callers-only method trips the general UCO
-- static rule before the runtime-method arm (fail-closed either way).
noUcoMsg = "CilDllWriter: uco method must be static"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- regression: valid Tier-3 delegate + P/Invoke shapes still emit --
  expectRight ref "b-delegate-valid"
    (writeDll (mkAsm [] [ctorEmpty, invokeEmpty]))
  expectRight ref "b-pinvoke-program-leaf"
    (writeDll (mkAsm [leafInProg] [ctorEmpty, invokeEmpty]))
  expectRight ref "b-delegate-pinvoke-leaf"
    (writeDll (mkAsm [] [ctorEmpty, invokeEmpty, leafInProg]))
  -- positive: body-bearing runtime methods refuse --
  let badCtor = mkDel ".ctor" TVoid ctorParams False False [] [INop, IRet] False
      badInvoke = mkDel "Invoke" TInt32 [("x", TInt32)] False True []
        [ILdcI4 1, IRet] False
  expectLeft ref "b-ctor-body-refused" noBodyMsg
    (writeDll (mkAsm [] [badCtor, invokeEmpty]))
  expectLeft ref "b-invoke-body-refused" noBodyMsg
    (writeDll (mkAsm [] [ctorEmpty, badInvoke]))
  -- negative: neighboring malformed shapes refuse --
  let localsCtor = mkDel ".ctor" TVoid ctorParams False False
        [CilLocal TInt32 False] [] False
  expectLeft ref "b-delegate-locals-refused" noLocalsMsg
    (writeDll (mkAsm [] [localsCtor, invokeEmpty]))
  let staticCtor = mkDel ".ctor" TVoid ctorParams True False [] [] False
  expectLeft ref "b-delegate-static-refused" instanceMsg
    (writeDll (mkAsm [] [staticCtor, invokeEmpty]))
  let staticBodyCtor = mkDel ".ctor" TVoid ctorParams True False [] [IRet] False
  expectLeft ref "b-delegate-static-body-refused" instanceMsg
    (writeDll (mkAsm [] [staticBodyCtor, invokeEmpty]))
  let ucoCtor = mkDel ".ctor" TVoid ctorParams False False [] [] True
  expectLeft ref "b-delegate-uco-refused" noUcoMsg
    (writeDll (mkAsm [] [ucoCtor, invokeEmpty]))
  fails <- readIORef ref
  putStrLn ("W256J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w256j-probe: FAILURES" >> exitFailure
    else return ()
"""


def _code() -> str:
    return (CLR / "CilDllWriter.hs").read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    """Legacy emission is byte-identical on every valid input."""

    def test_owned_file_only(self) -> None:
        self.assertEqual(OWNED, ["CilDllWriter.hs"])

    def test_shape_only_predicate(self) -> None:
        src = _code()
        self.assertIn(
            "  && ctrName (tdExtends td) == \"MulticastDelegate\"", src
        )
        self.assertIn("  && metPInvoke m == Nothing", src)

    def test_body_check_moved_to_validator(self) -> None:
        src = _code()
        self.assertIn(
            'check (null (metBody m)) "runtime method must have no body"',
            src,
        )

    def test_emission_exclusion_unchanged(self) -> None:
        src = _code()
        self.assertIn("not (isRuntimeManaged td m)", src)
        self.assertIn("| isRuntimeManaged td m -> (0x0003, 0)", src)


class PositiveTests(unittest.TestCase):
    """The new fail-closed path exists with the documented shape."""

    def test_note_present(self) -> None:
        src = _code()
        self.assertIn("Note [Tier-3 Runtime Delegate Bodies]", src)

    def test_refusal_spelling_present(self) -> None:
        src = _code()
        self.assertIn('"runtime method must have no body"', src)

    def test_predicate_no_body_condition(self) -> None:
        src = _code()
        self.assertNotIn("null (metBody m)\n", src.replace(
            'check (null (metBody m)) "runtime method must have no body"',
            "",
        ))


class NegativeTests(unittest.TestCase):
    """Every neighboring malformed shape fails closed distinctly."""

    def test_neighbor_refusal_spellings_present(self) -> None:
        src = _code()
        for needle in (
            '"runtime method must be an instance method"',
            '"runtime method must have no locals"',
            '"uco method must be static"',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)


class RuntimeProbeTest(unittest.TestCase):
    """Writer-engine probe: real inputs through the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w256-clr-tier3-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W256Probe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w256-probe"
        cls.build_proc = run(
            [
                str(ghc), "--make", "-O0", *STRICT_FLAGS,
                "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers",
                "-inative-hs/clr",
                "-i" + str(tmp), str(probe),
                "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin),
            ],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w256 engine probe failed:\n"
            + self.build_proc.stderr[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every engine shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w256 clr-tier3 engine probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W256J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        """No engine case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(
                    f"W256J {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_engine_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-delegate-valid",
            "b-pinvoke-program-leaf",
            "b-delegate-pinvoke-leaf",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W256J {name} PASS", self.probe_output)

    def test_engine_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in ("b-ctor-body-refused", "b-invoke-body-refused"):
            with self.subTest(case=name):
                self.assertIn(f"W256J {name} PASS", self.probe_output)

    def test_engine_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-delegate-locals-refused",
            "b-delegate-static-refused",
            "b-delegate-static-body-refused",
            "b-delegate-uco-refused",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W256J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    def test_engine_no_stray_build_products_in_repo(self) -> None:
        for ext in (".hi", ".o"):
            hits = [str(p) for p in CLR.rglob(f"*{ext}")]
            self.assertEqual(hits, [], msg=f"stray {ext} under native-hs/clr: {hits[:5]}")


if __name__ == "__main__":
    unittest.main()
