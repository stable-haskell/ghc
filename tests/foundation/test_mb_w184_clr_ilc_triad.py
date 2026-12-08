#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w207` CLR ILC pipeline + AOT single-cap optimizer.

`native-hs/clr/ClrIlcPipeline.hs` (audited, no change needed: descriptor
inputs are sorted/deduplicated, response files render in fixed flag order,
`confineOutputPath` refuses absolute/`..`/remote paths) is pinned here for
deterministic `.NET NativeAOT` `ilc` `rd.xml` root-manifest generation
(sorted, canonical attributes/elements, byte-identical across input
permutations), fail-closed RID/target/manifest refusal (unknown RIDs, empty
or case-variant spellings, empty app names, hot/cold overlap, unconfined
response-file inputs), and tamper-evident `ilc` response files.

`native-hs/clr/ClrAotSingleCapOpt.hs` gains one fail-closed fix: the
machine-checked image verdict `verifySingleCapImage` admitted a
self-contradictory link line (`["-N1", "-N2"]`) on the strength of the
existential legacy gate (`clrIsFixedSingleCap`: any single `-N1` token),
even though its contract promises exactly one frozen capability. It now
routes link options through `checkLinkSingleCap` first, so missing `-N1`,
bare `-N`, `-N<k>` with `k /= 1`, and distinct-capability mixes fail
closed instead of verifying. The runtime digit fold is also tightened
from lazy `foldl` to strict `Data.List.foldl'`. No valid input changes
verdict: previously accepted shapes verify identically.

This triad pins:

* regression: byte-pinned `rd.xml` / B3 descriptor / `ilc` response /
  native-linker response goldens, the exact failing-first conflicting-link
  shape, the checked optimizer strip+guard, and the clean-image verdict,
  plus a strict `-Wall -Werror` build of both modules;
* positive (+): RID round-trips and OS/arch/suffix components, descriptor
  permutation invariance, XML escaping, B3 hot-wins/cold-only split and
  B3/B11/B3Text/`Checked` twin agreement, sorted/dedup cores, sorted
  response-file emission with verifier round-trip, bundle shapes,
  confinement admission, gate identity off-contract, strip+guard with
  idempotent guard injection, telemetry agreement, and valid capability
  spellings;
* negative (-): fail-closed refusal of unknown/empty/case-variant RIDs
  and targets, out-of-contract ILC flags, empty app names, hot/cold
  overlap, absolute/traversal/remote output paths, tampered response
  files (appended, truncated, RID-swapped, reordered), and conflicting
  single-cap constraints at link, run, verify, and checked-optimize time
  (including an `ITail`-nested barrier the top-level telemetry cannot
  see but the deep scan refuses).

Failing-first evidence: against the pre-fix sources the new
`r-verify-conflict` leg reports `FAIL` (the conflicting link line is
admitted as `Right`); after the fix all legs pass.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here, with `-outputdir` inside a
`tempfile.TemporaryDirectory()` so zero `.hi`/`.o` land in `native-hs/`.
"""
from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]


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
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: byte-pinned goldens + failing-first shapes ----
    "r-rdxml-golden",
    "r-ilc-rsp-golden",
    "r-b3-golden",
    "r-linker-win-golden",
    "r-verify-conflict",
    "r-checked-opt",
    "r-verify-ok",
    # -- positive: valid inputs accepted ---------------------------
    "p-rid-roundtrip",
    "p-rid-components",
    "p-rdxml-permutation",
    "p-rdxml-escape",
    "p-b3-hotwins",
    "p-b3-twins",
    "p-sort-twins",
    "p-ilc-rsp-sorted",
    "p-linker-sorted",
    "p-bundle-shape",
    "p-confine-ok",
    "p-gate-identity",
    "p-gate-strips",
    "p-telemetry",
    "p-runtime-ok",
    "p-consistency-ok",
    "p-linkcap-ok",
    "p-ilc-minimal",
    "p-asm-ok",
    # -- negative: fail-closed refusals -----------------------------
    "n-rid-unknown",
    "n-rid-empty",
    "n-rid-case",
    "n-target-unknown",
    "n-target-empty",
    "n-ilc-badrid",
    "n-ilc-duprid",
    "n-ilc-missingtrim",
    "n-b3-empty",
    "n-b3-overlap",
    "n-ilc-empty-app",
    "n-ilc-unconfined",
    "n-linker-unconfined",
    "n-confine-traversal",
    "n-verify-tamper",
    "n-verify-missing-link",
    "n-verify-non-aot",
    "n-verify-rt",
    "n-verify-noguard",
    "n-verify-deep",
    "n-checked-opt",
    "n-runtime-cap",
    "n-consistency",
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


def native_objects() -> set[str]:
    """Every `.hi`/`.o` currently under `native-hs/` (build must add none)."""
    found: set[str] = set()
    for ext in ("*.hi", "*.o"):
        for path in ROOT.glob("native-hs/**/" + ext):
            found.add(str(path))
    return found


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , hasVolatileDeep
  , sysObject
  , version0000
  )
import ClrAotSingleCapOpt
  ( checkLinkSingleCap
  , checkRuntimeSingleCap
  , checkSingleCapConsistency
  , countVolatileBarriers
  , foldSavingsB8
  , guardNamespace
  , guardTypeName
  , hasSingleCapGuard
  , optimizeCilForAotSingleCap
  , optimizeCilForAotSingleCapB8
  , optimizeCilForAotSingleCapChecked
  , singleCapSavings
  , stripAndCountB3
  , stripBodyB8
  , verifySingleCapImage
  )
import ClrIlcPipeline
  ( TargetRid (..)
  , allTargetRids
  , aotBundleFiles
  , confineIlcInputs
  , confineOutputPath
  , ilcResponseFile
  , ilcResponseFileB8
  , ilcResponseFileChecked
  , intersectSortedB11
  , intersectSortedB3
  , isConfinedPath
  , isWindowsRid
  , minusSortedB11
  , minusSortedB3
  , nativeLinkerRsp
  , nativeLinkerRspB8
  , nativeLinkerRspChecked
  , parseRid
  , parseRidB11
  , parseRidB3
  , ridArchName
  , ridExeExt
  , ridName
  , ridOsName
  , rootDescriptorXml
  , rootDescriptorXmlB11
  , rootDescriptorXmlB3
  , rootDescriptorXmlB3Checked
  , rootDescriptorXmlB3Text
  , sortedNubB3
  , sortedNubB8
  , validateAssemblyName
  , validateIlcCapFlags
  , validateTargetAssembly
  , verifyIlcResponseFile
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W207 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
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

expectBool :: IORef Int -> String -> Bool -> IO ()
expectBool ref name ok =
  report ref name ok (if ok then "holds" else "wanted True")

-- | Index of the first exactly-matching line, if present.
lineIndex :: String -> [String] -> Maybe Int
lineIndex want = go 0
  where
    go :: Int -> [String] -> Maybe Int
    go _ [] = Nothing
    go n (l : ls)
      | l == want = Just n
      | otherwise = go (n + 1) ls

-- | Swap the first two lines (response-file reorder tamper probe).
swap12 :: [String] -> [String]
swap12 (a : b : rest) = b : a : rest
swap12 xs = xs

mkMethod :: String -> [CilInstr] -> CilMethod
mkMethod name body =
  CilMethod name TInt32 [] True True False True [] Nothing body Nothing False

mkType :: String -> [CilMethod] -> CilTypeDef
mkType name ms = CilTypeDef "W207" name True False False sysObject [] ms

-- | One top-level @volatile.@ barrier before @ret@.
fixtureAsm :: CilAssembly
fixtureAsm =
  CilAssembly "w207aot" version0000 [mkType "K" [mkMethod "run" barrierBody]]
    Nothing
  where
    barrierBody :: [CilInstr]
    barrierBody = [IVolatile (ILdLoc 0), IRet]

-- | The checked-strip of the fixture: barrier gone, guard stamped.
strippedGuarded :: CilAssembly
strippedGuarded = optimizeCilForAotSingleCap True ["-N1"] fixtureAsm

-- | The checked-strip with no guard (guard check must fail on it).
strippedNoGuard :: CilAssembly
strippedNoGuard =
  strippedGuarded
    { caTypes = filter (not . isGuard) (caTypes strippedGuarded) }
  where
    isGuard :: CilTypeDef -> Bool
    isGuard t = tdNamespace t == guardNamespace && tdName t == guardTypeName

-- | A barrier nested inside @ITail@: invisible to the top-level
-- telemetry, visible to the deep scan.
deepAsm :: CilAssembly
deepAsm =
  CilAssembly "w207deep" version0000
    [mkType "K" [mkMethod "run" [ITail (IVolatile (ILdLoc 0)), IRet]]] Nothing

-- | The gate applied to the deep body: guard stamped, barrier survives.
guardedDeep :: CilAssembly
guardedDeep = optimizeCilForAotSingleCap True ["-N1"] deepAsm

-- | A @nop@ before the barrier: the Tier-8 fusion folds it away.
nopAsm :: CilAssembly
nopAsm =
  CilAssembly "w207nop" version0000
    [mkType "K" [mkMethod "run" [INop, IVolatile (ILdLoc 0), IRet]]] Nothing

nopBody :: [CilInstr]
nopBody = [INop, IVolatile (ILdLoc 0), IRet]

-- | How many guard descriptors an assembly carries (idempotence pin).
guardCount :: CilAssembly -> Int
guardCount asm =
  length [t | t <- caTypes asm, tdNamespace t == guardNamespace
    , tdName t == guardTypeName]

-- | Byte-pinned canonical `rd.xml` golden.
goldenRdXml :: String
goldenRdXml = unlines
  [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
  , "<!-- clr-unknown-net10-aot-ghc root descriptor for hello: trimmode=full, zero runtime reflection required. -->"
  , "<Directives>"
  , "  <Application>"
  , "    <Assembly Name=\"hello\" Dynamic=\"Required All\">"
  , "      <!-- Haskell entrypoints: trimming must not sever main. -->"
  , "      <Type Name=\"alpha\" Preserve=\"all\" />"
  , "      <Type Name=\"zeta\" Preserve=\"all\" />"
  , ""
  , "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->"
  , "      <Method Name=\"ffia\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />"
  , "      <Method Name=\"ffib\" Preserve=\"all\" UnmanagedCallersOnly=\"true\" />"
  , ""
  , "      <!-- GhcClr.Rts closure hierarchy (typed, reflection-free). -->"
  , "      <Type Name=\"GhcClr.Rts.C1\" Preserve=\"all\" />"
  , "      <Type Name=\"GhcClr.Rts.C2\" Preserve=\"all\" />"
  , ""
  , "    </Assembly>"
  , "  </Application>"
  , "</Directives>"
  ]

-- | Byte-pinned canonical `ilc` response-file golden.
goldenIlcRsp :: String
goldenIlcRsp = unlines
  [ "# clr-unknown-net10-aot-ghc ilc response file (deterministic)"
  , "-o:hello.linux-x64.out"
  , "--runtimeidentifier:linux-x64"
  , "--trimmode:full"
  , "--zeroinitall"
  , "--initonlyfields:strict"
  , "--rootdescriptor:hello.rd.xml"
  , "--native"
  , "-r:a.dll"
  , "-r:b.dll"
  , "--deterministic"
  , "--os:linux"
  , "--arch:x64"
  ]

-- | Byte-pinned canonical B3 cold-trimmed descriptor golden: the hot
-- closure stays @Preserve="all"@ even though it also appears cold,
-- while the cold-only closure is a bare code root.
goldenB3 :: String
goldenB3 = unlines
  [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
  , "<!-- clr-unknown-net10-aot-ghc B3 root descriptor for hello: trimmode=full, cold-trimmed. -->"
  , "<Directives>"
  , "  <Application>"
  , "    <Assembly Name=\"hello\" Dynamic=\"Required All\">"
  , "      <!-- Haskell entrypoints: trimming must not sever main. -->"
  , "      <Type Name=\"m\" Preserve=\"all\" />"
  , "      <!-- [UnmanagedCallersOnly] C FFI exports (native call targets). -->"
  , "      <!-- GhcClr.Rts closure hierarchy: hot (reflection-retained). -->"
  , "      <Type Name=\"GhcClr.Rts.Hot\" Preserve=\"all\" />"
  , "      <!-- GhcClr.Rts closure hierarchy: cold (code-only roots). -->"
  , "      <Type Name=\"GhcClr.Rts.Cold\" />"
  , "    </Assembly>"
  , "  </Application>"
  , "</Directives>"
  ]

-- | Byte-pinned Windows native-linker response golden (@link@ tool,
-- @.exe@ suffix, sorted objects).
goldenLinkWin :: String
goldenLinkWin = unlines
  [ "# clr-unknown-net10-aot-ghc native linker response file"
  , "# rid=win-x64"
  , "# tool=link"
  , "-out:hello.exe"
  , "a.obj"
  , "b.obj"
  ]

-- | True when the refusal carries the wanted slice.
isLeftSub :: String -> Either String a -> Bool
isLeftSub sub (Left err) = sub `isInfixOf` err
isLeftSub _ (Right _) = False

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: byte-pinned goldens + failing-first shapes ----
  expectBool ref "r-rdxml-golden"
    (rootDescriptorXml "hello" ["zeta", "alpha"] ["ffib", "ffia"] ["C2", "C1"]
      == goldenRdXml)
  expectBool ref "r-ilc-rsp-golden"
    (ilcResponseFile "hello" RidLinuxX64 ["b.dll", "a.dll"] == goldenIlcRsp)
  expectBool ref "r-b3-golden"
    (rootDescriptorXmlB3 "hello" ["m"] [] ["Hot"] ["Cold", "Hot"] == goldenB3)
  expectBool ref "r-linker-win-golden"
    (nativeLinkerRsp "hello" RidWinX64 ["b.obj", "a.obj"] == goldenLinkWin)
  expectLeftSub ref "r-verify-conflict" "conflicting"
    (verifySingleCapImage True ["-N1", "-N2"] [] strippedGuarded)
  case optimizeCilForAotSingleCapChecked True ["-N1"] fixtureAsm of
    Right asm'
      | hasSingleCapGuard asm' && countVolatileBarriers asm' == 0 ->
          report ref "r-checked-opt" True "stripped and guarded"
      | otherwise ->
          report ref "r-checked-opt" False "barrier survives or no guard"
    Left err -> report ref "r-checked-opt" False err
  expectRight ref "r-verify-ok" ()
    (verifySingleCapImage True ["-N1"] [] strippedGuarded)
  -- -- positive: valid inputs accepted ---------------------------
  expectBool ref "p-rid-roundtrip"
    (length allTargetRids == 6
      && and [parseRid (ridName r) == Just r | r <- allTargetRids]
      && and [parseRidB3 s == parseRid s && parseRidB11 s == parseRid s
        | s <- ["linux-x64", "bogus", ""]])
  expectBool ref "p-rid-components"
    (ridOsName RidLinuxX64 == "linux" && ridArchName RidLinuxX64 == "x64"
      && ridExeExt RidLinuxX64 == "" && not (isWindowsRid RidLinuxX64)
      && ridOsName RidWinX64 == "windows" && ridExeExt RidWinX64 == ".exe"
      && isWindowsRid RidWinX64 && isWindowsRid RidWinArm64
      && ridOsName RidOsxArm64 == "macos" && ridArchName RidOsxArm64 == "arm64"
      && ridArchName RidOsxX64 == "x64"
      && ridOsName RidLinuxArm64 == "linux")
  let es = ["zeta", "alpha"]
      fs = ["ffib", "ffia"]
      cs = ["C2", "C1"]
      base = rootDescriptorXml "hello" es fs cs
  expectBool ref "p-rdxml-permutation"
    (base == rootDescriptorXml "hello" (reverse es ++ es) (fs ++ reverse fs)
      (cs ++ cs)
      && sortedNubB8 (es ++ es) == ["alpha", "zeta"])
  let esc = rootDescriptorXml "a&b<c>d\"e'f" ["e<1"] [] []
  expectBool ref "p-rdxml-escape"
    ("a&amp;b&lt;c&gt;d&quot;e&apos;f" `isInfixOf` esc
      && "e&lt;1" `isInfixOf` esc)
  let b3out = rootDescriptorXmlB3 "hello" ["m"] [] ["Hot"] ["Hot", "Cold"]
      hotLines = [l | l <- lines b3out, "GhcClr.Rts.Hot" `isInfixOf` l]
      coldLines = [l | l <- lines b3out, "GhcClr.Rts.Cold" `isInfixOf` l]
  expectBool ref "p-b3-hotwins"
    (hotLines == ["      <Type Name=\"GhcClr.Rts.Hot\" Preserve=\"all\" />"]
      && coldLines == ["      <Type Name=\"GhcClr.Rts.Cold\" />"])
  expectBool ref "p-b3-twins"
    (rootDescriptorXmlB3 "hello" ["m"] [] ["Hot"] ["Cold", "Hot"]
      == rootDescriptorXmlB3Text "hello" ["m"] [] ["Hot"] ["Cold", "Hot"]
      && rootDescriptorXmlB3 "hello" ["m"] [] ["Hot"] ["Cold", "Hot"]
        == rootDescriptorXmlB11 "hello" ["m"] [] ["Hot"] ["Cold", "Hot"] ""
      && rootDescriptorXmlB3Checked "hello" ["m"] [] ["Hot"] ["Cold"]
        == Right (rootDescriptorXmlB3 "hello" ["m"] [] ["Hot"] ["Cold"]))
  expectBool ref "p-sort-twins"
    (sortedNubB3 ["b", "a", "b"] == sortedNubB8 ["b", "a", "b"]
      && sortedNubB8 ["b", "a", "b"] == ["a", "b"]
      && minusSortedB3 ["a", "b", "c"] ["b"]
        == minusSortedB11 ["a", "b", "c"] ["b"]
      && minusSortedB11 ["a", "b", "c"] ["b"] == ["a", "c"]
      && intersectSortedB3 ["a", "b"] ["b", "c"]
        == intersectSortedB11 ["a", "b"] ["b", "c"]
      && intersectSortedB11 ["a", "b"] ["b", "c"] == ["b"])
  case ilcResponseFileChecked "hello" RidOsxArm64 ["z.dll", "a.dll", "m.dll"] of
    Left err -> report ref "p-ilc-rsp-sorted" False ("setup: " ++ err)
    Right rsp ->
      let ls = lines rsp
          ordered =
            case (lineIndex "-r:a.dll" ls, lineIndex "-r:m.dll" ls
              , lineIndex "-r:z.dll" ls) of
              (Just a, Just m, Just z) -> a < m && m < z
              _ -> False
      in expectBool ref "p-ilc-rsp-sorted"
        (ordered
          && verifyIlcResponseFile rsp "hello" RidOsxArm64
            ["z.dll", "a.dll", "m.dll"] == Right ()
          && ilcResponseFile "hello" RidOsxArm64 ["z.dll", "a.dll", "m.dll"]
            == (ilcResponseFileB8 "hello" RidOsxArm64
              ["z.dll", "a.dll", "m.dll"] ""))
  case nativeLinkerRspChecked "hello" RidLinuxX64 ["b.o", "a.o"] of
    Left err -> report ref "p-linker-sorted" False ("setup: " ++ err)
    Right rsp ->
      let ls = lines rsp
          ordered = case (lineIndex "a.o" ls, lineIndex "b.o" ls) of
            (Just a, Just b) -> a < b
            _ -> False
      in expectBool ref "p-linker-sorted"
        (ordered
          && "# tool=clang" `elem` ls
          && "-out:hello" `elem` ls
          && nativeLinkerRsp "hello" RidLinuxX64 ["b.o", "a.o"]
            == (nativeLinkerRspB8 "hello" RidLinuxX64 ["b.o", "a.o"] ""))
  expectBool ref "p-bundle-shape"
    (aotBundleFiles "app" RidLinuxX64
      == ["app", "app.rd.xml", "app.ilc.rsp", "app.linux-x64.link.rsp"]
      && aotBundleFiles "app" RidWinX64
        == ["app.exe", "app.rd.xml", "app.ilc.rsp", "app.win-x64.link.rsp"])
  expectBool ref "p-confine-ok"
    (confineOutputPath "a/b.dll" == Right "a/b.dll"
      && isConfinedPath "a/b"
      && confineIlcInputs ["b.dll", "a.dll"] == Right ["a.dll", "b.dll"])
  let offAot = optimizeCilForAotSingleCap False ["-N1"] fixtureAsm
      offN1 = optimizeCilForAotSingleCap True [] fixtureAsm
  expectBool ref "p-gate-identity"
    (offAot == fixtureAsm && offN1 == fixtureAsm
      && countVolatileBarriers offAot == 1 && not (hasSingleCapGuard offAot))
  let on = optimizeCilForAotSingleCap True ["-N1"] fixtureAsm
      onB8 = optimizeCilForAotSingleCapB8 True ["-N1"] fixtureAsm
      twice = optimizeCilForAotSingleCap True ["-N1"] on
  expectBool ref "p-gate-strips"
    (countVolatileBarriers on == 0 && hasSingleCapGuard on
      && countVolatileBarriers onB8 == 0 && hasSingleCapGuard onB8
      && guardCount twice == 1 && guardCount on == 1)
  expectBool ref "p-telemetry"
    (singleCapSavings True ["-N1"] nopAsm == 1
      && singleCapSavings False ["-N1"] nopAsm == 0
      && singleCapSavings True [] nopAsm == 0
      && countVolatileBarriers nopAsm == 1
      && stripAndCountB3 nopBody == ([INop, ILdLoc 0, IRet], 1)
      && stripBodyB8 nopBody == [ILdLoc 0, IRet]
      && foldSavingsB8 (optimizeCilForAotSingleCap True ["-N1"] nopAsm)
        (optimizeCilForAotSingleCapB8 True ["-N1"] nopAsm) == 1)
  expectBool ref "p-runtime-ok"
    (checkRuntimeSingleCap [] == Right ()
      && checkRuntimeSingleCap ["-N1"] == Right ()
      && checkRuntimeSingleCap ["--foo", "-N01"] == Right ()
      && checkRuntimeSingleCap ["-N1", "-N1"] == Right ())
  expectBool ref "p-consistency-ok"
    (checkSingleCapConsistency True ["-N1"] [] == Right ()
      && checkSingleCapConsistency True ["-N1", "-N1"] ["-N1"] == Right ())
  expectRight ref "p-linkcap-ok" () (checkLinkSingleCap ["-N1"])
  expectRight ref "p-ilc-minimal" ["--trimmode:full"]
    (validateIlcCapFlags ["--trimmode:full"])
  expectRight ref "p-asm-ok" "my-app_2" (validateAssemblyName "my-app_2")
  -- -- negative: fail-closed refusals ------------------------------
  expectBool ref "n-rid-unknown"
    (parseRid "plan9-x64" == Nothing
      && parseRidB3 "plan9-x64" == Nothing
      && parseRidB11 "plan9-x64" == Nothing)
  expectBool ref "n-rid-empty"
    (parseRid "" == Nothing && parseRidB3 "" == Nothing)
  expectBool ref "n-rid-case"
    (parseRid "Linux-x64" == Nothing && parseRid "LINUX-X64" == Nothing)
  expectLeftSub ref "n-target-unknown" "unknown"
    (validateTargetAssembly "hello" "plan9-x64")
  expectLeftSub ref "n-target-empty" "unknown"
    (validateTargetAssembly "hello" "")
  expectLeftSub ref "n-ilc-badrid" "unknown"
    (validateIlcCapFlags
      ["--trimmode:full", "--runtimeidentifier:plan9-x64"])
  expectLeftSub ref "n-ilc-duprid" "conflicting"
    (validateIlcCapFlags
      ["--trimmode:full", "--runtimeidentifier:linux-x64"
      , "--runtimeidentifier:win-x64"])
  expectLeftSub ref "n-ilc-missingtrim" "without --trimmode:full"
    (validateIlcCapFlags ["--zeroinitall"])
  expectLeftSub ref "n-b3-empty" "empty"
    (rootDescriptorXmlB3Checked "" ["m"] [] ["Hot"] ["Cold"])
  expectLeftSub ref "n-b3-overlap" "overlap"
    (rootDescriptorXmlB3Checked "hello" ["m"] [] ["Hot"] ["Hot", "Cold"])
  expectLeftSub ref "n-ilc-empty-app" "empty"
    (ilcResponseFileChecked "" RidLinuxX64 [])
  expectBool ref "n-ilc-unconfined"
    (isLeftSub "unconfined"
      (ilcResponseFileChecked "app" RidLinuxX64 ["../evil.dll"])
      && isLeftSub "remote"
        (ilcResponseFileChecked "app" RidLinuxX64 ["https://h/x.dll"]))
  expectBool ref "n-linker-unconfined"
    (isLeftSub "unconfined"
      (nativeLinkerRspChecked "app" RidLinuxX64 ["/abs.o"])
      && isLeftSub "empty" (nativeLinkerRspChecked "" RidLinuxX64 ["a.o"]))
  expectBool ref "n-confine-traversal"
    (isLeftSub "unconfined" (confineOutputPath "/abs/x")
      && isLeftSub "unconfined" (confineOutputPath "a/../b")
      && isLeftSub "unconfined" (confineOutputPath "")
      && isLeftSub "unconfined" (confineOutputPath "C:\\w\\x")
      && isLeftSub "remote" (confineOutputPath "https://h/x")
      && not (isConfinedPath "a\\..\\b"))
  case ilcResponseFileChecked "hello" RidLinuxX64 ["b.dll", "a.dll"] of
    Left err -> report ref "n-verify-tamper" False ("setup: " ++ err)
    Right canon ->
      expectBool ref "n-verify-tamper"
        (isLeftSub "line"
          (verifyIlcResponseFile (canon ++ "\n# evil") "hello" RidLinuxX64
            ["a.dll"])
          && isLeftSub "line"
            (verifyIlcResponseFile canon "hello" RidLinuxArm64
              ["a.dll", "b.dll"])
          && isLeftSub "line"
            (verifyIlcResponseFile (take (length canon - 1) canon) "hello"
              RidLinuxX64 ["a.dll", "b.dll"])
          && isLeftSub "line"
            (verifyIlcResponseFile (unlines (swap12 (lines canon))) "hello"
              RidLinuxX64 ["a.dll", "b.dll"]))
  expectLeftSub ref "n-verify-missing-link" "not a frozen"
    (verifySingleCapImage True [] [] strippedGuarded)
  expectLeftSub ref "n-verify-non-aot" "not a frozen"
    (verifySingleCapImage False ["-N1"] [] strippedGuarded)
  expectLeftSub ref "n-verify-rt" "refusing -N2"
    (verifySingleCapImage True ["-N1"] ["-N2"] strippedGuarded)
  expectLeftSub ref "n-verify-noguard" "guard"
    (verifySingleCapImage True ["-N1"] [] strippedNoGuard)
  expectBool ref "n-verify-deep"
    (countVolatileBarriers guardedDeep == 0
      && hasVolatileDeep [ITail (IVolatile (ILdLoc 0))]
      && isLeftSub "volatile barrier survives"
        (verifySingleCapImage True ["-N1"] [] guardedDeep))
  expectBool ref "n-checked-opt"
    (isLeftSub "non-AOT"
      (optimizeCilForAotSingleCapChecked False ["-N1"] fixtureAsm)
      && isLeftSub "miss -N1"
        (optimizeCilForAotSingleCapChecked True [] fixtureAsm)
      && isLeftSub "conflicting"
        (optimizeCilForAotSingleCapChecked True ["-N1", "-N4"] fixtureAsm))
  expectBool ref "n-runtime-cap"
    (isLeftSub "refusing -N2" (checkRuntimeSingleCap ["-N2"])
      && isLeftSub "refusing -N" (checkRuntimeSingleCap ["-N"])
      && isLeftSub "refusing -N0" (checkRuntimeSingleCap ["-N0"]))
  expectBool ref "n-consistency"
    (isLeftSub "non-AOT" (checkSingleCapConsistency False ["-N1"] [])
      && isLeftSub "miss -N1" (checkSingleCapConsistency True [] []))
  fails <- readIORef ref
  putStrLn ("W207 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w207-clr-ilc-probe: FAILURES" >> exitFailure
    else return ()
"""


class MbW184ClrIlcTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(prefix="w184-clr-ilc-")
        tmp = Path(cls._tmp.name)
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W184ClrIlcProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        cls.before = native_objects()
        cls.probe_bin = tmp / "bin" / "w184-clr-ilc-probe"
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *optl_crypto(),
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
        cls.after = native_objects()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    # -- regression: byte-pinned goldens + failing-first shapes ------

    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w207 probe failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new pin must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w207 clr-ilc probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W207 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W207 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    # -- positive (+) ------------------------------------------------

    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W207 {name} PASS", self.probe_output)

    def test_positive_exact_refusal_spellings(self) -> None:
        """Spot-check the fail-closed diagnostics in PASS detail lines."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertIn("conflicting", self.probe_output)
        self.assertIn("SingleCapFrozen", self.probe_output)
        self.assertIn("--trimmode:full", self.probe_output)

    # -- negative (-) ------------------------------------------------

    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W207 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    # -- workspace hygiene -------------------------------------------

    def test_native_hs_object_free(self) -> None:
        """The strict build must add zero `.hi`/`.o` under `native-hs/`."""
        self.assertEqual(self.after, self.before)


def optl_crypto() -> list[str]:
    if sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


if __name__ == "__main__":
    unittest.main()
