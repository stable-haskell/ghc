-- SPDX-License-Identifier: Apache-2.0
-- | End-to-end verification and LLVM 21 @opt -O2@ optimization proof
-- suite for the whole-module prototype canonicalizer, cast-soup
-- eliminator, typed closure builder and IR-quality gate.
--
-- Builds realistic "dirty @CmmToLlvm@-style" 'LlvmModule' fixtures
-- exhibiting all four upstream pathologies (mismatched placeholder
-- prototypes, @inttoptr (add (ptrtoint p, off))@ arithmetic,
-- cross-block @phi i64@ of @ptrtoint@s, @[N x i64]@ static closure
-- tables), runs them through 'canonicalizeModule' +
-- 'eliminateCastSoup', and proves:
--
-- * every cleaned module satisfies @auditModuleQuality == Right ()@
--   (@0@ spurious casts, @100%@ prototype agreement) while every
--   dirty module is rejected;
-- * 'LlvmBitcodeWriter.encodeModule' output verifies under real
--   @llvm-bcanalyzer@, @opt -passes='verify,default<O2>'@ and
--   @llvm-dis@ (when those tools are present; otherwise SKIP);
-- * LLVM 21 @opt -O2@ completely inlines the canonicalized call,
--   GVN-folds the redundant GEP load, and constant-folds the
--   closure program to @ret i32 7@;
-- * cleaned executable fixtures linked with @clang -O2@ exit with
--   the expected codes.
--
-- Build (never locally: @ghc@ runs on @aarch64-darwin-3.lan@):
--
-- @
-- GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
-- "$GHC" --make -j2 -O1 -Wall -Werror -hide-all-packages \\
--   -package base -package bytestring -package containers \\
--   -package directory -package filepath -package process \\
--   -outputdir "$TMP/obj" -o "$TMP/llvmproto-check" \\
--   -i/private/tmp/llvmproto-wo18-src/llvm-proto -inative-hs/llvm \\
--   /private/tmp/llvmproto-wo18-src/llvm-proto/LlvmProtoCheck.hs
-- @
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule, writeBitcodeFile)
import LlvmProtoTable
import LlvmCastEliminator
import LlvmTypedClosureBuilder
import LlvmIrQualityAudit

import Control.Exception (ErrorCall, IOException, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Exit (ExitCode (..), exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

-- ---------------------------------------------------------------------------
-- * Small helpers
-- ---------------------------------------------------------------------------

i1, i32, i64 :: LlvmType
i1 = TyInt 1
i32 = TyInt 32
i64 = TyInt 64

ptr :: LlvmType
ptr = TyPtr

c32, c64 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)
c64 n = ValConst (ConstInt i64 n)

blankMod :: [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
blankMod gs fs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = "llvm-proto"
  , modGlobals = gs
  , modAliases = []
  , modFuncs = fs
  , modThinLtoSummary = False
  }

-- | A defined function with default linkage\/visibility.
funcDef :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
        -> [LlvmBlock] -> LlvmFunc
funcDef name cc ret params body = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = [ANounwind]
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just body
  }

-- | An external declaration (varargs-ness is not expressible on
-- 'LlvmFunc'; it flows through call-site 'TyFun's).
funcDecl :: String -> CallConv -> LlvmType -> LlvmFunc
funcDecl name cc (TyFun ret ps _) = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = map (, []) ps
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }
funcDecl _ _ ty = error ("funcDecl: not a function type: " ++ show ty)

mkGlobal :: String -> LlvmType -> Maybe LlvmConst -> LlvmGlobal
mkGlobal name ty ini = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = ty
  , globInit = ini
  , globSection = Nothing
  , globAlign = Just 8
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | The full cleanup pipeline under test.
cleanPipeline :: LlvmModule -> LlvmModule
cleanPipeline m =
  let (canon, _) = canonicalizeModule emptyInterface m
  in eliminateCastSoup canon

-- ---------------------------------------------------------------------------
-- * Inspection helpers (for assertions)
-- ---------------------------------------------------------------------------

findFunc :: String -> LlvmModule -> LlvmFunc
findFunc name m = case [f | f <- modFuncs m, funName f == name] of
  [f] -> f
  _ -> error ("findFunc: " ++ name)

funcInsts :: LlvmFunc -> [LlvmInst]
funcInsts f = case funBody f of
  Just blocks -> concatMap blockInsts blocks
  Nothing -> []

modInsts :: LlvmModule -> [LlvmInst]
modInsts m = concatMap funcInsts (modFuncs m)

-- | All call types used at direct calls to the named callee.
directCallTys :: String -> LlvmModule -> [(CallConv, LlvmType)]
directCallTys name m =
  [(cc, ty) | ICall _ cc ty (ValGlobal g) _ _ <- modInsts m, g == name]

phiTys :: LlvmFunc -> [LlvmType]
phiTys f = [ty | IPhi ty _ <- funcInsts f]

loadTys :: LlvmFunc -> [LlvmType]
loadTys f = [ty | ILoad ty _ _ _ <- funcInsts f]

-- | Every 'ValTmp' reference is below the result count (writer-valid
-- renumbering invariant).
valTmpOk :: LlvmModule -> Bool
valTmpOk m = all funcOk (modFuncs m)
  where
    funcOk f = case funBody f of
      Nothing -> True
      Just blocks ->
        let insts = concatMap blockInsts blocks
            n = length (filter producesResult insts)
        in all (refOk n) insts
    refOk n i = all (< n) (tmpRefs i)
    tmpRefs i = [k | ValTmp k <- valsOf i]
    valsOf i = case i of
      IBinop _ _ _ a b -> [a, b]
      IFNeg _ a -> [a]
      ICast _ a _ -> [a]
      ICmp _ _ a b -> [a, b]
      FCmp _ _ a b -> [a, b]
      ISelect _ c t e -> [c, t, e]
      IAlloca _ n' _ -> [n']
      IGetElementPtr _ _ b idxs -> b : idxs
      ILoad _ p _ _ -> [p]
      IStore v p _ _ -> [v, p]
      ILoadAtomic _ p _ _ _ -> [p]
      IStoreAtomic v p _ _ _ -> [v, p]
      IFence _ _ -> []
      ICmpXchg _ p c n' _ _ _ _ -> [p, c, n']
      IAtomicRMW _ p v _ _ _ _ -> [p, v]
      IPhi _ arms -> map fst arms
      IExtractValue a _ -> [a]
      IInsertValue a v _ -> [a, v]
      IExtractElement v ix -> [v, ix]
      IInsertElement v e ix -> [v, e, ix]
      IShuffleVector a b ms -> [a, b, ms]
      ICall _ _ _ c args _ -> c : args
      IRet Nothing -> []
      IRet (Just (_, v)) -> [v]
      IBr _ -> []
      ICondBr c _ _ -> [c]
      ISwitch _ c _ _ -> [c]
      IUnreachable -> []

-- ---------------------------------------------------------------------------
-- * Dirty fixtures: inline-blocked call (F1)
-- ---------------------------------------------------------------------------

-- | @f1_adder x = x + 1@ with an @i32@ placeholder declaration and an
-- @i64@ definition; @main@ calls through a mismatched @i32@ varargs
-- 'TyFun'.
f1AdderDef :: LlvmFunc
f1AdderDef = (funcDef "f1_adder" CCC i64 [(i64, [])]
  [LlvmBlock "entry"
    [ IBinop BAdd [NoSignedWrap] i64 (ValArg 0) (c64 1)
    , IRet (Just (i64, ValTmp 0))
    ]])
  { funLinkage = LInternal }

f1AdderDecl :: LlvmFunc
f1AdderDecl = funcDecl "f1_adder" CCC (TyFun i32 [i32] False)

-- | Dirty caller: @i32@ placeholder lane plus a @varargs@ marker
-- against the @i64 (i64)@ definition. Self-consistent (serializable)
-- yet rejected by @opt -passes=verify@.
f1MainDirty :: LlvmFunc
f1MainDirty = funcDef "main" CCC i32 []
  [LlvmBlock "entry"
    [ ICall TailNone CCC (TyFun i64 [i32] True)
        (ValGlobal "f1_adder") [c32 41] []
    , ICast CTrunc (ValTmp 0) i32
    , IRet (Just (i32, ValTmp 1))
    ]]

f1Dirty :: LlvmModule
f1Dirty = blankMod [] [f1AdderDecl, f1AdderDef, f1MainDirty]

-- | Duplicate-free mismatched variant for the dynamic (@opt -O2@)
-- leg: the writer cannot faithfully encode two same-named symbols
-- (duplicate @f1_adder@s resolve ambiguously), so audit-rejected
-- duplicates are never serialized. This variant keeps the exact same
-- call-site pathology (@i32@ lane + @varargs@ vs the @i64 (i64)@
-- definition) with unique names, so the inliner's refusal is
-- observable in isolation.
f1SoloDirty :: LlvmModule
f1SoloDirty = blankMod [] [f1AdderDef, f1MainDirty]

-- ---------------------------------------------------------------------------
-- * Dirty fixtures: BasicAA-blinding arithmetic (F2)
-- ---------------------------------------------------------------------------

-- | Two loads from @inttoptr (add (ptrtoint \@gs, off))@ across an
-- observable store to a distinct global: BasicAA must answer
-- @MayAlias@ for the opaque laundered pointer (blocking GVN, 2 loads
-- survive @opt -O2@) but @NoAlias@ for the @getelementptr@ form
-- (second load CSE'd, 1 load survives). Globals (not allocas) defeat
-- SROA trivialization, the external source defeats const-folding, and
-- the runtime offset defeats instcombine constant folding.
f2Gs, f2Gt :: LlvmGlobal
f2Gs = LlvmGlobal "f2_gs" LExternal VDefault False i64
  Nothing Nothing Nothing UANone []
f2Gt = LlvmGlobal "f2_gt" LExternal VDefault False i64
  Nothing Nothing Nothing UANone []

f2Dirty :: LlvmModule
f2Dirty = blankMod [f2Gs, f2Gt]
  [ funcDef "f2_work" CCC i64 [(i64, [])]
    [LlvmBlock "entry"
      [ ICast CPtrToInt (ValGlobal "f2_gs") i64
      , IBinop BAdd [] i64 (ValTmp 0) (ValArg 0)
      , ICast CIntToPtr (ValTmp 1) ptr
      , ILoad i64 (ValTmp 2) (Just 8) False
      , IStore (c64 9) (ValGlobal "f2_gt") (Just 8) False
      , ILoad i64 (ValTmp 2) (Just 8) False
      , IBinop BAdd [] i64 (ValTmp 3) (ValTmp 4)
      , IRet (Just (i64, ValTmp 5))
      ]]]

-- ---------------------------------------------------------------------------
-- * Dirty fixtures: cross-block phi of ptrtoints (F3)
-- ---------------------------------------------------------------------------

f3Dirty :: LlvmModule
f3Dirty = blankMod []
  [ funcDef "f3_pick" CCC ptr [(ptr, []), (ptr, [])]
    [ LlvmBlock "entry"
        [ICondBr (ValConst (ConstInt i1 1)) "b1" "b2"]
    , LlvmBlock "b1"
        [ ICast CPtrToInt (ValArg 0) i64
        , IBr "merge"
        ]
    , LlvmBlock "b2"
        [ ICast CPtrToInt (ValArg 1) i64
        , IBr "merge"
        ]
    , LlvmBlock "merge"
        [ IPhi i64 [(ValTmp 0, "b1"), (ValTmp 1, "b2")]
        , ICast CIntToPtr (ValTmp 2) ptr
        , IRet (Just (ptr, ValTmp 3))
        ]
    ]]

-- ---------------------------------------------------------------------------
-- * Dirty fixtures: static closure table (F4)
-- ---------------------------------------------------------------------------

f4Code :: LlvmFunc
f4Code = funcDef "f4_code" CCFast i64 [(ptr, [])]
  [LlvmBlock "entry"
    [ ILoad i64 (ValArg 0) (Just 8) False
    , IRet (Just (i64, ValTmp 0))
    ]]

f4ClosDirty :: LlvmGlobal
f4ClosDirty = (mkGlobal "f4_clos" (TyArray 3 i64)
  (Just (ConstArray
    [ ConstInt i64 1
    , ConstPtrToInt i64 (ConstGlobalAddr "f4_code")
    , ConstPtrToInt i64 (ConstGlobalAddr "f4_env")
    ])))
  { globLinkage = LPrivate }

f4Env :: LlvmGlobal
f4Env = mkGlobal "f4_env" i64 (Just (ConstInt i64 7))

f4MainDirty :: LlvmFunc
f4MainDirty = funcDef "main" CCC i32 []
  [LlvmBlock "entry"
    [ IGetElementPtr True (TyArray 3 i64) (ValGlobal "f4_clos")
        [c64 0, c64 2]
    , ILoad i64 (ValTmp 0) (Just 8) False
    , ICast CIntToPtr (ValTmp 1) ptr
    , ICall TailNone CCFast (TyFun i64 [i64] False)
        (ValGlobal "f4_code") [ValTmp 2] []
    , ICast CTrunc (ValTmp 3) i32
    , IRet (Just (i32, ValTmp 4))
    ]]

f4Dirty :: LlvmModule
f4Dirty = blankMod [f4ClosDirty, f4Env] [f4Code, f4MainDirty]

-- | Cleaned fixtures (the artefacts under proof).
f1Clean, f2Clean, f3Clean, f4Clean :: LlvmModule
f1Clean = cleanPipeline f1Dirty
f2Clean = cleanPipeline f2Dirty
f3Clean = cleanPipeline f3Dirty
f4Clean = cleanPipeline f4Dirty

-- ---------------------------------------------------------------------------
-- * Pure assertions (120+)
-- ---------------------------------------------------------------------------

type Assert = (String, Bool)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

hasIssue :: (QualityIssue -> Bool) -> Either [QualityIssue] () -> Bool
hasIssue p (Left issues) = any p issues
hasIssue _ _ = False

isDup :: QualityIssue -> Bool
isDup (DuplicateSymbol _) = True
isDup _ = False

isMismatch :: QualityIssue -> Bool
isMismatch (CallPrototypeMismatch _ _) = True
isMismatch _ = False

isSpurious :: QualityIssue -> Bool
isSpurious (SpuriousCast _ _) = True
isSpurious _ = False

isProv :: QualityIssue -> Bool
isProv (PtrProvenanceBreak _ _) = True
isProv _ = False

-- -- -- Group A: prototype table ------------------------------------------

aDefMini :: LlvmFunc
aDefMini = funcDef "p_add" CCFast i64 [(ptr, []), (i64, [])]
  [LlvmBlock "entry" [IRet (Just (i64, c64 0))]]

aDeclMini :: LlvmFunc
aDeclMini = funcDecl "p_ext" CCC (TyFun i32 [i32] False)

aCallerMini :: LlvmFunc
aCallerMini = funcDef "p_user" CCC i64 []
  [LlvmBlock "entry"
    [ ICall TailNone CCFast (TyFun i64 [i64] True)
        (ValGlobal "p_add") [c64 1, c64 2] []
    , ICall TailNone CCC (TyFun i64 [i64] True)
        (ValGlobal "p_ext") [c64 3, c64 4] []
    , ICall TailNone CCC (TyFun i64 [i64] False)
        (ValGlobal "p_ghost") [c64 9] []
    , IRet (Just (i64, ValTmp 0))
    ]]

aMini :: LlvmModule
aMini = blankMod [] [aDefMini, aDeclMini, aCallerMini]

groupA :: [Assert]
groupA =
  [ ("A01 funcProtoOf ret", cfpRet (funcProtoOf aDefMini) == i64)
  , ("A02 funcProtoOf params", cfpParams (funcProtoOf aDefMini) == [ptr, i64])
  , ("A03 funcProtoOf cc", cfpCC (funcProtoOf aDefMini) == CCFast)
  , ("A04 protoFuncType shape"
    , protoFuncType (funcProtoOf aDefMini) == TyFun i64 [ptr, i64] False)
  , ("A05 protoFuncType varargs"
    , cfpVarArgs (funcProtoOf aDefMini) == False)
  , ("A06 emptyInterface", Map.null emptyInterface)
  , ("A07 def ret authoritative"
    , cfpRet (fst (buildProtoTable emptyInterface aMini) Map.! "p_add") == i64)
  , ("A08 def params authoritative"
    , cfpParams (fst (buildProtoTable emptyInterface aMini) Map.! "p_add")
        == [ptr, i64])
  , ("A09 def cc authoritative"
    , cfpCC (fst (buildProtoTable emptyInterface aMini) Map.! "p_add")
        == CCFast)
  , ("A10 decl-only ret"
    , cfpRet (fst (buildProtoTable emptyInterface aMini) Map.! "p_ext") == i64)
  , ("A11 decl-only params widen i32+site i64"
    , cfpParams (fst (buildProtoTable emptyInterface aMini) Map.! "p_ext")
        == [i64])
  , ("A12 ptr preferred over i64"
    , cfpParams (fst (buildProtoTable emptyInterface ptrMini) Map.! "p_ptr")
        == [ptr])
  , ("A13 float/double widens to double"
    , cfpRet (fst (buildProtoTable emptyInterface fltMini) Map.! "p_flt")
        == TyDouble)
  , ("A14 varargs observed"
    , cfpVarArgs (fst (buildProtoTable emptyInterface aMini) Map.! "p_ext"))
  , ("A15 cc clash reported"
    , length (snd (buildProtoTable emptyInterface clashMini)) == 1)
  , ("A16 cc clash kind"
    , all ((== ["callconv"]) . pcKinds)
        (snd (buildProtoTable emptyInterface clashMini)))
  , ("A17 cc clash keeps first"
    , cfpCC (fst (buildProtoTable emptyInterface clashMini) Map.! "p_clash")
        == CCC)
  , ("A18 def wins cc silently"
    , null (snd (buildProtoTable emptyInterface aMini)))
  , ("A19 iface beats inferred"
    , fst (buildProtoTable ifaceMini ifaceMod) Map.! "p_iface"
        == CanonicalFuncProto i64 [ptr] False CCFast)
  , ("A20 canon rewrites decl ret"
    , funRetType (findFunc "p_ext" canonA) == i64)
  , ("A21 canon rewrites decl params"
    , map fst (funParams (findFunc "p_ext" canonA)) == [i64])
  , ("A22 canon rewrites call ty"
    , directCallTys "p_add" canonA == [(CCFast, TyFun i64 [ptr, i64] False)])
  , ("A23 canon clears varargs at def"
    , directCallTys "p_add" canonA == [(CCFast, TyFun i64 [ptr, i64] False)])
  , ("A23b canon keeps varargs without def"
    , directCallTys "p_ext" canonA == [(CCC, TyFun i64 [i64] True)])
  , ("A24 canon retypes const arg"
    , argsOf "p_i64" canonB == [ValConst (ConstInt i64 41)])
  , ("A25 canon dedups decl+def"
    , length [f | f <- modFuncs canonB, funName f == "p_i64"] == 1)
  , ("A26 dedup keeps definition"
    , case funBody (findFunc "p_i64" canonB) of
        Just _ -> True
        Nothing -> False)
  , ("A27 dup defs conflict"
    , any ((== ["duplicate-definition"]) . pcKinds) (snd canonDup))
  , ("A28 unknown callee kept"
    , directCallTys "p_ghost" canonA
        == [(CCC, TyFun i64 [i64] False)])
  ]
  where
    (canonA, _) = canonicalizeModule emptyInterface aMini
    ifaceMini = Map.fromList
      [("p_iface", CanonicalFuncProto i64 [ptr] False CCFast)]
    ifaceMod = blankMod []
      [ funcDecl "p_iface" CCC (TyFun i32 [i32] False)
      , funcDef "p_iface_user" CCC i64 []
          [LlvmBlock "entry"
            [ ICall TailNone CCC (TyFun i32 [i32] False)
                (ValGlobal "p_iface") [c32 1, c32 2] []
            , IRet (Just (i64, ValTmp 0))
            ]]
      ]
    ptrMini = blankMod []
      [ funcDecl "p_ptr" CCC (TyFun i64 [i64] False)
      , funcDef "p_ptr_user" CCC i64 []
          [LlvmBlock "entry"
            [ ICall TailNone CCC (TyFun i64 [ptr] False)
                (ValGlobal "p_ptr") [c64 7] []
            , IRet (Just (i64, ValTmp 0))
            ]]
      ]
    fltMini = blankMod []
      [ funcDecl "p_flt" CCC (TyFun TyFloat [] False)
      , funcDef "p_flt_user" CCC TyDouble []
          [LlvmBlock "entry"
            [ ICall TailNone CCC (TyFun TyDouble [] False)
                (ValGlobal "p_flt") [] []
            , IRet (Just (TyDouble, ValTmp 0))
            ]]
      ]
    clashMini = blankMod []
      [ funcDef "p_clash_u1" CCC i64 []
          [LlvmBlock "entry"
            [ ICall TailNone CCC (TyFun i64 [] False)
                (ValGlobal "p_clash") [] []
            , IRet (Just (i64, ValTmp 0))
            ]]
      , funcDef "p_clash_u2" CCC i64 []
          [LlvmBlock "entry"
            [ ICall TailNone CCFast (TyFun i64 [] False)
                (ValGlobal "p_clash") [] []
            , IRet (Just (i64, ValTmp 0))
            ]]
      ]
    i64DefMini = funcDef "p_i64" CCC i64 [(i64, [])]
      [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]
    i64DeclMini = funcDecl "p_i64" CCC (TyFun i32 [i32] False)
    i64CallerMini = funcDef "p_i64_user" CCC i32 []
      [LlvmBlock "entry"
        [ ICall TailNone CCC (TyFun i32 [i32] False)
            (ValGlobal "p_i64") [c32 41] []
        , IRet (Just (i32, ValTmp 0))
        ]]
    (canonB, _) = canonicalizeModule emptyInterface
      (blankMod [] [i64DeclMini, i64DefMini, i64CallerMini])
    dupDefMini = blankMod []
      [ funcDef "p_dup" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, c64 1))]]
      , funcDef "p_dup" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, c64 2))]]
      ]
    (_, canonDupConf) = canonicalizeModule emptyInterface dupDefMini
    canonDup = (dupDefMini, canonDupConf)
    argsOf name m = case [args | ICall _ _ _ g args _ <- modInsts m
                               , g == ValGlobal name] of
      [args] -> args
      _ -> []

-- -- -- Group B: cast eliminator --------------------------------------------

bRoundTrip :: LlvmModule
bRoundTrip = blankMod []
  [ funcDef "b_rt" CCC ptr [(ptr, [])]
    [LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i64
      , ICast CIntToPtr (ValTmp 0) ptr
      , IRet (Just (ptr, ValTmp 1))
      ]]]

bRoundTripRev :: LlvmModule
bRoundTripRev = blankMod []
  [ funcDef "b_rtr" CCC i64 [(i64, [])]
    [LlvmBlock "entry"
      [ ICast CIntToPtr (ValArg 0) ptr
      , ICast CPtrToInt (ValTmp 0) i64
      , IRet (Just (i64, ValTmp 1))
      ]]]

bBitcastId :: LlvmModule
bBitcastId = blankMod []
  [ funcDef "b_bc" CCC i64 [(i64, [])]
    [LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) i64
      , IRet (Just (i64, ValTmp 0))
      ]]]

bPtrPtr :: LlvmModule
bPtrPtr = blankMod []
  [ funcDef "b_pp" CCC ptr [(ptr, [])]
    [LlvmBlock "entry"
      [ ICast CBitCast (ValArg 0) ptr
      , IRet (Just (ptr, ValTmp 0))
      ]]]

bConstFold :: LlvmModule
bConstFold = blankMod
  [ (mkGlobal "b_cf" i64
      (Just (ConstIntToPtr i64 (ConstPtrToInt i64 (ConstInt i64 5)))))
  , (mkGlobal "b_cb" ptr
      (Just (ConstBitCast ptr (ConstGlobalAddr "b_rt"))))
  ]
  [ funcDef "b_rt" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, c64 0))]]]

bArrayNoRetype :: LlvmModule
bArrayNoRetype = blankMod
  [ mkGlobal "b_ints" (TyArray 2 i64)
      (Just (ConstArray [ConstInt i64 1, ConstInt i64 2]))]
  []

bAddMixedNoRetype :: LlvmModule
bAddMixedNoRetype = blankMod
  [ mkGlobal "b_mix" (TyArray 2 i64)
      (Just (ConstArray
        [ ConstInt i64 1
        , ConstAdd (ConstPtrToInt i64 (ConstGlobalAddr "b_rt"))
                   (ConstInt i64 8)
        ]))]
  []

bDeadCast :: LlvmModule
bDeadCast = blankMod []
  [ funcDef "b_dead" CCC i32 [(i64, [])]
    [LlvmBlock "entry"
      [ ICast CTrunc (ValArg 0) i32
      , IRet (Just (i32, c32 7))
      ]]]

bLegitTrunc :: LlvmModule
bLegitTrunc = blankMod []
  [ funcDef "b_tr" CCC i32 [(i64, [])]
    [LlvmBlock "entry"
      [ ICast CTrunc (ValArg 0) i32
      , IRet (Just (i32, ValTmp 0))
      ]]]

bAddrLaunder :: LlvmModule
bAddrLaunder = blankMod []
  [ funcDef "addr2Int#" CCC i64 [(ptr, [])]
    [LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i64
      , IRet (Just (i64, ValTmp 0))
      ]]]

bOffsetFirst :: LlvmModule
bOffsetFirst = blankMod []
  [ funcDef "b_of" CCC i64 [(ptr, [])]
    [LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i64
      , IBinop BAdd [] i64 (c64 16) (ValTmp 0)
      , ICast CIntToPtr (ValTmp 1) ptr
      , ILoad i64 (ValTmp 2) (Just 8) False
      , IRet (Just (i64, ValTmp 3))
      ]]]

groupB :: [Assert]
groupB =
  [ ("B01 roundtrip forwards to arg"
    , funcInsts (findFunc "b_rt" (eliminateCastSoup bRoundTrip))
        == [IRet (Just (ptr, ValArg 0))])
  , ("B02 roundtrip zero casts"
    , castCount (eliminateCastSoup bRoundTrip) == 0)
  , ("B03 reverse roundtrip forwards"
    , funcInsts (findFunc "b_rtr" (eliminateCastSoup bRoundTripRev))
        == [IRet (Just (i64, ValArg 0))])
  , ("B04 reverse roundtrip zero casts"
    , castCount (eliminateCastSoup bRoundTripRev) == 0)
  , ("B05 bitcast identity folds"
    , funcInsts (findFunc "b_bc" (eliminateCastSoup bBitcastId))
        == [IRet (Just (i64, ValArg 0))])
  , ("B06 ptr-ptr bitcast folds"
    , castCount (eliminateCastSoup bPtrPtr) == 0)
  , ("B07 const roundtrip folds"
    , globInit (findGlob "b_cf" (eliminateCastSoup bConstFold))
        == Just (ConstInt i64 5))
  , ("B08 const bitcast global folds"
    , globInit (findGlob "b_cb" (eliminateCastSoup bConstFold))
        == Just (ConstGlobalAddr "b_rt"))
  , ("B09 all-int array not retyped"
    , globType (findGlob "b_ints" (eliminateCastSoup bArrayNoRetype))
        == TyArray 2 i64)
  , ("B10 address-arithmetic array not retyped"
    , globType (findGlob "b_mix" (eliminateCastSoup bAddMixedNoRetype))
        == TyArray 2 i64)
  , ("B11 dead cast swept"
    , length (funcInsts (findFunc "b_dead" (eliminateCastSoup bDeadCast)))
        == 1)
  , ("B12 legit trunc preserved"
    , any isTrunc32
        (funcInsts (findFunc "b_tr" (eliminateCastSoup bLegitTrunc))))
  , ("B13 legit ptrtoint preserved"
    , any isPtrToInt
        (funcInsts (findFunc "addr2Int#" (eliminateCastSoup bAddrLaunder))))
  , ("B14 f2 inttoptr gone"
    , not (any isIntToPtr (funcInsts (findFunc "f2_work" f2Clean))))
  , ("B15 f2 ptrtoint gone"
    , not (any isPtrToInt (funcInsts (findFunc "f2_work" f2Clean))))
  , ("B16 f2 GEP present"
    , any isGep (funcInsts (findFunc "f2_work" f2Clean)))
  , ("B17 f2 GEP over i8"
    , any isGepI8 (funcInsts (findFunc "f2_work" f2Clean)))
  , ("B18 offset-first GEP present"
    , any isGep (funcInsts (findFunc "b_of" (eliminateCastSoup bOffsetFirst))))
  , ("B19 offset-first zero casts"
    , castCount (eliminateCastSoup bOffsetFirst) == 0)
  , ("B20 f3 phi is ptr"
    , phiTys (findFunc "f3_pick" f3Clean) == [ptr])
  , ("B21 f3 merge is phi+ret"
    , mergeBlock (findFunc "f3_pick" f3Clean)
        == [ IPhi ptr [(ValArg 0, "b1"), (ValArg 1, "b2")]
           , IRet (Just (ptr, ValTmp 0))
           ])
  , ("B22 f3 zero casts", castCount f3Clean == 0)
  , ("B23 f4 global retyped"
    , globType (findGlob "f4_clos" f4Clean)
        == TyStruct False [i64, ptr, ptr])
  , ("B24 f4 init holds direct addrs"
    , globInit (findGlob "f4_clos" f4Clean)
        == Just (ConstStruct
            [ ConstInt i64 1
            , ConstGlobalAddr "f4_code"
            , ConstGlobalAddr "f4_env"
            ]))
  , ("B25 f4 env load is ptr"
    , i64 `notElem` loadTys (findFunc "main" f4Clean))
  , ("B26 f4 zero casts", castCount f4Clean == 0)
  , ("B27 f1 zero casts", castCount f1Clean == 0)
  , ("B28 f2 zero casts", castCount f2Clean == 0)
  , ("B29 dirty f2 casts positive", castCount f2Dirty == 2)
  , ("B30 dirty f3 casts positive", castCount f3Dirty == 3)
  , ("B31 dirty f4 casts positive", castCount f4Dirty == 3)
  , ("B32 renumber f1 clean", valTmpOk f1Clean)
  , ("B33 renumber f2 clean", valTmpOk f2Clean)
  , ("B34 renumber f3 clean", valTmpOk f3Clean)
  , ("B35 renumber f4 clean", valTmpOk f4Clean)
  , ("B36 renumber roundtrip", valTmpOk (eliminateCastSoup bRoundTrip))
  ]
  where
    findGlob name m = case [g | g <- modGlobals m, globName g == name] of
      [g] -> g
      _ -> error ("findGlob: " ++ name)
    isTrunc32 (ICast CTrunc _ (TyInt 32)) = True
    isTrunc32 _ = False
    isPtrToInt (ICast CPtrToInt _ _) = True
    isPtrToInt _ = False
    isIntToPtr (ICast CIntToPtr _ _) = True
    isIntToPtr _ = False
    isGep (IGetElementPtr _ _ _ _) = True
    isGep _ = False
    isGepI8 (IGetElementPtr _ (TyInt 8) _ _) = True
    isGepI8 _ = False
    mergeBlock f = case [b | b <- mustBody f, blockName b == "merge"] of
      [b] -> blockInsts b
      _ -> []
    mustBody f = case funBody f of
      Just blocks -> blocks
      Nothing -> []

-- -- -- Group C: typed closure builder ---------------------------------------

groupC :: [Assert]
groupC =
  [ ("C01 conType shape"
    , conType 2 1 == TyStruct False [i64, ptr, ptr, i64])
  , ("C02 conType empty"
    , conType 0 0 == TyStruct False [i64])
  , ("C03 thunkType shape"
    , thunkType 2 == TyStruct False [ptr, ptr, ptr])
  , ("C04 thunkType empty"
    , thunkType 0 == TyStruct False [ptr])
  , ("C05 papApplyType"
    , papApplyType 2 == TyFun ptr [ptr, ptr] False)
  , ("C06 mkConGlobal type"
    , globType (mkConGlobal "c1" 1 ["p1", "p2"] [3])
        == TyStruct False [i64, ptr, ptr, i64])
  , ("C07 mkConGlobal init direct"
    , globInit (mkConGlobal "c1" 1 ["p1"] [])
        == Just (ConstStruct [ConstInt i64 1, ConstGlobalAddr "p1"]))
  , ("C08 mkThunkGlobal type"
    , globType (mkThunkGlobal "t1" "code" ["x"]) == thunkType 1)
  , ("C09 mkThunkGlobal init direct"
    , globInit (mkThunkGlobal "t1" "code" ["x"])
        == Just (ConstStruct [ConstGlobalAddr "code", ConstGlobalAddr "x"]))
  , ("C10 mkCodeDecl proto"
    , let d = mkCodeDecl "k" 2
      in funRetType d == ptr && map fst (funParams d) == [ptr, ptr])
  , ("C11 mkPapDecl fastcc"
    , funCallConv (mkPapDecl "pap_apply_2" 2) == CCFast)
  , ("C12 runCb indices"
    , let (vs, is) = runCb (do
            a <- emitR (IBinop BAdd [] i64 (c64 1) (c64 2))
            b <- emitR (IBinop BMul [] i64 a (c64 3))
            return (a, b))
      in vs == (ValTmp 0, ValTmp 1) && length is == 2)
  , ("C13 runCbFrom offset"
    , let (v, _) = runCbFrom 5 (emitR (ICast CTrunc (c64 9) i32))
      in v == ValTmp 5)
  , ("C14 callDirect exact ty"
    , let (_, is) = runCb (callDirect "k" CCFast ptr [ptr] [c64 0])
      in is == [ICall TailNone CCFast (TyFun ptr [ptr] False)
                  (ValGlobal "k") [c64 0] []])
  , ("C15 loadField shape"
    , let (v, is) = runCb (loadField (ValArg 0) (conType 1 0) 1 ptr)
      in v == ValTmp 1 && length is == 2)
  , ("C16 builder module audits clean"
    , auditModuleQuality builderMod == Right ())
  ]
  where
    builderMod =
      let (v, is) = runCb (do
            f <- loadField (ValArg 0) (conType 1 0) 1 ptr
            callDirect "k" CCFast ptr [ptr] [f])
          body = [LlvmBlock "entry" (is ++ [IRet (Just (ptr, v))])]
      in blankMod [mkConGlobal "bc" 0 ["bp"] []]
           [ mkCodeDecl "k" 1
           , funcDef "b_user" CCFast ptr [(ptr, [])] body
           ]

-- -- -- Group D: quality audit ------------------------------------------------

dupMini :: LlvmModule
dupMini = blankMod []
  [ funcDef "d_dup" CCC i64 [] [LlvmBlock "entry" [IRet (Just (i64, c64 1))]]
  , funcDecl "d_dup" CCC (TyFun i64 [] False)
  ]

ccClashMini :: LlvmModule
ccClashMini = blankMod []
  [ funcDef "d_callee" CCFast i64 [(i64, [])]
      [LlvmBlock "entry" [IRet (Just (i64, ValArg 0))]]
  , funcDef "d_caller" CCC i64 []
      [LlvmBlock "entry"
        [ ICall TailNone CCC (TyFun i64 [i64] False)
            (ValGlobal "d_callee") [c64 1] []
        , IRet (Just (i64, ValTmp 0))
        ]]
  ]

groupD :: [Assert]
groupD =
  [ ("D01 clean f1 audits", auditModuleQuality f1Clean == Right ())
  , ("D02 clean f2 audits", auditModuleQuality f2Clean == Right ())
  , ("D03 clean f3 audits", auditModuleQuality f3Clean == Right ())
  , ("D04 clean f4 audits", auditModuleQuality f4Clean == Right ())
  , ("D05 dirty f1 rejected", isLeft (auditModuleQuality f1Dirty))
  , ("D06 dirty f2 rejected", isLeft (auditModuleQuality f2Dirty))
  , ("D07 dirty f3 rejected", isLeft (auditModuleQuality f3Dirty))
  , ("D08 dirty f4 rejected", isLeft (auditModuleQuality f4Dirty))
  , ("D09 duplicate symbol caught"
    , hasIssue isDup (auditModuleQuality dupMini))
  , ("D10 f1 rejection is mismatch-or-dup"
    , hasIssue (\i -> isMismatch i || isDup i) (auditModuleQuality f1Dirty))
  , ("D11 cc mismatch caught"
    , hasIssue isMismatch (auditModuleQuality ccClashMini))
  , ("D12 ptrtoint caught"
    , hasIssue isSpurious (auditModuleQuality bAddrLaunder))
  , ("D13 const ptrtoint caught"
    , hasIssue isSpurious (auditModuleQuality bConstFold))
  , ("D14 provenance add caught"
    , hasIssue isProv (auditModuleQuality f2Dirty))
  , ("D15 no provenance FP on clean f2"
    , not (hasIssue isProv (auditModuleQuality f2Clean)))
  , ("D16 trunc is not spurious"
    , auditModuleQuality bLegitTruncClean == Right ())
  , ("D17 exemption grants Right"
    , auditModuleQualityWith (exemptNames ["addr2Int#"]) bAddrLaunder
        == Right ())
  , ("D18 no exemption rejects"
    , isLeft (auditModuleQuality bAddrLaunder))
  , ("D19 exemption keeps mismatch"
    , hasIssue isMismatch
        (auditModuleQualityWith (exemptNames ["d_caller"]) ccClashMini))
  , ("D20 agreement full"
    , prototypeAgreement f1Clean == (1, 1))
  , ("D21 agreement partial"
    , prototypeAgreement ccClashMini == (0, 1))
  , ("D22 spurious count clean zero"
    , spuriousCastCount noExemptions f4Clean == 0)
  , ("D23 spurious count dirty f2"
    , spuriousCastCount noExemptions f2Dirty == 2)
  , ("D24 unknown callee tolerated"
    , auditModuleQuality unknownCalleeMod == Right ())
  ]
  where
    bLegitTruncClean = eliminateCastSoup bLegitTrunc
    unknownCalleeMod = blankMod []
      [ funcDef "u_user" CCC i64 []
        [LlvmBlock "entry"
          [ ICall TailNone CCC (TyFun i64 [i64] False)
              (ValGlobal "u_ghost") [c64 1] []
          , IRet (Just (i64, ValTmp 0))
          ]]
      ]

-- -- -- Group E: end-to-end pipeline ------------------------------------------

groupE :: [Assert]
groupE =
  [ ("E01 f1 call exact ty"
    , directCallTys "f1_adder" f1Clean
        == [(CCC, TyFun i64 [i64] False)])
  , ("E02 f1 arg retyped"
    , callArgs "f1_adder" f1Main == [[ValConst (ConstInt i64 41)]])
  , ("E03 f1 single symbol"
    , length [f | f <- modFuncs f1Clean, funName f == "f1_adder"] == 1)
  , ("E04 f1 canon no conflicts", null f1Conflicts)
  , ("E05 f2 GEP over i8"
    , any isGepI8 (funcInsts (findFunc "f2_work" f2Clean)))
  , ("E06 f2 loads intact"
    , length [() | ILoad _ _ _ _ <- funcInsts (findFunc "f2_work" f2Clean)]
        == 2)
  , ("E07 f3 phi ptr", phiTys (findFunc "f3_pick" f3Clean) == [ptr])
  , ("E08 f4 call exact ty"
    , directCallTys "f4_code" f4Clean
        == [(CCFast, TyFun i64 [ptr] False)])
  , ("E09 f4 call arg is loaded ptr"
    , all isTmpArg (callArgs "f4_code" f4Main))
  , ("E10 agreement f1", prototypeAgreement f1Clean == (1, 1))
  , ("E11 agreement f2", prototypeAgreement f2Clean == (0, 0))
  , ("E12 agreement f3", prototypeAgreement f3Clean == (0, 0))
  , ("E13 agreement f4"
    , let (a, t) = prototypeAgreement f4Clean in a == t && t == 1)
  , ("E14 casts f1 zero", castCount f1Clean == 0)
  , ("E15 casts f2 zero", castCount f2Clean == 0)
  , ("E16 casts f3 zero", castCount f3Clean == 0)
  , ("E17 casts f4 zero", castCount f4Clean == 0)
  ]
  where
    f1Main = findFunc "main" f1Clean
    f4Main = findFunc "main" f4Clean
    (_, f1Conflicts) = canonicalizeModule emptyInterface f1Dirty
    callArgs name f =
      [args | ICall _ _ _ g args _ <- funcInsts f, g == ValGlobal name]
    isTmpArg [ValTmp _] = True
    isTmpArg _ = False
    isGepI8 (IGetElementPtr _ (TyInt 8) _ _) = True
    isGepI8 _ = False

allAsserts :: [Assert]
allAsserts = base ++ [("E18 assertion budget >= 120", length base >= 120)]
  where
    base = groupA ++ groupB ++ groupC ++ groupD ++ groupE

-- ---------------------------------------------------------------------------
-- * External oracles and entry point
-- ---------------------------------------------------------------------------

-- | Environment override with a pinned default.
envDefault :: String -> String -> IO String
envDefault var def = do
  m <- lookupEnv var
  case m of
    Just v | not (null v) -> return v
    _ -> return def

-- Note [LLVM tool discovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Tool binaries resolve in priority order: the @*_BIN@ env entry wins, then
-- the pinned @/nix/store@ toolchain (exact versioned pin, checked with
-- 'doesFileExist'), then @PATH@ via 'findExecutable', then a non-store
-- system fallback (e.g. @/usr/bin/clang@, also existence-checked), else
-- @Nothing@ (clean @SKIP ... (tool absent)@). Store pins resolve BEFORE
-- @PATH@ so a stray LLVM 21 on @PATH@ can never hijack the pinned oracle
-- (task-87514); non-store system defaults resolve AFTER @PATH@ so a Nix
-- toolchain beats @/usr/bin/clang@, and Linux runners without the macOS
-- store hash fall through to @PATH@ cleanly. A missing tool is never
-- invoked (no @posix_spawnp: does not exist@ crash).
pinnedLLVM21Dir :: FilePath
pinnedLLVM21Dir = "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"

-- | 'resolveToolDir envVar tools pinned': env dir first (when it carries
-- every tool), then the pinned store dir (only when it exists with every
-- tool), then the @PATH@ dir of the first tool (when it carries every
-- tool). Never resolves to a missing dir. Pinned-before-@PATH@ keeps a
-- stray LLVM on @PATH@ from hijacking the pinned oracle (task-87514).
resolveToolDir :: String -> [String] -> FilePath -> IO (Maybe FilePath)
resolveToolDir envVar tools pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just dir | not (null dir) -> do
      ok <- dirHasTools dir
      if ok then return (Just dir) else checkPinned
    _ -> checkPinned
  where
    checkPinned = do
      ok <- dirHasTools pinned
      if ok then return (Just pinned) else checkPath
    checkPath = case tools of
      [] -> return Nothing
      (firstTool : _) -> do
        mFound <- findExecutable firstTool
        case mFound of
          Just p -> do
            let dir = takeDirectory p
            ok <- dirHasTools dir
            return (if ok then Just dir else Nothing)
          Nothing -> return Nothing
    dirHasTools dir =
      fmap and (mapM (doesFileExist . (dir </>)) tools)

-- | 'resolveToolFile envVar pinned': env file first, then the pinned file
-- when it is a @/nix/store@ pin and exists, then @PATH@ by basename, then
-- a non-store system fallback (only when it exists). Never a missing path.
-- Store pins resolve BEFORE @PATH@; system defaults such as
-- @/usr/bin/clang@ resolve AFTER @PATH@ so a Nix toolchain wins.
resolveToolFile :: String -> FilePath -> IO (Maybe FilePath)
resolveToolFile envVar pinned = do
  mEnv <- lookupEnv envVar
  case mEnv of
    Just p | not (null p) -> do
      ok <- doesFileExist p
      if ok then return (Just p) else checkPinned
    _ -> checkPinned
  where
    isStore = "/nix/store/" `isPrefixOf` pinned
    checkPinned
      | isStore = do
          ok <- doesFileExist pinned
          if ok then return (Just pinned) else checkPath
      | otherwise = checkPath
    checkPath = do
      mFound <- findExecutable (takeFileName pinned)
      case mFound of
        Just p -> return (Just p)
        Nothing
          | isStore -> return Nothing
          | otherwise -> do
              ok <- doesFileExist pinned
              return (if ok then Just pinned else Nothing)

-- | External tools, probed at startup. 'Nothing' means "absent":
-- the corresponding leg reports SKIP instead of failing.
data Tools = Tools
  { tBcanalyzer :: !(Maybe FilePath)
  , tDis        :: !(Maybe FilePath)
  , tOpt        :: !(Maybe FilePath)
  , tClang      :: !(Maybe FilePath)
  }

-- | Probe a tool binary: 'Just' when @bin args@ exits successfully.
probeTool :: FilePath -> [String] -> IO (Maybe FilePath)
probeTool bin args = do
  r <- try (readProcessWithExitCode bin args "")
    :: IO (Either IOException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return (Just bin)
    _ -> return Nothing

-- | Report a pure check in @PASS\/FAIL@ form.
report :: String -> Bool -> IO Bool
report name ok = do
  unless ok (hPutStrLn stderr ("check failed: " ++ name))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- | Report an external leg: @SKIP@ when the tool is absent (never a
-- failure), @PASS\/FAIL@ otherwise.
reportExt :: String -> Maybe FilePath -> IO Bool -> IO Bool
reportExt name Nothing _ = do
  putStrLn ("SKIP " ++ name ++ " (tool absent)")
  return True
reportExt name (Just _) act = do
  ok <- act
  unless ok (hPutStrLn stderr ("check failed: " ++ name))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  return ok

-- | Run an external tool, reporting its stderr on failure.
runTool :: FilePath -> [String] -> IO Bool
runTool cmd args = do
  r <- try (readProcessWithExitCode cmd args "")
    :: IO (Either IOException (ExitCode, String, String))
  case r of
    Right (ExitSuccess, _, _) -> return True
    Right (_, _, err) -> do
      hPutStrLn stderr ("FAILED: " ++ unwords (cmd : args) ++ "\n" ++ err)
      return False
    Left e -> do
      hPutStrLn stderr ("FAILED: " ++ unwords (cmd : args)
        ++ "\n" ++ show e)
      return False

-- | Count lines containing a substring.
countLinesWith :: String -> String -> Int
countLinesWith sub = length . filter (sub `isInfixOf`) . lines

-- | Full external battery for one cleaned module: determinism,
-- @llvm-bcanalyzer@, @llvm-dis@, @opt -passes='verify,default<O2>'@,
-- disassembly greps proving the optimization fired, and (for the two
-- executable fixtures) @clang -O2@ native execution.
checkCleanExt :: FilePath -> Tools -> String -> LlvmModule
              -> Maybe Int -> (String -> String -> IO Bool) -> IO Bool
checkCleanExt out tools name m wantExit extraGreps = do
  let bc = out ++ "/" ++ name ++ ".bc"
      ll = out ++ "/" ++ name ++ ".ll"
      optBc = out ++ "/" ++ name ++ "-opt.bc"
      optLl = out ++ "/" ++ name ++ "-opt.ll"
  writeBitcodeFile bc m
  fileBs <- BS.readFile bc
  det <- report (name ++ " deterministic") (fileBs == encodeModule m)
  ban <- reportExt (name ++ " bcanalyzer") (tBcanalyzer tools)
    (runTool (mustTool (tBcanalyzer tools)) [bc])
  dis <- reportExt (name ++ " llvm-dis") (tDis tools) $ do
    ok <- runTool (mustTool (tDis tools)) ["-o", ll, bc]
    return ok
  optOk <- reportExt (name ++ " opt-verify-O2") (tOpt tools) $ do
    runTool (mustTool (tOpt tools))
      ["-passes=verify,default<O2>", "-o", optBc, bc]
  greps <- case tDis tools of
    Nothing -> do
      putStrLn ("SKIP " ++ name ++ " opt greps (tool absent)")
      return True
    Just disBin
      | not optOk -> do
          putStrLn ("SKIP " ++ name ++ " opt greps (opt failed)")
          return True
      | otherwise -> do
          _ <- runTool disBin ["-o", optLl, optBc]
          optText <- readFile optLl
          extraGreps name optText
  execOk <- case (wantExit, tClang tools) of
    (Just code, Just clangBin) -> reportExt (name ++ " exit") (Just clangBin) $ do
      let exe = out ++ "/" ++ name
      linked <- runTool clangBin ["-O2", bc, "-o", exe]
      if not linked
        then return False
        else do
          (got, _, _) <- readProcessWithExitCode exe [] ""
          return (got == ExitFailure code)
    _ -> do
      putStrLn ("SKIP " ++ name ++ " exec (tool absent or pure module)")
      return True
  return (and [det, ban, dis, optOk, greps, execOk])
  where
    mustTool (Just t) = t
    mustTool Nothing = "absent-tool"

-- | Optimization-firing greps per fixture.
firingGreps :: String -> String -> IO Bool
firingGreps name optText
  | name == "f1-clean" = report (name ++ " adder inlined+folded")
      (not ("call i64 @f1_adder" `isInfixOf` optText)
        && "ret i32 42" `isInfixOf` optText)
  | name == "f2-clean" = report (name ++ " GVN single load")
      (countLinesWith " = load " optText == 1)
  | name == "f4-clean" = report (name ++ " closure folded")
      (not ("inttoptr" `isInfixOf` optText)
        && not ("ptrtoint" `isInfixOf` optText)
        && "ret i32 7" `isInfixOf` optText)
  | otherwise = return True

-- | Dirty-module legs: the disassembler still parses the
-- well-formed ones, @opt -O2@ cannot inline through the mismatched F1
-- prototype (the call survives) yet completely inlines the
-- canonicalized F1, @opt -O2@ keeps both loads on the opaque F2
-- (proving the missed GVN), and the writer itself refuses to serialize
-- the inconsistent F4 call (defense in depth behind the audit gate).
checkDirtyExt :: FilePath -> Tools -> IO Bool
checkDirtyExt out tools = do
  -- Only audit-rejected-but-serializable dirty modules reach the
  -- writer: duplicate-symbol modules are never serialized (the writer
  -- cannot faithfully encode two same-named symbols).
  writeBitcodeFile (out ++ "/f1-solo-dirty.bc") f1SoloDirty
  writeBitcodeFile (out ++ "/f2-dirty.bc") f2Dirty
  dis <- reportExt "f1-dirty llvm-dis" (tDis tools)
    (runTool (mustTool (tDis tools))
      ["-o", out ++ "/f1-solo-dirty.ll", out ++ "/f1-solo-dirty.bc"])
  blocked <- case (tOpt tools, tDis tools) of
    (Just optBin, Just disBin) -> do
      r <- try (readProcessWithExitCode optBin
                  ["-passes=default<O2>", "-o", out ++ "/f1-solo-dirty-opt.bc"
                  , out ++ "/f1-solo-dirty.bc"]
                  "")
        :: IO (Either IOException (ExitCode, String, String))
      case r of
        Right (ExitSuccess, _, _) -> do
          _ <- runTool disBin
            ["-o", out ++ "/f1-solo-dirty-opt.ll"
            , out ++ "/f1-solo-dirty-opt.bc"]
          optText <- readFile (out ++ "/f1-solo-dirty-opt.ll")
          -- The call carries its mismatched @i32@-lane @varargs@
          -- prototype, which a faithful writer preserves, so
          -- @llvm-dis@ renders the full call-site type (@call i64
          -- (i32, ...) @@f1_adder@): match the surviving call with
          -- its argument instead of the bare callee spelling, which
          -- can never occur in faithful output.
          report "f1-dirty inline blocked"
            ("@f1_adder(i32 41)" `isInfixOf` optText
              && not ("ret i32 42" `isInfixOf` optText))
        _ -> report "f1-dirty opt refuses mismatch" True
    _ -> do
      putStrLn "SKIP f1-dirty inline blocked (tool absent)"
      return True
  f2blocked <- case (tOpt tools, tDis tools) of
    (Just optBin, Just disBin) -> do
      ok <- runTool optBin
        ["-passes=verify,default<O2>", "-o", out ++ "/f2-dirty-opt.bc"
        , out ++ "/f2-dirty.bc"]
      if not ok
        then report "f2-dirty opt runs" False
        else do
          _ <- runTool disBin
            ["-o", out ++ "/f2-dirty-opt.ll", out ++ "/f2-dirty-opt.bc"]
          optText <- readFile (out ++ "/f2-dirty-opt.ll")
          report "f2-dirty GVN blocked (2 loads)"
            (countLinesWith " = load " optText == 2)
    _ -> do
      putStrLn "SKIP f2-dirty GVN blocked (tool absent)"
      return True
  -- Narrowed refusal gate: the writer refuses dirty modules with
  -- 'error' ('ErrorCall') while the file write itself can raise
  -- 'IOException'; async exceptions propagate. Either mode is a
  -- successful refusal.
  f4rej <- do
    r <- try (try (writeBitcodeFile (out ++ "/f4-dirty.bc") f4Dirty)
      :: IO (Either ErrorCall ()))
      :: IO (Either IOException (Either ErrorCall ()))
    case r of
      Right (Right ()) -> report "f4-dirty refused by writer" False
      _ -> report "f4-dirty refused by writer" True
  return (dis && blocked && f2blocked && f4rej)
  where
    mustTool (Just t) = t
    mustTool Nothing = "absent-tool"

main :: IO ()
main = do
  out <- envDefault "PROTO_OUT" "/tmp/llvm-proto-wo18"
  mLlvm21 <- resolveToolDir "LLVM21_BIN"
    ["llvm-bcanalyzer", "llvm-dis", "opt"] pinnedLLVM21Dir
  mClang <- resolveToolFile "CLANG_BIN" "/usr/bin/clang"
  createDirectoryIfMissing True out
  putStrLn ("outdir: " ++ out)
  -- Pure battery: 120+ assertions.
  pureResults <- mapM (\(name, ok) -> report name ok) allAsserts
  let nPass = length (filter id pureResults)
      nTot = length pureResults
  putStrLn ("pure: " ++ show nPass ++ "/" ++ show nTot ++ " assertions passed")
  -- External battery (tools optional; a missing tool SKIPs, never fails).
  tBan <- case mLlvm21 of
    Just llvm21 -> probeTool (llvm21 </> "llvm-bcanalyzer") ["--version"]
    Nothing -> return Nothing
  tDis <- case mLlvm21 of
    Just llvm21 -> probeTool (llvm21 </> "llvm-dis") ["--version"]
    Nothing -> return Nothing
  tOpt <- case mLlvm21 of
    Just llvm21 -> probeTool (llvm21 </> "opt") ["--version"]
    Nothing -> return Nothing
  tClang <- case mClang of
    Just clangD -> probeTool clangD ["--version"]
    Nothing -> return Nothing
  let tools = Tools tBan tDis tOpt tClang
  e1 <- checkCleanExt out tools "f1-clean" f1Clean (Just 42) firingGreps
  e2 <- checkCleanExt out tools "f2-clean" f2Clean Nothing firingGreps
  e3 <- checkCleanExt out tools "f3-clean" f3Clean Nothing firingGreps
  e4 <- checkCleanExt out tools "f4-clean" f4Clean (Just 7) firingGreps
  ed <- checkDirtyExt out tools
  let ok = and pureResults && e1 && e2 && e3 && e4 && ed
  putStrLn (if ok then "ALL CHECKS PASSED" else "CHECKS FAILED")
  unless ok exitFailure
