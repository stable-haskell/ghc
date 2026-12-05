-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Self-contained verification for the @mb-clr-tier7-b3@ slice:
-- B3 optimization and fail-closed hardening for the unified CLR
-- backend: single-pass builder emission, Tier7 CIL peepholes,
-- dead-local pruning, and Tail-prefix tightening.
--
-- The slice adds general-purpose, benchmark-agnostic optimizations
-- (INV-QUAL-006: no benchmark-name special-casing):
--
-- * 'CilBlobSig.concatBlobsB7' \/ 'spliceBytesB7' \/
--   'encodeTypeSigListB7' \/ 'encodeUtf8B7' \/ 'encodeUtf16LEB7':
--   single-pass difference-list builders behind the legacy codec and
--   signature entry points (See Note [Tier7 B3 Blob Builders]);
-- * 'JstgToCil.sanitizeNameB7' \/ 'conKeyB7': single-pass 'ShowS'
--   name mangling behind the legacy entry points
--   (See Note [Tier7 B3 Name Builders]);
-- * 'JstgToCil.peepholeTier7B3' \/ 'pruneDeadLocalsB7' \/
--   'optAssemblyTier7B3': dead-traffic, box\/unbox, branch (with
--   explicit pops, so the writer stack check stays green), and
--   dead-local rules (See Note [Tier7 B3 CIL Peephole]);
-- * 'JstgToCil.tightenTailB7' \/ 'checkTailPrefixB7': verifiable
--   Tail normalization plus the fail-closed gate
--   (See Note [Tier7 B3 Tail Prefix]).
--
-- Every leg prints @Pass@\/@FAIL@ with evidence; the binary exits
-- nonzero on any @FAIL@. Leg coverage follows the INV-QUAL-007
-- triad: regression pins (new shapes present, value-identical to the
-- pre-slice paths), positive pins (valid general, boundary, and
-- real-corpus inputs), and negative pins (corrupt\/out-of-contract
-- inputs fail closed deterministically).
--
-- Run (pinned GHC 9.14, warning-clean):
--
-- > ghc --make -O0 -Wall -Werror -Wcompat -Wincomplete-uni-patterns \
-- >   -Wincomplete-record-updates -Widentities -Wredundant-constraints \
-- >   -Wmissing-export-lists -threaded -rtsopts \
-- >   -hide-all-packages -package base -package bytestring \
-- >   -package containers -package directory -package filepath \
-- >   -package process -inative-hs/clr -inative-hs/jstg \
-- >   -main-is Main native-hs/clr/MbClrTier7B3Check.hs \
-- >   -outputdir <work>/obj -o <work>/mb-clr-tier7-b3-check
module Main (main) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , Label (..)
  , sysObject
  , version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , TypeRefResolver
  , TypeRefUnresolver
  , concatBlobsB7
  , encodeCustomAttributeString
  , encodeCustomAttributeTypeArray
  , encodeTypeSig
  , encodeTypeSigListB7
  , encodeUtf16LE
  , encodeUtf16LEB7
  , encodeUtf8
  , encodeUtf8B7
  , spliceBytesB7
  , verifyFieldSigRoundtrip
  , verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip
  , verifyTypeSigRoundtrip
  )
import CilDllWriter (writeDll)
import CilSimOracle
  ( OracleValue (..)
  , evalMethod
  )
import JstgToCil
  ( checkTailPrefixB7
  , conKey
  , conKeyB7
  , deadLocalsB7
  , optAssemblyTier7B3
  , optBodyTier7B3
  , optMethodTier7B3
  , peepholeSavingsTier7B3
  , peepholeTier7B3
  , pruneDeadLocalsB7
  , sanitizeName
  , sanitizeNameB7Str
  , tightenTailB7
  )
import Jstg.Ast (AstIdent (AstIdent), Entity (BindingEntity))
import PeCliVerifier (verifyDll)

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

-- | One named assertion.
type Check = (String, Bool)

-- | True for @Left@ outcomes.
isLeftE :: Either String a -> Bool
isLeftE e = case e of
  Left _err -> True
  Right _val -> False

-- | True for @Right@ outcomes.
isRightE :: Either String a -> Bool
isRightE e = case e of
  Left _err -> False
  Right _val -> True

-- | Report one leg: every failure prints immediately, then the leg
-- verdict line with exact counts. Returns @(asserts, failures)@.
runLeg :: String -> [Check] -> IO (Int, Int)
runLeg name checks = do
  let bad = [n | (n, cond) <- checks, not cond]
  mapM_ (\n -> putStrLn ("FAIL " ++ name ++ ":" ++ n)) bad
  putStrLn ("Pass: " ++ name ++ " -- asserts=" ++ show (length checks)
    ++ " failed=" ++ show (length bad))
  return (length checks, length bad)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The single framework type used by the Tier7 signature fixtures.
testRef :: CilTypeRef
testRef = CilTypeRef (Just "mscorlib") "System" "Object"

-- | Resolver for the Tier7 fixtures: the single test reference only.
testResolve :: TypeRefResolver
testResolve r =
  if r == testRef
    then Right (TDORTypeRef 1)
    else Left "tier7-test: unexpected type reference"

-- | Inverse of 'testResolve'.
testUnresolve :: TypeRefUnresolver
testUnresolve tdor = case tdor of
  TDORTypeRef 1 -> Right testRef
  TDORTypeRef _other -> Left "tier7-test: unexpected TypeRef row"
  TDORTypeDef _other -> Left "tier7-test: unexpected TypeDef row"
  TDORTypeSpec _other -> Left "tier7-test: unexpected TypeSpec row"

-- | Dummy call site for pure Tail-prefix bodies (never emitted).
tailSite :: CallSite
tailSite = CallSite
  (CilTypeRef Nothing "Tier7" "Kernels") "callee" False [] TVoid []

-- | A static method with no locals.
plainMethod :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
plainMethod name ret params body = CilMethod
  name ret params True True False True [] Nothing body Nothing False

-- | A static method with explicit locals.
localMethod :: String -> CilType -> [CilLocal] -> [CilInstr] -> CilMethod
localMethod name ret locals body = CilMethod
  name ret [] True True False True locals Nothing body Nothing False

-- | Evaluate one integer kernel (Tier7 fixtures only).
evalInt :: ByteString -> String -> Integer -> Bool
evalInt dll name want = case evalMethod dll name [] of
  Right (VInt got) -> got == want
  Right _other -> False
  Left _why -> False

-- | Method body of a named method in an assembly (Tier7 fixtures only).
lookupBody :: CilAssembly -> String -> [CilInstr]
lookupBody asm name =
  [ body
  | td <- caTypes asm
  , m <- tdMethods td
  , metName m == name
  , body <- [metBody m]
  ] `firstOr` []
  where
    firstOr :: [[CilInstr]] -> [CilInstr] -> [CilInstr]
    firstOr [] def = def
    firstOr (b : _rest) _def = b

-- | Local count of a named method (Tier7 fixtures only).
lookupLocalCount :: CilAssembly -> String -> Int
lookupLocalCount asm name =
  [ length (metLocals m)
  | td <- caTypes asm
  , m <- tdMethods td
  , metName m == name
  ] `firstOrInt` (-1)
  where
    firstOrInt :: [Int] -> Int -> Int
    firstOrInt [] def = def
    firstOrInt (n : _rest) _def = n

-- | Joint Tier7 fixture assembly: integer kernels exercising every
-- Tier7 rule family through 'writeDll' \/ 'verifyDll' \/ 'evalMethod'.
tier7Asm :: CilAssembly
tier7Asm = CilAssembly "MbClrTier7B3" version0000 [td] Nothing
  where
    td :: CilTypeDef
    td = CilTypeDef "MbClrTier7B3" "Kernels" True False False sysObject
      [] [mConst, mSpill, mReload, mCond, mDead]
    mConst :: CilMethod
    mConst = plainMethod "Const42" TInt32 [] [ILdcI4 42, IRet]
    mSpill :: CilMethod
    mSpill = localMethod "Spill7" TInt32 [CilLocal TInt32 False]
      [ILdcI4 7, IDup, IStLoc 0, IPop, ILdLoc 0, IRet]
    mReload :: CilMethod
    mReload = localMethod "Reload7" TInt32 [CilLocal TInt32 False]
      [ILdcI4 7, IStLoc 0, ILdLoc 0, IStLoc 0, ILdLoc 0, IRet]
    mCond :: CilMethod
    mCond = plainMethod "CondBeq42" TInt32 []
      [ ILdcI4 5, ILdcI4 5, IBeq (Label "same"), ILabel (Label "same")
      , ILdcI4 42, IRet
      ]
    mDead :: CilMethod
    mDead = localMethod "DeadLoc3" TInt32
      [CilLocal TInt32 False, CilLocal TString False]
      [ILdcI4 3, IStLoc 0, ILdLoc 0, IRet]

-- | Constructor for 'conKey' corpus identities.
mkIdent :: Maybe String -> Maybe String -> String -> AstIdent
mkIdent u m n = AstIdent BindingEntity u m "v" n Nothing Nothing

-- | Name-mangling corpus: real GHC external symbols plus edge cases.
nameCorpus :: [String]
nameCorpus =
  [ ""
  , "9lives"
  , "$trModule3"
  , "void#"
  , "[]"
  , ":"
  , "#"
  , "a b"
  , "0"
  , "GHC.Internal.Types"
  , "_x41_"
  , "a-b_c$d.e`f<g>h"
  ]

-- | Text codec corpus: boundary code points plus real text.
textCorpus :: [String]
textCorpus =
  [ ""
  , "hello"
  , "A"
  , "\x7F"
  , "\x80"
  , "\x7FF"
  , "\x800"
  , "\xFFFF"
  , "\x10000"
  , "\x1F600"
  , "GHC.Internal.Types"
  ]

-- | The twelve conditional branches covered by the Tier7 rule family.
allCondBr :: [(String, Label -> CilInstr)]
allCondBr =
  [ ("beq", IBeq)
  , ("bge", IBge)
  , ("bge.un", IBgeUn)
  , ("bgt", IBgt)
  , ("bgt.un", IBgtUn)
  , ("ble", IBle)
  , ("ble.un", IBleUn)
  , ("blt", IBlt)
  , ("blt.un", IBltUn)
  , ("bne.un", IBneUn)
  , ("brtrue", IBrTrue)
  , ("brfalse", IBrFalse)
  ]

-- | Expected pops for one collapsed conditional branch.
condPops :: String -> [CilInstr]
condPops name
  | name == "brtrue" = [IPop]
  | name == "brfalse" = [IPop]
  | otherwise = [IPop, IPop]

-- ---------------------------------------------------------------------------
-- Legs
-- ---------------------------------------------------------------------------

-- | Builders leg: regression (builder output is byte-identical to the
-- legacy paths on real symbols, the signature corpus, and
-- multi-kilobyte inputs), positive (boundary code points and the full
-- roundtrip family through the builder paths).
legBuilders :: [Check]
legBuilders = regression ++ positive
  where
    longName :: String
    longName = concat (replicate 2000 "ab#")
    longNameWant :: String
    longNameWant = concat (replicate 2000 "ab_x35_")
    longText :: String
    longText = concat (replicate 5000 "a\x80\x800\x1F600")
    sigTypes :: [CilType]
    sigTypes =
      [ TInt32, TString, TSzArray TInt32, TByRef TObject
      , TGenericInst (TClass testRef) [TInt32, TString]
      ]
    sigChunks :: Either String [[Word8]]
    sigChunks = mapM (encodeTypeSig testResolve) sigTypes
    regression :: [Check]
    regression =
      [ ("sanitize-empty", sanitizeName "" == "_")
      , ("sanitize-digit", sanitizeName "9lives" == "_9lives")
      , ("sanitize-tr", sanitizeName "$trModule3" == "$trModule3")
      , ("sanitize-hash", sanitizeName "void#" == "void_x35_")
      , ("sanitize-list", sanitizeName "[]" == "_x91__x93_")
      , ("sanitize-colon", sanitizeName ":" == "_x58_")
      , ("sanitize-space", sanitizeName "a b" == "a_x32_b")
      , ("sanitize-zero", sanitizeName "0" == "_0")
      , ("sanitize-dotted"
        , sanitizeName "GHC.Internal.Types" == "GHC.Internal.Types")
      , ("sanitize-escaped", sanitizeName "_x41_" == "_x41_")
      , ("sanitize-allowed"
        , sanitizeName "a-b_c$d.e`f<g>h" == "a-b_c$d.e`f<g>h")
      , ("sanitize-nul", sanitizeName "\x00" == "_x0_")
      , ("sanitize-e9", sanitizeName "\xE9" == "_x233_")
      , ("sanitize-long", sanitizeName longName == longNameWant)
      , ("sanitize-builder-agrees"
        , all (\s -> sanitizeName s == sanitizeNameB7Str s)
          (nameCorpus ++ [longName]))
      , ("conkey-full"
        , conKey (mkIdent (Just "u") (Just "m") "n") == "u.m.n")
      , ("conkey-no-unit"
        , conKey (mkIdent Nothing (Just "m") "n") == "m.n")
      , ("conkey-bare", conKey (mkIdent Nothing Nothing "n") == "n")
      , ("conkey-no-module"
        , conKey (mkIdent (Just "u") Nothing "n") == "u.n")
      , ("conkey-builder-agrees"
        , all (\i -> conKey i == conKeyB7 i "")
          [ mkIdent (Just "u") (Just "m") "n"
          , mkIdent Nothing (Just "m") "n"
          , mkIdent Nothing Nothing "n"
          , mkIdent (Just "u") Nothing "n"
          ])
      , ("utf8-ascii", encodeUtf8 "A" == [0x41])
      , ("utf8-2byte", encodeUtf8 "\x80" == [0xC2, 0x80])
      , ("utf8-2byte-max", encodeUtf8 "\x7FF" == [0xDF, 0xBF])
      , ("utf8-3byte", encodeUtf8 "\x800" == [0xE0, 0xA0, 0x80])
      , ("utf8-3byte-max", encodeUtf8 "\xFFFF" == [0xEF, 0xBF, 0xBF])
      , ("utf8-4byte", encodeUtf8 "\x1F600" == [0xF0, 0x9F, 0x98, 0x80])
      , ("utf16-ascii", encodeUtf16LE "A" == [0x41, 0x00])
      , ("utf16-surrogate"
        , encodeUtf16LE "\x1F600" == [0x3D, 0xD8, 0x00, 0xDE])
      , ("utf8-builder-agrees"
        , all (\s -> encodeUtf8 s == encodeUtf8B7 s []) textCorpus)
      , ("utf8-builder-long", encodeUtf8 longText == encodeUtf8B7 longText [])
      , ("utf16-builder-agrees"
        , all (\s -> encodeUtf16LE s == encodeUtf16LEB7 s []) textCorpus)
      , ("utf16-builder-long"
        , encodeUtf16LE longText == encodeUtf16LEB7 longText [])
      , ("concat-fuses"
        , concatBlobsB7 [[1, 2], [], [3], [4, 5]] [] == [1, 2, 3, 4, 5])
      , ("concat-empty", concatBlobsB7 [] [] == [])
      , ("splice-fuses", spliceBytesB7 [1] [2, 3] [4] == [1, 2, 3, 4])
      , ("splice-empty", spliceBytesB7 [] [] [] == [])
      , ("typelist-agrees"
        , case sigChunks of
            Right chunks -> case encodeTypeSigListB7 testResolve sigTypes of
              Right diff -> diff [] == concat chunks
              Left _msg -> False
            Left _msg -> False)
      , ("typelist-empty"
        , case encodeTypeSigListB7 testResolve [] of
            Right diff -> diff [] == []
            Left _msg -> False)
      ]
    positive :: [Check]
    positive =
      [ ("roundtrip-int32"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve TInt32))
      , ("roundtrip-genericinst"
        , isRightE (verifyTypeSigRoundtrip testResolve testUnresolve
            (TGenericInst (TClass testRef) [TInt32, TString])))
      , ("roundtrip-method-params"
        , isRightE (verifyMethodSigRoundtrip testResolve testUnresolve
            False 0 TInt32 sigTypes))
      , ("roundtrip-method-this"
        , isRightE (verifyMethodSigRoundtrip testResolve testUnresolve
            True 0 TString [TObject]))
      , ("roundtrip-field"
        , isRightE (verifyFieldSigRoundtrip testResolve testUnresolve
            (TSzArray TObject)))
      , ("roundtrip-locals"
        , isRightE (verifyLocalSigRoundtrip testResolve testUnresolve
            [CilLocal TInt32 False, CilLocal TString True]))
      , ("attr-string-deterministic"
        , encodeCustomAttributeString "Tier7" ==
          encodeCustomAttributeString "Tier7")
      , ("attr-string-nonempty"
        , not (null (encodeCustomAttributeString "Tier7")))
      , ("attr-array-deterministic"
        , encodeCustomAttributeTypeArray ["a", "b"] ==
          encodeCustomAttributeTypeArray ["a", "b"])
      , ("attr-array-nonempty"
        , not (null (encodeCustomAttributeTypeArray ["a"])))
      ]

-- | Peephole leg: regression (every Tier7 rule fires exactly, the
-- pass is a fixpoint, mismatched shapes are preserved), positive
-- (dead-local pruning renumbers exactly, savings are exact),
-- negative (out-of-range locals fail closed).
legPeephole :: [Check]
legPeephole = regression ++ positive ++ negative
  where
    condChecks :: [Check]
    condChecks =
      [ ( "cond-" ++ name
        , peepholeTier7B3 [br (Label "t"), ILabel (Label "t")]
          == condPops name ++ [ILabel (Label "t")])
      | (name, br) <- allCondBr
      ]
    regression :: [Check]
    regression =
      [ ("ldloc-stloc-same"
        , peepholeTier7B3 [ILdLoc 0, IStLoc 0] == [])
      , ("spill-scaffolding"
        , peepholeTier7B3 [IDup, IStLoc 0, IPop] == [IStLoc 0])
      , ("store-reload-store"
        , peepholeTier7B3 [IStLoc 0, ILdLoc 0, IStLoc 0] == [IStLoc 0])
      , ("box-castclass-same"
        , peepholeTier7B3 [IBox TInt32, ICastClass TInt32]
          == [IBox TInt32])
      , ("isinst-pop", peepholeTier7B3 [IIsInst TInt32, IPop] == [IPop])
      , ("switch-empty", peepholeTier7B3 [ISwitch []] == [IPop])
      , ("cascade-fixpoint"
        , peepholeTier7B3 [ILdLoc 0, IDup, IStLoc 0, IPop] == [])
      , ("idempotent-spill"
        , let once = peepholeTier7B3
                [ILdcI4 7, IDup, IStLoc 0, IPop, ILdLoc 0, IRet]
          in peepholeTier7B3 once == once)
      , ("idempotent-branches"
        , let once = peepholeTier7B3
                [ILdcI4 5, ILdcI4 5, IBeq (Label "t")
                , ILabel (Label "t"), IRet]
          in peepholeTier7B3 once == once)
      , ("box-castclass-mismatch-kept"
        , peepholeTier7B3 [IBox TInt32, ICastClass TString]
          == [IBox TInt32, ICastClass TString])
      , ("box-unboxany-kept"
        , peepholeTier7B3 [IBox TInt32, IUnboxAny TInt32]
          == [IBox TInt32, IUnboxAny TInt32])
      , ("ldloc-stloc-mismatch-kept"
        , peepholeTier7B3 [ILdLoc 0, IStLoc 1]
          == [ILdLoc 0, IStLoc 1])
      , ("stloc-stloc-mismatch-kept"
        , peepholeTier7B3 [IStLoc 0, IStLoc 1]
          == [IStLoc 0, IStLoc 1])
      , ("branch-other-label-kept"
        , peepholeTier7B3 [IBeq (Label "a"), ILabel (Label "b")]
          == [IBeq (Label "a"), ILabel (Label "b")])
      , ("brtrue-other-label-kept"
        , peepholeTier7B3 [IBrTrue (Label "a"), ILabel (Label "b")]
          == [IBrTrue (Label "a"), ILabel (Label "b")])
      , ("switch-nonempty-kept"
        , peepholeTier7B3 [ISwitch [Label "a"]]
          == [ISwitch [Label "a"]])
      , ("isinst-bare-kept"
        , peepholeTier7B3 [IIsInst TInt32] == [IIsInst TInt32])
      ] ++ condChecks
    positive :: [Check]
    positive =
      [ ("dead-locals-found"
        , deadLocalsB7 (localMethod "m" TVoid
            [CilLocal TInt32 False, CilLocal TString False]
            [ILdcI4 3, IStLoc 0, ILdLoc 0, IRet]) == [1])
      , ("dead-locals-none"
        , deadLocalsB7 (localMethod "m" TInt32 [CilLocal TInt32 False]
            [ILdLoc 0, IRet]) == [])
      , ("prune-renumbers"
        , pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False, CilLocal TString False,
             CilLocal TInt32 False]
            [ILdcI4 3, IStLoc 2, ILdLoc 2, IRet])
          == Right (localMethod "m" TInt32 [CilLocal TInt32 False]
              [ILdcI4 3, IStLoc 0, ILdLoc 0, IRet]))
      , ("prune-noop"
        , let m = localMethod "m" TInt32 [CilLocal TInt32 False]
                [ILdLoc 0, IRet]
          in pruneDeadLocalsB7 m == Right m)
      , ("prune-all-dead"
        , case pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False] [ILdcI4 1, IRet]) of
            Right m -> metLocals m == []
            Left _msg -> False)
      , ("optmethod-spill"
        , optMethodTier7B3 (localMethod "Spill7" TInt32
            [CilLocal TInt32 False]
            [ILdcI4 7, IDup, IStLoc 0, IPop, ILdLoc 0, IRet])
          == Right (localMethod "Spill7" TInt32 [CilLocal TInt32 False]
              [ILdcI4 7, IStLoc 0, ILdLoc 0, IRet]))
      , ("savings-spill-exact"
        , peepholeSavingsTier7B3
            [ILdcI4 7, IDup, IStLoc 0, IPop, ILdLoc 0, IRet]
            [ILdcI4 7, IStLoc 0, ILdLoc 0, IRet] == 2)
      , ("savings-cond-exact"
        , peepholeSavingsTier7B3
            [ILdcI4 5, ILdcI4 5, IBeq (Label "t")
            , ILabel (Label "t"), IRet]
            [ILdcI4 5, ILdcI4 5, IPop, IPop, ILabel (Label "t"), IRet]
          == -1)
      , ("optbody-idempotent"
        , let once = optBodyTier7B3
                [ILdcI4 7, IDup, IStLoc 0, IPop, ILdLoc 0
                , ILdcI4 5, ILdcI4 5, IBeq (Label "t")
                , ILabel (Label "t"), IRet]
          in optBodyTier7B3 once == once)
      ]
    negative :: [Check]
    negative =
      [ ("prune-range-stloc"
        , isLeftE (pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False] [IStLoc 5, IRet])))
      , ("prune-range-ldloc"
        , isLeftE (pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False] [ILdLoc 1, IRet])))
      , ("prune-range-ldloca"
        , isLeftE (pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False] [ILdLocA 7, IRet])))
      , ("prune-volatile-range"
        , isLeftE (pruneDeadLocalsB7 (localMethod "m" TInt32
            [CilLocal TInt32 False] [IVolatile (IStLoc 4), IRet])))
      ]

-- | Tail leg: regression (verifiable prefixes survive, the rest are
-- normalized), positive (the gate accepts verifiable shapes),
-- negative (every unverifiable prefix is refused).
legTail :: [Check]
legTail = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("tail-call-kept"
        , tightenTailB7 [ITail (ICall tailSite), IRet]
          == [ITail (ICall tailSite), IRet])
      , ("tail-callvirt-kept"
        , tightenTailB7 [ITail (ICallVirt tailSite), IRet]
          == [ITail (ICallVirt tailSite), IRet])
      , ("tail-noncall-stripped"
        , tightenTailB7 [ITail IAdd, IRet] == [IAdd, IRet])
      , ("tail-nonterminal-stripped"
        , tightenTailB7 [ITail (ICall tailSite), ILdcI4 1, IRet]
          == [ICall tailSite, ILdcI4 1, IRet])
      , ("tail-trailing-stripped"
        , tightenTailB7 [ITail (ICall tailSite)] == [ICall tailSite])
      , ("tail-nop-stripped"
        , tightenTailB7 [ITail INop, IRet] == [INop, IRet])
      , ("tighten-idempotent"
        , let once = tightenTailB7
                [ITail (ICall tailSite), IRet, ITail IAdd, IRet]
          in tightenTailB7 once == once)
      , ("tighten-output-passes"
        , isRightE (checkTailPrefixB7 (tightenTailB7
            [ITail (ICall tailSite), IRet, ITail IAdd, IRet
            , ITail (ICall tailSite), ILdcI4 1, IRet])))
      ]
    positive :: [Check]
    positive =
      [ ("gate-terminal-call"
        , isRightE (checkTailPrefixB7 [ITail (ICall tailSite), IRet]))
      , ("gate-terminal-callvirt"
        , isRightE (checkTailPrefixB7 [ITail (ICallVirt tailSite), IRet]))
      , ("gate-tail-free"
        , isRightE (checkTailPrefixB7 [ILdcI4 1, IRet]))
      , ("gate-empty", isRightE (checkTailPrefixB7 []))
      , ("optbody-keeps-tail"
        , optBodyTier7B3 [ITail (ICall tailSite), IRet]
          == [ITail (ICall tailSite), IRet])
      ]
    negative :: [Check]
    negative =
      [ ("gate-tail-add"
        , isLeftE (checkTailPrefixB7 [ITail IAdd, IRet]))
      , ("gate-nonterminal"
        , isLeftE (checkTailPrefixB7
            [ITail (ICall tailSite), ILdcI4 1, IRet]))
      , ("gate-trailing"
        , isLeftE (checkTailPrefixB7 [ITail (ICall tailSite)]))
      , ("gate-tail-ret"
        , isLeftE (checkTailPrefixB7 [ITail IRet, IRet]))
      , ("gate-tail-nop"
        , isLeftE (checkTailPrefixB7 [ITail INop, IRet]))
      ]

-- | DLL leg: regression (the Tier7-optimized fixture assembly emits,
-- verifies, and simulates identically), positive (the optimized
-- image is smaller and every kernel simulates), negative (truncated
-- and empty images fail closed).
legDll :: ByteString -> ByteString -> [Check]
legDll dll optDll = regression ++ positive ++ negative
  where
    regression :: [Check]
    regression =
      [ ("opt-emits", isRightE (optAssemblyTier7B3 tier7Asm))
      , ("opt-verifies", isRightE (verifyDll optDll))
      , ("opt-sim-const", evalInt optDll "Const42" 42)
      , ("opt-sim-spill", evalInt optDll "Spill7" 7)
      , ("opt-sim-reload", evalInt optDll "Reload7" 7)
      , ("opt-sim-cond", evalInt optDll "CondBeq42" 42)
      , ("opt-sim-dead", evalInt optDll "DeadLoc3" 3)
      , ("opt-spill-exact"
        , lookupBody optAsm "Spill7"
          == [ILdcI4 7, IStLoc 0, ILdLoc 0, IRet])
      , ("opt-reload-exact"
        , lookupBody optAsm "Reload7"
          == [ILdcI4 7, IStLoc 0, ILdLoc 0, IRet])
      , ("opt-dead-locals", lookupLocalCount optAsm "DeadLoc3" == 1)
      ]
      where
        optAsm :: CilAssembly
        optAsm = case optAssemblyTier7B3 tier7Asm of
          Right a -> a
          Left _msg -> tier7Asm
    positive :: [Check]
    positive =
      [ ("dll-verifies", isRightE (verifyDll dll))
      , ("sim-const", evalInt dll "Const42" 42)
      , ("sim-spill", evalInt dll "Spill7" 7)
      , ("sim-reload", evalInt dll "Reload7" 7)
      , ("sim-cond", evalInt dll "CondBeq42" 42)
      , ("sim-dead", evalInt dll "DeadLoc3" 3)
      , ("opt-shrinks"
        , totalInstr optAsm < totalInstr tier7Asm)
      ]
      where
        optAsm :: CilAssembly
        optAsm = case optAssemblyTier7B3 tier7Asm of
          Right a -> a
          Left _msg -> tier7Asm
        totalInstr :: CilAssembly -> Int
        totalInstr asm = sum
          [ length (metBody m) | td <- caTypes asm, m <- tdMethods td ]
    negative :: [Check]
    negative =
      [ ("truncated-refused", isLeftE (verifyDll (BS.take 64 dll)))
      , ("empty-refused", isLeftE (verifyDll BS.empty))
      ]

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Expected total assertion count (kept exact: the triad asserts it).
expectedAsserts :: Int
expectedAsserts = 48 + 42 + 18 + 19

-- | Write the Tier7-optimized fixture DLL (live @ilverify@ input).
emitTier7Dll :: FilePath -> IO ()
emitTier7Dll path = case optAssemblyTier7B3 tier7Asm of
  Left msg -> do
    putStrLn ("FAIL mb-clr-tier7-b3-emit: " ++ msg)
    exitFailure
  Right optAsm -> case writeDll optAsm of
    Left msg -> do
      putStrLn ("FAIL mb-clr-tier7-b3-emit: " ++ msg)
      exitFailure
    Right dll -> do
      BS.writeFile path dll
      putStrLn ("emit: " ++ path ++ " bytes=" ++ show (BS.length dll))

-- | Run the four triad legs and check the exact tally.
runTally :: IO ()
runTally = do
  (a1, f1) <- runLeg "mb-clr-tier7-b3-builders" legBuilders
  (a2, f2) <- runLeg "mb-clr-tier7-b3-peephole" legPeephole
  (a3, f3) <- runLeg "mb-clr-tier7-b3-tail" legTail
  dll <- case writeDll tier7Asm of
    Left why -> do
      putStrLn ("FAIL mb-clr-tier7-b3-dll:emit: " ++ why)
      exitFailure
    Right out -> return out
  optDll <- case optAssemblyTier7B3 tier7Asm >>= writeDll of
    Left why -> do
      putStrLn ("FAIL mb-clr-tier7-b3-dll:opt-emit: " ++ why)
      exitFailure
    Right out -> return out
  (a4, f4) <- runLeg "mb-clr-tier7-b3-dll" (legDll dll optDll)
  let total = a1 + a2 + a3 + a4
      failed = f1 + f2 + f3 + f4
  putStrLn ("tally: asserts=" ++ show total ++ " failed=" ++ show failed)
  if failed /= 0 || total /= expectedAsserts
    then exitFailure
    else exitSuccess

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    ["--emit", path] -> emitTier7Dll path
    [] -> runTally
    _other -> do
      putStrLn ("usage: mb-clr-tier7-b3-check [--emit <dll>]: "
        ++ show _other)
      exitFailure
