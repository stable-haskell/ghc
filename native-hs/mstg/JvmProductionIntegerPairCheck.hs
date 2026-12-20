-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned pair workers @integerQuotRem#@ (opcode 0) /
-- @integerDivMod#@ (opcode 1) in 'JvmProductionLower.lowerAppTail',
-- through the public emitter only: bytes must link
-- @IntegerFastOps.evalPairBoundedToScratch@ for admitted
-- two-reference shapes, never for declined ones, and never the
-- unbounded predecessor (which would run an oversized or padded
-- raw-limb scan or division synchronously past the trial poll).
-- No Java runs here; the coordinator's generated-program legs
-- discriminate opcode (truncating vs flooring) and lane order.
--
-- * Regression (base 90f1d3205): @integerQuotRem#@ in the pinned
--   @MMultiAlt 2@ \/ @(#,#)@ case emitted no pair linkage ("+"
--   legs fail pre-fix for exactly that reason).
-- * Regression (base 975345406): an operand whose 'lowerRArg' load
--   allocates a @Pap@ (a local @LFun@ operand, or an unlocated
--   top-level code operand) linked the speculative trial, so a
--   runtime miss paid a second allocation on the general call.
--   Both operand legs fail pre-fix for exactly that reason and
--   must decline cleanly afterwards.
-- * Regression (base f2d86986e): the admitted legs linked the
--   unbounded pair helper, whose raw-limb entry had no cap, so a
--   huge or padded operand could be scanned and divided
--   synchronously after the poll gate with no second poll. Every
--   positive leg below fails pre-fix (bounded name absent,
--   unbounded name present) and must link only the bounded entry
--   afterwards; every negative leg must link neither.
-- * Positive: both workers link; a client with no local @Integer@
--   rows links through triggered archive rows.
-- * Negative: shadowed callee, linked sibling, spoofed unit,
--   literal actual, single-reference position, allocating
--   operands never link. Declines are pinned exactly: a clean
--   decline (compiles, no pair linkage) or the specific refusal
--   the untouched general path raises for that shape; an
--   arbitrary 'Left' never passes.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionIntegerPairCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower
  ( lowerProductionArchive, lowerProductionArchiveWith )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

intMod :: String
intMod = "GHC.Internal.Bignum.Integer"

intId :: String -> String -> MstgIdent
intId ns n = MstgIdent (Just "ghc-internal") (Just intMod) ns n Nothing Nothing

worker :: String -> MstgIdent
worker = intId "v"

isCon, ipCon, inCon, integerTy, tupleCon, tupleTy :: MstgIdent
isCon = intId "d" "IS"; ipCon = intId "d" "IP"; inCon = intId "d" "IN"
integerTy = intId "t" "Integer"
tupleCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
tupleTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "(,)" Nothing Nothing

pairNames :: [String]
pairNames = ["integerQuotRem#", "integerDivMod#"]

intCtors :: [MstgDataCon]
intCtors =
  [ MstgDataCon isCon integerTy 1 1 (FieldReps [MstgRep "int"])
  , MstgDataCon ipCon integerTy 2 1 (FieldReps [MstgRep "unlifted"])
  , MstgDataCon inCon integerTy 3 1 (FieldReps [MstgRep "unlifted"]) ]

tupleCtor :: MstgDataCon
tupleCtor = MstgDataCon tupleCon tupleTy 1 2 (UnboxedLayout "tuple")

intTyCons :: [MstgTyCon]
intTyCons =
  [ MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]
  , MstgTyCon tupleTy [(tupleCon, 1)] ]

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

local :: String -> Integer -> MstgIdent
local n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

xId, yId, qId, rId, dsId :: MstgIdent
xId = local "x" 0; yId = local "y" 1
qId = local "ipv" 2; rId = local "ipv1" 3; dsId = local "ds" 4

fId, aId :: MstgIdent
fId = local "operandFun" 5; aId = local "operandFunArg" 6

-- | Pinned pair worker definition: @name x y = (# x, y #)@ over two
-- lifted result reps.
pairWorkerBind :: String -> MstgBind
pairWorkerBind name = MstgBind (binder (worker name) ["lifted", "lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder xId ["lifted"], binder yId ["lifted"]]
    (MUnboxedReturn tupleCon [MVarArg xId, MVarArg yId])
    (Just [MstgRep "lifted", MstgRep "lifted"]) Nothing)

provider :: MstgModule
provider = MstgModule
  { mstgUnit = "ghc-internal", mstgName = intMod, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors ++ [tupleCtor]
  , mstgTyCons = intTyCons
  , mstgExternals = []
  , mstgItems = [MBindGroup False (map pairWorkerBind pairNames)] }

clientId :: MstgIdent
clientId = MstgIdent (Just "main") (Just "IntPairClient") "v" "entry" Nothing Nothing

-- | The pinned real shape: @case callee a b of (# q, r #) -> q@ with
-- the case binder @ds@ over @["lifted","lifted"]@, multi-alt 2.
pairCase :: MstgIdent -> [MstgArg] -> MstgExpr
pairCase callee args = MCase (MApp callee args)
  (binder dsId ["lifted", "lifted"]) (MMultiAlt 2)
  [MstgAlt (MDataAlt tupleCon)
     [binder qId ["lifted"], binder rId ["lifted"]] (MVar qId)]

clientWith :: [MstgDataCon] -> [MstgTyCon] -> MstgExpr -> MstgModule
clientWith ctors tyCons body = MstgModule
  { mstgUnit = "main", mstgName = "IntPairClient", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = ctors, mstgTyCons = tyCons, mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder clientId ["lifted"])
      (MClosure "reentrant" "dont-care" []
        [binder xId ["lifted"], binder yId ["lifted"]]
        body (Just [MstgRep "lifted"]) Nothing)

client :: MstgExpr -> MstgModule
client = clientWith (intCtors ++ [tupleCtor]) intTyCons

-- | No local @Integer@ rows: admitted only through triggered rows.
clientNoIntCtors :: MstgExpr -> MstgModule
clientNoIntCtors = clientWith [tupleCtor] [MstgTyCon tupleTy [(tupleCon, 1)]]

bytesOfClasses :: [(String, BS.ByteString)] -> String
bytesOfClasses classes =
  map (toEnum . fromIntegral) (concatMap (BS.unpack . snd) classes)

archiveFrom :: MstgModule -> MstgModule -> Either String String
archiveFrom prov cli = do
  (_, jar) <- lowerProductionArchive [prov]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot [cli]
  Right (bytesOfClasses classes)

archiveClient :: MstgExpr -> Either String String
archiveClient body = archiveFrom provider (client body)

linkedClient :: MstgExpr -> Either String String
-- Compile both modules as peers. The client consumes lifted arguments,
-- so the Int# -> Int# standalone entry would reject it before lowering.
linkedClient body = do
  (classes, _) <- lowerProductionArchive [provider, client body]
  Right (bytesOfClasses classes)

hasPair :: Either String String -> Bool
hasPair (Right text) =
  "ghcjvm/rts/IntegerFastOps" `isInfixOf` text
    && "evalPairBoundedToScratch" `isInfixOf` text
    && not ("evalPairToScratch" `isInfixOf` text)
    && not ("evalBinaryOrNull" `isInfixOf` text)
hasPair (Left _) = False

-- | Clean decline: the module compiles through the untouched
-- general call with no pair linkage anywhere, bounded or unbounded.
declinedCleanly :: Either String String -> Bool
declinedCleanly (Right text) =
  not ("evalPairBoundedToScratch" `isInfixOf` text)
    && not ("evalPairToScratch" `isInfixOf` text)
declinedCleanly (Left _) = False

-- | Matching refusal: compilation fails with exactly the refusal
-- the untouched general path raises for this shape (the needle is
-- a substring of that refusal), never an arbitrary 'Left'.
refusedWith :: String -> Either String String -> Bool
refusedWith needle (Left why) = needle `isInfixOf` why
refusedWith _ (Right _) = False

bothVars :: [MstgArg]
bothVars = [MVarArg xId, MVarArg yId]

pairBody :: String -> MstgExpr
pairBody name = pairCase (worker name) bothVars

shadowBody :: MstgExpr
shadowBody = MLet False
  [MstgBind (binder (worker "integerQuotRem#") ["lifted", "lifted"])
     (MClosure "reentrant" "dont-care" []
       [binder xId ["lifted"], binder yId ["lifted"]]
       (MUnboxedReturn tupleCon [MVarArg xId, MVarArg yId])
       (Just [MstgRep "lifted", MstgRep "lifted"]) Nothing)]
  (pairBody "integerQuotRem#")

spoofBody :: MstgExpr
spoofBody = pairCase
  (MstgIdent (Just "ghc-interna1") (Just intMod) "v" "integerQuotRem#" Nothing Nothing)
  bothVars

-- | Allocating operand, lexical shape: @f@ is a capture-free local
-- closure (@\\a -> a@), so the let binds it @LFun@ and 'lowerRArg'
-- materialises a fresh @Pap@ for it on every load. The pair leg
-- must decline before that load; pre-fix it linked the trial
-- (and paid a second @Pap@ on the general call after a miss).
funOperandBody :: MstgExpr
funOperandBody = MLet False
  [MstgBind (binder fId ["lifted"])
     (MClosure "reentrant" "dont-care" []
       [binder aId ["lifted"]]
       (MVar aId)
       (Just [MstgRep "lifted"]) Nothing)]
  (pairCase (worker "integerQuotRem#") [MVarArg fId, MVarArg yId])

-- | Allocating operand, top-level shape: the other pair worker
-- itself as an unlocated code operand. No lexical location and
-- no statics slot (functions fill no slot), so 'lowerRArg'
-- resolves the import and materialises a fresh @Pap@ per load.
-- The pair leg must decline before that load.
topOperandBody :: MstgExpr
topOperandBody = pairCase (worker "integerDivMod#")
  [MVarArg (worker "integerQuotRem#"), MVarArg yId]

checks :: [(String, Bool)]
checks =
  [ ("+" ++ name ++ "-pairfastlink", hasPair (archiveClient (pairBody name)))
  | name <- pairNames ]
  ++ [ ("+triggered-ctor-rows"
       , hasPair (archiveFrom provider (clientNoIntCtors (pairBody "integerDivMod#")))) ]
  ++ [ ("-shadowed-callee", declinedCleanly (archiveClient shadowBody))
     , ("-linked-sibling"
       , declinedCleanly (linkedClient (pairBody "integerQuotRem#")))
     , ("-literal-actual"
       , declinedCleanly (archiveClient (pairCase (worker "integerQuotRem#")
           [MVarArg xId, MLitArg (NumberLit "int" "1")])))
     , ("-single-ref-position"
       , refusedWith "result shape mismatch in tail call"
           (archiveClient (MApp (worker "integerQuotRem#") bothVars)))
     , ("-spoofed-unit"
       , refusedWith "unknown import (Just \"ghc-interna1\",Just \"GHC.Internal.Bignum.Integer\",\"integerQuotRem#\")"
           (archiveClient spoofBody))
     , ("-fun-operand-as-pap"
       , declinedCleanly (archiveClient funOperandBody))
     , ("-topcode-operand-as-pap"
       , declinedCleanly (archiveClient topOperandBody))
     ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveClient (pairBody "integerQuotRem#") of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmProductionIntegerPairCheck ok=" ++ show (length checks))
