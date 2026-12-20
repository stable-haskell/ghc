-- SPDX-License-Identifier: Apache-2.0
-- | Triad for scalar @IS@ elimination at confirmed @integerMul@
-- (Note [Scalar IS elimination] in 'JvmProductionLower'): a strict
-- @IS@ box over a signed word formal, feeding immediately a tail or
-- case-scrutinised @integerMul@ as its sole use, must link
-- @ghcjvm\/rts\/IntegerFastOps.evalMulScalarOrNull@ (and not the
-- boxed-box trial) through the public emitter only
-- ('lowerProductionArchive' / 'lowerProductionArchiveWith'). The
-- installed differential separately runs the resulting bytecode.
--
-- * Regression (pre-fix reproducer on base e7111b548): the same
--   clients emit the strict @IS@ construction plus
--   @evalBinaryOrNull@ linkage and never @evalMulScalarOrNull@, so
--   every "+" leg below fails on the base emitter.
-- * Positive: scalar-first and scalar-second tail applications and
--   reference-case scrutinees of the exact pinned @integerMul@ over
--   an @int@ formal link the scalar entry with no boxed-box trial.
-- * Negative (declines never link the scalar entry; the box is
--   constructed and the ordinary trial\/general call runs, or the
--   shape refuses): an unsigned @word@ scalar formal, a box used
--   twice, a box captured by a nested thunk, a lexically shadowed
--   @integerMul@, @integerAdd@ in place of @integerMul@, a literal
--   @IS@ payload, and a spoofed @IS@ identity.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmScalarMulCheck.hs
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
isCon, ipCon, inCon, integerTy :: MstgIdent
isCon = intId "d" "IS"; ipCon = intId "d" "IP"; inCon = intId "d" "IN"
integerTy = intId "t" "Integer"

intCtors :: [MstgDataCon]
intCtors =
  [ MstgDataCon isCon integerTy 1 1 (FieldReps [MstgRep "int"])
  , MstgDataCon ipCon integerTy 2 1 (FieldReps [MstgRep "unlifted"])
  , MstgDataCon inCon integerTy 3 1 (FieldReps [MstgRep "unlifted"]) ]

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing

scalarId, yId, boxId, resId, thunkId, xId :: MstgIdent
scalarId = MstgIdent Nothing Nothing "v" "s" Nothing (Just 0)
yId = MstgIdent Nothing Nothing "v" "y" Nothing (Just 1)
boxId = MstgIdent Nothing Nothing "v" "box" Nothing (Just 2)
resId = MstgIdent Nothing Nothing "v" "res" Nothing (Just 3)
thunkId = MstgIdent Nothing Nothing "v" "t" Nothing (Just 4)
xId = MstgIdent Nothing Nothing "v" "x" Nothing (Just 5)

-- | One pinned worker definition: @name x y = x@ over lifted reps.
workerBind :: String -> MstgBind
workerBind name = MstgBind (binder (worker name) ["lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder xId ["lifted"], binder yId ["lifted"]]
    (MVar xId) (Just [MstgRep "lifted"]) Nothing)

provider :: MstgModule
provider = MstgModule
  { mstgUnit = "ghc-internal", mstgName = intMod, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False
      (map workerBind ["integerMul", "integerAdd"])] }

clientId :: MstgIdent
clientId = MstgIdent (Just "main") (Just "ScalarClient") "v" "entry" Nothing Nothing

-- | Archive client: @entry s y = body@ with caller-supplied scalar
-- formal rep and body.
clientWith :: String -> MstgExpr -> MstgModule
clientWith scalarRep body = MstgModule
  { mstgUnit = "main", mstgName = "ScalarClient", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = intCtors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder clientId ["lifted"])
      (MClosure "reentrant" "dont-care" []
        [binder scalarId [scalarRep], binder yId ["lifted"]]
        body (Just [MstgRep "lifted"]) Nothing)

bytesOfClasses :: [(String, BS.ByteString)] -> String
bytesOfClasses classes =
  map (toEnum . fromIntegral) (concatMap (BS.unpack . snd) classes)

archiveClient :: String -> MstgExpr -> Either String String
archiveClient scalarRep body = do
  (_, jar) <- lowerProductionArchive [provider]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot
    [clientWith scalarRep body]
  Right (bytesOfClasses classes)

hasScalar :: Either String String -> Bool
hasScalar (Right text) =
  "evalMulScalarOrNull" `isInfixOf` text
    && not ("evalBinaryOrNull" `isInfixOf` text)
hasScalar (Left _) = False

lacksScalar :: Either String String -> Bool
lacksScalar (Right text) = not ("evalMulScalarOrNull" `isInfixOf` text)
lacksScalar (Left _) = False

noScalarOrRefusal :: Either String String -> Bool
noScalarOrRefusal (Left _) = True
noScalarOrRefusal ok = lacksScalar ok

boxBind :: MstgIdent -> MstgArg -> MstgBind
boxBind con arg = MstgBind (binder boxId ["lifted"])
  (MConRhs "dont-care" con [arg] Nothing)

scalarBox :: MstgBind
scalarBox = boxBind isCon (MVarArg scalarId)

spoofBox :: MstgBind
spoofBox = boxBind (MstgIdent (Just "ghc-interna1") (Just intMod)
  "d" "IS" Nothing Nothing) (MVarArg scalarId)

literalBox :: MstgBind
literalBox = boxBind isCon (MLitArg (NumberLit "int" "7"))

mulApp :: [MstgArg] -> MstgExpr
mulApp = MApp (worker "integerMul")

tailBoxFirst, tailScalarSecond, scrutBoxFirst, scrutScalarSecond :: MstgExpr
tailBoxFirst = MLet False [scalarBox]
  (mulApp [MVarArg boxId, MVarArg yId])
tailScalarSecond = MLet False [scalarBox]
  (mulApp [MVarArg yId, MVarArg boxId])
scrutBoxFirst = MLet False [scalarBox]
  (MCase (mulApp [MVarArg boxId, MVarArg yId]) (binder resId ["lifted"])
    (MAlgAlt integerTy) [MstgAlt MDefaultAlt [] (MVar resId)])
scrutScalarSecond = MLet False [scalarBox]
  (MCase (mulApp [MVarArg yId, MVarArg boxId]) (binder resId ["lifted"])
    (MAlgAlt integerTy) [MstgAlt MDefaultAlt [] (MVar resId)])

-- The scrutinee alone does not establish single use. In this
-- case the continuation needs the input box even on a fast hit.
liveInArm :: MstgExpr
liveInArm = MLet False [scalarBox]
  (MCase (mulApp [MVarArg boxId, MVarArg yId]) (binder resId ["lifted"])
    (MAlgAlt integerTy) [MstgAlt MDefaultAlt [] (MVar boxId)])

twoUseBody, capturedBody, shadowBody, addBody :: MstgExpr
twoUseBody = MLet False [scalarBox]
  (mulApp [MVarArg boxId, MVarArg boxId])
capturedBody = MLet False [scalarBox]
  (MLet False [MstgBind (binder thunkId ["lifted"])
    (MClosure "updatable" "dont-care" [boxId, yId] []
      (mulApp [MVarArg boxId, MVarArg yId]) (Just [MstgRep "lifted"]) Nothing)]
    (MVar thunkId))
shadowBody = MLet False [scalarBox]
  (MLet False [MstgBind (binder (worker "integerMul") ["lifted"])
      (MClosure "reentrant" "dont-care" []
        [binder xId ["lifted"], binder yId ["lifted"]]
        (MVar xId) (Just [MstgRep "lifted"]) Nothing)]
    (mulApp [MVarArg boxId, MVarArg yId]))
addBody = MLet False [scalarBox]
  (MApp (worker "integerAdd") [MVarArg boxId, MVarArg yId])

checks :: [(String, Bool)]
checks =
  -- (R/+) direct scalar hits link the scalar entry and never the
  -- boxed-box trial; the pre-fix emitter lacked the scalar entry
  -- (see header reproducer).
  [ ("+tail-box-first", hasScalar (archiveClient "int" tailBoxFirst))
  , ("+tail-scalar-second", hasScalar (archiveClient "int" tailScalarSecond))
  , ("+scrutinee-box-first", hasScalar (archiveClient "int" scrutBoxFirst))
  , ("+scrutinee-scalar-second"
    , hasScalar (archiveClient "int" scrutScalarSecond)) ]
  -- (-): declined shapes never link the scalar entry.
  ++ [ ("-unsigned-scalar"
       , lacksScalar (archiveClient "word" tailBoxFirst))
     , ("-live-in-arm", lacksScalar (archiveClient "int" liveInArm))
     , ("-box-used-twice"
       , lacksScalar (archiveClient "int" twoUseBody))
     , ("-box-captured-by-thunk"
       , lacksScalar (archiveClient "int" capturedBody))
     , ("-shadowed-mul"
       , noScalarOrRefusal (archiveClient "int" shadowBody))
     , ("-integer-add"
       , lacksScalar (archiveClient "int" addBody))
     , ("-literal-scalar"
       , lacksScalar (archiveClient "int"
           (MLet False [literalBox]
             (mulApp [MVarArg boxId, MVarArg yId]))))
     , ("-spoofed-is"
       , noScalarOrRefusal (archiveClient "int"
           (MLet False [spoofBox]
             (mulApp [MVarArg boxId, MVarArg yId]))))
     ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveClient "int" capturedBody of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  case archiveClient "int" tailBoxFirst of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmScalarMulCheck ok=" ++ show (length checks))
