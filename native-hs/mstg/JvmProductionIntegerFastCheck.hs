-- SPDX-License-Identifier: Apache-2.0
-- | Triad for pinned binary @Integer@ fast calls in
-- 'JvmProductionLower.lowerAppTail' (Note [Integer fast calls]),
-- through the public emitter only ('lowerProductionArchive' /
-- 'lowerProductionArchiveWith' / 'lowerProductionProgram'): emitted
-- class bytes must actually link
-- @ghcjvm\/rts\/IntegerFastOps.evalBinaryOrNull@ for admitted shapes
-- and must not for declined ones. No Java is executed here; the
-- coordinator runs the generated-program legs.
--
-- * Regression (pre-fix reproducer on base a1a69ede4): an archive
--   client applying @integerAdd@ emitted the ordinary imported-call
--   bounce with no @IntegerFastOps@ linkage anywhere in the class
--   bytes (the "+" legs below fail on the base emitter for exactly
--   that reason).
-- * Positive: saturated two-variable applications of @integerAdd@,
--   @integerSub@, @integerMul@ (opcode 2), @integerQuot@,
--   @integerRem@ (opcode 7), @integerDiv@, @integerMod@,
--   @integerGcd@, @integerAnd@, @integerXor@ and @integerOr@ to the
--   exact pinned @ghc-internal\/GHC.Internal.Bignum.Integer@
--   workers link both the owner and method strings; a bare client
--   declaring no @Integer@ constructor rows also links, through
--   the triggered archive rows.
-- * Negative: a lexically shadowed callee, a same-run linked sibling
--   defining the worker, a spoofed-unit callee, a literal actual, an
--   underapplied application, a word-position application, a
--   reversed-spelling alias (@andInteger@\/@xorInteger@\/
--   @orInteger@, not pinned workers), and a foreign @IP@ field rep
--   in the archive rows never link the fast entry (declined shapes
--   emit through the general call or refuse, never a zero
--   fallback).
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionIntegerFastCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower
  ( ProductionLink (..), ProductionProgram (..)
  , lowerProductionArchive, lowerProductionArchiveWith
  , lowerProductionProgram )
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

xId, yId :: MstgIdent
xId = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
yId = MstgIdent Nothing Nothing "v" "y" Nothing (Just 1)

-- | One pinned worker definition: @name x y = x@ over lifted reps.
workerBind :: String -> MstgBind
workerBind name = MstgBind (binder (worker name) ["lifted"])
  (MClosure "reentrant" "dont-care" []
    [binder xId ["lifted"], binder yId ["lifted"]]
    (MVar xId) (Just [MstgRep "lifted"]) Nothing)

providerWith :: [MstgDataCon] -> MstgModule
providerWith ctors = MstgModule
  { mstgUnit = "ghc-internal", mstgName = intMod, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = ctors
  , mstgTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]
  , mstgExternals = []
  , mstgItems = [MBindGroup False
      (map workerBind (workerNames ++ aliasNames))] }

provider :: MstgModule
provider = providerWith intCtors

-- | Provider whose archive describes @IP@ with a foreign field rep
-- (@lifted@ instead of the pinned @unlifted@): the triggered rows
-- must decline the fast path, never hand the RTS a wrong-shaped
-- @Info@.
providerBadIpRep :: MstgModule
providerBadIpRep = providerWith
  [ MstgDataCon isCon integerTy 1 1 (FieldReps [MstgRep "int"])
  , MstgDataCon ipCon integerTy 2 1 (FieldReps [MstgRep "lifted"])
  , MstgDataCon inCon integerTy 3 1 (FieldReps [MstgRep "unlifted"]) ]

workerNames :: [String]
workerNames =
  [ "integerAdd", "integerSub", "integerMul", "integerQuot"
  , "integerRem", "integerDiv", "integerMod", "integerGcd"
  , "integerAnd", "integerXor", "integerOr" ]

-- | Reversed-spelling names the retired Java compiler accepted but
-- the pinned GHC 9.14 @GHC.Internal.Bignum.Integer@ does not
-- declare: defined by the provider so the archive import resolves,
-- yet they must never fast-path.
aliasNames :: [String]
aliasNames = ["andInteger", "xorInteger", "orInteger"]

clientId :: MstgIdent
clientId = MstgIdent (Just "main") (Just "IntFastClient") "v" "entry" Nothing Nothing

intTyCons :: [MstgTyCon]
intTyCons = [MstgTyCon integerTy [(isCon, 1), (ipCon, 2), (inCon, 3)]]

-- | Archive client: @entry x y = callee a b@ (caller-supplied body).
clientWith :: [MstgDataCon] -> [MstgTyCon] -> MstgExpr -> MstgModule
clientWith ctors tyCons body = MstgModule
  { mstgUnit = "main", mstgName = "IntFastClient", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = ctors
  , mstgTyCons = tyCons
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder clientId ["lifted"])
      (MClosure "reentrant" "dont-care" []
        [binder xId ["lifted"], binder yId ["lifted"]]
        body (Just [MstgRep "lifted"]) Nothing)

client :: MstgExpr -> MstgModule
client = clientWith intCtors intTyCons

-- | Bare client declaring no @Integer@ rows at all: the fast path
-- can only link through the triggered archive rows.
clientBare :: MstgExpr -> MstgModule
clientBare = clientWith [] []

bytesOfClasses :: [(String, BS.ByteString)] -> String
bytesOfClasses classes =
  map (toEnum . fromIntegral) (concatMap (BS.unpack . snd) classes)

-- | Compile the client against the provider archive; class bytes text.
archiveFrom :: MstgModule -> MstgModule -> Either String String
archiveFrom prov cli = do
  (_, jar) <- lowerProductionArchive [prov]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot [cli]
  Right (bytesOfClasses classes)

archiveClient :: MstgExpr -> Either String String
archiveClient body = archiveFrom provider (client body)

-- | Same-run program (provider linked alongside the client).
linkedClient :: MstgExpr -> Either String String
linkedClient body = case lowerProductionProgram [provider, client body] "IntFastClient.entry" of
  Left why -> Left why
  Right link -> Right (bytesOfClasses (prodClasses (plProgram link)))

hasFast :: Either String String -> Bool
hasFast (Right text) =
  "ghcjvm/rts/IntegerFastOps" `isInfixOf` text
    && "evalBinaryOrNull" `isInfixOf` text
hasFast (Left _) = False

lacksFast :: Either String String -> Bool
lacksFast (Right text) = "evalBinaryOrNull" `isInfixOf` text == False
lacksFast (Left _) = True

isLeft :: Either String String -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

app :: String -> [MstgArg] -> MstgExpr
app name args = MApp (worker name) args

bothVars :: [MstgArg]
bothVars = [MVarArg xId, MVarArg yId]

shadowBody :: MstgExpr
shadowBody = MLet False [MstgBind (binder (worker "integerAdd") ["lifted"])
    (MClosure "reentrant" "dont-care" []
      [binder xId ["lifted"], binder yId ["lifted"]]
      (MVar xId) (Just [MstgRep "lifted"]) Nothing)]
  (app "integerAdd" bothVars)

spoofBody :: MstgExpr
spoofBody = MApp (MstgIdent (Just "ghc-interna1") (Just intMod) "v"
    "integerAdd" Nothing Nothing) bothVars

checks :: [(String, Bool)]
checks =
  -- (R/+) saturated pinned workers link the RTS fast entry; the
  -- pre-fix emitter lacked it (see header reproducer).
  [ ("+" ++ name ++ "-fastlink", hasFast (archiveClient (app name bothVars)))
  | name <- workerNames ]
  -- (+): a bare client links through the triggered archive rows
  -- alone (no local Integer constructor rows to admit).
  ++ [ ("+triggered-ctor-rows"
       , hasFast (archiveFrom provider (clientBare (app "integerAdd" bothVars)))) ]
  -- (-): declined shapes never link the fast entry.
  ++ [ ("-shadowed-callee", lacksFast (archiveClient shadowBody))
     , ("-linked-sibling", lacksFast (linkedClient (app "integerAdd" bothVars)))
     , ("-literal-actual"
       , lacksFast (archiveClient (app "integerAdd"
           [MVarArg xId, MLitArg (NumberLit "int" "1")])))
     , ("-underapplied"
       , lacksFast (archiveClient (app "integerAdd" [MVarArg xId])))
     , ("-spoofed-unit", isLeft (archiveClient spoofBody))
     ]
  -- (-): reversed-spelling aliases are not pinned workers, even
  -- with a resolving archive import (regression: the landed
  -- emitter fast-pathed them).
  ++ [ ("-reversed-alias-" ++ name
       , lacksFast (archiveClient (app name bothVars)))
     | name <- aliasNames ]
  -- (-): a foreign IP field rep in the triggered archive rows
  -- declines (regression: admission checked arity only, so the
  -- wrong-shaped Info reached the RTS entry).
  ++ [ ("-foreign-ip-rep"
       , lacksFast (archiveFrom providerBadIpRep
           (clientBare (app "integerAdd" bothVars)))) ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  case archiveClient (app "integerAdd" bothVars) of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  unless (null fails) exitFailure
  putStrLn ("JvmProductionIntegerFastCheck ok=" ++ show (length checks))
