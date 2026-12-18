-- SPDX-License-Identifier: Apache-2.0
-- | Real-shape triad for nested self-join admission in
-- 'JvmProductionLower' @tailSelfApps@ (the three remaining
-- @Pap.unsafeSharingEnv@ knots in carry91 @Native@: @b104$direct@
-- @loop@, @b19$direct@ @go@ ord 2, @b58$direct@ @go@ ord 1).
-- Unlike the toy cells in JvmProductionRecursiveJoinCheck (nested
-- free list @[go]@ alone, one @int@ formal, body a bare application),
-- the measured nested joins carry the worker itself PLUS other
-- captures and a worker formal in the free list, take a void formal
-- beside a word formal, and tail-apply the worker only at the bottom
-- of a case chain. (R) that shape lowers Pap-free; pre-fix it kept
-- the Pap. (+) depth-2 likewise. (-) dead-end and scrutinee-suspended
-- nested twins keep the Pap.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionRecursiveJoinReal54Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "RecursiveJoinReal54Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
wId, fId, tokId, dwId :: MstgIdent
wId = loc "w" 6; fId = loc "f" 61; tokId = loc "tok" 24; dwId = loc "dw" 40
goId, dsId, ds1Id, vjId :: MstgIdent
goId = loc "go1" 0; dsId = loc "ds" 1; ds1Id = loc "ds1" 2; vjId = loc "void" 6
j1Id, jvId, j2Id, jv2Id, dwvId, dwv2Id :: MstgIdent
j1Id = loc "$j1" 1; jvId = loc "ipv9" 0; j2Id = loc "$j2" 76
jv2Id = loc "ipv10" 0; dwvId = loc "dwv" 900; dwv2Id = loc "dwv2" 901
plusW :: MstgIdent -> MstgIdent -> MstgExpr
plusW a b = MOp (MPrimOp "+#") [MVarArg a, MVarArg b] [MstgRep "int"] Nothing
satArgsW :: [MstgArg]
satArgsW = [MVarArg dsId, MVarArg ds1Id, MVarArg tokId]
satOuter :: MstgExpr
satOuter = MApp goId [ MLitArg (NumberLit "int" "3")
                     , MLitArg (NumberLit "word" "5"), MVarArg tokId ]
paramsR :: [MstgBinder]
paramsR = [binder wId ["int"], binder fId ["lifted"], binder tokId ["void"]]
-- Nested join body: two case layers (scrutinees a captured ref and
-- the join's own word formal) over the saturated tail self-app.
jBodyReal :: MstgIdent -> MstgIdent -> MstgExpr
jBodyReal jv dwv = MCase (MVar fId) (binder (loc "ds5" 902) ["lifted"]) MPolyAlt
  [ MstgAlt MDefaultAlt []
      (MCase (MVar jv) (binder dwv ["word"]) (MPrimAlt (MstgRep "word"))
        [ MstgAlt MDefaultAlt []
            (MApp goId [MVarArg dsId, MVarArg dwv, MVarArg tokId]) ]) ]
-- Real free list: captures w/f/tok, worker formal ds, and self go.
realFree :: [MstgIdent]
realFree = [wId, dsId, goId, fId, tokId]
jBindReal :: MstgIdent -> MstgIdent -> MstgIdent -> MstgExpr -> Maybe Bool -> MstgBind
jBindReal vid jid jv body de = MstgBind (binder jid ["lifted"])
  (MClosure "jumped-to" "current" realFree
    [binder vid [], binder jv ["word"]] body
    (Just [MstgRep "int"]) de)
goBindBody :: MstgExpr -> MstgBind
goBindBody body = MstgBind (binder goId ["lifted"])
  (MClosure "jumped-to" "dont-care" []
    [binder dsId ["int"], binder ds1Id ["word"], binder vjId ["void"]] body
    (Just [MstgRep "int"]) Nothing)
workerWith :: MstgExpr -> MstgBind
workerWith inner = goBindBody
  (MCase (MVar dsId) (binder dwId ["int"]) (MPrimAlt (MstgRep "int"))
    [ MstgAlt (MLitAlt (NumberLit "int" "0")) [] (plusW dwId wId)
    , MstgAlt MDefaultAlt [] inner ])
-- (R) $j1 (void+word formals, real free list, deep body) tail-applied
-- by the worker alt; no direct self application in the worker body.
goBodyReal :: MstgBind
goBodyReal = workerWith
  (MLetNoEscape False [jBindReal (loc "void" 15) j1Id jvId (jBodyReal jvId dwvId) Nothing]
    (MApp j1Id [MVarArg tokId, MVarArg ds1Id]))
-- (+) depth-2: $j1 binds $j2 (same real shape) and tail-applies it.
goBodyReal2 :: MstgBind
goBodyReal2 = workerWith
  (MLetNoEscape False
    [jBindReal (loc "void" 15) j1Id jvId
      (MLetNoEscape False
        [jBindReal (loc "void" 16) j2Id jv2Id (jBodyReal jv2Id dwv2Id) Nothing]
        (MApp j2Id [MVarArg tokId, MVarArg jvId])) Nothing]
    (MApp j1Id [MVarArg tokId, MVarArg ds1Id]))
-- (-) dead-end nested twin.
goBodyRealDead :: MstgBind
goBodyRealDead = workerWith
  (MLetNoEscape False [jBindReal (loc "void" 15) j1Id jvId (jBodyReal jvId dwvId) (Just True)]
    (MApp j1Id [MVarArg tokId, MVarArg ds1Id]))
-- (-) nested self application suspended in the join's own scrutinee.
goBodyRealScrut :: MstgBind
goBodyRealScrut = workerWith
  (MLetNoEscape False
    [jBindReal (loc "void" 15) j1Id jvId
      (MCase (MApp goId satArgsW) (binder (loc "ns" 903) ["int"])
        (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt [] (plusW (loc "ns" 903) wId)]) Nothing]
    (MApp j1Id [MVarArg tokId, MVarArg ds1Id]))
runReal :: MstgBind -> Either String ProductionProgram
runReal binds = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False
          [funBind "entry" paramsR ["int"]
            (MLetNoEscape True [binds] satOuter)]] }
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
lacks :: String -> Either String ProductionProgram -> Bool
lacks needle r = case r of
  Right prog -> not (needle `isInfixOf` bytesOf prog)
  Left _ -> False
papFree :: Either String ProductionProgram -> Bool
papFree r = lacks "ghcjvm/rts/Pap" r && lacks "ghcjvm/rts/Apply" r
  && lacks "unsafeSharingEnv" r
keepsPap :: Either String ProductionProgram -> Bool
keepsPap r = has "unsafeSharingEnv" r
checks :: [(String, Bool)]
checks =
  [ ("R-real54-nested-join-no-pap", papFree (runReal goBodyReal))
  , ("+real54-nested-join-depth2-no-pap", papFree (runReal goBodyReal2))
  , ("-real54-nested-deadend-keeps-pap", keepsPap (runReal goBodyRealDead))
  , ("-real54-nested-scrutinee-keeps-pap", keepsPap (runReal goBodyRealScrut))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionRecursiveJoinReal54Check ok=" ++ show (length checks))
