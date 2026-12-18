-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the non-recursive 'localPap' loan in
-- 'JvmProductionLower': fresh lane arrays built inline and handed
-- straight to the cloning @Pap.ofN@ paid a second defensive clone
-- of every lane (measured Temurin higher-order-pap: 248 MB
-- @long[]@ clone, 103 MB @byte[]@ reps clone per run; the two
-- production sites are a 2-word capture and a 2-ref capture).
-- Non-recursive captures are fully filled before the call and
-- never retained or mutated afterwards, so flat shapes now emit
-- the zero-lane-allocation @Pap.of*@ factories with the shared
-- canonical reps, and wide shapes emit the existing adopting
-- @Pap.unsafeSharingEnv@ with an explicit @Pap.seal@, instead of
-- @ofN@. The recursive arm is untouched.
--
-- (R) the measured W2 and R2 capture shapes emit @ofW2@/@ofR2@,
-- canonical reps, and no @ofN@; an all-erased (void-only) capture
-- emits @Pap.of0@ with its exact @(Info,Info,I)@ descriptor (the
-- actual RTS @of0@ signature) and no reps operand at all.
-- (+) the remaining flat shapes emit their exact @Pap.of*@
-- factory; a wide (3-word + 1-ref) capture emits
-- @unsafeSharingEnv@ plus @seal@ and no @ofN@; a recursive twin
-- of a flat shape keeps @unsafeSharingEnv@ verbatim.
-- (-) an unknown capture and a multi-rep formal still refuse
-- fail-closed, the wide shape refuses every flat factory, and a
-- physical variable in the void multi scrutinee refuses as a
-- non-state-token instead of taking the all-erased leg.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionPapLoan70Check.hs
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
unitName = "ghc-internal"; modName = "PapLoan70Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
funBind :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
funBind n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
intP :: MstgIdent -> MstgBinder
intP i = binder i ["int"]
refP :: MstgIdent -> MstgBinder
refP i = binder i ["lifted"]
voidP :: MstgIdent -> MstgBinder
voidP i = binder i ["void"]
w1Id, w2Id, w3Id, fId, pId, vId :: MstgIdent
w1Id = loc "w1" 11; w2Id = loc "w2" 12; w3Id = loc "w3" 13
fId = loc "f" 61; pId = loc "p" 62; vId = loc "s" 71
jId, dsId :: MstgIdent
jId = loc "j" 4; dsId = loc "ds" 7
lit3 :: MstgArg
lit3 = MLitArg (NumberLit "int" "3")
wrapW :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapW acc w i = MCase (MVar w) (binder (loc "dw" (80 + i)) ["int"])
  (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] acc]
wrapR :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapR acc r i = MCase (MVar r) (binder (loc "dsx" i) ["lifted"])
  MPolyAlt [MstgAlt MDefaultAlt [] acc]
plusW :: MstgExpr -> MstgIdent -> MstgExpr
plusW _acc w = MOp (MPrimOp "+#") [MVarArg w, MVarArg dsId] [MstgRep "int"] Nothing
-- A plain-let closure over @body@'s free captures, one int formal.
capBind :: MstgExpr -> MstgBind
capBind body = MstgBind (binder jId ["lifted"])
  (MClosure "reentrant" "dont-care" [] [binder dsId ["int"]]
    body (Just [MstgRep "int"]) Nothing)
data LetKind = LetPlain | LetRecursive
run :: [MstgBinder] -> LetKind -> MstgBind -> Either String ProductionProgram
run params kind bind = case lowerProductionArchive [mkMod] of
    Left why -> Left why
    Right (classes, _) -> Right (ProductionProgram modName classes)
  where
    entryBody = case kind of
      LetPlain -> MLet False [bind] (MApp jId [lit3])
      LetRecursive -> MLet True [bind] (MApp jId [lit3])
    mkMod = MstgModule
      { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
      , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
      , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
      , mstgItems = [MBindGroup False
          [funBind "entry" params ["int"] entryBody]] }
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
allOf :: [Either String ProductionProgram -> Bool]
      -> Either String ProductionProgram -> Bool
allOf ps r = all (\p -> p r) ps
leftWith :: String -> Either String ProductionProgram -> Bool
leftWith needle (Left why) = needle `isInfixOf` why
leftWith _ (Right _) = False
flatNames :: [String]
flatNames = ["ofW1", "ofW2", "ofR1", "ofR2", "ofW1R1", "ofW1R2", "ofW2R1", "ofW2R2"]
-- (R) measured shapes: 2-word and 2-ref captures.
w2Bind, r2Bind :: MstgBind
w2Bind = capBind (wrapW (wrapW (plusW (MVar dsId) w1Id) w2Id 0) w1Id 1)
r2Bind = capBind (wrapR (wrapR (MVar dsId) fId 100) pId 101)
-- (+) remaining flat shapes.
w1Bind, r1Bind, w1r1Bind, w2r2Bind :: MstgBind
w1Bind = capBind (wrapW (plusW (MVar dsId) w1Id) w1Id 2)
r1Bind = capBind (wrapR (MVar dsId) fId 102)
w1r1Bind = capBind (wrapR (wrapW (plusW (MVar dsId) w1Id) w1Id 3) fId 103)
w2r2Bind = capBind (wrapR (wrapR (wrapW (wrapW (plusW (MVar dsId) w1Id) w2Id 4) w1Id 5) fId 104) pId 105)
-- (+) wide shape: 3 words + 1 ref loans by reference.
wideBind :: MstgBind
wideBind = capBind (wrapR (wrapW (wrapW (wrapW (plusW (MVar dsId) w1Id) w2Id 6) w3Id 7) w1Id 8) fId 106)
wideParams :: [MstgBinder]
wideParams = [intP w1Id, intP w2Id, intP w3Id, refP fId]
-- (R) all-erased capture: scrutinee is the void token, arm body
-- is the closure formal; the only capture is @LVoid@, so the
-- physical lane lists are empty and the shape is @(0,0)@.
soloCon :: MstgIdent
soloCon = MstgIdent (Just unitName) (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
wrapV :: MstgExpr -> MstgIdent -> Integer -> MstgExpr
wrapV acc v i = MCase (MVar v) (binder (loc "dv" i) ["void"]) (MMultiAlt 0)
  [MstgAlt (MDataAlt soloCon) [] acc]
voidBind, badVoidBind :: MstgBind
voidBind = capBind (wrapV (MVar dsId) vId 90)
badVoidBind = capBind (wrapV (MVar dsId) w1Id 91)
-- (-) malformed binds.
badBodyBind, badRepsBind :: MstgBind
badBodyBind = capBind (plusW (MVar dsId) (loc "u" 99))
badRepsBind = MstgBind (binder jId ["lifted"])
  (MClosure "reentrant" "dont-care" [] [binder dsId ["int", "int"]]
    (wrapW (plusW (MVar dsId) w1Id) w1Id 9) (Just [MstgRep "int"]) Nothing)
flatCase :: String -> String -> [MstgBinder] -> MstgBind
         -> (String, Bool)
flatCase name factory params bind =
  (name, allOf [ has "ghcjvm/rts/Pap", has factory, has "canonicalReps"
               , lacks "ofN", lacks "unsafeSharingEnv" ]
         (run params LetPlain bind))
checks :: [(String, Bool)]
checks =
  [ flatCase "R-w2-loan" "ofW2" [intP w1Id, intP w2Id] w2Bind
  , flatCase "R-r2-loan" "ofR2" [refP fId, refP pId] r2Bind
  , flatCase "+w1-loan" "ofW1" [intP w1Id] w1Bind
  , flatCase "+r1-loan" "ofR1" [refP fId] r1Bind
  , flatCase "+w1r1-loan" "ofW1R1" [intP w1Id, refP fId] w1r1Bind
  , flatCase "+w2r2-loan" "ofW2R2"
      [intP w1Id, intP w2Id, refP fId, refP pId] w2r2Bind
  , ("+wide-loan-sealed",
      allOf ([has "unsafeSharingEnv", has "seal", lacks "ofN"]
             ++ map lacks flatNames)
        (run wideParams LetPlain wideBind))
  , ("+recursive-flat-keeps-sharing",
      allOf [has "unsafeSharingEnv", lacks "ofW1R2", lacks "ofN"]
        (run [intP w1Id, refP fId, refP pId] LetRecursive
          (capBind (wrapR (wrapR (wrapW (plusW (MVar dsId) w1Id) w1Id 10) fId 107) pId 108))))
  , ("R-all-erased-of0-no-reps",
      allOf [ has "ghcjvm/rts/Pap", has "of0"
            , has "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;I)Lghcjvm/rts/Pap;"
            , lacks "canonicalReps", lacks "ofN", lacks "unsafeSharingEnv" ]
        (run [voidP vId] LetPlain voidBind))
  , ("-physical-void-scrutinee",
      leftWith "non-state-token variable in void multi scrutinee"
        (run [intP w1Id] LetPlain badVoidBind))
  , ("-unknown-capture",
      leftWith "captures unknown" (run [intP w1Id] LetPlain badBodyBind))
  , ("-multi-rep-formal",
      leftWith "multi-rep binder" (run [intP w1Id] LetPlain badRepsBind))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionPapLoan70Check ok=" ++ show (length checks))
