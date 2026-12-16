-- SPDX-License-Identifier: Apache-2.0
-- | Triad for dead-end-flagged self-loop forwarding (see Note
-- [Dead-end-flagged self loops] in 'JvmProductionLower'): a closure
-- GHC certifies @dead_end@ whose every tail path applies itself
-- saturated plans @ResForward@ -- the result representation is never
-- delivered, so the omitted reps fabricate no lanes. (R) the void
-- wrapper\/worker pair refused "uninferrable result reps" in the
-- planner. (+) flagged self-loops (void and lifted formals, case
-- arms), a flagged caller of a proven loop, and a concrete-result
-- caller of a proven loop (the 'forwardBind' emission reproof)
-- emit. (-) unflagged self-loops, wrong-arity and partial
-- self-application, flagged nullary closures, self-shadowing
-- let\\/case binders, mutual cycles (seeding only the candidate
-- itself cannot prove its partner), and flagged bodies
-- tail-calling unknown callees all still refuse. Standalone:
-- ghc --make -O0 -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionDeadEndLoopCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchiveWith)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

top :: String -> String -> String -> String -> MstgIdent
top u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
bnd :: MstgIdent -> String -> MstgBinder
bnd i r = MstgBinder i [MstgRep r] Nothing
var :: MstgIdent -> MstgArg
var = MVarArg
wId, fId, loopId, gId, hId, otherId :: MstgIdent
wId = top "main" "DeadEndLoopCheck" "v" "w"
fId = top "main" "DeadEndLoopCheck" "v" "f"
loopId = top "main" "DeadEndLoopCheck" "v" "loop"
gId = top "main" "DeadEndLoopCheck" "v" "g"
hId = top "main" "DeadEndLoopCheck" "v" "h"
otherId = top "main" "DeadEndLoopCheck" "v" "other"
concId :: MstgIdent
concId = top "main" "DeadEndLoopCheck" "v" "conc"
voidId, dId, xId, scrutId :: MstgIdent
voidId = loc "void" 0; dId = loc "d" 1; xId = loc "x" 2; scrutId = loc "scrut" 3
voidB, dB, xB :: MstgBinder
voidB = MstgBinder voidId [] Nothing
dB = bnd dId "lifted"
xB = bnd xId "lifted"
voidVarId :: MstgIdent
voidVarId = top "ghc-internal" "GHC.Internal.Types" "v" "(##)"
voidCon, unitTy :: MstgIdent
voidCon = top "ghc-internal" "GHC.Internal.Types" "d" "(##)"
unitTy = top "ghc-internal" "GHC.Internal.Types" "t" "Unit#"
-- | Omitted-rep closure bind with an explicit dead-end flag.
omitBind :: MstgIdent -> [MstgBinder] -> MstgExpr -> Maybe Bool -> MstgBind
omitBind i formals body deadEnd = MstgBind (bnd i "lifted")
  (MClosure "reentrant" "dont-care" [] formals body Nothing deadEnd)
wBind, fBind, loopBind, unflaggedBind, wrongArityBind, caseBind :: MstgBind
wBind = omitBind wId [voidB] (MApp wId [var voidVarId]) (Just True)
fBind = omitBind fId [xB] (MApp wId [var voidVarId]) (Just True)
loopBind = omitBind loopId [dB] (MApp loopId [var dId]) (Just True)
unflaggedBind = omitBind loopId [dB] (MApp loopId [var dId]) Nothing
wrongArityBind = omitBind loopId [dB] (MApp loopId [var dId, var dId]) (Just True)
caseBind = omitBind loopId [dB]
  (MCase (MVar dId) (bnd scrutId "lifted") MPolyAlt
    [MstgAlt MDefaultAlt [] (MApp loopId [var dId])]) (Just True)
gBind, hBind, unknownBind :: MstgBind
gBind = omitBind gId [dB] (MApp hId [var dId]) (Just True)
hBind = omitBind hId [dB] (MApp gId [var dId]) (Just True)
unknownBind = omitBind loopId [dB] (MApp otherId [var dId]) (Just True)
partialBind, nullaryBind, letShadowBind, caseShadowBind, concBind :: MstgBind
partialBind = omitBind loopId [dB, xB] (MApp loopId [var dId]) (Just True)
nullaryBind = omitBind loopId [] (MApp loopId [var dId]) (Just True)
letShadowBind = omitBind loopId [dB]
  (MLet True [MstgBind (bnd loopId "lifted")
    (MClosure "reentrant" "dont-care" [] [dB] (MApp loopId [var dId])
      Nothing Nothing)]
    (MApp loopId [var dId])) (Just True)
caseShadowBind = omitBind loopId [dB]
  (MCase (MVar dId) (bnd loopId "lifted") MPolyAlt
    [MstgAlt MDefaultAlt [] (MApp loopId [var dId])]) (Just True)
concBind = MstgBind (bnd concId "lifted")
  (MClosure "reentrant" "dont-care" [] [dB] (MApp loopId [var dId])
    (Just [MstgRep "lifted"]) Nothing)
exts :: [MstgExternal]
exts = [MstgExternal voidVarId 0 "constructor" "con-worker" (Just []) Nothing]
modWith :: [MstgBind] -> MstgModule
modWith binds = MstgModule
  { mstgUnit = "main", mstgName = "DeadEndLoopCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [MstgTyCon unitTy [(voidCon, 1)]], mstgExternals = exts
  , mstgItems = [MBindGroup True binds] }
type Out = Either String ([(String, BS.ByteString)], BS.ByteString)
run :: [MstgBind] -> Out
run binds = lowerProductionArchiveWith [] [modWith binds]
ok :: Out -> Bool
ok (Right (classes, jar)) =
  not (null classes) && BS.take 4 jar == BS.pack [80, 75, 3, 4]
ok (Left _) = False
uninferrable :: Out -> Bool
uninferrable (Left why) = "uninferrable result reps" `isInfixOf` why
uninferrable (Right _) = False
checks :: [(String, Bool)]
checks =
  [ ("R-void-wrapper-worker-pair"
    , ok (run [fBind, wBind]))
  , ("+lifted-self-loop"
    , ok (run [loopBind]))
  , ("+case-arm-self-loop"
    , ok (run [caseBind]))
  , ("+concrete-caller-of-self-loop"
    , ok (run [concBind, loopBind]))
  , ("-unflagged-self-loop"
    , uninferrable (run [unflaggedBind]))
  , ("-flagged-wrong-arity"
    , uninferrable (run [wrongArityBind]))
  , ("-flagged-mutual-cycle"
    , uninferrable (run [gBind, hBind]))
  , ("-flagged-unknown-callee"
    , uninferrable (run [unknownBind]))
  , ("-flagged-partial-self"
    , uninferrable (run [partialBind]))
  , ("-flagged-nullary"
    , uninferrable (run [nullaryBind]))
  , ("-flagged-let-shadow"
    , uninferrable (run [letShadowBind]))
  , ("-flagged-case-shadow"
    , uninferrable (run [caseShadowBind]))
  ]
main :: IO ()
main = do
  mapM_ (either (hPutStrLn stderr) (const (pure ())) . run)
    [[fBind, wBind], [loopBind], [caseBind], [concBind, loopBind]]
  let failures = [n | (n, okv) <- checks, not okv]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionDeadEndLoopCheck ok=" ++ show (length checks))
