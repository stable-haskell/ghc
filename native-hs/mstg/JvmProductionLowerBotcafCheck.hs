-- SPDX-License-Identifier: Apache-2.0
-- | Triad for statically proven bottom CAFs in 'lowerVarTail'
-- (slot botcaf, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: a proven bottom CAF (@raise#@ \/ @raiseOverflow#@
--   bodies, and a @MApp@ to a bottoming thrower whose body is
--   @let sat = ...; raise# sat@) referenced in word\/tuple tail
--   position was refused as "static slot in word position".
-- * Positive: those references now enter the CAF through the
--   thunk protocol ('Thunk.enterForCaseReturn' bytes present), so
--   the original raise propagates and no reference is delivered
--   into a word register.
-- * Negative: a non-bottom CAF, a cyclic CAF pair, a same-named
--   bottom CAF in another module, and an unlinked foreign name
--   all still refuse fail-closed.
--
-- The trio CAF block itself is lowered by the sibling trio-primop
-- family; this check owns only the consumer-side entry.
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionLowerBotcafCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive, lowerProductionArchiveWith)
import JvmProductionBootIndex (readProductionBootIndex)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

u :: String
u = "tu"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
mkMod :: String -> [MstgBind] -> MstgModule
mkMod m binds = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1
      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False binds] }
funBind :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
funBind m n args body res = MstgBind (binder (top m "v" n) ["lifted"])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
cafBind :: String -> String -> MstgExpr -> MstgBind
cafBind m n body = MstgBind (binder (top m "v" n) ["lifted"])
  (MClosure "updatable" "caf" [] [] body (Just [MstgRep "lifted"]) Nothing)
excBind :: String -> MstgBind
excBind m = MstgBind (binder (top m "v" "exc1") ["lifted"])
  (MConRhs "singleton" (top m "d" "MkT") [MLitArg (NumberLit "word" "7")] Nothing)
op :: String -> [MstgArg] -> [String] -> MstgExpr
op n args reps = MOp (MPrimOp n) args (map MstgRep reps) Nothing
tokArg :: MstgArg
tokArg = MVarArg (MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing)
consumer :: String -> String -> MstgIdent -> [String] -> MstgBind
consumer m n caf res = funBind m n
  [binder (loc "x" 0) ["int"]] (MVar caf) res
wordUse :: String -> MstgIdent -> [String] -> MstgBind
wordUse m caf res = consumer m "useBot" caf res

m :: String
m = "Botcaf"
excI, botRaiseI, botTrioI, botAppI, msgI, throwerI, satI, sI :: MstgIdent
excI = top m "v" "exc1"; botRaiseI = top m "v" "botRaise"
botTrioI = top m "v" "botTrio"; botAppI = top m "v" "botApp"
msgI = top m "v" "msg1"; throwerI = top m "v" "thrower"
satI = loc "sat" 1; sI = loc "s" 0
throwerBind :: MstgBind
throwerBind = funBind m "thrower" [binder sI ["lifted"]]
  (MLet False [MstgBind (binder satI ["lifted"])
    (MClosure "updatable" "" [sI] [] (MVar sI) (Just [MstgRep "lifted"]) Nothing)]
    (op "raise#" [MVarArg satI] ["lifted"])) ["lifted"]
conBody :: String -> MstgExpr
conBody mm = MCon (top mm "d" "MkT") [MLitArg (NumberLit "word" "7")]
posRaise, posTrio, posApp, posTuple :: MstgModule
posRaise = mkMod m [excBind m
  , cafBind m "botRaise" (op "raise#" [MVarArg excI] ["lifted"])
  , wordUse m botRaiseI ["word"]]
posTrio = mkMod m [cafBind m "botTrio" (op "raiseOverflow#" [tokArg] ["lifted"])
  , wordUse m botTrioI ["word"]]
posApp = mkMod m [cafBind m "msg1" (conBody m), throwerBind
  , cafBind m "botApp" (MApp throwerI [MVarArg msgI])
  , wordUse m botAppI ["word"]]
posTuple = mkMod m [excBind m
  , cafBind m "botRaise" (op "raise#" [MVarArg excI] ["lifted"])
  , wordUse m botRaiseI ["word", "lifted"]]
negCon, negCycle, negGhost :: MstgModule
negCon = mkMod m [cafBind m "botCon" (conBody m)
  , wordUse m (top m "v" "botCon") ["word"]]
negCycle = mkMod m
  [ cafBind m "cycA" (MApp (top m "v" "cycB") [])
  , cafBind m "cycB" (MApp (top m "v" "cycA") [])
  , wordUse m (top m "v" "cycA") ["word"] ]
negGhost = mkMod m [wordUse m (top "Elsewhere" "v" "botRaise") ["word"]]
negImpostor :: [MstgModule]
negImpostor =
  [ mkMod "BotcafA" [cafBind "BotcafA" "bot1" (conBody "BotcafA")
    , wordUse "BotcafA" (top "BotcafA" "v" "bot1") ["word"]]
  , mkMod "BotcafB" [excBind "BotcafB"
    , cafBind "BotcafB" "bot1"
        (op "raise#" [MVarArg (top "BotcafB" "v" "exc1")] ["lifted"])] ]

run :: [MstgModule] -> Either String String
run mods = case lowerProductionArchive mods of
  Left why -> Left why
  Right (classes, _jar) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack) (map snd classes))
entered :: Either String String -> Bool
entered (Right bytes) = "enterForCaseReturn" `isInfixOf` bytes
  && "ghcjvm/rts/Thunk" `isInfixOf` bytes
entered _ = False
refusedSlot :: Either String String -> Bool
refusedSlot (Left why) = "static slot in word position" `isInfixOf` why
refusedSlot _ = False
detail :: Either String String -> String
detail (Left why) = "actual refusal: " ++ why
detail (Right _) = "actual: accepted"

-- A lifted CAF whose body is a saturated separately compiled call.
-- The return guard must be present even when the imported function
-- actually returns, contrary to the serialized dead-end annotation.
archiveUse :: Maybe Bool -> Integer -> [String] -> Either String String
archiveUse dead n result = do
  let lib = "BotcafLib"
      fun = top lib "v" "thrower"
      ext = MstgExternal fun n "function" "other" (Just [MstgRep "lifted"]) dead
      args = [binder (loc "x" 0) ["lifted"], binder (loc "y" 1) ["lifted"]]
      provider = mkMod lib [funBind lib "thrower" args (MVar (loc "x" 0)) ["lifted"]]
      client = (mkMod m [excBind m,
          cafBind m "botApp" (MApp fun [MVarArg excI, MVarArg excI]),
          wordUse m botAppI result]) { mstgExternals = [ext] }
  (_, jar) <- lowerProductionArchive [provider]
  boot <- readProductionBootIndex jar
  (classes, _) <- lowerProductionArchiveWith boot [client]
  pure (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)

checks :: [(String, Bool, String)]
checks =
  let rRaise = run [posRaise]; rTrio = run [posTrio]
      rApp = run [posApp]; rTuple = run [posTuple]
      nCon = run [negCon]; nCycle = run [negCycle]
      nGhost = run [negGhost]; nImp = run negImpostor
      fromBoot = archiveUse (Just True) 2 ["int"]
      guarded (Right bytes) = "dead-end CAF returned unexpectedly" `isInfixOf` bytes
      guarded (Left _) = False
  in
  [ ("R-saturated-import-caf", entered fromBoot && guarded fromBoot, detail fromBoot)
  , ("+import-caf-multi", guarded (archiveUse (Just True) 2 ["int","word"]), "missing guard")
  , ("-missing-import-proof", refusedSlot (archiveUse Nothing 2 ["int"]), "missing marker")
  , ("-false-import-proof", refusedSlot (archiveUse (Just False) 2 ["int"]), "false marker")
  , ("-wrong-import-arity", refusedSlot (archiveUse (Just True) 1 ["int"]), "wrong arity")
  , ("R-raise-caf-word", entered rRaise, detail rRaise)
  , ("+-trio-caf-word", entered rTrio, detail rTrio)
  , ("+-app-thrower-caf-word", entered rApp, detail rApp)
  , ("+-raise-caf-tuple", entered rTuple, detail rTuple)
  , ("-nonbottom-caf-word", refusedSlot nCon, detail nCon)
  , ("-cyclic-caf-pair", refusedSlot nCycle, detail nCycle)
  , ("-same-name-other-module", refusedSlot nImp, detail nImp)
  , ("-unlinked-foreign-caf", case nGhost of Left _ -> True; Right _ -> False
    , detail nGhost)
  ]

main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionLowerBotcafCheck ok=" ++ show (length checks))
