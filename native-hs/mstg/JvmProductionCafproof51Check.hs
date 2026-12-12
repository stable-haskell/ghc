-- SPDX-License-Identifier: Apache-2.0
-- | Cross-boot structural bottom-CAF proof triad (slot cafproof51),
-- through public APIs only ('lowerProductionArchive' producer ->
-- boot index -> 'lowerProductionArchiveWith' consumer):
-- (R) a @raiseDivZero#@-bodied lifted CAF (the @divZeroError@ shape:
-- nullary @["lifted"]@ thunk external, no JSTG dead-end key)
-- referenced in word position by a separately compiled consumer was
-- refused as "static slot in word position".
-- (+) the producer stamps @LM.KindBottomCaf@ (wire caf +
-- dead_end:true) only for its linked local proof; the archive
-- consumer enters the marked @SlotCaf@ cell through the thunk
-- protocol under the dynamic return guard.
-- (-) non-bottom CAFs, absent/forged marks (forged still guarded),
-- wrong-key or wrong-shape externals, and malformed bottom rows
-- refuse fail-closed. Standalone: ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionCafproof51Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import qualified LinkMetadata as LM
import MstgAst
import JvmProductionBootIndex (readProductionBootIndex)
import JvmProductionLower (lowerProductionArchive, lowerProductionArchiveWith)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

u :: String
u = "tu51"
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
cafBind :: String -> MstgExpr -> MstgBind
cafBind m body = MstgBind (binder (top m "v" "divZeroError") ["lifted"])
  (MClosure "updatable" "caf" [] [] body (Just [MstgRep "lifted"]) Nothing)
opE :: String -> [MstgArg] -> [String] -> MstgExpr
opE n args reps = MOp (MPrimOp n) args (map MstgRep reps) Nothing
tokArg :: MstgArg
tokArg = MVarArg (MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing)

lib, mainMod :: String
lib = "Cafproof51Lib"; mainMod = "Cafproof51Main"
cafId :: MstgIdent
cafId = top lib "v" "divZeroError"
bottomBody, conBody :: MstgExpr
bottomBody = opE "raiseDivZero#" [tokArg] ["lifted"]
conBody = MCon (top lib "d" "MkT") [MLitArg (NumberLit "word" "7")]
exactExt :: MstgExternal
exactExt = MstgExternal cafId 0 "thunk" "other" (Just [MstgRep "lifted"]) Nothing

producer :: MstgExpr -> Either String [LM.Manifest]
producer body = do
  (_, jar) <- lowerProductionArchive [mkMod lib [cafBind lib body]]
  readProductionBootIndex jar
mutateRow :: [LM.Manifest] -> (LM.Binding -> LM.Binding) -> [LM.Manifest]
mutateRow mans f = map (\mf -> mf { LM.manifestBindings =
  map (\b -> if LM.identName (LM.bindingId b) == "divZeroError" then f b else b)
      (LM.manifestBindings mf) }) mans
rowKind :: Either String [LM.Manifest] -> Either String LM.BindingKind
rowKind (Right mans) = case [LM.bindingKind b | mf <- mans
  , b <- LM.manifestBindings mf
  , LM.identName (LM.bindingId b) == "divZeroError"] of
  (k : _) -> Right k
  [] -> Left "producer row missing"
rowKind (Left why) = Left why

consumer :: MstgExternal -> [String] -> MstgModule
consumer ext res = (mkMod mainMod
  [funBind mainMod "useIt" [binder (loc "x" 0) ["int"]] (MVar cafId) res])
  { mstgExternals = [ext] }
runConsumer :: [LM.Manifest] -> MstgExternal -> [String] -> Either String String
runConsumer mans ext res = case lowerProductionArchiveWith mans [consumer ext res] of
  Left why -> Left why
  Right (classes, _) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
entered, guarded :: Either String String -> Bool
entered (Right b) = "enterForCaseReturn" `isInfixOf` b
entered _ = False
guarded (Right b) = "dead-end CAF returned unexpectedly" `isInfixOf` b
guarded _ = False
slotRefused :: Either String String -> Bool
slotRefused (Left why) = "static slot in word position" `isInfixOf` why
slotRefused _ = False


checks :: [(String, Bool)]
checks =
  let botM = producer bottomBody
      conM = producer conBody
      applyMut (Left _) _ = []
      applyMut (Right mans) f = mutateRow mans f
      forged = applyMut conM (\b -> b { LM.bindingKind = LM.KindBottomCaf })
      unmarked = applyMut botM (\b -> b { LM.bindingKind = LM.KindCaf })
      malformed = applyMut botM (\b -> b { LM.bindingArity = Just 0 })
      wrongKeyId = MstgIdent (Just "other") (Just lib) "v" "divZeroError" Nothing Nothing
      wrongKeyExt = MstgExternal wrongKeyId 0 "thunk" "other"
        (Just [MstgRep "lifted"]) Nothing
      funExt = MstgExternal cafId 0 "function" "other" (Just [MstgRep "lifted"]) Nothing
      intExt = MstgExternal cafId 0 "thunk" "other" (Just [MstgRep "int"]) Nothing
      runBot ext res = botM >>= \mans -> runConsumer mans ext res
      runCon ext res = conM >>= \mans -> runConsumer mans ext res
  in [ ("R+producer-stamps-bottom", rowKind botM == Right LM.KindBottomCaf)
     , ("+-producer-nonbottom-plain-caf", rowKind conM == Right LM.KindCaf)
     , ("R+archive-consumer-word", entered (runBot exactExt ["word"])
        && guarded (runBot exactExt ["word"]))
     , ("+archive-consumer-tuple", guarded (runBot exactExt ["word", "lifted"]))
     , ("-nonbottom-caf-word", slotRefused (runCon exactExt ["word"]))
     , ("-absent-archive-mark", slotRefused (runConsumer unmarked exactExt ["word"]))
     , ("GUARD-forged-mark", guarded (runConsumer forged exactExt ["word"])
        && entered (runConsumer forged exactExt ["word"]))
     , ("-wrong-key-external", slotRefused (runBot wrongKeyExt ["word"]))
     , ("-function-not-thunk-external", slotRefused (runBot funExt ["word"]))
     , ("-wrong-reps-external", slotRefused (runBot intExt ["word"]))
     , ("-malformed-bottom-row-arity",
        case runConsumer malformed exactExt ["word"] of
          Left why -> "malformed bottom CAF" `isInfixOf` why
          Right _ -> False)
     ]

main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) $ do
    case producer bottomBody of
      Left why -> hPutStrLn stderr ("producer: " ++ why)
      Right _ -> pure ()
    exitFailure
  putStrLn ("JvmProductionCafproof51Check ok=" ++ show (length checks))
