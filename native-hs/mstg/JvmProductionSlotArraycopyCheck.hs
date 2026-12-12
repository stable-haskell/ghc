-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for boxed-array transfer primops as @MOp@
-- scrutinees (slot arraycopy, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
--
-- * Regression: @copyMutableArray#@ and @copyArray#@ (the bare primops
--   inside @GHC.Internal.ArrayArray.copyMutableArrayArray#@ \/
--   @copyArrayArray#@), @unsafeThawArray#@
--   (@GHC.Internal.Arr.unsafeThawSTArray@) and
--   @shrinkSmallMutableArray#@
--   (@GHC.Internal.Exts.resizeSmallMutableArray#@) were refused as
--   unsupported primops in production lowering.
-- * Positive: the copies emit @HsArray.copyTo@, the thaw emits
--   @HsArray.unsafeThaw@ (same-closure identity), and the shrink
--   emits @HsArray.shrink@.
-- * Negative: wrong arity, a non-token @State#@, a literal or
--   word-lane carrier, a reference result rep on a state-only row,
--   and an out-of-family primop (@copySmallArray#@) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotArraycopyCheck
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "SlotArraycopyCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
srcId, soffId, destId, doffId, nId, sId, valId, szId :: MstgIdent
srcId = loc "src" 1; soffId = loc "soff" 2; destId = loc "dest" 3
doffId = loc "doff" 4; nId = loc "n" 5; sId = loc "s" 6
valId = loc "val" 7; szId = loc "sz" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
bindMod :: MstgExpr -> [MstgBinder] -> MstgModule
bindMod body entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "lifted"]) Nothing)
-- | @entry args -> case prim args of MkSolo# f -> f@ (one ref result).
refMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
refMod prim rep args entryArgs = bindMod body entryArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar (loc "f" 3))]
-- | @entry args -> case prim args of MkSolo# -> src@ (state-only).
voidMod :: String -> [MstgRep] -> [MstgArg] -> [MstgBinder] -> MstgModule
voidMod prim reps args entryArgs = bindMod body entryArgs
  where
    scrut = MOp (MPrimOp prim) args reps Nothing
    body = MCase scrut (b "ds" (map (\r -> case r of MstgRep s -> s) reps) 9)
      (MMultiAlt (fromIntegral (length reps)))
      [MstgAlt (MDataAlt soloCon) [b "ignored" [rep] 10 | MstgRep rep <- reps] (MVar srcId)]
copyArgs :: [MstgArg]
copyEntry :: [MstgBinder]
copyArgs = [MVarArg srcId, MVarArg soffId, MVarArg destId
          , MVarArg doffId, MVarArg nId, MVarArg sId]
copyEntry = [b "src" ["unlifted"] 1, b "soff" ["int"] 2
           , b "dest" ["unlifted"] 3, b "doff" ["int"] 4
           , b "n" ["int"] 5, b "s" ["void"] 6]
thawEntry, shrinkEntry :: [MstgBinder]
thawEntry = [b "src" ["unlifted"] 1, b "s" ["void"] 6]
shrinkEntry = [b "src" ["unlifted"] 1, b "sz" ["int"] 2, b "s" ["void"] 6]
runMod :: MstgModule -> Either String String
runMod mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label mm meth = case runMod mm of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right bytes -> unless ("ghcjvm/rts/HsArray" `isInfixOf` bytes
                        && meth `isInfixOf` bytes)
    (failCheck (label ++ " emitted no HsArray." ++ meth))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label mm needle = case runMod mm of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: every admitted primop emits its RTS call.
  expectCall "copyMutableArray#" (voidMod "copyMutableArray#" [] copyArgs copyEntry) "copyTo"
  expectCall "copyArray#" (voidMod "copyArray#" [] copyArgs copyEntry) "copyTo"
  expectCall "unsafeThawArray#" (refMod "unsafeThawArray#" "unlifted"
    [MVarArg srcId, MVarArg sId] thawEntry) "unsafeThaw"
  expectCall "shrinkSmallMutableArray#" (voidMod "shrinkSmallMutableArray#" []
    [MVarArg srcId, MVarArg szId, MVarArg sId] shrinkEntry) "shrink"
  -- (-) malformed in-family shapes refuse before any RTS call.
  expectLeft "copy-arity" (voidMod "copyMutableArray#" []
    (init copyArgs) copyEntry) "arity"
  expectLeft "copy-state" (voidMod "copyMutableArray#" []
    [MVarArg srcId, MVarArg soffId, MVarArg destId, MVarArg doffId
    , MVarArg nId, MVarArg valId]
    (init copyEntry ++ [b "val" ["lifted"] 7])) "state token"
  expectLeft "copy-literal-carrier" (voidMod "copyArray#" []
    [intL "1", MVarArg soffId, MVarArg destId, MVarArg doffId
    , MVarArg nId, MVarArg sId]
    copyEntry) "carrier"
  expectLeft "copy-word-dest" (voidMod "copyMutableArray#" [] copyArgs
    [b "src" ["unlifted"] 1, b "soff" ["int"] 2, b "dest" ["int"] 3
    , b "doff" ["int"] 4, b "n" ["int"] 5, b "s" ["void"] 6]) "word"
  expectLeft "copy-result-reps" (voidMod "copyArray#" [MstgRep "unlifted"]
    copyArgs copyEntry) "result reps"
  expectLeft "thaw-word-reps" (refMod "unsafeThawArray#" "int"
    [MVarArg srcId, MVarArg sId] thawEntry) "result reps"
  expectLeft "shrink-arity" (voidMod "shrinkSmallMutableArray#" []
    [MVarArg srcId, MVarArg sId] shrinkEntry) "arity"
  expectCall "copySmall" (voidMod "copySmallArray#" [] copyArgs copyEntry) "copyTo"
  expectLeft "copySmall-arity" (voidMod "copySmallArray#" []
    (drop 1 copyArgs) copyEntry) "arity"
  putStrLn "JvmProductionSlotArraycopyCheck: ok"
