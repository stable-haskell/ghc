-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the one admitted higher-order rubbish lane in
-- 'JvmProductionLower' (slot holit69; pinned Pixel failure
-- @T23914@: "higher-order argument lane unknown for literal
-- RubbishLit [MstgRep {repSpelling = \"lifted\"}]").
-- FP-bit lanes are already covered by @JvmProductionHoarg48Check@
-- and are not duplicated here. Exactly @RubbishLit [\"lifted\"]@
-- classifies 'HoR' through the current 'lowerRArg' binding for
-- lifted rubbish (@CNull@); every other rubbish rep keeps the
-- lane-unknown refusal (preserving @JvmProductionNullho55Check@'s
-- @-rubbish-addr@ negative). The lane is chosen from the exact
-- rep list only.
--
-- * Regression (R): verbatim @RubbishLit [\"lifted\"]@ (T23914
--   @$wp@) as sole higher-order argument emits the @applyRef@ PIC.
-- * Positive (+): word + @RubbishLit [\"lifted\"]@ composes to
--   @apply2WR@.
-- * Negative (-): word (@word@\/@int@\/@int32@\/@word64@), @addr@,
--   @unlifted@, @boxed@, float and double single-rep rubbish,
--   zero\/multi\/mixed-rep rubbish, and a string literal all
--   refuse fail-closed, exactly as before this admission.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionHolit69Check.hs
module Main (main) where

import Data.Word (Word8)
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"; modName = "Holit69Check"
top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
binder :: MstgIdent -> [String] -> MstgBinder
binder i reps = MstgBinder i (map MstgRep reps) Nothing
fun :: String -> [MstgBinder] -> [String] -> MstgExpr -> MstgBind
fun n args res body = MstgBind (binder (top "v" n) [])
  (MClosure "reentrant" "dont-care" [] args body (Just (map MstgRep res)) Nothing)
xId, fId, scrId :: MstgIdent
xId = loc "x" 1; fId = loc "f" 2; scrId = loc "scr" 4
mkF :: MstgIdent
mkF = top "d" "MkF"
fnBind :: MstgBind
fnBind = fun "fn" [binder (loc "fx" 6) ["int"], binder (loc "fr" 7) ["lifted"]]
  ["int"] (MVar (loc "fx" 6))
-- | @case MkF fn of MkF f -> body@ (f: LRJava, entry param: LWParam).
withF :: MstgExpr -> MstgExpr
withF body = MCase (MCon mkF [MVarArg (top "v" "fn")]) (binder scrId ["lifted"])
  MPolyAlt [MstgAlt (MDataAlt mkF) [binder fId ["lifted"]] body]
mkMod :: MstgExpr -> MstgModule
mkMod entryBody = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons =
      [ MstgDataCon mkF (top "t" "F") 1 1 (FieldReps [MstgRep "lifted"]) ]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False
      [ fnBind
      , fun "entry" [binder xId ["int"]] ["int"] entryBody ]] }
entryName :: String
entryName = modName ++ ".entry"
run1 :: MstgExpr -> Either String ProductionProgram
run1 body = case lowerProductionProgram [mkMod body] entryName of
  Left why -> Left why
  Right link -> Right (plProgram link)
bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))
app :: [MstgArg] -> MstgExpr
app = MApp fId
xA, strA :: MstgArg
xA = MVarArg xId
strA = MLitArg (StringLit "00")
rub :: String -> MstgArg
rub r = MLitArg (RubbishLit [MstgRep r])
rub2 :: [String] -> MstgArg
rub2 rs = MLitArg (RubbishLit (map MstgRep rs))
laneNeedle :: String
laneNeedle = "higher-order argument lane unknown"
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False
-- | Exact dynamic outcome for a sole-ref apply to the unknown @f@:
-- one class carries the @applyRef@ PIC site (bootstrap handle, site
-- name/descriptor, @BootstrapMethods@ entry and the @invokedynamic@
-- opcode past its header) and no class retains static @apply1R@.
picClass :: (String, BS.ByteString) -> Bool
picClass (_, bs) =
  let s = map (toEnum . fromIntegral) (BS.unpack bs)
  in all (`isInfixOf` s)
       [ "bootstrapRef", "applyRef", "ghcjvm/rts/ApplyBootstrap"
       , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
       , "BootstrapMethods" ]
       && indyOpcode (drop 8 (BS.unpack bs))
dynPic :: Either String ProductionProgram -> Bool
dynPic (Right prog) =
  any picClass (prodClasses prog)
    && not ("apply1R" `isInfixOf` bytesOf prog)
dynPic (Left _) = False
-- | JVMS @invokedynamic@ (@0xBA@, pool index, two zero bytes),
-- scanned past the 8-byte class header (magic contains @0xBA@).
indyOpcode :: [Word8] -> Bool
indyOpcode (186 : _ : _ : 0 : 0 : _) = True
indyOpcode (_ : rest) = indyOpcode rest
indyOpcode [] = False
refusedLane :: Either String ProductionProgram -> Bool
refusedLane (Left why) = laneNeedle `isInfixOf` why
refusedLane (Right _) = False
checks :: [(String, Bool)]
checks =
  [ -- (R) verbatim Pixel regression: T23914 RubbishLit ["lifted"]
    ("R-t23914-rubbish-lifted", dynPic (run1 (withF (app [rub "lifted"]))))
    -- (+) composition keeps lane order
  , ("+word-rubbish-lifted-apply2WR", has "apply2WR" (run1 (withF (app [xA, rub "lifted"]))))
    -- (-) every other rubbish shape keeps the lane-unknown refusal
  , ("-rubbish-word", refusedLane (run1 (withF (app [rub "word"]))))
  , ("-rubbish-int", refusedLane (run1 (withF (app [rub "int"]))))
  , ("-rubbish-int32", refusedLane (run1 (withF (app [rub "int32"]))))
  , ("-rubbish-word64", refusedLane (run1 (withF (app [rub "word64"]))))
  , ("-rubbish-addr", refusedLane (run1 (withF (app [rub "addr"]))))
  , ("-rubbish-unlifted", refusedLane (run1 (withF (app [rub "unlifted"]))))
  , ("-rubbish-boxed", refusedLane (run1 (withF (app [rub "boxed"]))))
  , ("-rubbish-float", refusedLane (run1 (withF (app [rub "float"]))))
  , ("-rubbish-double", refusedLane (run1 (withF (app [rub "double"]))))
  , ("-rubbish-empty", refusedLane (run1 (withF (app [rub2 []]))))
  , ("-rubbish-two-lifted", refusedLane (run1 (withF (app [rub2 ["lifted", "lifted"]]))))
  , ("-rubbish-two", refusedLane (run1 (withF (app [rub2 ["int", "int"]]))))
  , ("-rubbish-mixed", refusedLane (run1 (withF (app [rub2 ["lifted", "int"]]))))
  , ("-stringlit-ho", refusedLane (run1 (withF (app [strA]))))
  ]
main :: IO ()
main = do
  let fails = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionHolit69Check ok=" ++ show (length checks))
