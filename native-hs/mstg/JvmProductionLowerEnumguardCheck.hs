-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the enum/tag guards in 'JvmProductionLower' (slot
-- enumguard, Goal 0037), through the public emitter only:
-- 'lowerProductionArchive' over a one-bind closure module.
--
-- * Regression: a void-field constructor (rep arity 1, physical
--   field reps @[]@) was accepted as nullary by @tagToEnum#@, and a
--   @tagToEnum#@\/@dataToTag*@ site with absent result reps (@[]@)
--   was accepted, although Java @Codegen.tagToEnumConstructors@
--   (@repArity() != 0@ refuses) and @TagToEnumFamily@\/
--   @Admission@ Spec (@[LIFTED]@ \/ @[INT]@ exactly) refuse both.
-- * Positive: true nullary enums and exact result reps still lower.
-- * Negative: physical-field constructors, absent\/wrong result
--   reps, and a void-field member of an otherwise nullary enum all
--   refuse fail-closed.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerEnumguardCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "EnumguardCheck"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just modName) ns name Nothing Nothing
xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing
enumTy :: MstgIdent
enumTy = top "t" "E"
ea, eb, ev :: MstgIdent
ea = top "d" "Ea"
eb = top "d" "Eb"
ev = top "d" "Ev"

mkCon :: String -> Integer -> Integer -> [String] -> MstgDataCon
mkCon name tag arity reps =
  MstgDataCon (top "d" name) enumTy tag arity (FieldReps (map MstgRep reps))
nullary :: String -> Integer -> MstgDataCon
nullary name tag = mkCon name tag 0 []
-- | @Void#@-field constructor: one logical field, no physical reps.
voidField :: MstgDataCon
voidField = mkCon "Ev" 2 1 []

goodCons :: [MstgDataCon]
goodCons = [nullary "Ea" 1, nullary "Eb" 2]
goodTyCons :: [MstgTyCon]
goodTyCons = [MstgTyCon enumTy [(ea, 1), (eb, 2)]]

mkMod :: [MstgDataCon] -> [MstgTyCon] -> [String] -> String -> [MstgArg]
      -> [String] -> Maybe MstgIdent -> [String] -> MstgModule
mkMod cons tycons argReps prim args reps tycon resReps = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = tycons, mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (binder (top "v" "entry") resReps)
      (MClosure "reentrant" "dont-care" []
        [binder xIdent argReps]
        (MOp (MPrimOp prim) args (map MstgRep reps) tycon)
        (Just (map MstgRep resReps)) Nothing)

intR, liftedR :: [String]
intR = ["int"]; liftedR = ["lifted"]

run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)
modBytes :: ProductionProgram -> [Int]
modBytes prog = concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
hasText :: String -> ProductionProgram -> Bool
hasText needle prog = map ord needle `isInfixOf` modBytes prog
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectRightText :: String -> String -> MstgModule -> IO ()
expectRightText label needle m = case run m of
  Right prog -> unless (hasText needle prog)
    (failCheck (label ++ " output lacks '" ++ needle ++ "'"))
  Left why -> failCheck (label ++ " refused: " ++ why)
expectLeft :: String -> String -> MstgModule -> IO ()
expectLeft label needle m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))

main :: IO ()
main = do
  let xv = MVarArg xIdent
      lit1 = MLitArg (NumberLit "int" "1")
      dSmall = mkMod goodCons goodTyCons liftedR "dataToTagSmall#" [xv] intR Nothing intR
      tEnum = mkMod goodCons goodTyCons intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR
  -- (+) true nullary enums with exact result reps still lower.
  expectRightText "dataToTagSmall#" "enterForCaseReturn" dSmall
  expectRightText "tagToEnum#" "tagToEnumOutOfRange" tEnum
  expectRightText "tagToEnum# literal" "tagToEnumOutOfRange"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [lit1] liftedR (Just enumTy) liftedR)
  -- Regression: void-field constructors are not nullary (repArity 1).
  expectLeft "tagToEnum# void-field sole" "not nullary"
    (mkMod [mkCon "Ev" 1 1 []] [MstgTyCon enumTy [(ev, 1)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
  expectLeft "tagToEnum# void-field member" "not nullary"
    (mkMod [nullary "Ea" 1, voidField] [MstgTyCon enumTy [(ea, 1), (ev, 2)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
  -- Regression: absent result reps never default to the Spec lane.
  expectLeft "dataToTagSmall# absent reps" "non-int"
    (mkMod goodCons goodTyCons liftedR "dataToTagSmall#" [xv] [] Nothing intR)
  expectLeft "tagToEnum# absent reps" "non-lifted"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] [] (Just enumTy) liftedR)
  -- (-) wrong lanes and physical-field constructors refuse too.
  expectLeft "dataToTagLarge# word reps" "non-int"
    (mkMod goodCons goodTyCons liftedR "dataToTagLarge#" [xv] ["word"] Nothing intR)
  expectLeft "tagToEnum# unlifted reps" "non-lifted"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] ["unlifted"] (Just enumTy) liftedR)
  expectLeft "tagToEnum# physical-field" "not nullary"
    (mkMod [mkCon "Ea" 1 1 ["int"]] [MstgTyCon enumTy [(ea, 1)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
