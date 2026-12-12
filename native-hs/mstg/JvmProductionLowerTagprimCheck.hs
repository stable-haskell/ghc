-- SPDX-License-Identifier: Apache-2.0
-- | Triad for tag-conversion primops in 'JvmProductionLower' (slot
-- tagprim, Goal 0037), through the public emitter only:
-- 'lowerProductionProgram' over a one-bind closure module.
--
-- * Regression: tail @dataToTagSmall#@ fell through to word-primop
--   lowering ("unsupported primop") and tail @tagToEnum#@ refused as
--   "primop in reference position".
-- * Positive: @dataToTagSmall#@/@dataToTagLarge#@ force WHNF and read
--   @info.tag - 1@; @tagToEnum#@ bounds-checks and allocates the
--   nullary constructor with stored tag @t + 1@.
-- * Negative: wrong arity/lane/result reps, misplaced result tycon,
--   unknown/empty/non-dense/non-nullary/tag-disagreeing tycons, and
--   the unpinned @dataToTag#@ spelling all refuse fail-closed.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionLowerTagprimCheck.hs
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
modName = "TagprimCheck"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just modName) ns name Nothing Nothing
xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

binder :: MstgIdent -> [String] -> MstgBinder
binder ident reps = MstgBinder ident (map MstgRep reps) Nothing
enumTy :: MstgIdent
enumTy = top "t" "E"
ea, eb :: MstgIdent
ea = top "d" "Ea"
eb = top "d" "Eb"

nullary :: String -> Integer -> MstgDataCon
nullary name tag = MstgDataCon (top "d" name) enumTy tag 0 (FieldReps [])

goodCons :: [MstgDataCon]
goodCons = [nullary "Ea" 1, nullary "Eb" 2]
goodTyCons :: [MstgTyCon]
goodTyCons = [MstgTyCon enumTy [(ea, 1), (eb, 2)]]
-- | Entry closure @x -> primop args@ with the given tables.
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
expectRight :: String -> MstgModule -> IO ()
expectRight label m = case run m of
  Right _ -> pure ()
  Left why -> failCheck (label ++ " refused: " ++ why)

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
      dLarge = mkMod goodCons goodTyCons liftedR "dataToTagLarge#" [xv] intR Nothing intR
      tEnum = mkMod goodCons goodTyCons intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR
      tEnumLit = mkMod goodCons goodTyCons intR "tagToEnum#" [lit1] liftedR (Just enumTy) liftedR
  -- (+) exact pinned spellings lower through the public emitter.
  expectRightText "dataToTagSmall#" "enterForCaseReturn" dSmall
  expectRight "dataToTagLarge#" dLarge
  expectRightText "tagToEnum#" "tagToEnumOutOfRange" tEnum
  expectRight "tagToEnum# literal" tEnumLit
  -- (-) unsupported shapes fail closed.
  expectLeft "dataToTag# unpinned" "unsupported primop"
    (mkMod goodCons goodTyCons liftedR "dataToTag#" [xv] intR Nothing intR)
  expectLeft "dataToTagSmall# word arg" "reference argument is a word"
    (mkMod goodCons goodTyCons intR "dataToTagSmall#" [xv] intR Nothing intR)
  expectLeft "dataToTagSmall# arity" "dataToTagSmall# arity"
    (mkMod goodCons goodTyCons liftedR "dataToTagSmall#" [xv, xv] intR Nothing intR)
  expectLeft "dataToTagSmall# tycon" "result tycon"
    (mkMod goodCons goodTyCons liftedR "dataToTagSmall#" [xv] intR (Just enumTy) intR)
  expectLeft "dataToTagSmall# ref result" "dataToTagSmall#"
    (mkMod goodCons goodTyCons liftedR "dataToTagSmall#" [xv] intR Nothing liftedR)
  expectLeft "tagToEnum# no tycon" "without result_tycon"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] liftedR Nothing liftedR)
  expectLeft "tagToEnum# unknown tycon" "unknown tycon"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] liftedR (Just (top "t" "Nope")) liftedR)
  expectLeft "tagToEnum# word result" "tagToEnum#"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] liftedR (Just enumTy) intR)
  expectLeft "tagToEnum# int reps" "non-lifted"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [xv] intR (Just enumTy) liftedR)
  expectLeft "tagToEnum# arity" "tagToEnum# arity"
    (mkMod goodCons goodTyCons intR "tagToEnum#" [] liftedR (Just enumTy) liftedR)
  expectLeft "tagToEnum# non-dense" "not dense"
    (mkMod [nullary "Ea" 1, nullary "Eb" 3] [MstgTyCon enumTy [(ea, 1), (eb, 3)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
  expectLeft "tagToEnum# tag disagrees" "tag disagrees"
    (mkMod goodCons [MstgTyCon enumTy [(ea, 2)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
  expectLeft "tagToEnum# non-nullary" "not nullary"
    (mkMod [MstgDataCon (top "d" "MkE") enumTy 1 1 (FieldReps [MstgRep "int"])]
      [MstgTyCon enumTy [(top "d" "MkE", 1)]]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
  expectLeft "tagToEnum# empty tycon" "empty tycon"
    (mkMod goodCons [MstgTyCon enumTy []]
      intR "tagToEnum#" [xv] liftedR (Just enumTy) liftedR)
