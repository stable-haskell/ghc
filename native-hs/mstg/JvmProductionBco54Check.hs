-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for BCO primops (bco54, Goal 0037), through the
-- public emitter only ('lowerProductionArchive'):
--
-- * Regression: the @GHC.Internal.PrimopWrappers@ rows for
--   @newBCO#@ and @mkApUpd0#@ refused as unsupported primops in
--   reference position / multi scrutinee.
-- * Positive: each wrapper shape, tail and multi-scrutinee, emits
--   the exact frozen production RTS status call
--   (@BcoOps.newBCO@, @BcoOps.mkApUpd0@).
-- * Negative: literal\/word operands in reference positions, a
--   non-token trailing @State#@, wrong result reps and wrong arity
--   refuse fail-closed.
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Bco54Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
a1Id, a2Id, a3Id, a4Id, a5Id :: MstgIdent
a1Id = loc "a1" 1; a2Id = loc "a2" 2; a3Id = loc "a3" 3
a4Id = loc "a4" 4; a5Id = loc "a5" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: MstgExpr -> [String] -> [MstgBinder] -> MstgModule
mkMod body res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
tailMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod prim args reps entryArgs =
  mkMod (MOp (MPrimOp prim) args (map MstgRep reps) Nothing) reps entryArgs
seqMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
seqMod prim args reps entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    fields = [b "item" [r] ix | (ix, r) <- zip [10..] reps]
    body = MCase scrut (b "s2" ["void"] 9) (MMultiAlt (fromIntegral (length reps)))
      [MstgAlt (MDataAlt unit) fields (MLit (NumberLit "int" "7"))]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
newBcoArgsT, liftedArgs :: [MstgBinder]
liftedArgs = [b "a1" ["lifted"] 1]
newBcoArgsT = [b "a1" ["unlifted"] 1, b "a2" ["unlifted"] 2
  , b "a3" ["unlifted"] 3, b "a4" ["int"] 4, b "a5" ["unlifted"] 5]
newBcoCall, mkCall :: [String]
newBcoCall = ["ghcjvm/rts/BcoOps", "newBCO"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;JLjava/lang/Object;)I"]
mkCall = ["ghcjvm/rts/BcoOps", "mkApUpd0"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
newBcoVarArgs :: [MstgArg]
newBcoVarArgs = [MVarArg a1Id, MVarArg a2Id, MVarArg a3Id
  , MVarArg a4Id, MVarArg a5Id, MVarArg voidGlobal]
main :: IO ()
main = do
  -- (R)+(+) regression shapes: PrimopWrappers tails, pinned reps.
  expectCall "newbco-tail" newBcoCall
    (runMod (tailMod "newBCO#" newBcoVarArgs ["lifted"] newBcoArgsT))
  expectCall "newbco-lit-arity" newBcoCall
    (runMod (tailMod "newBCO#"
      [MVarArg a1Id, MVarArg a2Id, MVarArg a3Id
      , MLitArg (NumberLit "int" "0"), MVarArg a5Id, MVarArg voidGlobal]
      ["lifted"] newBcoArgsT))
  expectCall "mkapupd0-tail" mkCall
    (runMod (tailMod "mkApUpd0#" [MVarArg a1Id] ["lifted"] liftedArgs))
  -- (+) multi-scrutinee rows.
  expectCall "newbco-multi" newBcoCall
    (runMod (seqMod "newBCO#" newBcoVarArgs ["lifted"] newBcoArgsT))
  expectCall "mkapupd0-multi" mkCall
    (runMod (seqMod "mkApUpd0#" [MVarArg a1Id] ["lifted"] liftedArgs))
  -- (-) literal operands, bad state, wrong reps, wrong arity.
  expectLeft "newbco-lit" (runMod (tailMod "newBCO#"
    [MLitArg NullAddrLit, MVarArg a2Id, MVarArg a3Id
    , MVarArg a4Id, MVarArg a5Id, MVarArg voidGlobal]
    ["lifted"] newBcoArgsT)) "must be a variable"
  expectLeft "mkapupd0-lit" (runMod (tailMod "mkApUpd0#"
    [MLitArg NullAddrLit] ["lifted"] liftedArgs)) "must be a variable"
  expectLeft "newbco-badstate" (runMod (tailMod "newBCO#"
    [MVarArg a1Id, MVarArg a2Id, MVarArg a3Id
    , MVarArg a4Id, MVarArg a5Id, MVarArg a1Id]
    ["lifted"] newBcoArgsT)) "state argument"
  expectLeft "newbco-badres" (runMod (seqMod "newBCO#"
    newBcoVarArgs ["unlifted"] newBcoArgsT)) "result reps"
  expectLeft "mkapupd0-badres" (runMod (tailMod "mkApUpd0#"
    [MVarArg a1Id] ["int"] liftedArgs)) "result reps"
  expectLeft "newbco-arity" (runMod (seqMod "newBCO#"
    [MVarArg a1Id, MVarArg a2Id, MVarArg a3Id, MVarArg a4Id, MVarArg a5Id]
    ["lifted"] newBcoArgsT)) "arity"
  expectLeft "mkapupd0-arity" (runMod (tailMod "mkApUpd0#"
    [MVarArg a1Id, MVarArg a1Id] ["lifted"] liftedArgs)) "arity"
  putStrLn "JvmProductionBco54Check: ok"
