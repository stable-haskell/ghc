-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for heap-inspection primops (heapprim52, Goal
-- 0037), through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: the @GHC.Internal.PrimopWrappers@ rows for
--   @unpackClosure#@, @getApStackVal#@, @anyToAddr#@ and
--   @addrToAny#@ (plus the @StaticPtr@ / @Compact.Serialized@
--   multi-scrutinee rows) refused as unsupported primops in
--   reference position / multi scrutinee.
-- * Positive: each wrapper shape, tail and multi-scrutinee, emits
--   the exact frozen production RTS status call
--   (@UnpackClosureOps.unpack@, @ApStackValOps.get@,
--   @HeapAddrOps.anyToAddr@ \/ @addrToAny@).
-- * Negative: literal\/word operands in reference positions, wrong
--   result reps and wrong arity refuse fail-closed.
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
unitName = "main"; moduleName = "Heapprim52Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
a1Id, a2Id :: MstgIdent
a1Id = loc "a1" 1; a2Id = loc "a2" 2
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
liftedArgs, addrArgs, intArgs :: [MstgBinder]
liftedArgs = [b "a1" ["lifted"] 1]
addrArgs = [b "a1" ["addr"] 1]
intArgs = [b "a1" ["lifted"] 1, b "a2" ["int"] 2]
unpackCall, apCall, anyAddrCall, addrAnyCall :: [String]
unpackCall = ["ghcjvm/rts/UnpackClosureOps", "unpack"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
apCall = ["ghcjvm/rts/ApStackValOps", "get"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"]
anyAddrCall = ["ghcjvm/rts/HeapAddrOps", "anyToAddr"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
addrAnyCall = ["ghcjvm/rts/HeapAddrOps", "addrToAny"
  , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"]
main :: IO ()
main = do
  -- (R)+(+) regression shapes: PrimopWrappers tails, pinned reps.
  expectCall "unpack-tail" unpackCall
    (runMod (tailMod "unpackClosure#" [MVarArg a1Id]
      ["addr", "unlifted", "unlifted"] liftedArgs))
  expectCall "apstack-tail" apCall
    (runMod (tailMod "getApStackVal#" [MVarArg a1Id, MVarArg a2Id]
      ["int", "lifted"] intArgs))
  expectCall "anytoaddr-tail" anyAddrCall
    (runMod (tailMod "anyToAddr#" [MVarArg a1Id, MVarArg voidGlobal]
      ["addr"] liftedArgs))
  expectCall "addrtoany-tail" addrAnyCall
    (runMod (tailMod "addrToAny#" [MVarArg a1Id] ["lifted"] addrArgs))
  -- (+) multi-scrutinee rows: StaticPtr addrToAny#, Serialized anyToAddr#.
  expectCall "unpack-multi" unpackCall
    (runMod (seqMod "unpackClosure#" [MVarArg a1Id]
      ["addr", "unlifted", "unlifted"] liftedArgs))
  expectCall "apstack-multi" apCall
    (runMod (seqMod "getApStackVal#" [MVarArg a1Id, MVarArg a2Id]
      ["int", "lifted"] intArgs))
  expectCall "anytoaddr-multi" anyAddrCall
    (runMod (seqMod "anyToAddr#" [MVarArg a1Id, MVarArg voidGlobal]
      ["addr"] liftedArgs))
  expectCall "addrtoany-multi" addrAnyCall
    (runMod (seqMod "addrToAny#" [MVarArg a1Id] ["lifted"] addrArgs))
  -- (-) literal operands, wrong reps, wrong arity fail closed.
  expectLeft "unpack-lit" (runMod (tailMod "unpackClosure#"
    [MLitArg (NumberLit "int" "1")] ["addr", "unlifted", "unlifted"]
    liftedArgs)) "must be a variable"
  expectLeft "addrtoany-lit" (runMod (seqMod "addrToAny#"
    [MLitArg NullAddrLit] ["lifted"] addrArgs)) "must be a variable"
  expectLeft "anytoaddr-wordres" (runMod (tailMod "anyToAddr#"
    [MVarArg a1Id, MVarArg voidGlobal] ["word"] liftedArgs)) "result reps"
  expectLeft "unpack-badres" (runMod (seqMod "unpackClosure#"
    [MVarArg a1Id] ["lifted"] liftedArgs)) "result reps"
  expectLeft "apstack-arity" (runMod (seqMod "getApStackVal#"
    [MVarArg a1Id] ["int", "lifted"] intArgs)) "arity"
  putStrLn "JvmProductionHeapprim52Check: ok"
