-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @catch#@\/@raiseIO#@ terminal transfers (slot
-- catchio, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: tail and multi-scrutinee @catch#@\/@raiseIO#@ were
--   refused as unsupported primop shapes, so every
--   @IO.Handle@\/@Control.Exception@ body using them could not
--   lower at all.
-- * Positive: @catch#@ emits the standard compiled frame
--   (@CatchFrame.pushCompiledWithPop@ plus @standardTrampoline@,
--   @Apply.applyVoid@, inline pop and the @popFromReturnPoint@
--   return point) and @raiseIO#@ emits @Fiber.raiseUser@, at tail,
--   single-word, and under a pushed multi continuation.
-- * Negative: wrong arities, non-token state arguments, word-lane
--   or literal catch operands, word raise payloads, malformed
--   result reps, and outside-family spellings refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionCatchioCheck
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
unitName = "main"; moduleName = "CatchioCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
tyId, soloCon :: MstgIdent
tyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
ioId, hId, sId, eId :: MstgIdent
ioId = loc "io" 0; hId = loc "h" 1; sId = loc "s" 2; eId = loc "e" 3
ioA, hA, sA, eA :: MstgArg
ioA = MVarArg ioId; hA = MVarArg hId; sA = MVarArg sId; eA = MVarArg eId
stdCatch :: [MstgBinder]
stdCatch = [b "io" ["lifted"] 0, b "h" ["lifted"] 1, b "s" ["void"] 2]
mkMod :: [MstgBinder] -> [String] -> MstgExpr -> MstgModule
mkMod entryArgs res body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon soloCon tyId 1 1 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
op :: String -> [MstgArg] -> [String] -> MstgExpr
op n args reps = MOp (MPrimOp n) args (map MstgRep reps) Nothing
catchE :: [MstgArg] -> [String] -> MstgExpr
catchE args reps = op "catch#" args reps
raiseE :: [MstgArg] -> [String] -> MstgExpr
raiseE args reps = op "raiseIO#" args reps
-- | @case catch# io h s of MkSolo# ipv -> 41@ (multi continuation).
multi :: MstgExpr -> MstgExpr
multi scrut = MCase scrut (b "ds" ["lifted"] 9) (MMultiAlt 1)
  [MstgAlt (MDataAlt soloCon) [b "ipv" ["lifted"] 8] (MLit (NumberLit "int" "41"))]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectOk :: String -> MstgModule -> [String] -> IO ()
expectOk label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> mapM_ (\n -> unless (hasUtf8 n prog)
    (failCheck (label ++ " emitted no '" ++ n ++ "'"))) needles
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: tail catch#, lifted and single-word.
  let catchNeedles = ["ghcjvm/rts/CatchFrame", "pushCompiledWithPop"
        , "standardTrampoline", "popCompiledInline", "popFromReturnPoint"
        , "ghcjvm/rts/Apply", "applyVoid"]
  expectOk "tail-catch-lifted"
    (mkMod stdCatch ["lifted"] (catchE [ioA, hA, sA] ["lifted"])) catchNeedles
  expectOk "tail-catch-word"
    (mkMod stdCatch ["int"] (catchE [ioA, hA, sA] ["int"])) catchNeedles
  expectOk "word-primitive-scrutinee"
    (mkMod stdCatch ["int"] (MCase (catchE [ioA, hA, sA] ["int"])
      (b "v" ["int"] 42) (MPrimAlt (MstgRep "int"))
      [MstgAlt MDefaultAlt [] (MVar (loc "v" 42))])) catchNeedles
  -- (+) tail raiseIO#.
  expectOk "tail-raiseIO"
    (mkMod [b "e" ["lifted"] 3, b "s" ["void"] 2] ["lifted"]
      (raiseE [eA, sA] ["lifted"]))
    ["ghcjvm/rts/Fiber", "raiseUser"]
  -- (+) under a pushed multi continuation: catch# and raiseIO#.
  expectOk "multi-catch"
    (mkMod stdCatch ["int"] (multi (catchE [ioA, hA, sA] ["lifted"])))
    catchNeedles
  expectOk "multi-raiseIO"
    (mkMod [b "e" ["lifted"] 3, b "s" ["void"] 2] ["int"]
      (multi (raiseE [eA, sA] ["lifted"])))
    ["raiseUser"]
  -- (-) malformed in-family shapes refuse before any frame emission.
  expectLeft "catch-arity-2"
    (mkMod stdCatch ["lifted"] (catchE [ioA, hA] ["lifted"])) "catch# arity"
  expectLeft "catch-arity-4"
    (mkMod stdCatch ["lifted"] (catchE [ioA, hA, sA, sA] ["lifted"])) "catch# arity"
  expectLeft "catch-nontoken"
    (mkMod stdCatch ["lifted"] (catchE [ioA, hA, ioA] ["lifted"])) "State# token"
  expectLeft "catch-word-action"
    (mkMod [b "io" ["int"] 0, b "h" ["lifted"] 1, b "s" ["void"] 2] ["lifted"]
      (catchE [ioA, hA, sA] ["lifted"])) "reference argument is a word"
  expectLeft "catch-lit-handler"
    (mkMod stdCatch ["lifted"]
      (catchE [ioA, MLitArg (NumberLit "int" "1"), sA] ["lifted"]))
    "reference-lane variable"
  expectLeft "catch-bad-reps"
    (mkMod stdCatch ["lifted"] (catchE [ioA, hA, sA] ["float"])) ""
  expectLeft "raise-arity-1"
    (mkMod [b "e" ["lifted"] 3, b "s" ["void"] 2] ["lifted"]
      (raiseE [eA] ["lifted"])) "raiseIO# arity"
  expectLeft "raise-arity-3"
    (mkMod [b "e" ["lifted"] 3, b "s" ["void"] 2] ["lifted"]
      (raiseE [eA, sA, sA] ["lifted"])) "raiseIO# arity"
  expectLeft "raise-nontoken"
    (mkMod [b "e" ["lifted"] 3, b "s" ["void"] 2] ["lifted"]
      (raiseE [eA, eA] ["lifted"])) "State# token"
  expectLeft "raise-word-payload"
    (mkMod [b "e" ["int"] 3, b "s" ["void"] 2] ["lifted"]
      (raiseE [eA, sA] ["lifted"])) "reference argument is a word"
  -- (-) outside the family fails closed, no fallback.
  expectLeft "catchRetry-missing-right"
    (mkMod stdCatch ["lifted"] (op "catchRetry#" [ioA, sA] ["lifted"])) "arity"
  expectLeft "primcall-spelling"
    (mkMod stdCatch ["lifted"]
      (MOp (MPrimCall "catch#" "ghc-internal") [ioA, hA, sA]
        [MstgRep "lifted"] Nothing)) ""
  putStrLn "JvmProductionCatchioCheck: ok"
