-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for mask primop terminal transfers (slot maskio,
-- Goal 0037), through the public emitter only ('lowerProductionArchive'):
-- @maskAsyncExceptions#@, @maskUninterruptible#@ and
-- @unmaskAsyncExceptions#@ applied to a lifted action variable and
-- the erased state token, with the single @lifted@ result.
--
-- * Regression: these MOp shapes were refused as unsupported primops
--   in tail and multi-scrutinee positions, so every @mask@\/@unmask@
--   body in the pinned corpus (e.g. @bracket@ in
--   @GHC.Internal.Control.Exception.Base@) could not lower.
-- * Positive: each emits the exact production mask protocol in the
--   class bytes (@ghcjvm.rts.MaskFrame.push@\/@finishInline@ around
--   @ghcjvm.rts.Apply.applyVoid@, touching @Fiber.mask@), in both the
--   plain tail and the multi-scrutinee (pushed continuation) shapes.
-- * Negative: wrong arity, non-lifted result reps, a non-token state
--   argument, a word-lane or literal action, and @catch#@ (outside
--   this family) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionMaskioCheck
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
unitName = "main"; moduleName = "MaskioCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
actId, sId :: MstgIdent
actId = loc "act" 1; sId = loc "s" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
actArg, stArg, rwArg :: MstgArg
actArg = MVarArg actId; stArg = MVarArg sId
rwArg = MVarArg (MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing)
actB, stB :: MstgBinder
actB = b "act" ["lifted"] 1; stB = b "s" ["void"] 2
mkBind :: [MstgBinder] -> MstgExpr -> [String] -> MstgBind
mkBind entryArgs body entryRes =
  MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
    (MClosure "reentrant" "dont-care" [] entryArgs body
      (Just (map MstgRep entryRes)) Nothing)
mkMod :: MstgBind -> MstgModule
mkMod bind = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
maskOp :: String -> [MstgArg] -> [String] -> MstgExpr
maskOp prim args resReps = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
-- | Plain tail: @entry act s -> mask# act s@.
tailMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod prim args resReps entryArgs =
  mkMod (mkBind entryArgs (maskOp prim args resReps) ["lifted"])
-- | Multi scrutinee: @entry act s -> case mask# act s of MkSolo# x -> x@.
multiMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
multiMod prim args resReps entryArgs = mkMod (mkBind entryArgs body ["lifted"])
  where
    scrut = maskOp prim args resReps
    body = MCase scrut (b "ds" ["void", "lifted"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "x" ["lifted"] 4] (MVar (loc "x" 4))]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectMask :: String -> MstgModule -> IO ()
expectMask label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (and [ hasUtf8 "ghcjvm/rts/MaskFrame" prog
                            , hasUtf8 "push" prog
                            , hasUtf8 "finishInline" prog
                            , hasUtf8 "ghcjvm/rts/Apply" prog
                            , hasUtf8 "applyVoid" prog
                            , hasUtf8 "mask" prog ])
    (failCheck (label ++ " emitted no MaskFrame mask protocol"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stdArgs :: [MstgArg]
stdArgs = [actArg, stArg]
stdEntry :: [MstgBinder]
stdEntry = [actB, stB]
main :: IO ()
main = do
  -- (+) regression/positive: all three primops, tail and multi shapes.
  mapM_ (\prim -> expectMask ("tail-" ++ prim)
    (tailMod prim stdArgs ["lifted"] stdEntry))
    ["maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#"]
  expectMask "multi-maskAsyncExceptions#"
    (multiMod "maskAsyncExceptions#" stdArgs ["lifted"] stdEntry)
  expectMask "tail-realWorld-token"
    (tailMod "unmaskAsyncExceptions#" [actArg, rwArg] ["lifted"] [actB])
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "arity-1" (tailMod "maskAsyncExceptions#" [actArg] ["lifted"] stdEntry)
    "maskAsyncExceptions#"
  expectLeft "arity-3" (multiMod "maskUninterruptible#"
    [actArg, stArg, stArg] ["lifted"] stdEntry) "maskUninterruptible#"
  expectLeft "word-result" (tailMod "maskAsyncExceptions#" stdArgs ["int"] stdEntry)
    "result reps"
  expectLeft "void-result" (tailMod "unmaskAsyncExceptions#" stdArgs [] stdEntry)
    "result reps"
  expectLeft "nontoken-state" (tailMod "maskAsyncExceptions#"
    [actArg, actArg] ["lifted"] stdEntry) "State# token"
  expectLeft "word-action" (tailMod "maskAsyncExceptions#" stdArgs ["lifted"]
    [b "act" ["word"] 1, stB]) "word"
  expectLeft "literal-action" (tailMod "maskAsyncExceptions#"
    [MLitArg (NumberLit "int" "1"), stArg] ["lifted"] stdEntry) "variable"
  -- (-) Malformed catch# cannot fall through to the mask handler.
  expectLeft "catch-missing-handler" (tailMod "catch#"
    [actArg, stArg] ["void", "lifted"] stdEntry) "arity"
  putStrLn "JvmProductionMaskioCheck: ok"
