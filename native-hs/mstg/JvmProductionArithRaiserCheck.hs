-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the arithmetic raise trio terminal transfers
-- (slot raiser, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the defining primops in
--   @GHC.Internal.Prim.Exception@ failed as @primop in reference
--   position@, so every @raiseDivZero#@\/@raiseOverflow#@\/
--   @raiseUnderflow@ body could not lower at all.
-- * Positive: each trio primop emits its @RtsExceptions@ singleton
--   placeholder through @Fiber.raiseUser@ (status @CIReturn@), at
--   tail, single-word, and under a pushed multi continuation.
-- * Negative: wrong arities, a non-token state argument, malformed
--   result reps, and non-bare-primop spellings refuse fail-closed.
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
unitName = "main"; moduleName = "ArithRaiserCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
tyId, soloCon :: MstgIdent
tyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
sId, eId :: MstgIdent
sId = loc "s" 2; eId = loc "e" 0
sA, eA :: MstgArg
sA = MVarArg sId; eA = MVarArg eId
stdTok :: [MstgBinder]
stdTok = [b "s" ["void"] 2]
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
-- | @case scrut of MkSolo# ipv -> 41@ (multi continuation).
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
  -- (+) regression/positive: tail trio, one per primop.
  let trio = [ ("raiseDivZero#", "divZero")
             , ("raiseOverflow#", "overflow")
             , ("raiseUnderflow#", "underflow") ]
  mapM_ (\(p, meth) -> expectOk ("tail-" ++ p)
    (mkMod stdTok ["lifted"] (op p [sA] ["lifted"]))
    ["ghcjvm/rts/RtsExceptions", meth, "ghcjvm/rts/Fiber", "raiseUser"]) trio
  -- (+) single-word scrutinee and multi continuation (divZero row).
  expectOk "word-divzero-scrutinee"
    (mkMod stdTok ["int"]
      (MCase (op "raiseDivZero#" [sA] ["int"]) (b "v" ["int"] 42)
        (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt [] (MVar (loc "v" 42))]))
    ["divZero", "raiseUser"]
  expectOk "multi-overflow"
    (mkMod stdTok ["int"] (multi (op "raiseOverflow#" [sA] ["lifted"])))
    ["overflow", "raiseUser"]
  expectOk "multi-underflow"
    (mkMod stdTok ["int"] (multi (op "raiseUnderflow#" [sA] ["lifted"])))
    ["underflow", "raiseUser"]
  -- (-) malformed trio shapes refuse fail-closed.
  expectLeft "divzero-arity-0"
    (mkMod stdTok ["lifted"] (op "raiseDivZero#" [] ["lifted"]))
    "raiseDivZero# arity"
  expectLeft "overflow-arity-2"
    (mkMod stdTok ["lifted"] (op "raiseOverflow#" [sA, sA] ["lifted"]))
    "raiseOverflow# arity"
  expectLeft "underflow-nontoken"
    (mkMod [b "e" ["lifted"] 0] ["lifted"]
      (op "raiseUnderflow#" [eA] ["lifted"]))
    "raiseUnderflow# state argument is not the erased State# token"
  expectLeft "divzero-lit-token"
    (mkMod stdTok ["lifted"]
      (op "raiseDivZero#" [MLitArg (NumberLit "int" "1")] ["lifted"]))
    "raiseDivZero# state argument is not the erased State# token"
  expectLeft "overflow-bad-reps"
    (mkMod stdTok ["lifted"] (op "raiseOverflow#" [sA] ["float"]))
    "transfer result reps do not match the return shape"
  -- (-) spellings outside the bare-primop family refuse.
  expectLeft "divzero-primcall-spelling"
    (mkMod stdTok ["lifted"]
      (MOp (MPrimCall "raiseDivZero#" "ghc-internal") [sA]
        [MstgRep "lifted"] Nothing)) ""
  expectLeft "unknown-primop-spelling"
    (mkMod stdTok ["lifted"] (op "raiseDivZer0#" [sA] ["lifted"])) ""
  putStrLn "JvmProductionArithRaiserCheck: ok"
