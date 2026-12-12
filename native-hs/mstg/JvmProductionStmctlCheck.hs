-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for STM primop terminal transfers (slot stmctl,
-- Goal 0037), through the public emitter only ('lowerProductionArchive'):
--
-- * Regression: tail and multi-scrutinee @atomically#@, @retry#@,
--   @catchRetry#@ and @catchSTM#@ were refused as unsupported primop
--   shapes in the pinned 207 corpus (@GHC.Internal.Conc.Sync@,
--   @GHC.Internal.Conc.IO@, @GHC.Internal.Event.Thread@).
-- * Positive: each emits its exact RTS frame protocol at tail, under
--   a pushed multi continuation in scrutinee
--   position (@finishInline@ around @Apply.applyVoid@, push +
--   applyVoid with no mask for catchSTM#, @Stm.retry@ for retry#).
-- * Negative: arity, state-token, operand-lane, result-rep, TVar and
--   @MPrimCall@ shapes refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionStmctlCheck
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
unitName = "main"; moduleName = "StmctlCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
actId, altId, sId :: MstgIdent
actId = loc "act" 0; altId = loc "alt" 1; sId = loc "s" 2
actA, altA, sA :: MstgArg
actA = MVarArg actId; altA = MVarArg altId; sA = MVarArg sId
std2, std3, std1 :: [MstgBinder]
std2 = [b "act" ["lifted"] 0, b "s" ["void"] 2]
std3 = [b "act" ["lifted"] 0, b "alt" ["lifted"] 1, b "s" ["void"] 2]
std1 = [b "s" ["void"] 2]
mkMod :: [MstgBinder] -> [String] -> MstgExpr -> MstgModule
mkMod entryArgs res body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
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
expectAbsent :: String -> MstgModule -> String -> IO ()
expectAbsent label m needle = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (not (hasUtf8 needle prog))
    (failCheck (label ++ " unexpectedly emitted '" ++ needle ++ "'"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  let atomNeedles = ["ghcjvm/rts/AtomicallyFrame", "push", "finishInline"
        , "ghcjvm/rts/Apply", "applyVoid"]
      retryNeedles = ["ghcjvm/rts/CatchRetryFrame", "push", "finishInline"
        , "ghcjvm/rts/Apply", "applyVoid"]
  -- (+) regression/positive: tail position, all four primops.
  expectOk "tail-atomically"
    (mkMod std2 ["lifted"] (op "atomically#" [actA, sA] ["lifted"])) atomNeedles
  expectOk "tail-atomically-unlifted"
    (mkMod std2 ["unlifted"] (op "atomically#" [actA, sA] ["unlifted"])) atomNeedles
  expectLeft "tail-atomically-addr"
    (mkMod std2 ["addr"] (op "atomically#" [actA, sA] ["addr"])) "result reps"
  expectLeft "tail-atomically-word"
    (mkMod std2 ["int"] (op "atomically#" [actA, sA] ["int"])) "result reps"
  expectOk "tail-catchRetry"
    (mkMod std3 ["lifted"] (op "catchRetry#" [actA, altA, sA] ["lifted"])) retryNeedles
  expectOk "tail-catchSTM"
    (mkMod std3 ["lifted"] (op "catchSTM#" [actA, altA, sA] ["lifted"]))
    ["ghcjvm/rts/CatchStmFrame", "push", "ghcjvm/rts/Apply", "applyVoid"]
  expectAbsent "catchSTM-no-finishInline-or-mask"
    (mkMod std3 ["lifted"] (op "catchSTM#" [actA, altA, sA] ["lifted"])) "finishInline"
  expectOk "tail-retry"
    (mkMod std1 ["lifted"] (op "retry#" [sA] ["lifted"]))
    ["ghcjvm/rts/Stm", "retry"]
  -- (+) under a pushed multi continuation.
  expectOk "multi-atomically"
    (mkMod std2 ["int"] (multi (op "atomically#" [actA, sA] ["lifted"]))) atomNeedles
  expectOk "multi-catchRetry"
    (mkMod std3 ["int"] (multi (op "catchRetry#" [actA, altA, sA] ["lifted"]))) retryNeedles
  expectOk "multi-retry"
    (mkMod std1 ["int"] (multi (op "retry#" [sA] ["lifted"])))
    ["ghcjvm/rts/Stm", "retry"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "atomically-arity-1"
    (mkMod std2 ["lifted"] (op "atomically#" [actA] ["lifted"])) "atomically# arity"
  expectLeft "atomically-arity-3"
    (mkMod std2 ["lifted"] (op "atomically#" [actA, sA, sA] ["lifted"])) "atomically# arity"
  expectLeft "atomically-nontoken"
    (mkMod std2 ["lifted"] (op "atomically#" [actA, actA] ["lifted"])) "State# token"
  expectLeft "atomically-lit-action"
    (mkMod std2 ["lifted"] (op "atomically#" [MLitArg (NumberLit "int" "1"), sA] ["lifted"])) "reference-lane variable"
  expectLeft "atomically-word-action"
    (mkMod [b "act" ["int"] 0, b "s" ["void"] 2] ["lifted"] (op "atomically#" [actA, sA] ["lifted"])) "reference argument is a word"
  expectLeft "atomically-bad-reps"
    (mkMod std2 ["lifted"] (op "atomically#" [actA, sA] ["lifted", "lifted"])) "result reps"
  expectLeft "retry-arity-0"
    (mkMod std1 ["lifted"] (op "retry#" [] ["lifted"])) "retry# arity"
  expectLeft "retry-arity-2"
    (mkMod std1 ["lifted"] (op "retry#" [sA, sA] ["lifted"])) "retry# arity"
  expectLeft "retry-bad-reps"
    (mkMod std1 ["lifted"] (op "retry#" [sA] [])) "result reps"
  expectLeft "catchRetry-arity-2"
    (mkMod std3 ["lifted"] (op "catchRetry#" [actA, sA] ["lifted"])) "catchRetry# arity"
  expectLeft "catchRetry-lit-right"
    (mkMod std3 ["lifted"] (op "catchRetry#" [actA, MLitArg (NumberLit "int" "1"), sA] ["lifted"])) "reference-lane variable"
  expectLeft "catchSTM-arity-2"
    (mkMod std3 ["lifted"] (op "catchSTM#" [actA, sA] ["lifted"])) "catchSTM# arity"
  expectLeft "catchSTM-nontoken"
    (mkMod std3 ["lifted"] (op "catchSTM#" [actA, altA, actA] ["lifted"])) "State# token"
  -- (-) malformed TVar primops and non-primop spellings.
  expectLeft "newTVar-no-state" (mkMod std2 ["unlifted"] (op "newTVar#" [actA] ["unlifted"])) ""
  expectLeft "primcall-spelling"
    (mkMod std2 ["lifted"] (MOp (MPrimCall "atomically#" "ghc-internal") [actA, sA] [MstgRep "lifted"] Nothing)) ""
  putStrLn "JvmProductionStmctlCheck: ok"
