-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for pure @raise#@\/@keepAlive#@ terminal transfers
-- (slot purethrow, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: tail and multi-scrutinee @raise#@\/@keepAlive#@ were
--   refused as unsupported primop shapes, so every
--   @GHC.Internal.Exception@\/@GHC.Internal.Err@ throw body and every
--   @alloca@\/@ForeignPtr@ keep-alive body could not lower at all.
--   Regression (T10481 capture shape): @raise# payload :: Int#@
--   (node reps @["int"]@, reference-lane payload) in a
--   @["lifted"]@-result closure tail ('ResR') was refused by strict
--   result-shape equality although @raise#@ never returns a lane.
-- * Positive: @raise#@ emits @Fiber.raiseUser@ and @keepAlive#@
--   emits @KeepAlive.apply@ (the RTS rooting entry), at tail,
--   single-word, and under a pushed multi continuation; an
--   unlifted kept operand is admitted.
-- * Negative: wrong arities, a non-token state argument, word-lane
--   or literal keepAlive operands, word raise payloads, malformed
--   result reps, and primcall spellings refuse fail-closed.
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
unitName = "main"; moduleName = "PurethrowCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
tyId, soloCon :: MstgIdent
tyId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
eId, kId, sId, aId :: MstgIdent
eId = loc "e" 0; kId = loc "kept" 1; sId = loc "s" 2; aId = loc "act" 3
eA, kA, sA, aA :: MstgArg
eA = MVarArg eId; kA = MVarArg kId; sA = MVarArg sId; aA = MVarArg aId
stdKeep :: [MstgBinder]
stdKeep = [b "kept" ["lifted"] 1, b "s" ["void"] 2, b "act" ["lifted"] 3]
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
raiseE :: [MstgArg] -> [String] -> MstgExpr
raiseE args reps = op "raise#" args reps
keepE :: [MstgArg] -> [String] -> MstgExpr
keepE args reps = op "keepAlive#" args reps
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
  -- (+) regression/positive: tail raise#, lifted and single-word.
  let raiseNeedles = ["ghcjvm/rts/Fiber", "raiseUser"]
      keepNeedles = ["ghcjvm/rts/KeepAlive", "apply"]
  expectOk "tail-raise-lifted"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA] ["lifted"]))
    raiseNeedles
  -- (+) regression: T10481 shape, @["int"]@ raise# in a lifted tail.
  expectOk "tail-raise-int-in-lifted"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA] ["int"]))
    raiseNeedles
  expectOk "word-raise-scrutinee"
    (mkMod [b "e" ["lifted"] 0] ["int"]
      (MCase (raiseE [eA] ["int"]) (b "v" ["int"] 42) (MPrimAlt (MstgRep "int"))
        [MstgAlt MDefaultAlt [] (MVar (loc "v" 42))])) raiseNeedles
  expectOk "multi-raise"
    (mkMod [b "e" ["lifted"] 0] ["int"] (multi (raiseE [eA] ["lifted"])))
    raiseNeedles
  -- (+) tail/multi keepAlive#, lifted and unlifted kept operands.
  expectOk "tail-keepalive"
    (mkMod stdKeep ["lifted"] (keepE [kA, sA, aA] ["lifted"])) keepNeedles
  expectOk "tail-keepalive-unlifted-kept"
    (mkMod [b "kept" ["unlifted"] 1, b "s" ["void"] 2, b "act" ["lifted"] 3]
      ["lifted"] (keepE [kA, sA, aA] ["lifted"])) keepNeedles
  expectOk "multi-keepalive"
    (mkMod stdKeep ["int"] (multi (keepE [kA, sA, aA] ["lifted"]))) keepNeedles
  -- (-) malformed raise# shapes refuse before any raise emission.
  expectLeft "raise-arity-0"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [] ["lifted"])) "raise# arity"
  expectLeft "raise-arity-2"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA, eA] ["lifted"]))
    "raise# arity"
  expectLeft "raise-word-payload"
    (mkMod [b "e" ["int"] 0] ["lifted"] (raiseE [eA] ["lifted"]))
    "reference argument is a word"
  expectLeft "raise-bad-reps"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA] ["float"])) ""
  -- (-) the narrow admission is exactly ["int"] into ResR: every
  -- other mismatch, and malformed checked-transfer shapes, refuse.
  expectLeft "raise-int-in-tuple"
    (mkMod [b "e" ["lifted"] 0] ["int", "int"] (raiseE [eA] ["int"]))
    "transfer result reps do not match"
  expectLeft "raise-word-in-lifted"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA] ["word"]))
    "transfer result reps do not match"
  expectLeft "raise-bogus-reps"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA] ["bogus"]))
    "raise# result reps"
  expectLeft "raise-int-word-payload"
    (mkMod [b "e" ["int"] 0] ["lifted"] (raiseE [eA] ["int"]))
    "reference argument is a word"
  expectLeft "raise-int-arity-0"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [] ["int"]))
    "raise# arity"
  expectLeft "raise-int-arity-2"
    (mkMod [b "e" ["lifted"] 0] ["lifted"] (raiseE [eA, eA] ["int"]))
    "raise# arity"
  expectLeft "raise-int-multi-scrutinee"
    (mkMod [b "e" ["lifted"] 0] ["int"] (multi (raiseE [eA] ["int"])))
    "do not disambiguate"
  -- (-) malformed keepAlive# shapes refuse fail-closed.
  expectLeft "keepalive-arity-2"
    (mkMod stdKeep ["lifted"] (keepE [kA, sA] ["lifted"])) "keepAlive# arity"
  expectLeft "keepalive-arity-4"
    (mkMod stdKeep ["lifted"] (keepE [kA, sA, aA, aA] ["lifted"]))
    "keepAlive# arity"
  expectLeft "keepalive-nontoken"
    (mkMod stdKeep ["lifted"] (keepE [kA, kA, aA] ["lifted"])) "State# token"
  expectLeft "keepalive-bad-reps"
    (mkMod stdKeep ["lifted"] (keepE [kA, sA, aA] ["int"])) "keepAlive#"
  expectLeft "keepalive-word-kept"
    (mkMod [b "kept" ["int"] 1, b "s" ["void"] 2, b "act" ["lifted"] 3]
      ["lifted"] (keepE [kA, sA, aA] ["lifted"])) "reference argument is a word"
  expectLeft "keepalive-lit-action"
    (mkMod stdKeep ["lifted"]
      (keepE [kA, sA, MLitArg (NumberLit "int" "1")] ["lifted"]))
    "reference-lane variable"
  expectLeft "keepalive-word-action"
    (mkMod [b "kept" ["lifted"] 1, b "s" ["void"] 2, b "act" ["int"] 3]
      ["lifted"] (keepE [kA, sA, aA] ["lifted"])) "reference argument is a word"
  -- (-) primcall spelling is outside the bare-primop family.
  expectLeft "raise-primcall-spelling"
    (mkMod [b "e" ["lifted"] 0] ["lifted"]
      (MOp (MPrimCall "raise#" "ghc-internal") [eA] [MstgRep "lifted"] Nothing)) ""
  putStrLn "JvmProductionPurethrowCheck: ok"
