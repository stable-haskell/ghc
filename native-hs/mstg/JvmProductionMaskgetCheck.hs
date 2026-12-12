-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @getMaskingState#@ and @myThreadId#@ as
-- @MMultiAlt@ scrutinees through the public emitter only
-- ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: these MOp scrutinees were refused as unsupported
--   primops in the production kernel.
-- * Positive: each emits its exact RTS leg in the produced class
--   bytes (@Fiber.mask@ volatile read widened to the word lane;
--   @ThreadId.forFiber@ on the running fiber), via both the erased
--   local state token and the pinned @void#@ global of the real
--   boot-corpus shapes.
-- * Negative: wrong arity, mismatched physical result reps, a
--   non-token state argument, a literal state argument, and an
--   out-of-family primop refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerMaskQuery' at the MOp callsites in JvmProductionLower
-- (not run this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionMaskgetCheck.hs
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
unitName = "main"; moduleName = "MaskgetCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
sId, vId :: MstgIdent
sId = loc "s" 3; vId = loc "v" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> String -> MstgModule
mkMod prim resReps args entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    altB = b "x" resReps 4
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] (MVar (loc "x" 4))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label m owner meth = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stBind :: MstgBinder
stBind = b "s" ["void"] 3
maskLocal, maskGlobal, tidLocal :: MstgModule
maskLocal = mkMod "getMaskingState#" ["int"] [MVarArg sId] [stBind] "int"
maskGlobal = mkMod "getMaskingState#" ["int"] [MVarArg voidGlobal] [stBind] "int"
tidLocal = mkMod "myThreadId#" ["unlifted"] [MVarArg sId] [stBind] "unlifted"
main :: IO ()
main = do
  -- (+) regression/positive: the exact Java-emitter legs.
  expectCall "getMaskingState#-local" maskLocal "ghcjvm/rts/Fiber" "mask"
  expectCall "getMaskingState#-void-global" maskGlobal "ghcjvm/rts/Fiber" "mask"
  expectCall "myThreadId#" tidLocal "ghcjvm/rts/ThreadId" "forFiber"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "mask-arity-0" (runMod (mkMod "getMaskingState#" ["int"]
    [] [stBind] "int")) "mask-query getMaskingState# arity"
  expectLeft "mask-arity-2" (runMod (mkMod "getMaskingState#" ["int"]
    [MVarArg sId, MVarArg sId] [stBind] "int")) "arity"
  expectLeft "mask-result-rep" (runMod (mkMod "getMaskingState#" ["lifted"]
    [MVarArg sId] [stBind] "lifted")) "result reps"
  expectLeft "mask-state-not-token" (runMod (mkMod "getMaskingState#" ["int"]
    [MVarArg vId] [b "v" ["lifted"] 1] "int")) "State# token"
  expectLeft "mask-literal-state" (runMod (mkMod "getMaskingState#" ["int"]
    [intL "0"] [stBind] "int")) "State# token"
  expectLeft "tid-arity-0" (runMod (mkMod "myThreadId#" ["unlifted"]
    [] [stBind] "unlifted")) "mask-query myThreadId# arity"
  expectLeft "tid-result-rep" (runMod (mkMod "myThreadId#" ["int"]
    [MVarArg sId] [stBind] "int")) "result reps"
  expectLeft "tid-state-not-token" (runMod (mkMod "myThreadId#" ["unlifted"]
    [MVarArg vId] [b "v" ["lifted"] 1] "unlifted")) "State# token"
  -- (-) outside the family: no fallback, fail closed downstream.
  expectLeft "outside-family" (runMod (mkMod "noSuchMaskgetPrimop#" ["int"]
    [MVarArg sId] [stBind] "int")) "unsupported"
  putStrLn "JvmProductionMaskgetCheck: ok"
