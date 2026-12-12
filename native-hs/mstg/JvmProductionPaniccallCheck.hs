-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for boot-closure panic primcalls (slot paniccall,
-- Goal 0037), through the public emitter only ('lowerProductionProgram'):
-- the exact @GHC.Internal.Prim.Panic@ shape -- a zero-arity
-- @MMultiAlt@ case whose scrutinee is
-- @MPrimCall stg_paniczh\/stg_absentErrorzh@ @(addr, void#) -> []@.
--
-- * Regression: that scrutinee was refused as an unsupported multi
--   primop shape, so @panicError@\/@absentError@\/@absentSumFieldError@
--   bodies could not lower at all.
-- * Positive: both labels emit a terminal
--   @ghcjvm.rts.CStringOps.panic@\/@absentError@ call (fiber plus the
--   @Addr@-cast message) in the produced class bytes; the multi
--   alternative body is dead (FAULT is terminal, never a value).
-- * Negative: wrong unit, arity, result reps, message lane, state
--   token, and non-primcall spellings all refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionPaniccallCheck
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
unitName = "main"; moduleName = "PaniccallCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
errId, stateId :: MstgIdent
errId = loc "errmsg" 0; stateId = loc "s" 1
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
addrArg, rwArg :: MstgArg
addrArg = MVarArg errId; rwArg = MVarArg rwId
-- | @entry errmsg -> case primcall err realWorld# of (##) -> 41@.
mkMod :: MstgOp -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args resReps Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
pc :: String -> String -> MstgOp
pc label unit = MPrimCall label unit
stdEntry :: [MstgBinder]
stdEntry = [b "errmsg" ["addr"] 0]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> IO ()
expectCall label meth = case run (mkMod (pc label "ghc-internal")
    [addrArg, rwArg] [] stdEntry) of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/CStringOps" prog
                      && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no CStringOps." ++ meth ++ " call"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: both pinned primcall labels, terminal.
  expectCall "stg_paniczh" "panic"
  expectCall "stg_absentErrorzh" "absentError"
  -- (+) a void formal state token takes the same terminal leg.
  case run (mkMod (pc "stg_paniczh" "ghc-internal")
      [addrArg, MVarArg stateId] [] [b "errmsg" ["addr"] 0, b "s" ["void"] 1]) of
    Right _ -> pure ()
    Left why -> failCheck ("void-token formal refused: " ++ why)
  -- (-) malformed in-family shapes refuse before any call.
  expectLeft "wrong-unit" (mkMod (pc "stg_paniczh" "other-unit")
    [addrArg, rwArg] [] stdEntry) "stg_paniczh unit"
  expectLeft "arity-1" (mkMod (pc "stg_paniczh" "ghc-internal")
    [addrArg] [] stdEntry) "stg_paniczh arity"
  expectLeft "arity-3" (mkMod (pc "stg_absentErrorzh" "ghc-internal")
    [addrArg, rwArg, rwArg] [] stdEntry) "stg_absentErrorzh arity"
  expectLeft "result-reps" (mkMod (pc "stg_paniczh" "ghc-internal")
    [addrArg, rwArg] [MstgRep "int"] stdEntry) "stg_paniczh"
  expectLeft "lifted-message" (mkMod (pc "stg_paniczh" "ghc-internal")
    [addrArg, rwArg] [] [b "errmsg" ["lifted"] 0]) "not an addr lane"
  expectLeft "word-message" (mkMod (pc "stg_paniczh" "ghc-internal")
    [addrArg, rwArg] [] [b "errmsg" ["int"] 0]) "not an addr lane"
  expectLeft "nontoken-second" (mkMod (pc "stg_paniczh" "ghc-internal")
    [addrArg, addrArg] [] stdEntry) "state token"
  -- (-) outside the family fails closed, no fallback.
  expectLeft "other-primcall" (mkMod (pc "stg_memcpyzh" "ghc-internal")
    [addrArg, rwArg] [] stdEntry) ""
  expectLeft "primop-spelling" (mkMod (MPrimOp "stg_paniczh")
    [addrArg, rwArg] [] stdEntry) ""
  putStrLn "JvmProductionPaniccallCheck: ok"
