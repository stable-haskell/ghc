-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the sixteen prefetch cache-hint primops as
-- @MMultiAlt@ scrutinees through the public emitter only
-- ('lowerProductionArchive'), Goal 0037 slot prefetch50:
--
-- * Regression: the sixteen @GHC.Internal.PrimopWrappers@ shapes
--   were refused as primops in reference position.
-- * Positive: every exact name with its pinned lanes, the @void#@
--   global, a local void formal and @realWorld#@ state tokens, a
--   literal int offset, and a @nullAddr#@ carrier (empty stack).
-- * Negative: wrong arity, non-empty result reps, a non-token
--   state, a wrong-lane or literal carrier, a word-lane value, a
--   reference-lane offset, an unbound carrier, and out-of-family
--   spellings (@prefetchByteArray4#@) refuse fail-closed.
module Main (main) where
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "Prefetch50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidGlobal, rwId :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
cId, iId, sId, vId :: MstgIdent
cId = loc "a1" 1; iId = loc "a2" 2; sId = loc "s" 3; vId = loc "v" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# x -> 41@ (the exact
-- state-only shape of the pinned corpus: result reps @[]@, a void
-- alternative binder, and the continuation in the alternative).
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectOk :: String -> MstgModule -> IO ()
expectOk label m = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right _ -> pure ()
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
voidArg, rwArg :: MstgArg
voidArg = MVarArg voidGlobal; rwArg = MVarArg rwId
altVoid :: MstgBinder
altVoid = b "st" ["void"] 4
body41 :: MstgExpr
body41 = MLit (NumberLit "int" "41")
hintMod :: String -> [MstgBinder] -> [MstgArg] -> MstgModule
hintMod prim entryArgs args =
  mkMod prim [] args entryArgs altVoid body41 "int"
main :: IO ()
main = do
  -- (+) regression/positive: all sixteen exact names, pinned shape,
  -- plus local-token, realWorld#, literal-offset and nullAddr legs.
  forM_ [(p, d) | p <- ["prefetchByteArray", "prefetchMutableByteArray"]
              , d <- "0123"] $ \(p, d) ->
    expectOk (p ++ [d] ++ "#") (hintMod (p ++ [d] ++ "#")
      [b "a1" ["unlifted"] 1, b "a2" ["int"] 2]
      [MVarArg cId, MVarArg iId, voidArg])
  forM_ "0123" $ \d ->
    expectOk ("prefetchAddr" ++ [d] ++ "#") (hintMod ("prefetchAddr" ++ [d] ++ "#")
      [b "a1" ["addr"] 1, b "a2" ["int"] 2]
      [MVarArg cId, MVarArg iId, rwArg])
  forM_ "0123" $ \d ->
    expectOk ("prefetchValue" ++ [d] ++ "#") (hintMod ("prefetchValue" ++ [d] ++ "#")
      [b "v" ["lifted"] 1, b "s" ["void"] 3]
      [MVarArg vId, MVarArg sId])
  expectOk "bytearray-literal-offset" (hintMod "prefetchByteArray0#"
    [b "a1" ["unlifted"] 1]
    [MVarArg cId, intL "8", voidArg])
  expectOk "addr-null-carrier" (hintMod "prefetchAddr0#"
    [b "a2" ["int"] 2]
    [MLitArg NullAddrLit, MVarArg iId, voidArg])
  -- (-) malformed in-family shapes refuse fail-closed.
  let baArgs = [MVarArg cId, MVarArg iId, voidArg]
      baEntry = [b "a1" ["unlifted"] 1, b "a2" ["int"] 2]
  expectLeft "arity-2" (runMod (hintMod "prefetchByteArray0#"
    baEntry (take 2 baArgs))) "prefetch prefetchByteArray0# arity"
  expectLeft "arity-4" (runMod (hintMod "prefetchByteArray0#"
    baEntry (baArgs ++ [voidArg]))) "arity"
  expectLeft "value-arity-1" (runMod (hintMod "prefetchValue0#"
    [b "v" ["lifted"] 1] [MVarArg vId])) "arity"
  expectLeft "value-arity-3" (runMod (hintMod "prefetchValue0#"
    [b "v" ["lifted"] 1, b "s" ["void"] 3]
    [MVarArg vId, MVarArg sId, voidArg])) "arity"
  expectLeft "result-rep" (runMod (mkMod "prefetchAddr0#" ["int"]
    [MVarArg cId, MVarArg iId, voidArg]
    [b "a1" ["addr"] 1, b "a2" ["int"] 2]
    (b "x" ["int"] 4) (MVar (loc "x" 4)) "int")) "result reps"
  expectLeft "state-not-token" (runMod (hintMod "prefetchByteArray0#"
    baEntry [MVarArg cId, MVarArg iId, MVarArg cId])) "State#"
  expectLeft "carrier-lifted" (runMod (hintMod "prefetchByteArray0#"
    [b "a1" ["lifted"] 1, b "a2" ["int"] 2] baArgs)) "unlifted"
  expectLeft "carrier-literal" (runMod (hintMod "prefetchByteArray0#"
    [b "a2" ["int"] 2] [intL "1", MVarArg iId, voidArg])) "prefetch"
  expectLeft "carrier-unbound" (runMod (hintMod "prefetchMutableByteArray0#"
    [b "a2" ["int"] 2] baArgs)) "unbound"
  expectLeft "addr-word-carrier" (runMod (hintMod "prefetchAddr0#"
    [b "a1" ["int"] 1, b "a2" ["int"] 2] baArgs)) "addr"
  expectLeft "offset-reference" (runMod (hintMod "prefetchByteArray0#"
    baEntry [MVarArg cId, MVarArg cId, voidArg])) "prefetch"
  expectLeft "offset-lifted-var" (runMod (hintMod "prefetchAddr0#"
    [b "a1" ["addr"] 1, b "a2" ["lifted"] 2]
    [MVarArg cId, MVarArg iId, voidArg])) "int"
  expectLeft "value-word-carrier" (runMod (hintMod "prefetchValue0#"
    [b "v" ["word"] 1, b "s" ["void"] 3]
    [MVarArg vId, MVarArg sId])) "lifted"
  expectLeft "value-literal" (runMod (hintMod "prefetchValue1#"
    [b "s" ["void"] 3] [intL "0", MVarArg sId])) "prefetch"
  -- (-) outside the family: exact names only, no fallback admit.
  expectLeft "outside-family-4" (runMod (hintMod "prefetchByteArray4#"
    baEntry baArgs)) "unsupported"
  putStrLn "JvmProductionPrefetch50Check: ok"
