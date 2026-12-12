-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for extra word-lane primops (slot newwords,
-- Goal 0037), through the public emitters only
-- ('lowerProductionArchive'):
--
-- * R (regression): @negateInt64#@ refused as @unsupported primop@
--   and narrow quotRem pairs (@quotRemInt8#@ etc.) refused as a
--   staged multi scrutinee in probe16; both now emit (raw @lneg@;
--   one signed @ldiv@ with narrowed quotient and remainder in
--   @Fiber.w[0]@ \/ @w[1]@).
-- * + (positive): variable and literal operands at every narrow
--   width, signed and unsigned, plus the @Int64#@ @minBound@
--   literal boundary.
-- * - (negative): wrong result reps, wrong arity, cross-kind
--   reps, a reference-lane operand, and a spelling outside the
--   family (@negateWord64#@) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionNewwordsCheck
module Main (main) where
import Control.Monad (unless)
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..)
  , lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "NewwordsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, yId, qId, rId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; qId = loc "q" 3; rId = loc "r" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
lit :: String -> String -> MstgArg
lit rep v = MLitArg (NumberLit rep v)
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry a b -> case prim a b of (# q, r #) -> body@ (multi shape).
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String]
      -> MstgExpr -> MstgModule
mkMod prim args reps entryArgs binderReps body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    caseE = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "q" binderReps 3, b "r" binderReps 4] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
-- | @entry x -> prim x@ (single-result tail shape).
mkNeg :: String -> [MstgArg] -> [String] -> [String] -> MstgModule
mkNeg prim args reps paramReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "int64"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [b "x" paramReps 1]
        (MOp (MPrimOp prim) args (map MstgRep reps) Nothing)
        (Just [MstgRep "int64"]) Nothing)
addQR :: MstgExpr
addQR = MOp (MPrimOp "+#") [MVarArg qId, MVarArg rId] [MstgRep "int"] Nothing
w2iQ :: MstgExpr
w2iQ = MOp (MPrimOp "word2Int#") [MVarArg qId] [MstgRep "int"] Nothing
runA :: MstgModule -> Either String ProductionProgram
runA moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
isR :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
xy :: [MstgArg]
xy = [MVarArg xId, MVarArg yId]
argsOf :: String -> [MstgBinder]
argsOf rep = [b "x" [rep] 1, b "y" [rep] 2]
pairOf :: String -> [String]
pairOf rep = [rep, rep]
neg :: String -> [MstgArg] -> [String] -> [String] -> Either String ProductionProgram
neg prim args reps paramReps = runA (mkNeg prim args reps paramReps)
checks :: [(String, Bool)]
checks =
  -- Regression: probe16 staged-multi refusals now emit, all widths.
  [ ("R-quotRemInt8", isR (runA (mkMod "quotRemInt8#" xy (pairOf "int8") (argsOf "int8") ["int8"] addQR)))
  , ("R-quotRemInt16", isR (runA (mkMod "quotRemInt16#" xy (pairOf "int16") (argsOf "int16") ["int16"] addQR)))
  , ("R-quotRemInt32", isR (runA (mkMod "quotRemInt32#" xy (pairOf "int32") (argsOf "int32") ["int32"] addQR)))
  , ("R-quotRemWord8", isR (runA (mkMod "quotRemWord8#" xy (pairOf "word8") (argsOf "word8") ["word8"] w2iQ)))
  , ("R-quotRemWord16", isR (runA (mkMod "quotRemWord16#" xy (pairOf "word16") (argsOf "word16") ["word16"] w2iQ)))
  , ("R-quotRemWord32", isR (runA (mkMod "quotRemWord32#" xy (pairOf "word32") (argsOf "word32") ["word32"] w2iQ)))
  -- Regression: probe16 unsupported primop now emits in tail shape.
  , ("R-negateInt64", isR (neg "negateInt64#" [MVarArg xId] ["int64"] ["int64"]))
  -- Positive: literal operands incl. the MIN / -1 wrap boundary.
  , ("+-quotRemInt8-lits", isR (runA (mkMod "quotRemInt8#" [lit "int8" "-128", lit "int8" "-1"] (pairOf "int8") (argsOf "int8") ["int8"] addQR)))
  , ("+-quotRemWord32-lits", isR (runA (mkMod "quotRemWord32#" [lit "word32" "4294967295", lit "word32" "16"] (pairOf "word32") (argsOf "word32") ["word32"] w2iQ)))
  , ("+-negateInt64-minBound-lit", isR (neg "negateInt64#" [lit "int64" "-9223372036854775808"] ["int64"] ["int64"]))
  -- Negative: reps, arity, cross-kind, reference operand, outside.
  , ("--quotRemInt8-reps1", not (isR (runA (mkMod "quotRemInt8#" xy ["int8"] (argsOf "int8") ["int8"] addQR))))
  , ("--quotRemInt8-reps16", not (isR (runA (mkMod "quotRemInt8#" xy (pairOf "int16") (argsOf "int8") ["int8"] addQR))))
  , ("--quotRemWord8-repsInt", not (isR (runA (mkMod "quotRemWord8#" xy (pairOf "int8") (argsOf "word8") ["word8"] w2iQ))))
  , ("--quotRemInt16-arity1", not (isR (runA (mkMod "quotRemInt16#" [MVarArg xId] (pairOf "int16") (argsOf "int16") ["int16"] addQR))))
  , ("--quotRemInt16-arity3", not (isR (runA (mkMod "quotRemInt16#" (xy ++ [lit "int16" "1"]) (pairOf "int16") (argsOf "int16") ["int16"] addQR))))
  , ("--quotRem-ref-operand", not (isR (runA (mkMod "quotRemInt8#" xy (pairOf "int8") [b "x" ["int8"] 1, b "y" ["lifted"] 2] ["int8"] addQR))))
  , ("--negateInt64-repsInt", not (isR (neg "negateInt64#" [MVarArg xId] ["int"] ["int64"])))
  , ("--negateInt64-arity2", not (isR (neg "negateInt64#" xy ["int64"] ["int64"])))
  , ("--negateInt64-arity0", not (isR (neg "negateInt64#" [] ["int64"] ["int64"])))
  , ("--negateInt64-ref-operand", not (isR (neg "negateInt64#" [MVarArg xId] ["int64"] ["lifted"])))
  , ("--outside-family", not (isR (neg "negateWord64#" [MVarArg xId] ["int64"] ["int64"])))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionNewwordsCheck: " ++ show (length checks) ++ " checks passed")
