-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for two-result word carry primops (slot
-- morewords, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * R (regression): @plusWord2#@ \/ @addWordC#@ \/ @subWordC#@
--   \/ @timesWord2#@ as an @MMultiAlt@ scrutinee were refused as
--   a staged multi primop; they now emit with both results in
--   @Fiber.w[0]@ \/ @w[1]@ in declared order (carry ops:
--   @(# low, flag #)@; wide ops: @(# high, low #)@).
-- * + (positive): each primop over variable and literal word
--   operands (the pinned corpus shapes in
--   @GHC.Internal.Bignum.*@: @[word,int]@ \/ @[word,word]@
--   result reps) emits; the carry ops carry
--   @Long.compareUnsigned@ and @timesWord2#@ carries
--   @Math.unsignedMultiplyHigh@ in the class bytes.
-- * - (negative): wrong result reps, wrong arity, a
--   reference-lane operand, and a spelling outside the family
--   refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionMorewordsCheck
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
unitName = "main"; moduleName = "MorewordsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, yId, qId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; qId = loc "q" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
wordL :: String -> MstgArg
wordL v = MLitArg (NumberLit "word" v)
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry a b -> case prim a b of (# q, r #) -> body@.
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String]
      -> [String] -> MstgExpr -> MstgModule
mkMod prim args reps entryArgs qReps rReps body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    caseE = MCase scrut (b "ds" ["word"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "q" qReps 3, b "r" rReps 4] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
w2iQ :: MstgExpr
w2iQ = MOp (MPrimOp "word2Int#") [MVarArg qId] [MstgRep "int"] Nothing
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
isR :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = hasUtf8 needle prog
has _ (Left _) = False
wordArgs :: [MstgBinder]
wordArgs = [b "x" ["word"] 1, b "y" ["word"] 2]
xy :: [MstgArg]
xy = [MVarArg xId, MVarArg yId]
ww, wi :: [String]
ww = ["word", "word"]; wi = ["word", "int"]
checks :: [(String, Bool)]
checks =
  [ ("R-plusWord2", has "compareUnsigned"
      (run (mkMod "plusWord2#" xy ww wordArgs ["word"] ["word"] w2iQ)))
  , ("R-addWordC", has "compareUnsigned"
      (run (mkMod "addWordC#" xy wi wordArgs ["word"] ["int"] w2iQ)))
  , ("R-subWordC", has "compareUnsigned"
      (run (mkMod "subWordC#" xy wi wordArgs ["word"] ["int"] w2iQ)))
  , ("R-timesWord2", has "unsignedMultiplyHigh"
      (run (mkMod "timesWord2#" xy ww wordArgs ["word"] ["word"] w2iQ)))
  , ("+-plusWord2-lits", has "compareUnsigned"
      (run (mkMod "plusWord2#" [wordL "18446744073709551615", wordL "1"]
        ww wordArgs ["word"] ["word"] w2iQ)))
  , ("+-timesWord2-lits", has "unsignedMultiplyHigh"
      (run (mkMod "timesWord2#" [wordL "18446744073709551615", wordL "2"]
        ww wordArgs ["word"] ["word"] w2iQ)))
  , ("+-addWordC-lit1", isR
      (run (mkMod "addWordC#" [MVarArg xId, wordL "1"]
        wi [b "x" ["word"] 1] ["word"] ["int"] w2iQ)))
  , ("--addWordC-repsWord", not (isR (run (mkMod "addWordC#" xy ww
      wordArgs ["word"] ["word"] w2iQ))))
  , ("--plusWord2-repsInt", not (isR (run (mkMod "plusWord2#" xy wi
      wordArgs ["word"] ["int"] w2iQ))))
  , ("--timesWord2-repsInt", not (isR (run (mkMod "timesWord2#"
      xy ["int", "int"] wordArgs ["word"] ["word"] w2iQ))))
  , ("--subWordC-reps1", not (isR (run (mkMod "subWordC#" xy ["word"]
      wordArgs ["word"] ["int"] w2iQ))))
  , ("--plusWord2-arity1", not (isR (run (mkMod "plusWord2#"
      [MVarArg xId] ww wordArgs ["word"] ["word"] w2iQ))))
  , ("--timesWord2-arity3", not (isR (run (mkMod "timesWord2#"
      (xy ++ [wordL "1"]) ww wordArgs ["word"] ["word"] w2iQ))))
  , ("--ref-operand", not (isR (run (mkMod "addWordC#" xy wi
      [b "x" ["word"] 1, b "y" ["lifted"] 2] ["word"] ["int"] w2iQ))))
  , ("--outside-family", not (isR (run (mkMod "plusWord2Foo#" xy ww
      wordArgs ["word"] ["word"] w2iQ))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionMorewordsCheck: " ++ show (length checks) ++ " checks passed")
