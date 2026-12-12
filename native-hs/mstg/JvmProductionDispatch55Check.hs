-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for two-level @run@ dispatch in large modules
--   (slot dispatch55, Goal 0037) through the public emitter only
--   ('lowerProductionArchive'):
--
-- * Regression: a generated module with 10000 blocks puts
--   ~100000 bytes in the single-switch @run@ method, over the 65535
--   @code_length@ limit (the real Data.Sequence.Internal failure
--   reached 133714). It was refused at class assembly; now @run@
--   tableswitches on the label high bits to private @runRange$k@
--   shards, each tableswitching on the low bits.
-- * Positive: the large module lowers, shard helpers and the exact
--   bad-run fault text are present in the class bytes, and a
--   just-over-one-shard module (300 tops) already shards.
-- * Boundary\\/negative: a 3-top module keeps the single-switch path
--   (no @runRange@ names); a selector top still refuses fail-closed.
--
-- Run with: ghc --make -inative-hs/mstg -inative-hs/driver
--   -inative-hs/jstg JvmProductionDispatch55Check.hs
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString.Char8 as BSC
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"
moduleName = "Dispatch55Check"

top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing

mkTCon :: MstgIdent
mkTCon = MstgIdent (Just unitName) (Just moduleName) "d" "MkT"
  Nothing Nothing

wordSeven :: MstgArg
wordSeven = MLitArg (NumberLit "word" "7")

binder :: String -> MstgBinder
binder n = MstgBinder (top n) [MstgRep "lifted"] Nothing

-- Constructor RHSs live in the static table and generate no workers.
-- Every identity below therefore uses a real word-lane entry.
worker :: Int -> Int -> MstgBind
worker locals i = MstgBind (binder ("f" ++ show i))
  (MClosure "reentrant" "dont-care" [] [arg] body
    (Just [MstgRep "word"]) Nothing)
  where
    body = foldr (\k -> MLet False [local k]) (MVar x) [1 .. locals]
    local k = MstgBind
      (MstgBinder (MstgIdent Nothing Nothing "v" "local" Nothing (Just (toInteger k)))
         [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" [] [yArg] (MVar y)
        (Just [MstgRep "word"]) Nothing)
    y = MstgIdent Nothing Nothing "v" "y" Nothing (Just 12)
    yArg = MstgBinder y [MstgRep "word"] Nothing
    x = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)
    arg = MstgBinder x [MstgRep "word"] Nothing

moduleWith :: [MstgBind] -> MstgModule
moduleWith binds = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = []
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False binds] }

manyModule :: Int -> MstgModule
manyModule n = moduleWith (map (worker 0) [0 .. n - 1])

badModule :: MstgModule
badModule = moduleWith
  [MstgBind (binder "bad1") (MSelector 0 mkTCon wordSeven)]

run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog =
  any (BSC.isInfixOf (BSC.pack needle) . snd) (prodClasses prog)

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectOk :: String -> MstgModule -> [String] -> IO ()
expectOk label moduled needles = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> mapM_ check needles
    where
      check needle = unless (hasUtf8 needle prog) $
        failCheck (label ++ " emitted no " ++ needle)

expectAbsent :: String -> MstgModule -> String -> IO ()
expectAbsent label moduled needle = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (not (hasUtf8 needle prog)) $
    failCheck (label ++ " unexpectedly emitted " ++ needle)

expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

main :: IO ()
main = do
  -- Regression: 10000 blocks overflowed single-switch run code_length.
  -- Keep 1000 importable tops and nine lexical workers each, as in real modules.
  expectOk "large-10000" (moduleWith (map (worker 9) [0 .. 999]))
    ["runRange$0", "runRange$39", "b999$sdirect", "b9999$direct", "bad run label in"]
  -- Positive boundary: just over one 256-block shard already shards.
  expectOk "just-over-shard" (manyModule 300) ["runRange$1"]
  -- Boundary: small module keeps the single-switch path unchanged.
  expectAbsent "small-3" (manyModule 3) "runRange$"
  -- Negative: selector top refuses fail-closed.
  expectLeft "selector-top" badModule
