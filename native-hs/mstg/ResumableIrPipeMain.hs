-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Unix-pipe CLI: @ghc-ir-pipe --phase=core|stg|ustg|cmm@.
--
-- Reads one IR from stdin (binary or S-expression), runs @--lint@,
-- applies @--opt=p1,p2@ endomorphic passes, and writes the result to
-- stdout (binary or S-expression); @--lower-next@ instead advances
-- one cross-phase lowering (@core->stg->ustg->cmm@).
module Main (main) where

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import DualWireCodec
import PhaseIrs
import PhaseLinter
import PhasePipeline

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
    Right cfg -> runCfg cfg

data Fmt = Bin | SExpr deriving (Eq, Show)

data Cfg = Cfg
  { cfgPhase :: String
  , cfgOpts :: [String]
  , cfgLint :: Bool
  , cfgInFmt :: Fmt
  , cfgOutFmt :: Fmt
  , cfgLowerNext :: Bool
  } deriving (Show)

parseArgs :: [String] -> Either String Cfg
parseArgs args = do
  phase <- require "--phase" phaseOf
  inFmt <- parseFmt (flag inOf)
  outFmt <- parseFmt (flag outOf)
  return (Cfg phase (commaSplit (flag optsOf))
    (hasFlag "--lint" args) inFmt outFmt (hasFlag "--lower-next" args))
  where
    phaseOf = pickPrefix "--phase="
    optsOf = pickPrefix "--opt="
    inOf = pickPrefix "--in-fmt="
    outOf = pickPrefix "--out-fmt="
    require :: String -> (String -> Maybe String) -> Either String String
    require what f = case [v | a <- args, Just v <- [f a]] of
      (v : _) -> Right v
      [] -> Left ("missing " ++ what ++ "=...")
    flag :: (String -> Maybe String) -> String
    flag f = case [v | a <- args, Just v <- [f a]] of
      (v : _) -> v
      [] -> ""
    hasFlag :: String -> [String] -> Bool
    hasFlag f as = f `elem` as
    pickPrefix :: String -> String -> Maybe String
    pickPrefix p a
      | isPrefixOf p a = Just (drop (length p) a)
      | otherwise = Nothing
    isPrefixOf :: String -> String -> Bool
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys
    parseFmt :: String -> Either String Fmt
    parseFmt s = case s of
      "" -> Right Bin
      "bin" -> Right Bin
      "sexpr" -> Right SExpr
      _ -> Left ("unknown format " ++ s)
    commaSplit :: String -> [String]
    commaSplit "" = []
    commaSplit s = case break (== ',') s of
      (w, []) -> [w | not (null w)]
      (w, _ : rest) -> [w | not (null w)] ++ commaSplit rest

readStdin :: IO BS.ByteString
readStdin = BS.getContents

emitOut :: Fmt -> BS.ByteString -> IO ()
emitOut _ = BS.putStr

thawCore :: Fmt -> BS.ByteString -> Either String CoreModule
thawCore Bin bs = decodeBinary "BCOR" bs >>= fromTree
thawCore SExpr bs = parseSTree (bytesToString bs) >>= fromTree

thawStg :: Fmt -> BS.ByteString -> Either String StgModule
thawStg Bin bs = decodeBinary "BSTG" bs >>= fromTree
thawStg SExpr bs = parseSTree (bytesToString bs) >>= fromTree

thawUstg :: Fmt -> BS.ByteString -> Either String UstgModule
thawUstg Bin bs = decodeBinary "BUST" bs >>= fromTree
thawUstg SExpr bs = parseSTree (bytesToString bs) >>= fromTree

thawCmm :: Fmt -> BS.ByteString -> Either String CmmModule
thawCmm Bin bs = decodeBinary "BCMM" bs >>= fromTree
thawCmm SExpr bs = parseSTree (bytesToString bs) >>= fromTree

bytesToString :: BS.ByteString -> String
bytesToString = map (toEnum . fromEnum) . BS.unpack

stringToBytes :: String -> BS.ByteString
stringToBytes = BS.pack . map (toEnum . fromEnum)

renderOut :: Fmt -> String -> STree -> BS.ByteString
renderOut Bin magic t = encodeBinary magic t
renderOut SExpr _ t = stringToBytes (renderSTree t)

checkLint :: String -> [LintError] -> IO ()
checkLint _ [] = return ()
checkLint phase errs = do
  mapM_ (hPutStrLn stderr . formatLint) errs
  hPutStrLn stderr ("ghc-ir-pipe: " ++ phase ++ " lint failed")
  exitFailure

runCfg :: Cfg -> IO ()
runCfg cfg = do
  raw <- readStdin
  case cfgPhase cfg of
    "core" -> case thawCore (cfgInFmt cfg) raw of
      Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
      Right m -> do
        if cfgLint cfg then checkLint "core" (coreLint m) else return ()
        if cfgLowerNext cfg
          then do
            let stg = coreToStg (applyOpts coreToDos m)
            emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BSTG" (toTree stg))
          else do
            passes <- either failEth return
              (installToDos (cfgOpts cfg) coreToDos)
            let m2 = runToDos passes m
            if cfgLint cfg then checkLint "core" (coreLint m2)
              else return ()
            emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BCOR" (toTree m2))
    "stg" -> case thawStg (cfgInFmt cfg) raw of
      Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
      Right m -> do
        if cfgLint cfg then checkLint "stg" (stgLint m) else return ()
        if cfgLowerNext cfg
          then case unariseStg (applyOpts stgToDos m) of
            Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e)
              >> exitFailure
            Right u -> emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BUST" (toTree u))
          else do
            passes <- either failEth return
              (installToDos (cfgOpts cfg) stgToDos)
            let m2 = runToDos passes m
            if cfgLint cfg then checkLint "stg" (stgLint m2)
              else return ()
            emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BSTG" (toTree m2))
    "ustg" -> case thawUstg (cfgInFmt cfg) raw of
      Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
      Right m -> do
        if cfgLint cfg then checkLint "ustg" (ustgLint m) else return ()
        if cfgLowerNext cfg
          then do
            let cmm = ustgToCmm (applyOpts ustgToDos m)
            emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BCMM" (toTree cmm))
          else do
            passes <- either failEth return
              (installToDos (cfgOpts cfg) ustgToDos)
            let m2 = runToDos passes m
            if cfgLint cfg then checkLint "ustg" (ustgLint m2)
              else return ()
            emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BUST" (toTree m2))
    "cmm" -> case thawCmm (cfgInFmt cfg) raw of
      Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
      Right m -> do
        if cfgLint cfg then checkLint "cmm" (cmmLint m) else return ()
        passes <- either failEth return
          (installToDos (cfgOpts cfg) cmmToDos)
        let m2 = runToDos passes m
        if cfgLint cfg then checkLint "cmm" (cmmLint m2)
          else return ()
        emitOut (cfgOutFmt cfg)
          (renderOut (cfgOutFmt cfg) "BCMM" (toTree m2))
    other -> hPutStrLn stderr ("ghc-ir-pipe: unknown phase " ++ other)
      >> exitFailure
  where
    failEth :: String -> IO a
    failEth e = hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
    applyOpts :: [IrToDo ir] -> ir -> ir
    applyOpts todos m = case installToDos (cfgOpts cfg) todos of
      Right passes -> runToDos passes m
      Left _ -> m
