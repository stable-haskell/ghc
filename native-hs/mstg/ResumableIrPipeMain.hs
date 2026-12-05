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
import Data.Maybe (fromMaybe)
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
  let (mPhase, mOpts, mIn, mOut, lint, lower) = walk args
  phase <- case mPhase of
    Just v -> Right v
    Nothing -> Left "missing --phase=..."
  inFmt <- parseFmt (fromMaybe "" mIn)
  outFmt <- parseFmt (fromMaybe "" mOut)
  return (Cfg phase (commaSplit (fromMaybe "" mOpts)) lint inFmt outFmt lower)
  where
    -- See Note [B3 Mstg Omni Perf]: argv is walked once, keeping the
    -- first value per flag kind (was four full-list scans plus two
    -- 'elem' scans: O(6N)).
    walk :: [String] -> (Maybe String, Maybe String, Maybe String, Maybe String, Bool, Bool)
    walk = go Nothing Nothing Nothing Nothing False False
    go ph op inf outf li lo [] = (ph, op, inf, outf, li, lo)
    go ph op inf outf li lo (a : rest) =
      case pickPrefix "--phase=" a of
        Just v -> go (firstTo ph v) op inf outf li lo rest
        Nothing -> case pickPrefix "--opt=" a of
          Just v -> go ph (firstTo op v) inf outf li lo rest
          Nothing -> case pickPrefix "--in-fmt=" a of
            Just v -> go ph op (firstTo inf v) outf li lo rest
            Nothing -> case pickPrefix "--out-fmt=" a of
              Just v -> go ph op inf (firstTo outf v) li lo rest
              Nothing -> go ph op inf outf (li || a == "--lint") (lo || a == "--lower-next") rest
    firstTo :: Maybe String -> String -> Maybe String
    firstTo Nothing v = Just v
    firstTo cur _ = cur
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

{-
Note [B3 Mstg Omni Perf]
~~~~~~~~~~~~~~~~~~~~~~~~
B3 linearizes the pipe's argument handling with byte-identical
errors and zero new flags (INV-QUAL-006):

* 'parseArgs' walks argv once, keeping the first value per flag
  kind (was four full-list scans plus two 'elem' scans).
* 'commaSplit', 'bytesToString' and 'stringToBytes' were already
  single-pass and are untouched.
-}
