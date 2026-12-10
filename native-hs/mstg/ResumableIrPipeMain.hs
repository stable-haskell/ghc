-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Unix-pipe CLI: @ghc-ir-pipe --phase=core|stg|ustg|cmm|mstg@
-- (bare @--from-mstg@ selects @mstg@; see Note [Resumable LLVM Pipe]).
--
-- Reads one IR from stdin (binary or S-expression), runs @--lint@,
-- applies @--opt=p1,p2@ endomorphic passes, and writes the result to
-- stdout (binary or S-expression); @--lower-next@ instead advances
-- one cross-phase lowering (@core->stg->ustg->cmm@).
--
-- Multi-stage MSTG composition (Goal 0037 w271-s10c): three further
-- phases compose over stdin\/stdout pipes across both backends:
--
-- > ghc-ir-pipe --phase=stg-to-mstg   --target=jvm|llvm
-- >   | ghc-ir-pipe --phase=opt-mstg  --target=jvm|llvm [--opt=p1,p2]
-- >   | ghc-ir-pipe --phase=emit-target --target=jvm|llvm --entry=NAME
--
-- @stg-to-mstg@ thaws a @BUST@ (post-unarise) or @BSTG@ module
-- (unarised in-pipe), bridges it via 'ustgToJstgDoc' into MSTG 3.0,
-- and freezes @BMSTG@ binary (default) or canonical text
-- (@--out-fmt=sexpr@). @opt-mstg@ thaws any MSTG stream
-- ('thawAny'), runs the 'MstgOpt' pipeline (default or @--opt=@
-- selection; unknown pass names fail closed), and refreezes.
-- @emit-target@ lowers the (optimized) MSTG module in-process to a
-- runnable JVM @.jar@ ('MstgToJvmClass') or LLVM bitcode
-- ('MstgToLlvmBitcode' + 'LlvmBitcodeWriter', the same library the
-- standalone @mstg-llvm-driver@ uses) and writes the artifact bytes
-- to stdout. All failures exit nonzero with nothing on stdout.
--
-- Optimization levels (w272-s10c): every MSTG-bearing stage accepts
-- @-O0@/@-O1@/@-O2@ (and @-O@/@--opt-mstg[@=all|none@]) so a level can
-- ride the whole @ghc | ghc | ghc@ chain; the last -O flag wins and
-- any other @-O*@ refuses fail-closed. @opt-mstg@ runs the default
-- pipeline absent a level (or at level >= 1) and no passes at @-O0@;
-- the @mstg@/@stg-to-mstg@ stages stay identity absent a level and
-- run the default pipeline at level >= 1. An explicit @--opt=@ pass
-- selection on @opt-mstg@ overrides the level. Every MSTG thaw on
-- the pipe first passes 'checkBmstgHeader' (exact
-- @BMSTG\\x03\\x00\\x00@ demanding, empty refused).
module Main (main) where

import qualified Data.ByteString as BS
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import DualWireCodec
import LlvmBitcodeWriter (encodeModule)
import MstgAst (MstgModule, TargetProfile, jvm25Profile, llvmPhaseBProfile)
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, freezeText, thawAny)
import qualified MstgLint as ML
import MstgOpt
  ( MstgOptEnv (..), MstgToDo, defaultOptEnv, defaultPipeline, passName,
    passStrictConProjection, runMstgPipeline )
import MstgToJvmClass (jvmAssembleJar, mstgToJvmProgram)
import MstgToLlvmBitcode (lowerDocWith)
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
  , cfgDumpMstg :: Bool
  , cfgOptLevel :: Maybe Int
  , cfgTarget :: String
  , cfgEntry :: String
  } deriving (Show)

parseArgs :: [String] -> Either String Cfg
parseArgs args = do
  let (mPhase, mOpts, mIn, mOut, lint, lower, fromMstg, dump, mLvl, mBad, mTgt, mEntry) = walk args
  _ <- case mBad of
    Nothing -> Right ()
    Just e -> Left e
  -- See Note [Resumable LLVM Pipe]: bare @--from-mstg@ selects the
  -- mstg phase so @--dump-mstg | --from-mstg@ composes without
  -- repeating @--phase=mstg@.
  phase <- case (mPhase, fromMstg) of
    (Just v, _) -> Right v
    (Nothing, True) -> Right "mstg"
    (Nothing, False) -> Left "missing --phase=..."
  inFmt <- parseFmt (fromMaybe "" mIn)
  outFmt <- parseFmt (fromMaybe "" mOut)
  return (Cfg phase (commaSplit (fromMaybe "" mOpts)) lint inFmt outFmt
    lower dump mLvl (fromMaybe "" mTgt) (fromMaybe "main" mEntry))
  where
    -- See Note [B3 Mstg Omni Perf]: argv is walked once, keeping the
    -- first value per flag kind (was four full-list scans plus two
    -- 'elem' scans: O(6N)).
    walk :: [String] -> (Maybe String, Maybe String, Maybe String, Maybe String, Bool, Bool, Bool, Bool, Maybe Int, Maybe String, Maybe String, Maybe String)
    walk = go Nothing Nothing Nothing Nothing False False False False Nothing Nothing Nothing Nothing
    go ph op inf outf li lo fm dm lv bd tg en [] = (ph, op, inf, outf, li, lo, fm, dm, lv, bd, tg, en)
    go ph op inf outf li lo fm dm lv bd tg en (a : rest) =
      case pickPrefix "--phase=" a of
        Just v -> go (firstTo ph v) op inf outf li lo fm dm lv bd tg en rest
        Nothing -> case pickPrefix "--opt=" a of
          Just v -> go ph (firstTo op v) inf outf li lo fm dm lv bd tg en rest
          Nothing -> case pickPrefix "--in-fmt=" a of
            Just v -> go ph op (firstTo inf v) outf li lo fm dm lv bd tg en rest
            Nothing -> case pickPrefix "--out-fmt=" a of
              Just v -> go ph op inf (firstTo outf v) li lo fm dm lv bd tg en rest
              Nothing -> case pickPrefix "--target=" a of
                Just v -> go ph op inf outf li lo fm dm lv bd (firstTo tg v) en rest
                Nothing -> case pickPrefix "--entry=" a of
                  Just v -> go ph op inf outf li lo fm dm lv bd tg (firstTo en v) rest
                  Nothing -> case optFlag a of
                    Just (Right lvl) -> go ph op inf outf li lo fm dm (Just lvl) bd tg en rest
                    Just (Left e) -> go ph op inf outf li lo fm dm lv (firstTo bd e) tg en rest
                    Nothing -> go ph op inf outf (li || a == "--lint")
                      (lo || a == "--lower-next") (fm || a == "--from-mstg")
                      (dm || a == "--dump-mstg") lv bd tg en rest
    -- See Note [W272 pipe opt levels]: @-O0@/@-O1@/@-O2@ (plus @-O@ and
    -- the @--opt-mstg[@=all|none@] spellings) are the accepted level
    -- door; any other @-O*@ or @--opt-mstg=*@ refuses fail-closed
    -- instead of being silently ignored as before.
    optFlag :: String -> Maybe (Either String Int)
    optFlag a
      | a == "-O0" || a == "--opt-mstg=none" = Just (Right 0)
      | a == "-O1" || a == "-O2" || a == "-O" || a == "--opt-mstg"
          || a == "--opt-mstg=all" = Just (Right 1)
      | take 2 a == "-O" = Just (Left ("unknown optimization level: " ++ a))
      | "--opt-mstg=" `isPrefixOf` a =
          Just (Left ("unknown --opt-mstg level: " ++ a))
      | otherwise = Nothing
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

-- | Target profile for the MSTG stages: @llvm@ selects the LLVM
-- Phase B profile; @jvm@ (and an absent target on the IR-to-IR
-- stages) selects JVM 25. @emit-target@ validates the target
-- strictly before emission (see 'emitTargetBytes').
profileForTarget :: String -> TargetProfile
profileForTarget "llvm" = llvmPhaseBProfile
profileForTarget _other = jvm25Profile

-- | Thaw @stg-to-mstg@ input: a post-unarise @BUST@ module directly,
-- or a pre-unarise @BSTG@ module unarised in-pipe (the canonical
-- MSTG handoff is post-unarise either way).
thawUstgOrStg :: Fmt -> BS.ByteString -> Either String UstgModule
thawUstgOrStg Bin bs = case thawUstg Bin bs of
  Right u -> Right u
  Left _err -> thawStg Bin bs >>= unariseStg
thawUstgOrStg SExpr bs = do
  t <- parseSTree (bytesToString bs)
  case fromTree t of
    Right u -> Right u
    Left _err -> (fromTree t :: Either String StgModule) >>= unariseStg

freezeMstg :: Fmt -> MstgModule -> BS.ByteString
freezeMstg Bin = freezeBinary
freezeMstg SExpr = freezeText

-- | Resolve @opt-mstg@ pass names (empty selection = default
-- pipeline; @all@\/@none@ spell the ends). Unknown names fail
-- closed, mirroring 'installToDos' for the PhaseIrs pipelines.
resolveMstgPasses :: [String] -> Either String [MstgToDo]
resolveMstgPasses [] = Right defaultPipeline
resolveMstgPasses names = concat <$> mapM expand names
  where
    known = defaultPipeline ++ [passStrictConProjection]
    expand "all" = Right defaultPipeline
    expand "none" = Right []
    expand n = case filter ((== n) . passName) known of
      (p : _) -> Right [p]
      [] -> Left ("opt-mstg: unknown pass " ++ n)

-- | Strict .bmstg header gate for pipe stages (w272-s10c): an empty
-- stream is refused, and any stream opening with @BMSTG@ must carry
-- the exact 8-byte @BMSTG\\x03\\x00\\x00@ header (major 3) before any
-- thaw. Text streams not opening with @BMSTG@ pass to 'thawAny'.
bmstgMagicBytes :: BS.ByteString
bmstgMagicBytes = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

checkBmstgHeader :: BS.ByteString -> Either String ()
checkBmstgHeader bs
  | BS.null bs = Left "empty MSTG stream refused"
  | BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
      && BS.take 8 bs /= bmstgMagicBytes =
      Left "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)"
  | otherwise = Right ()

thawMstgPipe :: BS.ByteString -> Either String MstgModule
thawMstgPipe bs = checkBmstgHeader bs >> thawAny bs

-- | @opt-mstg@ pass resolution with the level door: an explicit
-- @--opt=@ selection wins; otherwise @-O0@ means no passes and any
-- other (or absent) level means the default pipeline.
resolvePipeOptPasses :: Cfg -> Either String [MstgToDo]
resolvePipeOptPasses cfg
  | not (null (cfgOpts cfg)) = resolveMstgPasses (cfgOpts cfg)
  | cfgOptLevel cfg == Just 0 = Right []
  | otherwise = Right defaultPipeline

-- | Level door for the identity stages (@mstg@, @stg-to-mstg@):
-- absent level or @-O0@ is the identity; level >= 1 runs the
-- default pipeline. Lint follows @--lint@ exactly as before.
runStageOpt :: Cfg -> MstgModule -> Either String MstgModule
runStageOpt cfg mm = case stagePasses of
    [] -> Right mm
    passes ->
      let env = (defaultOptEnv (profileForTarget (cfgTarget cfg)))
            { envLint = cfgLint cfg }
      in case runMstgPipeline env passes mm of
           Left errs -> Left
             ("opt-mstg lint failed: " ++ unlines (map show errs))
           Right mm2 -> Right mm2
  where
    stagePasses = case cfgOptLevel cfg of
      Just 0 -> []
      Just _ -> defaultPipeline
      Nothing -> []

-- | Emit a finished artifact: JVM runs the real
-- 'MstgToJvmClass' jar assembler; LLVM bridges to a JSTG document,
-- lowers with 'lowerDocWith', and serializes wrapperless bitcode
-- via 'encodeModule' (magic-checked, as in
-- @StgMultiTargetPipeline@). Any other target fails closed.
emitTargetBytes :: Cfg -> MstgModule -> Either String BS.ByteString
emitTargetBytes cfg mm = case cfgTarget cfg of
  "jvm" -> mstgToJvmProgram mm (cfgEntry cfg) [] >>= jvmAssembleJar
  "llvm" -> do
    doc <- toJstgDoc mm
    lmod <- lowerDocWith (Just (cfgEntry cfg)) doc
    let img = encodeModule lmod
    if BS.unpack (BS.take 4 img) == [0x42, 0x43, 0xC0, 0xDE]
      then Right img
      else Left "llvm: emitted bitcode lacks BC magic"
  other -> Left ("emit-target needs --target=jvm|llvm, got: " ++ other)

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
    -- See Note [Resumable LLVM Pipe]: the mstg phase is the
    -- resumable hand-off into the LLVM stage. Input format is
    -- auto-detected ('thawAny': BMSTG binary or text), --lint runs
    -- 'ML.lintModule', --dump-mstg echoes normalized text to
    -- stderr, and the module is re-emitted in --out-fmt. MSTG is
    -- terminal here: --lower-next and --opt passes are refused
    -- fail-closed (lowering to LLVM is mstg-llvm-driver's job).
    "mstg" -> case thawMstgPipe raw of
      Left e -> hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
      Right m
        | cfgLowerNext cfg -> hPutStrLn stderr
            "ghc-ir-pipe: mstg has no --lower-next here; use mstg-llvm-driver --from-mstg"
            >> exitFailure
        | not (null (cfgOpts cfg)) -> hPutStrLn stderr
            ("ghc-ir-pipe: unknown mstg opt " ++ unwords (cfgOpts cfg))
            >> exitFailure
        | otherwise -> case runStageOpt cfg m of
            Left e -> failEth e
            Right m2 -> do
              if cfgDumpMstg cfg
                then BS.hPutStr stderr (freezeText m2)
                else return ()
              case ML.lintModule m2 of
                Left errs | cfgLint cfg -> do
                  mapM_ (hPutStrLn stderr
                    . (\le -> ML.lintScope le ++ ": " ++ ML.lintMessage le))
                    errs
                  hPutStrLn stderr "ghc-ir-pipe: mstg lint failed"
                  exitFailure
                _ -> emitOut (cfgOutFmt cfg) (case cfgOutFmt cfg of
                  Bin -> freezeBinary m2
                  SExpr -> freezeText m2)
    "stg-to-mstg" -> case thawUstgOrStg (cfgInFmt cfg) raw of
      Left e -> failEth e
      Right u -> do
        if cfgLint cfg then checkLint "ustg" (ustgLint u) else return ()
        case fromJstgDoc (profileForTarget (cfgTarget cfg))
               (ustgToJstgDoc u) of
          Left e -> failEth e
          Right mm -> case runStageOpt cfg mm of
            Left e -> failEth e
            Right mm2 -> BS.putStr (freezeMstg (cfgOutFmt cfg) mm2)
    "opt-mstg" -> case thawMstgPipe raw of
      Left e -> failEth e
      Right mm -> case resolvePipeOptPasses cfg of
        Left e -> failEth e
        Right passes ->
          let env = (defaultOptEnv (profileForTarget (cfgTarget cfg)))
                { envLint = cfgLint cfg }
          in case runMstgPipeline env passes mm of
               Left errs -> failEth
                 ("opt-mstg lint failed: " ++ unlines (map show errs))
               Right mm2 -> BS.putStr (freezeMstg (cfgOutFmt cfg) mm2)
    "emit-target" -> case thawMstgPipe raw of
      Left e -> failEth e
      Right mm -> case emitTargetBytes cfg mm of
        Left e -> failEth e
        Right bytes -> BS.putStr bytes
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

{-
Note [W272 pipe opt levels]
~~~~~~~~~~~~~~~~~~~~~~~~~~~
The @-O0@/@-O1@/@-O2@ level door (last wins, @-O@/@--opt-mstg@ spell
the on end, other @-O*@ refuse) lets one level ride every stage of
@ghc | ghc | ghc@ without silently ignoring misspellings: @--opt-mstg@
maps absent/@O1@/@O2@ to the default pipeline and @O0@ to none (an
explicit @--opt=@ selection wins), while the identity stages stay
identity unless a level >= 1 is present. 'checkBmstgHeader' gates
every MSTG thaw: empty refused, @BMSTG@ streams must carry the exact
@BMSTG\\x03\\x00\\x00@ header. Mirrored in @mstg-llvm-driver@.
-}

{-
Note [Resumable LLVM Pipe]
~~~~~~~~~~~~~~~~~~~~~~~~~~
The @mstg@ phase (selected by @--phase=mstg@ or bare @--from-mstg@)
makes this binary the middle stage of
@producer --dump-mstg | ghc-ir-pipe --from-mstg --lint |
mstg-llvm-driver --from-mstg - -o -@: auto-detected text/binary
thaw, optional 'MstgLint.lintModule', normalized @--dump-mstg@ on
stderr, and format conversion on stdout. Corrupt streams refuse
with empty stdout; @--lower-next@/@--opt@ refuse fail-closed
because MSTG lowering lives in the LLVM driver, not here.
-}
