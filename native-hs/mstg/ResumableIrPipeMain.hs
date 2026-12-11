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
-- >
-- > -- multi-module LLVM: run the first two stages per module, then
-- > ghc-ir-pipe --phase=emit-target --target=llvm --entry-module=Main
-- >   --from-mstg-mod Lib=Lib.bmstg --from-mstg-mod Main=- < Main.bmstg
-- >   > prog.bc   (clang-link prog.bc; see Note [Multi-module pipe emit])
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
import Control.Exception (IOException, bracket, catch)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
  ( Handle, IOMode (..), hClose, hFlush, hPutStrLn, hSetBinaryMode
  , openBinaryFile, stderr, stdin, stdout )
import DualWireCodec
import qualified Jstg.Ast as Ast
import LlvmBitcodeWriter (encodeModule)
import MstgLlvmMultiLink (unionAgreeing)
import MstgAst (MstgModule, TargetProfile, jvm25Profile, llvmPhaseBProfile)
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec
  ( freezeBinary, freezeText, roundTripBinaryBytes, thawAny, thawAnyLossless )
import qualified MstgLint as ML
import MstgOpt
  ( MstgOptEnv (..), MstgToDo, defaultOptEnv, defaultPipeline, passName,
    passStrictConProjection, runMstgPipeline )
import MstgToJvmClass (jvmAssembleJar, mstgToJvmProgram)
import MstgToLlvmBitcode
  ( InfoLayout (..), docInterfaceProtosFor, docSigMapFor, lowerDocWith
  , lowerDocWithLayoutTarget, resolveTargetLayout, stripDeadMetadataBinds )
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
  , cfgMstgMods :: [(String, String)]
  , cfgEntryModule :: String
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
  (mods, entryMod) <- scanMultiMods args
  return (Cfg phase (commaSplit (fromMaybe "" mOpts)) lint inFmt outFmt
    lower dump mLvl (fromMaybe "" mTgt) (fromMaybe "main" mEntry)
    mods entryMod)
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
                      (dm || a == "--dump-mstg") lv (noteBad bd a) tg en rest
    -- See Note [W294 fail-closed pipe flags]: a dash-prefixed argv
    -- word this walk does not recognize is recorded as the parse
    -- error instead of being silently dropped. Previously a typo
    -- such as @--bogus-flag@ (or @--ligar@ for @--lint@) was ignored
    -- and the stage ran successfully without the operator's flag --
    -- a fail-open door no other stage of the
    -- @ghc | ghc | ghc@ chain has ('parsePipeArgs' in
    -- "UnifiedMstgPhasePipe" refuses unknown @-@ flags). The
    -- multi-module spellings consumed by 'scanMultiMods' and the
    -- bare boolean flags handled above are known; a lone @-@ (the
    -- stdin convention) and non-dash positionals stay ignored, as
    -- before.
    noteBad :: Maybe String -> String -> Maybe String
    noteBad (Just e) _arg = Just e
    noteBad Nothing arg
      | unknownDash arg = Just ("unknown pipe flag: " ++ arg)
      | otherwise = Nothing
    unknownDash :: String -> Bool
    unknownDash arg =
      "-" `isPrefixOf'` arg && arg /= "-" && arg /= "--"
        && arg `notElem` knownBoolFlags
        && not ("--from-mstg-mod=" `isPrefixOf'` arg)
        && not ("--entry-module=" `isPrefixOf'` arg)
      where
        knownBoolFlags =
          [ "--lint", "--lower-next", "--from-mstg", "--dump-mstg"
          , "--from-mstg-mod", "--entry-module" ]
        isPrefixOf' [] _sub = True
        isPrefixOf' _sub [] = False
        isPrefixOf' (x : xs) (y : ys) = x == y && isPrefixOf' xs ys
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
    -- See Note [Multi-module pipe emit]: one extra linear scan for
    -- the repeated '--from-mstg-mod NAME=PATH' members and the
    -- '--entry-module' owner (both spellings; last entry wins).
    scanMultiMods :: [String] -> Either String ([(String, String)], String)
    scanMultiMods = goMods [] ""
      where
        goMods mods entry [] = Right (reverse mods, entry)
        goMods mods entry (a : rest) = case pickPrefix "--from-mstg-mod=" a of
          Just spec -> case break (== '=') spec of
            (name, '=' : path)
              | not (null name) && not (null path) ->
                  goMods ((name, path) : mods) entry rest
            _ -> Left "--from-mstg-mod needs NAME=PATH"
          Nothing -> case pickPrefix "--entry-module=" a of
            Just name
              | null name -> Left "--entry-module needs a non-empty MODULE"
              | otherwise -> goMods mods name rest
            Nothing -> case a of
              "--from-mstg-mod" -> case rest of
                (spec : more) -> case break (== '=') spec of
                  (name, '=' : path)
                    | not (null name) && not (null path) ->
                        goMods ((name, path) : mods) entry more
                  _ -> Left "--from-mstg-mod needs NAME=PATH"
                [] -> Left "--from-mstg-mod needs NAME=PATH"
              "--entry-module" -> case rest of
                (name : more)
                  | null name ->
                      Left "--entry-module needs a non-empty MODULE"
                  | otherwise -> goMods mods name more
                [] -> Left "--entry-module needs a MODULE"
              _ -> goMods mods entry rest

-- | Hard stdin bound for one pipe stream (mirrors the unified pipe's
-- @maxBmstgInputBytes@ in "UnifiedMstgPhasePipe", w291-g04): past
-- 256 MiB the stage refuses and stops consuming, so an unbounded
-- producer can neither OOM nor quadratic-append the stage. See
-- Note [W291 pipe stream bounds] below.
maxPipeInputBytes :: Int
maxPipeInputBytes = 268435456

-- | Read one handle in binary mode, chunked and bounded (see
-- 'maxPipeInputBytes'): chunks are consed and concatenated once;
-- past the bound the reader stops consuming and returns 'Left'
-- instead of materializing the rest of an unbounded producer.
-- Shared by the stdin door and the @--from-mstg-mod@ file members
-- (w294-g01) so both legs of a composed stage enforce the same
-- bound -- previously the file members used an unbounded
-- 'BS.readFile', so a multi-gigabyte member file bypassed the
-- stdin bound entirely and was fully materialized before thaw.
readBoundedHandle :: Handle -> IO (Either String BS.ByteString)
readBoundedHandle h = do
  chunksE <- go 0 []
  return (BS.concat . reverse <$> chunksE)
  where
    go total acc = do
      chunk <- BS.hGet h 65536
      if BS.null chunk
        then return (Right acc)
        else
          let total' = total + BS.length chunk
          in if total' > maxPipeInputBytes
               then return (Left ("stream exceeds bound "
                      ++ show maxPipeInputBytes ++ " bytes"))
               else go total' (chunk : acc)

-- | Read stdin in binary mode, chunked and bounded (see
-- 'maxPipeInputBytes'): past the bound the stage exits nonzero
-- with nothing on stdout, before any phase thaw runs.
readStdin :: IO BS.ByteString
readStdin = do
  hSetBinaryMode stdin True
  result <- readBoundedHandle stdin
  case result of
    Left e -> hPutStrLn stderr ("ghc-ir-pipe: stdin " ++ e) >> exitFailure
    Right bytes -> return bytes

-- | Write exact artifact bytes to stdout in binary mode and flush,
-- so a @.bmstg@\/@.mstg@ stream or target artifact reaches the next
-- pipe stage byte-clean (no text-mode translation), flushed before
-- the stage exits.
emitBytes :: BS.ByteString -> IO ()
emitBytes bytes = do
  hSetBinaryMode stdout True
  BS.hPut stdout bytes
  hFlush stdout

emitOut :: Fmt -> BS.ByteString -> IO ()
emitOut _ = emitBytes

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
-- stages) selects JVM 25. Any other spelling refuses fail-closed
-- (w294-g01): previously every unknown spelling silently defaulted
-- to the JVM profile, so a typo such as @--target=llv@ on an
-- @opt-mstg@ stage optimized under the wrong profile and exited
-- zero instead of refusing. 'emit-target' validates its target
-- strictly as well (see 'emitTargetBytes').
profileForTarget :: String -> Either String TargetProfile
profileForTarget "" = Right jvm25Profile
profileForTarget "jvm" = Right jvm25Profile
profileForTarget "llvm" = Right llvmPhaseBProfile
profileForTarget other =
  Left ("unknown --target " ++ show other ++ " (want jvm|llvm)")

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
  | BS.length bs < BS.length bmstgMagicBytes
      && BS.take (BS.length bs) bmstgMagicBytes == bs =
      Left "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)"
  | BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
      && BS.take 8 bs /= bmstgMagicBytes =
      Left "bad .bmstg magic/version (want BMSTG\\x03\\x00\\x00)"
  | otherwise = Right ()

-- | Does this stream open with the @BMSTG@ magic (binary leg)?
isBmstgStream :: BS.ByteString -> Bool
isBmstgStream bs = BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]

-- | Pipe thaw (w282-s8c): the binary leg goes through
-- 'roundTripBinaryBytes', so an accepted @.bmstg@ stream re-freezes
-- bit-exact on stdout (non-canonical framing refuses instead of
-- silently normalizing); text streams keep the 'thawAny' door.
thawMstgPipe :: BS.ByteString -> Either String MstgModule
thawMstgPipe bs
  | isBmstgStream bs = checkBmstgHeader bs >> roundTripBinaryBytes bs
  | otherwise = checkBmstgHeader bs >> thawAny bs

-- | Lossless pipe thaw (w286-g09): both legs must re-freeze
-- bit-exact ('roundTripBinaryBytes' \/ 'roundTripTextBytes'). Used
-- only on identity passthrough legs (no transform, no format
-- conversion): a transform explicitly normalizes its input, but an
-- identity leg that silently re-spells a stream breaks the
-- @pipe1 | pipe2 ==@ single-shot contract in the text projection
-- exactly as the binary leg would have before w282.
thawMstgPipeLossless :: BS.ByteString -> Either String MstgModule
thawMstgPipeLossless bs = checkBmstgHeader bs >> thawAnyLossless bs

-- See Note [W289 lossless pipe re-entry] in "MstgCodec": the
-- identity legs now re-enter through the one shared lossless door
-- ('thawAnyLossless') after the strict header gate, so the pipe,
-- the codec and 'UnifiedMstgPhasePipe.roundTripMstgBytes' accept
-- exactly the same canonical streams -- a truncated @BMSTG@
-- prefix or empty stream refuses on the binary diagnostic, a
-- non-canonical spelling on either leg refuses as a round-trip
-- mismatch, and a canonical stream re-emits bit-exact on stdout.
-- Transform and format-conversion legs keep the lenient
-- 'thawMstgPipe' door above, which normalizes by design.

-- | Identity passthrough test: the stage applies no passes and
-- emits the same projection it consumed, so stdout must reproduce
-- stdin bit-exact or refuse.
losslessPassthrough :: Cfg -> Bool -> BS.ByteString -> Bool
losslessPassthrough cfg identity bs = identity && case cfgOutFmt cfg of
  Bin -> isBmstgStream bs
  SExpr -> not (isBmstgStream bs)

-- | The @mstg@ identity stage applies no passes absent a level
-- or at @-O0@ (mirrors 'runStageOpt').
stageIdentity :: Cfg -> Bool
stageIdentity cfg = case cfgOptLevel cfg of
  Just lvl -> lvl == 0
  Nothing -> True

-- | Thaw for a stage: lossless on identity passthrough legs,
-- the lenient 'thawMstgPipe' door on transform\/conversion legs.
thawPipeStage :: Cfg -> Bool -> BS.ByteString -> Either String MstgModule
thawPipeStage cfg identity bs
  | losslessPassthrough cfg identity bs = thawMstgPipeLossless bs
  | otherwise = thawMstgPipe bs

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
runStageOpt cfg mm = case profileForTarget (cfgTarget cfg) of
    Left e -> Left e
    Right prof -> case stagePasses of
      [] -> Right mm
      passes ->
        let env = (defaultOptEnv prof) { envLint = cfgLint cfg }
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
    doc0 <- toJstgDoc mm
    -- Mirror the multi-module leg: bridge docs omit thunk result
    -- reps and carry dead metadata binds the lowering refuses.
    doc <- case stripDeadMetadataBinds [annotateThunkReps doc0] of
      [d] -> Right d
      _ -> Left "llvm: document vanished in metadata strip"
    lmod <- lowerDocWith (Just (cfgEntry cfg)) doc
    let img = encodeModule lmod
    if BS.unpack (BS.take 4 img) == [0x42, 0x43, 0xC0, 0xDE]
      then Right img
      else Left "llvm: emitted bitcode lacks BC magic"
  other -> Left ("emit-target needs --target=jvm|llvm, got: " ++ other)

-- | Result rep for scalar integer/word primops whose @JSTG@ result
-- reps the Ustg bridge omits, mirroring the @lowerPrimop@ dispatch
-- families in @MstgToLlvmBitcode@. Only the repaired (empty-reps)
-- case consults this table; unknown, converted, narrow and
-- floating families return 'Nothing' and keep their empty reps, so
-- lowering still refuses them fail-closed as before.
opResultRep :: String -> Maybe Ast.AstRep
opResultRep name
  | name `elem` int64Ops = Just (Ast.AstRep "int64")
  | name `elem` intOps = Just (Ast.AstRep "int")
  | name `elem` word64Ops = Just (Ast.AstRep "word64")
  | name `elem` wordOps = Just (Ast.AstRep "word")
  | otherwise = Nothing
  where
    int64Ops =
      [ "plusInt64#", "subInt64#", "timesInt64#", "quotInt64#"
      , "remInt64#", "negateInt64#", "andInt64#", "orInt64#"
      , "xorInt64#", "notInt64#", "uncheckedIShiftL64#"
      , "uncheckedIShiftRA64#", "uncheckedIShiftRL64#", "eqInt64#"
      , "neInt64#", "gtInt64#", "geInt64#", "ltInt64#", "leInt64#" ]
    intOps =
      [ "+#", "-#", "*#", "quotInt#", "remInt#", "negateInt#"
      , "and#", "or#", "xor#", "not#", "andI#", "orI#", "xorI#"
      , "notI#", "uncheckedIShiftL#", "uncheckedIShiftRA#"
      , "uncheckedIShiftRL#", "eqInt#", "neInt#", "gtInt#"
      , "geInt#", "ltInt#", "leInt#", "==#", "/=#", "<#", "<=#"
      , ">#", ">=#" ]
    word64Ops =
      [ "and64#", "or64#", "xor64#", "not64#", "andWord64#"
      , "orWord64#", "xorWord64#", "notWord64#", "eqWord64#"
      , "neWord64#", "gtWord64#", "geWord64#", "ltWord64#"
      , "leWord64#", "uncheckedShiftL64#", "uncheckedShiftRL64#" ]
    wordOps =
      [ "plusWord#", "minusWord#", "timesWord#", "quotWord#"
      , "remWord#", "uncheckedShiftL#", "uncheckedShiftRL#"
      , "eqWord#", "neWord#", "gtWord#", "geWord#", "ltWord#"
      , "leWord#" ]

-- | Annotate nullary closures that lack 'Ast.closureTypeReps' with
-- their binder's single rep, and primops that lack result reps
-- with 'opResultRep'. Real JSTG documents carry both; the Ustg
-- bridge omits them, so a thunk body infers an empty result list
-- (refused by thunk lowering) and a primop result is refused for
-- want of its one rep. For a nullary closure the binder rep is
-- the value rep by Ustg well-formedness, so the annotation is
-- exact; fun closures, already-annotated closures and
-- already-repped primops are untouched.
annotateThunkReps :: Ast.AstDoc -> Ast.AstDoc
annotateThunkReps doc =
  doc { Ast.astItems = map fixItem (Ast.astItems doc) }
  where
    fixItem (Ast.AstBindGroup rec binds) =
      Ast.AstBindGroup rec (map fixBind binds)
    fixItem item = item
    fixBind (Ast.AstBind binder rhs) = Ast.AstBind binder (fixRhs binder rhs)
    fixRhs binder rhs = case rhs of
      Ast.AstClosure upd ccs free args body treps deadEnd ->
        let treps' = case (args, treps) of
              ([], Nothing) -> case Ast.binderReps binder of
                [rep] -> Just [rep]
                _other -> Nothing
              _other -> treps
        in Ast.AstClosure upd ccs free args (fixExpr body) treps' deadEnd
      Ast.AstConRhs kind ident args mf -> Ast.AstConRhs kind ident args mf
    fixExpr expr = case expr of
      Ast.AstApp _ _ -> expr
      Ast.AstLit _ -> expr
      Ast.AstCon _ _ _ -> expr
      Ast.AstOp (Ast.PrimOp name) args [] mid ->
        Ast.AstOp (Ast.PrimOp name) args
          (maybe [] (: []) (opResultRep name)) mid
      Ast.AstOp _ _ _ _ -> expr
      Ast.AstCase scr binder altTy alts ->
        Ast.AstCase (fixExpr scr) binder altTy (map fixAlt alts)
      Ast.AstLet rec binds body ->
        Ast.AstLet rec (map fixBind binds) (fixExpr body)
      Ast.AstLetNoEscape rec binds body ->
        Ast.AstLetNoEscape rec (map fixBind binds) (fixExpr body)
      Ast.AstTick tick body -> Ast.AstTick tick (fixExpr body)
    fixAlt (Ast.AstAlt con binders body) =
      Ast.AstAlt con binders (fixExpr body)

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
          then case applyOpts coreToDos m of
            Left e -> failEth e
            Right m2 -> emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BSTG" (toTree (coreToStg m2)))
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
          then case applyOpts stgToDos m of
            Left e -> failEth e
            Right m2 -> case unariseStg m2 of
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
          then case applyOpts ustgToDos m of
            Left e -> failEth e
            Right m2 -> emitOut (cfgOutFmt cfg)
              (renderOut (cfgOutFmt cfg) "BCMM" (toTree (ustgToCmm m2)))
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
    "mstg" -> case thawPipeStage cfg (stageIdentity cfg) raw of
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
        case profileForTarget (cfgTarget cfg) of
          Left e -> failEth e
          Right prof -> case fromJstgDoc prof (ustgToJstgDoc u) of
            Left e -> failEth e
            Right mm -> case runStageOpt cfg mm of
              Left e -> failEth e
              Right mm2 -> emitBytes (freezeMstg (cfgOutFmt cfg) mm2)
    "opt-mstg" -> case profileForTarget (cfgTarget cfg) of
      Left e -> failEth e
      Right prof -> case resolvePipeOptPasses cfg of
        Left e -> failEth e
        Right passes -> case thawPipeStage cfg (null passes) raw of
          Left e -> failEth e
          Right mm ->
            let env = (defaultOptEnv prof) { envLint = cfgLint cfg }
            in case runMstgPipeline env passes mm of
                 Left errs -> failEth
                   ("opt-mstg lint failed: " ++ unlines (map show errs))
                 Right mm2 -> emitBytes (freezeMstg (cfgOutFmt cfg) mm2)
    -- See Note [Multi-module pipe emit]: with '--from-mstg-mod'
    -- members the LLVM leg lowers one whole-program document
    -- (every member's items concatenated under the entry module);
    -- without members the single-stdin-stream path is unchanged.
    "emit-target" -> case cfgMstgMods cfg of
      [] -> case thawMstgPipe raw of
        Left e -> failEth e
        Right mm -> case emitTargetBytes cfg mm of
          Left e -> failEth e
          Right bytes -> emitBytes bytes
      mods
        | cfgTarget cfg /= "llvm" -> failEth
            "emit-target: --from-mstg-mod multi-module emit needs --target=llvm"
        | otherwise -> emitMultiMods mods raw
    other -> hPutStrLn stderr ("ghc-ir-pipe: unknown phase " ++ other)
      >> exitFailure
  where
    failEth :: String -> IO a
    failEth e = hPutStrLn stderr ("ghc-ir-pipe: " ++ e) >> exitFailure
    -- See Note [Multi-module pipe emit]: thaw every member (at most
    -- one stdin member), bridge to JSTG docs, union the other
    -- members' interfaces/signatures exactly as the standalone
    -- driver does, concatenate all items under the entry document,
    -- and lower the whole program once -- one nursery, one GOT
    -- table set, helpers and string tables minted once.
    emitMultiMods :: [(String, String)] -> BS.ByteString -> IO ()
    emitMultiMods mods raw = do
      let names = map fst mods
          stdinNames = [n | (n, p) <- mods, p == "-"]
      case [n | n <- names, length (filter (== n) names) > 1] of
        (dup : _) -> failEth ("emit-target: duplicate --from-mstg-mod module: " ++ dup)
        [] -> pure ()
      case stdinNames of
        (_ : _ : _) -> failEth
          "emit-target: at most one --from-mstg-mod member may read stdin (NAME=-)"
        _ -> pure ()
      if null stdinNames && not (BS.null raw)
        then failEth
          "emit-target: stdin bytes present but no --from-mstg-mod NAME=- member"
        else pure ()
      entryName <- case cfgEntryModule cfg of
        "" -> case stdinNames of
          [n] -> pure n
          _ -> failEth
            "emit-target: --entry-module MOD is required (no stdin member to infer it from)"
        given -> pure given
      if entryName `elem` names
        then pure ()
        else failEth ("emit-target: entry module not among members: " ++ entryName)
      members <- mapM readMember mods
      docs0 <- either failEth pure (mapM thawAndBridge members)
      target <- either failEth pure (resolveTargetLayout Nothing)
      entryDoc <- either failEth pure
        (case [d | (n, d) <- zip names docs0, n == entryName] of
          (d : _) -> Right d
          [] -> Left ("emit-target: entry module not among members: " ++ entryName))
      -- Interfaces/signatures are collected on the COMBINED doc:
      -- per-member collection cannot infer an entry binder whose
      -- body applies a cross-module callee defined in another
      -- member (the fixpoint needs both binds in one document).
      let combined0 = entryDoc
            { Ast.astItems = concatMap Ast.astItems docs0
            , Ast.astConstructors = concatMap Ast.astConstructors docs0
            , Ast.astTycons = concatMap Ast.astTycons docs0
            , Ast.astExternals = concatMap Ast.astExternals docs0
            }
      combined <- case stripDeadMetadataBinds [annotateThunkReps combined0] of
        [d] -> pure d
        _ -> failEth "emit-target: combined document vanished in metadata strip"
      iface <- either failEth pure (docInterfaceProtosFor target combined)
      sigmap <- either failEth pure (docSigMapFor target combined)
      unionAll <- either failEth pure
        (unionAgreeing "interface prototype" [iface])
      unionSig <- either failEth pure (unionAgreeing "signature" [sigmap])
      modul <- either failEth pure
        (lowerDocWithLayoutTarget InfoFatSlot (Just (cfgEntry cfg))
          target unionAll unionSig combined)
      let img = encodeModule modul
      if BS.unpack (BS.take 4 img) == [0x42, 0x43, 0xC0, 0xDE]
        then emitBytes img
        else failEth "llvm: emitted bitcode lacks BC magic"
      where
        -- Bounded chunked member read (w294-g01): file members now
        -- enforce the same 'maxPipeInputBytes' bound as stdin via
        -- 'readBoundedHandle', stopping past the bound instead of
        -- materializing an unbounded member file in 'BS.readFile'.
        readMember (name, path)
          | path == "-" = pure (name, raw)
          | otherwise = readMemberFile name path
        readMemberFile name path =
          bracket (openBinaryFile path ReadMode) hClose
            (\h -> readBoundedHandle h >>= \result -> case result of
              Left e -> failEth
                ("emit-target: cannot read member " ++ name ++ " ("
                  ++ path ++ "): " ++ e)
              Right bytes -> pure (name, bytes))
            `catch`
              (\(e :: IOException) -> failEth
                ("emit-target: cannot read member " ++ name ++ " (" ++ path
                  ++ "): " ++ show e))
        thawAndBridge (name, bytes) = case thawMstgPipe bytes of
          Left e -> Left ("emit-target: member " ++ name ++ ": " ++ e)
          Right mm -> case toJstgDoc mm of
            Left e -> Left ("emit-target: member " ++ name ++ ": bridge: " ++ e)
            Right doc -> Right doc
    -- --lower-next opt installation fails closed (w294-g01):
    -- previously an unknown --opt pass on a lowering leg was
    -- silently dropped and the unoptimized module lowered
    -- successfully, unlike the non-lowering legs which refuse via
    -- 'installToDos' + 'failEth'. The error now propagates.
    applyOpts :: [IrToDo ir] -> ir -> Either String ir
    applyOpts todos m = case installToDos (cfgOpts cfg) todos of
      Right passes -> Right (runToDos passes m)
      Left e -> Left e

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
Note [W274 LLVM determinism and corrupt-pipe refusal]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
@emit-target --target=llvm@ serializes the pure lowering with
'encodeModule', so repeated runs and binary/text thaw spellings of
one module emit byte-identical @.bc@. 'thawMstgPipe' gates every
MSTG thaw: corrupt streams (truncation, header or payload bitflip,
trailing bytes) refuse with empty stdout before any emission.
Pinned by @test_goal0037_w274_llvm_determinism_fuzz_triad.py@.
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
Note [W286 lossless text pipe]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The text leg joins the binary leg's canonical contract: identity
passthrough legs ('mstg' absent/@-O0@, @opt-mstg@ with no passes,
same-projection output) thaw through 'roundTripTextBytes' so a
non-canonical @.mstg@ spelling refuses with empty stdout instead of
being silently normalized, while transform\/conversion legs keep
the lenient 'thawAny' door. Text parsing is nesting-bounded
(@maxTextDepth@, mirroring the binary budget). Pinned by
@test_goal0037_w286_g09_mstg_pipe_lossless_triad.py@.

Note [W282 bit-exact pipe]
~~~~~~~~~~~~~~~~~~~~~~~~~~
'thawMstgPipe' guarantees the stdin->stdout identity leg: binary
streams must round-trip through 'roundTripBinaryBytes' (accepted
@.bmstg@ re-freezes bit-exact; non-canonical framing refuses with
empty stdout), the header gate also refuses truncated magic prefixes
(any nonempty proper prefix of @BMSTG\\x03\\x00\\x00@), and canonical
@mstg@ text re-emits bit-exact in its own format. Pinned by
@test_goal0037_w282_resumable_ir_roundtrip_triad.py@ and the
@mstgPipeChecks@ section of @ResumableIrCheck@.
-}

{-
Note [W294 fail-closed pipe composition]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Composability is only sound if every stage refuses what it does not
understand instead of silently succeeding differently: an unknown
dash flag (a typo for @--lint@, say) now refuses at parse time
rather than being dropped by the argv walk; an unknown
@--target=@ spelling on the MSTG-bearing stages refuses instead of
defaulting to the JVM profile; a @--lower-next@ leg refuses an
unknown @--opt=@ pass instead of lowering the unoptimized module;
and a @--from-mstg-mod@ file member is read through the same
bounded chunked door as stdin instead of an unbounded
'BS.readFile'. Canonical streams and accepted spellings are
byte-identical to before. Pinned by
@test_goal0037_w294_resumable_ir_pipe_triad.py@.
-}

{-
Note [W291 pipe stream bounds]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Every stdin\/stdout leg of this pipe is now byte-mode, bounded and
flushed, matching the unified pipe doors in "UnifiedMstgPhasePipe":
'readStdin' sets binary mode on stdin and consumes chunked input
past 'maxPipeInputBytes' (256 MiB, the unified
@maxBmstgInputBytes@ bound) refuses fail-closed with empty stdout
before any thaw, instead of the old lazy unbounded 'BS.getContents'
that materialized the whole producer stream before refusing a
corrupt prefix. 'emitBytes' (via 'emitOut' and every direct-emit
leg) sets binary mode on stdout, writes exact bytes and flushes, so
no text-mode translation can corrupt a @.bmstg@ frame in
@pipe1 | pipe2@ composition on any platform. Canonical streams are
byte-identical to before (binary mode is the identity on POSIX);
only oversized producers and translated terminators change
verdicts. Pinned by
@test_goal0037_w291_resumable_ir_pipe_triad.py@.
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

{-
Note [Multi-module pipe emit]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
With repeated '--from-mstg-mod NAME=PATH' (PATH '-' reads the one
stdin stream, at most one such member) '--phase=emit-target
--target=llvm' lowers a whole program: every member is thawed
('thawMstgPipe') and bridged ('toJstgDoc'); the members'
items/constructors/tycons/externals concatenate under the entry
module's document ('--entry-module', or the stdin member when
absent), dead metadata binds are stripped from the combined
document, and its interface prototypes and signatures are
collected on the combined document (unioned via 'unionAgreeing'
as in the standalone driver). Lowering runs once via
'lowerDocWithLayoutTarget' with the
'--entry' binder as the main override. One whole-program lowering
mints the nursery, GOT tables, runtime helpers and string tables
exactly once, so cross-module calls resolve in-module (identities
carry their GHC uniques across members) with no LlvmModule merging.
The standalone driver remains the sealed multi-.bc path; the pipe
form refuses '--target=jvm' multi-module emit fail-closed (JVM
multi-module linking lives in the in-process driver, not here).
Duplicate member names, two stdin members, stdin bytes without a
'-' member, and a missing entry module all refuse before lowering.
-}
