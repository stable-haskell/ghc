-- SPDX-License-Identifier: Apache-2.0
-- | @arm32@: standalone pure-Haskell @MSTG 3.0 -> A32
-- CodeAtom -> direct ELF32 PIE@ compiler.
--
-- Reads @.mstg@ and @.bmstg@ modules (several link together), runs the
-- @MstgLint@ gate, optionally runs the 6-pass 'MstgOpt' pipeline, lowers
-- through 'MstgToArm32Atoms.lowerMstg', and emits a finished @ELF32@
-- PIE image with 'Elf32Writer' directly: zero @.s@, zero @.o@, zero
-- @as@\/@ld@\/@clang@, zero Python, zero subprocesses.
--
-- Remote build (pinned GHC; the worktree Makefile is never modified):
--
-- @
-- .\/scripts\/remote_ssh.sh --rsync -az native-hs\/codegen\/ native-hs\/mstg\/ native-hs\/jstg\/ aarch64-darwin-3.lan:\/tmp\/arm32x\/
-- .\/scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages -package base -package bytestring -package containers -package directory -package filepath -i\/tmp\/arm32x\/codegen -i\/tmp\/arm32x\/mstg -i\/tmp\/arm32x\/jstg --make \/tmp\/arm32x\/codegen\/Arm32DirectCompilerMain.hs -outputdir \/tmp\/arm32x\/cli-obj -o \/tmp\/arm32x\/mstg-arm32-direct
-- @
--
-- The same recipe works locally with the same pinned @ghc@ binary.
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import GotInfoLayout (coldTableToBytes)
import MstgAst
import MstgCodec (thawBinary, thawText)
import MstgLint (lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToArm32Atoms (AtomProg (..), lowerMstg, patchTextGotDelta)
import Elf32Verifier (verifyElf32)
import Elf32Writer
  ( ElfLayout (..)
  , elf32BaseUnslid
  , emitElf32PIE
  , layoutElf32PIEAt
  )
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)

-- ------------------------------------------------------------ options

data Options = Options
  { oInputs :: [FilePath]
  , oOptMstg :: Bool
  , oEntry :: String
  , oOutput :: Maybe FilePath
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options [] False "main" Nothing

parseArgs :: [String] -> Either String Options
parseArgs = go defaultOptions
  where
    go opts [] = Right opts
    go _ ["-o"] = Left "missing output path after -o"
    go opts ("-o" : path : rest) = go (opts {oOutput = Just path}) rest
    go opts ("--opt-mstg" : rest) = go (opts {oOptMstg = True}) rest
    go opts ("--entry" : name : rest) = go (opts {oEntry = name}) rest
    go opts (flag : rest) = case break (== '=') flag of
      -- 'level' is an unbounded 'String': the fallthrough names its
      -- binding instead of discarding it, so an unknown level fails
      -- closed naming the offending text.
      ("--opt-mstg", '=' : level) -> case level of
        "0" -> go (opts {oOptMstg = False}) rest
        "6" -> go (opts {oOptMstg = True}) rest
        _other -> Left ("unknown --opt-mstg level: " ++ _other ++ " (want 0|6)")
      ("--entry", '=' : name) -> go (opts {oEntry = name}) rest
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
        | otherwise -> go (opts {oInputs = oInputs opts ++ [flag]}) rest

-- ------------------------------------------------------------ inputs

decodeInput :: FilePath -> B.ByteString -> Either String MstgModule
decodeInput path bytes
  | hasSuffixB3 ".bmstg" path = thawBinary bytes
  | hasSuffixB3 ".mstg" path = thawText bytes
  | otherwise = Left ("unknown input extension: " ++ path ++ " (want .mstg|.bmstg)")

mergeModules :: [MstgModule] -> Either String MstgModule
mergeModules [] = Left "needs at least one input module"
mergeModules (first : rest) = mergeModulesB3 (first : rest)

-- ---------------------------------------------------------------------------
-- B3 O(N log N) helpers.
-- ---------------------------------------------------------------------------
--
-- Note [B3 BcoV2 Arm32 Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The legacy paths above rescan per query: suffix matching traverses
-- each name twice ('length' plus 'drop'), module merging traverses the
-- module list four times ('concatMap' per field), and entry lookup
-- filters every binder of every group per call.
--
-- The @B3@ entry points below keep exactly identical results while
-- replacing the rescans with indexed single passes: 'hasSuffixB3'
-- compares reversed spellings once, 'mergeModulesB3' folds all four
-- fields in one traversal with difference lists, and 'entryArityB3'
-- consults a single-pass top-level index ('entryArityIndexB3', first
-- binder wins like the legacy filter). No new flags, no
-- benchmark-name special-casing (INV-QUAL-006); output is
-- deterministic across runs and platforms. See Note [B3 BcoV2 Arm32
-- Perf].

-- | Suffix test in one traversal. Identical output to the @hasSuffix@
-- binding of 'decodeInput'.
hasSuffixB3 :: String -> String -> Bool
hasSuffixB3 suffix name = go (reverse suffix) (reverse name)
  where
    go [] _ = True
    go _ [] = False
    go (x : xs) (y : ys) = x == y && go xs ys

-- | Merge input modules in one traversal. Identical output to the
-- legacy 'mergeModules'; every field accumulates through a difference
-- list instead of one 'concatMap' per field.
mergeModulesB3 :: [MstgModule] -> Either String MstgModule
mergeModulesB3 [] = Left "needs at least one input module"
mergeModulesB3 (first : rest) =
  Right
    ( first
        { mstgItems = itemsDL []
        , mstgDataCons = dcsDL []
        , mstgTyCons = tcsDL []
        , mstgExternals = extsDL []
        }
    )
  where
    (itemsDL, dcsDL, tcsDL, extsDL) = foldr step (id, id, id, id) (first : rest)
    step m (a, b, c, d) =
      ((mstgItems m ++) . a, (mstgDataCons m ++) . b, (mstgTyCons m ++) . c, (mstgExternals m ++) . d)

-- | Single-pass top-level binder index: entry name to right-hand
-- side. First binder wins, like the legacy 'entryArity' filter.
entryArityIndexB3 :: MstgModule -> Map.Map String MstgRhs
entryArityIndexB3 mm = Map.fromListWith keepFirst
  [ (miName (binderIdent b), rhs)
  | MBindGroup _ binds <- mstgItems mm
  , MstgBind b rhs <- binds
  ]
  where
    -- 'Map.fromListWith' combines as @f later earlier@.
    keepFirst _later earlier = earlier

-- | Entry arity through the top-level index. Agrees with
-- 'entryArity' exactly, including the fail-closed message.
entryArityB3 :: MstgModule -> String -> Either String Int
entryArityB3 mm name = case Map.lookup name (entryArityIndexB3 mm) of
  Just (MClosure _ _ _ args _ _ _) -> Right (length args)
  Just _ -> Right 0
  Nothing -> Left ("unknown entry function: " ++ name)

-- | Top-level binders in lowering ('preRegister') order.
topBinders :: MstgModule -> [MstgBinder]
topBinders mm =
  [binder | MBindGroup _ binds <- mstgItems mm, MstgBind binder _ <- binds]

entryArity :: MstgModule -> String -> Either String Int
entryArity mm name = entryArityB3 mm name

-- ------------------------------------------------------------ main

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("arm32: " ++ msg) >> exitFailure

readInput :: FilePath -> IO MstgModule
readInput path = do
  exists <- doesFileExist path
  if not exists
    then failWith ("input not found: " ++ path)
    else do
      bs <- B.readFile path
      either failWith return (decodeInput path bs)

runCompile :: Options -> IO ()
runCompile opts = do
  out <- maybe (failWith "needs -o <output>") return (oOutput opts)
  if null (oInputs opts)
    then failWith "needs at least one input module"
    else return ()
  mods <- mapM readInput (oInputs opts)
  mm0 <- either failWith return (mergeModules mods)
  case lintModule mm0 of
    Left errs -> failWith ("mstg-lint failed: " ++ show errs)
    Right () -> return ()
  mm <- if oOptMstg opts
    then case runMstgPipeline (defaultOptEnv llvmPhaseBProfile) defaultPipeline mm0 of
      Left errs -> failWith ("mstg-opt failed: " ++ show errs)
      Right mm2 -> return mm2
    else return mm0
  let entry = oEntry opts
  arity <- either failWith return (entryArity mm entry)
  if arity /= 0
    then failWith ("entry takes " ++ show arity ++ " arguments (want none)")
    else return ()
  prog <- either failWith return (lowerMstg mm entry)
  mapM_ (hPutStrLn stderr . ("arm32: note: " ++)) (atomRefuses prog)
  img <- either failWith return (emitImage mm prog)
  case verifyElf32 img of
    (v : _) -> failWith ("emitted image failed verification: " ++ v)
    [] -> return ()
  B.writeFile out img
  setFileMode out 0o755
  hPutStrLn stderr ("arm32: wrote " ++ out)

-- | Compose the linked image: cold table bytes, absolute GOT slots,
-- and @.dynsym@ globals in lowering order.
emitImage :: MstgModule -> AtomProg -> Either String B.ByteString
emitImage mm prog = do
  let names = [miName (binderIdent b) | b <- topBinders mm]
      rawWords = atomText prog
      coldBytes = B.unpack (coldTableToBytes (zip [0 ..] (atomCold prog)))
      nGot = length (atomGot prog)
      lay = layoutElf32PIEAt elf32BaseUnslid (length rawWords) (length coldBytes) nGot [(n, 0) | n <- "_start" : names]
      tBase = textBase lay
      patchedWords = patchTextGotDelta (gotBase lay - tBase) prog
      slots = [if off == 0 then 0 else tBase + off | off <- atomGot prog]
      syms = ("_start", tBase) : [(n, tBase + off) | (n, off) <- zip names (atomGot prog), off /= 0]
  emitElf32PIE patchedWords coldBytes slots syms

main :: IO ()
main = do
  args <- getArgs
  opts <- either failWith return (parseArgs args)
  runCompile opts
