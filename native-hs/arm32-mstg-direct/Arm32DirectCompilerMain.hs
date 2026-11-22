-- SPDX-License-Identifier: Apache-2.0
-- | @arm32-mstg-direct@: standalone pure-Haskell @MSTG 3.0 -> A32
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
-- .\/scripts\/remote_ssh.sh --rsync -az native-hs\/arm32-mstg-direct\/ native-hs\/arm32-ncg\/ native-hs\/got-info-table\/ native-hs\/mstg-ir\/ native-hs\/jstg-ast\/ native-hs\/jstg-reader\/ aarch64-darwin-3.lan:\/tmp\/arm32x\/
-- .\/scripts\/remote_ssh.sh aarch64-darwin-3.lan -- \/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc -O1 -Wall -Werror -threaded -rtsopts -hide-all-packages -package base -package bytestring -package containers -package directory -package filepath -i\/tmp\/arm32x\/arm32-mstg-direct -i\/tmp\/arm32x\/arm32-ncg -i\/tmp\/arm32x\/got-info-table -i\/tmp\/arm32x\/mstg-ir -i\/tmp\/arm32x\/jstg-ast -i\/tmp\/arm32x\/jstg-reader --make \/tmp\/arm32x\/arm32-mstg-direct\/Arm32DirectCompilerMain.hs -outputdir \/tmp\/arm32x\/cli-obj -o \/tmp\/arm32x\/mstg-arm32-direct
-- @
--
-- The same recipe works locally with the same pinned @ghc@ binary.
module Main (main) where

import qualified Data.ByteString as B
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
      ("--opt-mstg", '=' : level) -> case level of
        "0" -> go (opts {oOptMstg = False}) rest
        "6" -> go (opts {oOptMstg = True}) rest
        _ -> Left ("unknown --opt-mstg level: " ++ level ++ " (want 0|6)")
      ("--entry", '=' : name) -> go (opts {oEntry = name}) rest
      _ | take 1 flag == "-" -> Left ("unknown flag: " ++ flag)
        | otherwise -> go (opts {oInputs = oInputs opts ++ [flag]}) rest

-- ------------------------------------------------------------ inputs

decodeInput :: FilePath -> B.ByteString -> Either String MstgModule
decodeInput path bytes
  | hasSuffix ".bmstg" path = thawBinary bytes
  | hasSuffix ".mstg" path = thawText bytes
  | otherwise = Left ("unknown input extension: " ++ path ++ " (want .mstg|.bmstg)")
  where
    hasSuffix suffix name =
      length name >= length suffix
        && drop (length name - length suffix) name == suffix

mergeModules :: [MstgModule] -> Either String MstgModule
mergeModules [] = Left "needs at least one input module"
mergeModules (first : rest) =
  Right
    ( first
        { mstgItems = concatMap mstgItems (first : rest)
        , mstgDataCons = concatMap mstgDataCons (first : rest)
        , mstgTyCons = concatMap mstgTyCons (first : rest)
        , mstgExternals = concatMap mstgExternals (first : rest)
        }
    )

-- | Top-level binders in lowering ('preRegister') order.
topBinders :: MstgModule -> [MstgBinder]
topBinders mm =
  [binder | MBindGroup _ binds <- mstgItems mm, MstgBind binder _ <- binds]

entryArity :: MstgModule -> String -> Either String Int
entryArity mm name =
  case [rhs | MBindGroup _ binds <- mstgItems mm, MstgBind b rhs <- binds, miName (binderIdent b) == name] of
    (MClosure _ _ _ args _ _ _ : _) -> Right (length args)
    (_ : _) -> Right 0
    [] -> Left ("unknown entry function: " ++ name)

-- ------------------------------------------------------------ main

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("arm32-mstg-direct: " ++ msg) >> exitFailure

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
  mapM_ (hPutStrLn stderr . ("arm32-mstg-direct: note: " ++)) (atomRefuses prog)
  img <- either failWith return (emitImage mm prog)
  case verifyElf32 img of
    (v : _) -> failWith ("emitted image failed verification: " ++ v)
    [] -> return ()
  B.writeFile out img
  setFileMode out 0o755
  hPutStrLn stderr ("arm32-mstg-direct: wrote " ++ out)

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
