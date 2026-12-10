-- SPDX-License-Identifier: Apache-2.0
-- | CLR resumable-IR re-entry: decode one @.mstg@ \/ @.bmstg@ module
-- (checked, canonical, linted, exception-safe) and emit a verified,
-- deterministic PE32+\/CIL @.dll@ ('MstgToCilDll.mstgToDll' over
-- 'CilDllWriter', whose timestamps and table order are fixed).
--
-- Note [Clr From-Mstg Resume]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The input door is the single checked stream decode of
-- 'UnifiedMstgPhasePipe' (size bound, magic\/version, truncation and
-- trailing-byte refusal, canonical re-freeze equality, lint), so a
-- corrupt IR frame fails closed before any output file is touched:
-- decode and lowering\/emission complete fully before @writeFile@.
-- Format spelling is enforced against the bytes: a @.bmstg@ path (or
-- @-x bmstg@) must carry @BMSTG@ magic, a @.mstg@ path must not, and
-- an unknown extension refuses; stdin (@-@) sniffs the magic.
-- @--bmstg-out DIR@ additionally writes the canonical binary freeze
-- @DIR\/<Module>.bmstg@ of the resumed module, so stages compose as
-- @ghc | ghc | ghc@ with identical DLL bytes on every resume.
module ClrFromMstg
  ( ClrIrFormat (..)
  , OracleValue (..)
  , resolveClrIrFormat
  , decodeClrIr
  , emitClrDll
  , emitClrDllMulti
  , resumableDllFromBytes
  , resumableDllMultiFromBytes
  , resumableEvalFromBytes
  , resumableEvalMultiFromBytes
  , evalEmittedDll
  , validateModuleRtsHooks
  , runClrFromMstg
  , clrFromMstgMain
  ) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import Data.Char (toLower)
import Data.List (isSuffixOf, sortBy)
import Data.Ord (comparing)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getProgName)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import CilSimOracle (OracleValue (..), evalMethod)
import ClrCompilerMain
  ( ClrOptions (..)
  , clrInfoText
  , parseClrArgs
  )
import MstgAst (MstgModule (..))
import MstgCodec (freezeBinary)
import JstgToCil (checkClrRtsHooks)
import MstgToCilDll (mstgModulesToDll, mstgToCilAssembly, mstgToDll)
import UnifiedMstgPhasePipe
  ( decodeBmstgBytesCheckedSafe
  , decodeBmstgStreamCheckedSafe
  )

-- | Resumed IR format spelling enforced against the input bytes.
data ClrIrFormat = FmtBmstg | FmtMstg | FmtAuto
  deriving (Eq, Show)

bmstgMagic :: BS.ByteString
bmstgMagic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]

-- | Resolve the format: an @-x@ override for this exact path wins,
-- else the extension decides; @-@ (stdin) is auto. Unknown
-- extensions and non-MSTG overrides refuse closed.
resolveClrIrFormat :: [(FilePath, String)] -> FilePath -> Either String ClrIrFormat
resolveClrIrFormat overrides path = case lookup path overrides of
  Just "bmstg" -> Right FmtBmstg
  Just "mstg" -> Right FmtMstg
  Just lang -> Left ("clr --from-mstg: refusing -x " ++ lang
    ++ " input " ++ path ++ " (want .mstg or .bmstg)")
  Nothing
    | path == "-" -> Right FmtAuto
    | ".bmstg" `isSuffixOf` lowered -> Right FmtBmstg
    | ".mstg" `isSuffixOf` lowered -> Right FmtMstg
    | otherwise -> Left ("clr --from-mstg: refusing input " ++ path
        ++ " (want .mstg or .bmstg, or -x mstg|bmstg)")
  where
    lowered = map toLower path

-- | Checked decode of resumed IR bytes under the enforced format:
-- size bound, canonical re-freeze, lint and exception safety all
-- ride 'UnifiedMstgPhasePipe'; any corruption is a 'Left', never a
-- crash, hang, or partial module.
decodeClrIr :: ClrIrFormat -> BS.ByteString -> IO (Either String MstgModule)
decodeClrIr format bytes = case format of
  FmtBmstg
    | BS.take 5 bytes /= bmstgMagic ->
        pure (Left "clr --from-mstg: refusing non-.bmstg bytes (bad BMSTG magic)")
    | otherwise -> decodeBmstgBytesCheckedSafe bytes
  FmtMstg
    | BS.take 5 bytes == bmstgMagic ->
        pure (Left "clr --from-mstg: refusing .bmstg bytes as .mstg")
    | otherwise -> decodeBmstgStreamCheckedSafe bytes
  FmtAuto -> decodeBmstgStreamCheckedSafe bytes

-- | Refuse a resumed module whose lowered assembly does not carry
-- the explicit CLR RTS concurrency hooks (see Note [CLR RTS
-- Concurrency Hooks] in "JstgToCil"): @fork#@, @takeMVar#@,
-- @putMVar#@ and @yield#@ must resolve to RTS capability calls
-- (@INV-RTS-001@), so a resume that would emit a bare BCL\/CLR
-- scheduling primitive fails closed naming the missing hook.
validateModuleRtsHooks :: MstgModule -> Either String ()
validateModuleRtsHooks mm = do
  asm <- mstgToCilAssembly mm
  checkClrRtsHooks asm

-- | Emit the verified deterministic @.dll@ for one resumed module
-- ('mstgToDll': JSTG lowering, PE32+\/CIL emission, verifier gate),
-- gated on 'validateModuleRtsHooks' so every resumed DLL carries
-- the explicit RTS concurrency hooks.
emitClrDll :: MstgModule -> Either String BS.ByteString
emitClrDll mm = validateModuleRtsHooks mm >> mstgToDll mm

-- | Pure resume core: checked-format bytes to verified DLL bytes.
-- The decode half is 'IO' (exception-safe checked decode); lowering
-- or verification refusal is a 'Left' naming the stage.
resumableDllFromBytes
  :: ClrIrFormat -> BS.ByteString -> IO (Either String BS.ByteString)
resumableDllFromBytes format bytes = do
  decoded <- decodeClrIr format bytes
  case decoded of
    Left why -> pure (Left why)
    Right mm -> pure (emitClrDll mm)

-- Note [Deterministic Multi-Module Link]
-- Several resumed modules link into one assembly through the joint
-- lowering ('mstgModulesToDll') only after canonicalisation here:
-- modules sort by name, an empty link refuses, and duplicate module
-- names refuse (two same-named modules would make the joint order,
-- and therefore every cross-module AssemblyRef\/MemberRef row,
-- depend on input order). The assembly takes the first sorted
-- module's name, so permuting the input byte strings yields
-- byte-identical DLL bytes. See Note [Deterministic
-- Cross-Module Tables] in "CilDllWriter" for the row-level rule
-- inside the linked assembly.

-- | Link several resumed modules into one verified deterministic
-- DLL. Input order is irrelevant: modules are sorted by name
-- before joint lowering; empty and duplicate-named links refuse.
emitClrDllMulti :: [MstgModule] -> Either String BS.ByteString
emitClrDllMulti modules = case sorted of
  [] -> Left "clr --from-mstg: refusing multi-module link of zero modules"
  (firstModule : _)
    | hasDuplicateNames ->
        Left "clr --from-mstg: refusing multi-module link with duplicate module names"
    | otherwise -> mstgModulesToDll (mstgName firstModule) sorted
  where
    -- | Canonical link order (See Note [Deterministic
    -- Multi-Module Link]): by module name, total and stable.
    sorted :: [MstgModule]
    sorted = sortBy (comparing mstgName) modules
    hasDuplicateNames :: Bool
    hasDuplicateNames = go [] (map mstgName sorted)
      where
        go :: [String] -> [String] -> Bool
        go _ [] = False
        go seen (name : rest)
          | name `elem` seen = True
          | otherwise = go (name : seen) rest

-- | Bytes-level multi-module resume: checked-decode every input
-- under the same enforced format, then link deterministically.
-- Any corrupt frame refuses the whole link before emission.
resumableDllMultiFromBytes
  :: ClrIrFormat -> [BS.ByteString] -> IO (Either String BS.ByteString)
resumableDllMultiFromBytes format inputs = do
  decoded <- mapM (decodeClrIr format) inputs
  case sequence decoded of
    Left why -> pure (Left why)
    Right modules -> pure (emitClrDllMulti modules)

-- Note [Resume-Emit-Evaluate End-To-End]
-- Resuming IR used to stop at verified DLL bytes: nothing in this
-- module executed the emitted assembly, so recursion depth, MutVar#
-- state updates, and explicit-stack catch#\/raise# behaviour of the
-- resumed artifact were only ever checked on the direct lowering
-- path. 'resumableEvalFromBytes' closes that loop over the exact
-- bytes a .mstg\/.bmstg resume emits: checked decode, deterministic
-- emission (the same 'emitClrDll' the file door writes), then
-- 'CilSimOracle.evalMethod' interpretation of the named method with
-- the given integer arguments. Corrupt IR refuses before emission
-- (no DLL, no evaluation) and a method outside the simulated subset
-- is a 'Left' naming the kernel, never a fabricated value. The
-- multi-module spelling links through 'emitClrDllMulti' first, so
-- cross-module recursion evaluates over the one joint assembly.

-- | Evaluate one method of the DLL resumed from checked IR bytes.
resumableEvalFromBytes
  :: ClrIrFormat -> BS.ByteString -> String -> [Integer]
  -> IO (Either String OracleValue)
resumableEvalFromBytes format bytes method args = do
  dllE <- resumableDllFromBytes format bytes
  pure (dllE >>= \dll -> evalEmittedDll dll method args)

-- | Evaluate one method of the DLL linked from several resumed
-- modules (canonical link order, see Note [Deterministic
-- Multi-Module Link]).
resumableEvalMultiFromBytes
  :: ClrIrFormat -> [BS.ByteString] -> String -> [Integer]
  -> IO (Either String OracleValue)
resumableEvalMultiFromBytes format inputs method args = do
  dllE <- resumableDllMultiFromBytes format inputs
  pure (dllE >>= \dll -> evalEmittedDll dll method args)

-- | Interpret one named method of already-emitted DLL bytes (the
-- pure half of the resume-evaluate loop, shared by both spellings
-- above and by callers holding a DLL from 'emitClrDll').
evalEmittedDll
  :: BS.ByteString -> String -> [Integer] -> Either String OracleValue
evalEmittedDll dll method args = evalMethod dll method args

fail2 :: String -> IO Int
fail2 msg = hPutStrLn stderr msg >> pure 2

-- | One-shot driver: resume @--from-mstg@ input, emit the DLL to
-- @--emit-dll@ (or @-o@), optionally freeze @--bmstg-out@. Decode
-- and emission complete before any output is opened, so corrupt IR
-- creates no output file. Exit @0@ on success, @2@ on any refusal.
runClrFromMstg :: ClrOptions -> IO Int
runClrFromMstg opts = case optFromMstg opts of
  Nothing -> fail2 "clr-ghc: nothing to do (want --from-mstg=IN)"
  Just input -> runWith opts input

runWith :: ClrOptions -> FilePath -> IO Int
runWith opts input = do
  let pendingOverride = [(input, lang) | Just lang <- [optXPending opts]]
  outPath <- case (optEmitDll opts, optOut opts) of
    (Just dll, _) -> pure (Right dll)
    (Nothing, Just dll) -> pure (Right dll)
    (Nothing, Nothing) ->
      pure (Left "clr --from-mstg: refusing DLL emission without --emit-dll or -o")
  case outPath of
    Left why -> fail2 why
    Right dllPath -> case resolveClrIrFormat (pendingOverride ++ optXOverrides opts) input of
      Left why -> fail2 why
      Right format -> emitFromInput opts format input dllPath

emitFromInput :: ClrOptions -> ClrIrFormat -> FilePath -> FilePath -> IO Int
emitFromInput opts format input dllPath = do
  bytesE <- try (if input == "-" then BS.getContents else BS.readFile input)
    :: IO (Either SomeException BS.ByteString)
  case bytesE of
    Left err -> fail2 ("clr --from-mstg: cannot read " ++ input ++ ": " ++ show err)
    Right bytes -> do
      decoded <- decodeClrIr format bytes
      case decoded of
        Left why -> fail2 why
        Right mm -> case emitClrDll mm of
          Left why -> fail2 ("clr --from-mstg: " ++ why)
          Right dll -> do
            _ <- evaluate (BS.length dll)
            writeBmstgOut opts mm
            BS.writeFile dllPath dll
            pure 0

writeBmstgOut :: ClrOptions -> MstgModule -> IO ()
writeBmstgOut opts mm = case optBmstgOut opts of
  Nothing -> pure ()
  Just dir -> do
    createDirectoryIfMissing True dir
    BS.writeFile (dir </> mstgName mm ++ ".bmstg") (freezeBinary mm)

-- | CLI entry over 'parseClrArgs' (program-name bindist flavours
-- included); @--info@ keeps the legacy driver behaviour.
clrFromMstgMain :: [String] -> IO Int
clrFromMstgMain args = do
  prog <- getProgName
  case parseClrArgs prog args of
    Left why -> fail2 ("clr-unknown-net10-ghc: " ++ why)
    Right opts
      | optInfo opts -> putStr (clrInfoText (optIsAot opts)) >> pure 0
      | otherwise -> runClrFromMstg opts
