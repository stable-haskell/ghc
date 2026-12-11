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
  , validateEmittedDllBounds
  , validateModuleRtsHooks
  , validateModulesRtsHooks
  , runClrFromMstg
  , clrFromMstgMain
  ) where

import qualified Data.ByteString as BS
import Control.Exception (SomeException, evaluate, try)
import Data.Char (toLower)
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.List (isSuffixOf, sortBy)
import Data.Word (Word32)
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
import JstgToCil (checkCilStackMetadata, checkClrRtsHooks)
import MstgToCilDll (mstgModulesToDll, mstgToCilAssembly, mstgToDll)
import PeCliVerifier (maxStackVerify, verifyDll)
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
  checkCilStackMetadata asm

-- Note [Stack Metadata Resume Gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The resume door gated lowered assemblies on the RTS-hook census
-- and emitted bytes on 'verifyDll', but neither gate proved stack
-- discipline at this door: 'checkCilStackMetadata' (see Note [CIL
-- Stack Metadata] in "JstgToCil") now runs beside the hook census
-- in 'validateModuleRtsHooks', so a resumed module whose lowered
-- methods underflow, imbalance, or pin an out-of-range
-- @metMaxStack@ refuses before emission; and
-- 'validateEmittedDllBounds' additionally runs 'maxStackVerify'
-- over the emitted bytes, so the declared-vs-computed fat
-- @MaxStack@ agreement (see Note [Fat MaxStack Declaration] in
-- "PeCliVerifier") is checked at the door even though
-- 'verifyDll' now includes the same pass (see Note [Stack
-- Balance In VerifyDll] there).

-- Note [Multi-Module Resume Gates]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitClrDllMulti' used to link straight through
-- 'mstgModulesToDll' (which verifies the joint image with
-- 'verifyDll'), skipping the two gates 'emitClrDll' applies to
-- every single-module resume: the per-module RTS-hook census
-- ('validateModuleRtsHooks', see Note [CLR RTS Concurrency
-- Hooks] in "JstgToCil") and the emitted-PE bounds walk
-- ('validateEmittedDllBounds'). A joint link therefore carried
-- no hook guarantee at this door -- a module whose own lowering
-- lacked a hook could ride into a linked DLL -- and no bounds
-- guarantee beyond the verifier's structural pass. The multi
-- spelling now applies 'validateModulesRtsHooks' to every
-- module in canonical link order before joint lowering, and
-- 'validateEmittedDllBounds' to the linked bytes after it, so
-- single- and multi-module resumes refuse through identical
-- gates. 'mstgModulesToDll' verification stays as the inner
-- backstop; these gates are the resume door's contract.

-- | Refuse a multi-module link when any module's own lowering
-- lacks the explicit CLR RTS concurrency hooks (see Note
-- [Multi-Module Resume Gates]). Modules are checked in the
-- order given; callers pass canonical link order so the first
-- refusal is deterministic under input permutation.
validateModulesRtsHooks :: [MstgModule] -> Either String ()
validateModulesRtsHooks modules = mapM_ validateModuleRtsHooks modules


-- Note [Emitted PE Bounds Gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'emitClrDll' output and any '@evalEmittedDll@' input pass
-- 'validateEmittedDllBounds' before a byte leaves this module:
-- a total, bounds-checked walk of the DOS/PE/COFF/optional-header
-- chain (MZ magic, @e_lfanew@ inside the image, PE signature,
-- section table inside the file, CLI data directory 14 mapped
-- through its section with the COR20 header and metadata range
-- inside raw section data), followed by the full 'verifyDll'
-- audit. A malformed header refuses with the offset and field
-- named ('Left') instead of reaching the simulator or the caller
-- as a truncated/overlapping image.
-- Note [Optional Header Bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The bounds walk read @NumberOfRvaAndSizes@ and CLI data
-- directory 14 at fixed offsets from the optional-header base
-- without proving those offsets lie inside the declared
-- @SizeOfOptionalHeader@: a patched-shrunken size made the walk
-- read directory bytes out of the following section table and
-- refuse only downstream with a misleading section message.
-- The count field and all 15 directory slots through index 14
-- must now lie within @opt + sizeOpt@ before either is read.
-- Section fields likewise propagate their bounds refusal
-- instead of silently defaulting to zero. See Note [Emitted PE
-- Bounds Gate].

validateEmittedDllBounds :: BS.ByteString -> Either String ()
validateEmittedDllBounds dll = do
  checkLen 64 "truncated DOS header"
  checkBytes [0x4D, 0x5A] 0 "bad MZ magic"
  pe <- u32le 0x3C
  checkLenFrom (fromIntegral pe + 24) "truncated PE/COFF header"
  checkBytes [0x50, 0x45, 0x00, 0x00] (fromIntegral pe) "bad PE signature"
  let opt = fromIntegral pe + 24
  sizeOpt <- u32le (fromIntegral pe + 20) >>= \v ->
    checkLenFrom (opt + fromIntegral (v .&. 0xFFFF)) "optional header out of bounds"
      >> Right (v .&. 0xFFFF)
  magic <- u16le opt
  dirBase <- case magic of
    0x20B -> Right (opt + 112)
    0x10B -> Right (opt + 96)
    _ -> Left ("clr --from-mstg: bad optional-header magic 0x" ++ showHex magic)
  let optEnd = opt + fromIntegral sizeOpt
      countOff = if magic == 0x20B then opt + 108 else opt + 92
  check (countOff + 4 <= optEnd)
    "NumberOfRvaAndSizes outside optional header"
  nDirs <- u32le countOff
  check (nDirs > 14) "optional header has no CLI data directory (14)"
  check (dirBase + 15 * 8 <= optEnd)
    "CLI data directory (14) outside optional header"
  cliRVA <- u32le (dirBase + 14 * 8)
  cliSize <- u32le (dirBase + 14 * 8 + 4)
  check (cliRVA /= 0 && cliSize >= 72) "CLI header directory out of bounds"
  nSec <- u16le (fromIntegral pe + 6)
  let secBase = opt + fromIntegral sizeOpt
  checkLenFrom (secBase + fromIntegral nSec * 40) "truncated section table"
  (secVA, secRawPtr, secRawSize) <- findSection secBase (fromIntegral nSec :: Int) cliRVA
  let cliOff = fromIntegral secRawPtr + (fromIntegral cliRVA - fromIntegral secVA)
      secEnd = fromIntegral secRawPtr + fromIntegral secRawSize
  check (cliOff + 72 <= secEnd && cliOff + 72 <= len)
    "CLI header runs past its section raw data"
  cb <- u32le cliOff
  check (cb == 72) "CLI header cb out of bounds (want 72)"
  metaRVA <- u32le (cliOff + 8)
  metaSize <- u32le (cliOff + 12)
  let metaOff = fromIntegral secRawPtr + (fromIntegral metaRVA - fromIntegral secVA)
  check (metaRVA >= secVA && metaSize > 0
    && metaOff + fromIntegral metaSize <= secEnd
    && metaOff + fromIntegral metaSize <= len)
    "metadata directory out of bounds"
  _ <- verifyDll dll
  _ <- maxStackVerify dll
  Right ()
  where
    len = BS.length dll
    showHex v = [hexDigit ((v `shiftR` sh) .&. 0xF) | sh <- [12, 8, 4, 0]]
    hexDigit :: Word32 -> Char
    hexDigit 0 = '0'; hexDigit 1 = '1'; hexDigit 2 = '2'; hexDigit 3 = '3'
    hexDigit 4 = '4'; hexDigit 5 = '5'; hexDigit 6 = '6'; hexDigit 7 = '7'
    hexDigit 8 = '8'; hexDigit 9 = '9'; hexDigit 10 = 'a'; hexDigit 11 = 'b'
    hexDigit 12 = 'c'; hexDigit 13 = 'd'; hexDigit 14 = 'e'; hexDigit 15 = 'f'
    hexDigit _ = '0'
    check b msg = if b then Right () else Left ("clr --from-mstg: " ++ msg)
    checkLen n msg = check (len >= n) msg
    checkLenFrom n msg = check (n <= len && n >= 0) msg
    checkBytes want off msg =
      if off + length want <= len && BS.unpack (BS.take (length want) (BS.drop off dll)) == want
        then Right () else Left ("clr --from-mstg: " ++ msg ++ " at offset " ++ show off)
    u8le o = if o >= 0 && o < len then Right (fromIntegral (BS.index dll o) :: Word32) else Left ("clr --from-mstg: header read out of bounds at offset " ++ show o)
    u16le o = do b0 <- u8le o; b1 <- u8le (o + 1); Right (b0 .|. (b1 `shiftL` 8))
    u32le o = do b0 <- u16le o; b1 <- u16le (o + 2); Right (b0 .|. (b1 `shiftL` 16))
    findSection _ 0 _ = Left "clr --from-mstg: CLI RVA in no section"
    findSection base n rva
      | n < 0 = Left "clr --from-mstg: CLI RVA in no section"
      | otherwise = do
          va <- secField 12
          vsize <- secField 8
          rawsize <- secField 16
          rawptr <- secField 20
          if rva >= va && rva < va + max vsize rawsize
            then Right (va, rawptr, rawsize)
            else findSection (base + 40) (n - 1) rva
      where
        secField o = u32le (base + o)

-- | Emit the verified deterministic @.dll@ for one resumed module
-- ('mstgToDll': JSTG lowering, PE32+\/CIL emission, verifier gate),
-- gated on 'validateModuleRtsHooks' so every resumed DLL carries
-- the explicit RTS concurrency hooks.
emitClrDll :: MstgModule -> Either String BS.ByteString
emitClrDll mm = validateModuleRtsHooks mm >> mstgToDll mm
  >>= \dll -> validateEmittedDllBounds dll >> Right dll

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
-- Every module passes 'validateModulesRtsHooks' in canonical
-- order before the joint lowering, and the linked bytes pass
-- 'validateEmittedDllBounds' after it (see Note
-- [Multi-Module Resume Gates]), matching the 'emitClrDll'
-- single-module door exactly.
emitClrDllMulti :: [MstgModule] -> Either String BS.ByteString
emitClrDllMulti modules = case sorted of
  [] -> Left "clr --from-mstg: refusing multi-module link of zero modules"
  (firstModule : _)
    | hasDuplicateNames ->
        Left "clr --from-mstg: refusing multi-module link with duplicate module names"
    | otherwise -> validateModulesRtsHooks sorted
        >> mstgModulesToDll (mstgName firstModule) sorted
        >>= \dll -> validateEmittedDllBounds dll >> Right dll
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
evalEmittedDll dll method args =
  validateEmittedDllBounds dll >> evalMethod dll method args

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
