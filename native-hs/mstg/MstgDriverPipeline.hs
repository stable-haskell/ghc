-- SPDX-License-Identifier: Apache-2.0
-- | @MSTG 3.0@ Phase 0 unified driver phase controller.
--
-- Pure-Haskell driver logic for the @MSTG 3.0@ producer\/codegen cutover:
-- input-format detection (@.jstg@\/@.jstg.json@, @.mstg@ text, @.bmstg@
-- binary, plus @-x mstg@\/@-x bmstg@\/@-x jstg@ overrides), the
-- @--mstg-out@ output directory, @--opt-mstg[=passes]@ pass selection
-- over the shared 12-pass 'defaultPipeline', @-ddump-mstg-raw@\/
-- @-ddump-mstg@ dumps, and fail-closed @-dmstg-lint@ checking.
-- @--jstg-out@ and @-ddump-jstg@ stay accepted as backwards-compatible
-- transition aliases. No @IO@ beyond directory\/file helpers: flag
-- parsing, format resolution, decoding, optimization, and dumping are
-- total pure functions over explicit inputs.
module MstgDriverPipeline
  ( InputFormat (..)
  , inputFormatFor
  , resolveInputFormat
  , knownPassNames
  , resolvePasses
  , parseOptMstg
  , DriverOptions (..)
  , defaultDriverOptions
  , parseDriverArgs
  , decodeDriverInput
  , decodeDriverDoc
  , renderMstgText
  , renderMstgBinary
  , drivenToJstg
  , DrivenModule (..)
  , runDriverOpt
  , driverOutputName
  , driverDumpName
  , freezeFrozenIr
  , thawFrozenIr
  , frozenIrFingerprint
  , frozenIrToMstg
  , thawFrozenIrToMstg
  , frozenIrFileName
  ) where

import Data.Bits (xor)
import Data.Char (chr)
import qualified Data.Foldable as Foldable
import Data.List (intercalate, isPrefixOf, isSuffixOf)
import Data.Word (Word64, Word8)
import Numeric (showHex)
import qualified Data.ByteString as BS
import DualWireCodec (IsResumableIr (..), freezeBin, thawBin)
import Jstg.Ast (AstDoc, bootArchiveAstEnvelope, readAstDocWithEnvelope)
import Jstg.Json (parseJson)
import MstgAst
import MstgBridge (fromJstgDoc, toJstgDoc, stgToMstgModule, ustgToStgModule)
import MstgCodec (freezeBinary, freezeText, thawBinary, thawText, utf8ToString)
import JvmRtsAbi (RtsAbi, defaultRtsAbi, parseRtsAbi)
import MstgLint (LintError (..))
import MstgOpt
import qualified PhaseIrs as PI

-- ---------------------------------------------------------------------------
-- Input formats
-- ---------------------------------------------------------------------------

-- | Admitted driver input formats.
data InputFormat
  = InJstg
  | InMstg
  | InBmstg
  deriving (Eq, Show)

-- | Format implied by a file extension. @.jstg.json@ and @.jstg@ are the
-- pinned JSTG wire spelling; @.mstg@ is the MSTG text codec; @.bmstg@
-- is the MSTG binary codec.
inputFormatFor :: FilePath -> Either String InputFormat
inputFormatFor path
  | ".jstg.json" `isSuffixOf` path = Right InJstg
  | ".jstg" `isSuffixOf` path = Right InJstg
  | ".mstg" `isSuffixOf` path = Right InMstg
  | ".bmstg" `isSuffixOf` path = Right InBmstg
  | otherwise = Left ("unknown input extension (want .jstg/.jstg.json/.mstg/.bmstg): " ++ path)

-- | Resolve the effective input format: an explicit @-x@ language
-- override wins, otherwise the file extension decides. @-x jstg@ covers
-- both @.jstg@ spellings for transition compatibility.
resolveInputFormat :: Maybe String -> FilePath -> Either String InputFormat
resolveInputFormat override path = case override of
  Nothing -> inputFormatFor path
  Just lang -> case lang of
    "jstg" -> Right InJstg
    "mstg" -> Right InMstg
    "bmstg" -> Right InBmstg
    _ -> Left ("unknown -x language (want jstg|mstg|bmstg): " ++ lang)

-- ---------------------------------------------------------------------------
-- Pass selection
-- ---------------------------------------------------------------------------

-- | Admitted @--opt-mstg=@ pass names, mirroring @mstg-opt --passes=@.
knownPassNames :: [String]
knownPassNames =
  [ "peephole"
  , "single-entry-selector", "single-entry", "selector"
  , "virtual-con"
  , "tmc"
  , "worker-tier"
  , "charge-coalesce"
  , "all"
  , "none"
  ]

-- | Pass table shared by every 'resolvePasses' call. Hoisted to the
-- top level so per-call resolution performs no closure rebuild of the
-- descriptor list.
knownPassesTable :: [(String, MstgToDo)]
knownPassesTable =
  [ ("peephole", passPeephole)
  , ("single-entry-selector", passSingleEntrySelector)
  , ("single-entry", passSingleEntrySelector)
  , ("selector", passSingleEntrySelector)
  , ("virtual-con", passVirtualCon)
  , ("tmc", passTmc)
  , ("worker-tier", passWorkerTier)
  , ("charge-coalesce", passChargeCoalesce)
  ]

-- | Resolve an explicit pass list. @Nothing@ selects the full default
-- 12-pass pipeline; @Just []@ (or @["none"]@) selects zero passes;
-- @["all"]@ is the default pipeline spelled explicitly.
resolvePasses :: Maybe [String] -> Either String [MstgToDo]
resolvePasses Nothing = Right defaultPipeline
resolvePasses (Just names) = fmap concat (mapM expand names)
  where
    expand "all" = Right defaultPipeline
    expand "none" = Right []
    expand name = case lookup name knownPassesTable of
      Just pass -> Right [pass]
      Nothing -> Left ("unknown opt pass: " ++ name
        ++ " (want: " ++ commaList knownPassNames ++ ")")

-- | Parse one @--opt-mstg[=passes]@ occurrence. A bare @--opt-mstg@
-- selects the default pipeline; @--opt-mstg=none@ selects zero passes;
-- otherwise the value is a comma-separated pass list.
parseOptMstg :: String -> Either String (Maybe [String])
parseOptMstg flag
  | flag == "--opt-mstg" = Right Nothing
  | "--opt-mstg=" `isPrefixOf` flag =
      let rest = drop (length "--opt-mstg=") flag
      in if null rest
        then Left "empty --opt-mstg= list (want pass names or none)"
        else Right (Just (splitComma rest))
  | otherwise = Left ("not an --opt-mstg flag: " ++ flag)

splitComma :: String -> [String]
splitComma [] = []
splitComma text =
  let (field, rest) = break (== ',') text
  in field : case rest of
    [] -> []
    (_ : more) -> splitComma more

-- B3: 'intercalate' is a single linear pass instead of the
-- quadratic left-nested @(++)@ (identical text; see Note [B3 Mstg
-- Driver Perf] in 'MstgAst').
commaList :: [String] -> String
commaList = intercalate ","

-- ---------------------------------------------------------------------------
-- Driver options
-- ---------------------------------------------------------------------------

-- | Parsed MSTG driver options.
data DriverOptions = DriverOptions
  { drvMstgOut :: Maybe FilePath
  -- ^ @--mstg-out \<dir\>@ (or the @--jstg-out@ transition alias).
  , drvOptPasses :: Maybe (Maybe [String])
  -- ^ Outer 'Nothing' = flag absent (default pipeline); @Just Nothing@ =
  -- bare @--opt-mstg@ (default pipeline); @Just (Just ps)@ = explicit list.
  , drvDumpRaw :: Bool
  -- ^ @-ddump-mstg-raw@ (pre-optimization dump; @-ddump-jstg@ alias).
  , drvDumpMstg :: Bool
  -- ^ @-ddump-mstg@ (post-optimization dump).
  , drvLint :: Bool
  -- ^ @-dmstg-lint@: fail closed on any pre\/post-pass violation.
  , drvTarget :: TargetProfile
  -- ^ Codegen target profile selecting pass parameterization.
  , drvLangOverride :: Maybe String
  -- ^ @-x mstg|bmstg|jstg@ input language override.
  , drvRtsAbi :: RtsAbi
  -- ^ @--rts-abi=bridge|production@: JVM runtime ABI selection
  -- ('JvmRtsAbi'); bridge embeds the toy @bridge\/rt@ runtime,
  -- production targets the canonical @ghcjvm.rts.*@ ABI.
  } deriving (Eq, Show)

-- | Defaults: default pipeline, @jvm25@ target, no dumps, lint on.
defaultDriverOptions :: DriverOptions
defaultDriverOptions = DriverOptions
  { drvMstgOut = Nothing
  , drvOptPasses = Nothing
  , drvDumpRaw = False
  , drvDumpMstg = False
  , drvLint = True
  , drvTarget = jvm25Profile
  , drvLangOverride = Nothing
  , drvRtsAbi = defaultRtsAbi
  }

-- | Parse driver flags plus input paths. Unknown flags are refused;
-- the first @--@ ends flag parsing (remaining arguments are paths).
parseDriverArgs :: [String] -> Either String (DriverOptions, [FilePath])
parseDriverArgs = go defaultDriverOptions []
  where
    go opts paths [] = Right (opts, reverse paths)
    go opts paths ("--" : rest) = Right (opts', reverse paths ++ rest)
      where
        opts' = opts
    go opts paths (arg : rest)
      | arg == "--mstg-out" = need1 "--mstg-out" rest $ \val more ->
          go (opts {drvMstgOut = Just val}) paths more
      | "--mstg-out=" `isPrefixOf` arg =
          go (opts {drvMstgOut = Just (drop (length "--mstg-out=") arg)}) paths rest
      | arg == "--jstg-out" = need1 "--jstg-out" rest $ \val more ->
          go (opts {drvMstgOut = Just val}) paths more
      | "--jstg-out=" `isPrefixOf` arg =
          go (opts {drvMstgOut = Just (drop (length "--jstg-out=") arg)}) paths rest
      | arg == "--opt-mstg" || "--opt-mstg=" `isPrefixOf` arg = case parseOptMstg arg of
          Left why -> Left why
          Right sel -> go (opts {drvOptPasses = Just sel}) paths rest
      | arg == "-ddump-mstg-raw" = go (opts {drvDumpRaw = True}) paths rest
      | arg == "-ddump-mstg" = go (opts {drvDumpMstg = True}) paths rest
      | arg == "-ddump-jstg" = go (opts {drvDumpRaw = True}) paths rest
      | arg == "-dmstg-lint" = go (opts {drvLint = True}) paths rest
      | arg == "-fno-mstg-lint" = go (opts {drvLint = False}) paths rest
      | "--target=" `isPrefixOf` arg = case targetFor (drop (length "--target=") arg) of
          Left why -> Left why
          Right profile -> go (opts {drvTarget = profile}) paths rest
      | "--rts-abi=" `isPrefixOf` arg = case parseRtsAbi (drop (length "--rts-abi=") arg) of
          Left why -> Left why
          Right abi -> go (opts {drvRtsAbi = abi}) paths rest
      | arg == "--rts-abi" =
          Left "missing argument to --rts-abi (want bridge|production)"
      | arg == "-x" = need1 "-x" rest $ \val more ->
          go (opts {drvLangOverride = Just val}) paths more
      | "-x" `isPrefixOf` arg && length arg > 2 =
          go (opts {drvLangOverride = Just (drop 2 arg)}) paths rest
      | "-" `isPrefixOf` arg = Left ("unknown driver flag: " ++ arg)
      | otherwise = go opts (arg : paths) rest
    need1 _ [] _ = Left "missing argument to flag"
    need1 _ (val : more) k = k val more

-- | Target profiles by driver spelling.
targetFor :: String -> Either String TargetProfile
targetFor name = case name of
  "jvm" -> Right jvm25Profile
  "jvm25" -> Right jvm25Profile
  "clr" -> Right clr10Profile
  "clr10" -> Right clr10Profile
  "llvm" -> Right llvmPhaseBProfile
  "llvm-phaseB" -> Right llvmPhaseBProfile
  "wasmgc" -> Right wasmGcProfile
  _ -> Left ("unknown target: " ++ name ++ " (want jvm|clr|llvm|wasmgc)")

-- ---------------------------------------------------------------------------
-- Decode + optimize
-- ---------------------------------------------------------------------------

-- | Decode one input file to 'MstgModule'. JSTG inputs are admitted
-- under the finite 'bootArchiveAstEnvelope' (so every real boot module
-- decodes) and lifted for the requested target profile.
decodeDriverInput
  :: TargetProfile -> InputFormat -> BS.ByteString -> Either String MstgModule
decodeDriverInput profile format bytes = case format of
  InBmstg -> thawBinary bytes
  InMstg -> thawText bytes
  InJstg -> do
    text <- utf8ToString bytes
    val <- parseJson text
    doc <- readAstDocWithEnvelope bootArchiveAstEnvelope val
    fromJstgDoc profile doc

-- | Decode one input file and also retain its JSTG document when the
-- input was JSTG (used by backends that consume 'AstDoc').
decodeDriverDoc
  :: TargetProfile
  -> InputFormat
  -> BS.ByteString
  -> Either String (MstgModule, Maybe AstDoc)
decodeDriverDoc profile format bytes = case format of
  InJstg -> do
    text <- utf8ToString bytes
    val <- parseJson text
    doc <- readAstDocWithEnvelope bootArchiveAstEnvelope val
    mm <- fromJstgDoc profile doc
    Right (mm, Just doc)
  -- INV-QUAL-004: both non-JSTG formats are named, so a new
  -- 'InputFormat' variant fails the build (-Wincomplete-uni-patterns)
  -- instead of silently routing through the non-JSTG decoder.
  InMstg -> do
    mm <- decodeDriverInput profile format bytes
    Right (mm, Nothing)
  InBmstg -> do
    mm <- decodeDriverInput profile format bytes
    Right (mm, Nothing)

-- | A driven module: the pre-optimization input plus the
-- post-optimization output (identical when zero passes selected).
data DrivenModule = DrivenModule
  { drivenPre :: MstgModule
  , drivenPost :: MstgModule
  } deriving (Eq, Show)

-- | Run the selected pass pipeline with the driver's lint switch.
-- Fails closed with the offending pass name when '-dmstg-lint' is on.
runDriverOpt :: DriverOptions -> MstgModule -> Either [LintError] DrivenModule
runDriverOpt opts mm = do
  passes <- case drvOptPasses opts of
    Nothing -> Right defaultPipeline
    Just sel -> case resolvePasses sel of
      Left why -> Left [LintError "driver" why]
      Right ps -> Right ps
  let env = (defaultOptEnv (drvTarget opts)) {envLint = drvLint opts}
  post <- runMstgPipeline env passes mm
  Right (DrivenModule mm post)

-- | Input base name with any known input extension stripped. Shared
-- by the output- and dump-name helpers: one traversal pair instead of
-- two copies of the same closures.
baseNoExt :: FilePath -> FilePath
baseNoExt inputPath = stripKnownExt (reverse (takeWhile (/= '/') (reverse inputPath)))
  where
    stripKnownExt name
      | ".jstg.json" `isSuffixOf` name = take (length name - length ".jstg.json") name
      | ".jstg" `isSuffixOf` name = take (length name - length ".jstg") name
      | ".bmstg" `isSuffixOf` name = take (length name - length ".bmstg") name
      | ".mstg" `isSuffixOf` name = take (length name - length ".mstg") name
      | otherwise = name

-- | Output file name for a driven module inside @--mstg-out@: the input
-- base name with a @.mstg@ extension.
driverOutputName :: FilePath -> FilePath -> FilePath
driverOutputName outDir inputPath = outDir ++ "/" ++ baseNoExt inputPath ++ ".mstg"

-- | Dump file name for a driven module: @\<base\>.dump-mstg-raw@ or
-- @\<base\>.dump-mstg@ next to the output directory.
driverDumpName :: FilePath -> FilePath -> Bool -> FilePath
driverDumpName outDir inputPath isRaw =
  outDir ++ "/" ++ baseNoExt inputPath ++ if isRaw then ".dump-mstg-raw" else ".dump-mstg"

-- | Render helpers shared by dumps and @--mstg-out@ files.
renderMstgText :: MstgModule -> BS.ByteString
renderMstgText = freezeText

renderMstgBinary :: MstgModule -> BS.ByteString
renderMstgBinary = freezeBinary

-- | Lower a driven (post-optimization) module back to JSTG for backend
-- consumption. Managed nodes introduced by optimization lower back to
-- valid base-subset JSTG.
drivenToJstg :: DrivenModule -> Either String AstDoc
drivenToJstg = toJstgDoc . drivenPost

-- ---------------------------------------------------------------------------
-- PhaseIrs composition: deterministic freeze / re-entry / fingerprint
-- ---------------------------------------------------------------------------
--
-- Note [FrozenIr driver entry]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The driver historically composed only JSTG\/MSTG\/BMSTG inputs.
-- Frozen resumable IRs from the GHC phases ('PI.FrozenIr') now enter
-- through the same driver: freeze canonicalizes first (tycon tables
-- sorted, see Note [FrozenIr composition] in 'PhaseIrs'), and thaw
-- dispatches on the exact 4-byte magic, decodes with the matching
-- 'DualWireCodec' witness, then re-freezes and compares bytes.
-- Re-entry therefore accepts exactly the canonical byte streams
-- 'freezeFrozenIr' emits -- a bit-flipped, truncated, trailing-byte
-- or non-canonical-order stream refuses fail-closed instead of
-- resuming a subtly different module. The fingerprint is FNV-1a\/64
-- over those canonical bytes: deterministic across runs and
-- processes, and it changes iff the canonical frozen form changes.

-- | Freeze a frozen IR to its canonical binary bytes (magic +
-- wire version + payload, via 'DualWireCodec.freezeBin' on the
-- canonicalized module). Deterministic: equal canonical modules
-- freeze to identical bytes.
freezeFrozenIr :: PI.FrozenIr -> BS.ByteString
freezeFrozenIr frozen = case PI.frozenCanonical frozen of
  PI.FrozenCore m -> freezeBin m
  PI.FrozenStg m -> freezeBin m
  PI.FrozenUstg m -> freezeBin m
  PI.FrozenCmm m -> freezeBin m

-- | Thaw and check one phase module against its canonical bytes.
-- The witness supplies only the expected magic; the returned value
-- is the decoded module, re-frozen and byte-compared before use.
thawCheckedFrozen
  :: IsResumableIr ir
  => ir -> BS.ByteString -> (ir -> PI.FrozenIr) -> Either String PI.FrozenIr
thawCheckedFrozen witness bytes wrap = do
  decoded <- thawBin witness bytes
  let frozen = wrap decoded
  if freezeFrozenIr frozen == bytes
    then Right frozen
    else Left "thawFrozenIr: non-canonical IR bytes (re-freeze differs)"

-- | Re-enter a frozen IR from canonical binary bytes of any phase,
-- dispatched by exact magic. Refuses truncated headers, unknown
-- magics, unsupported wire versions (inside 'DualWireCodec'),
-- trailing bytes and non-canonical encodings.
thawFrozenIr :: BS.ByteString -> Either String PI.FrozenIr
thawFrozenIr bytes
  | BS.length bytes < 8 =
      Left "thawFrozenIr: truncated header (want magic + wire version)"
  | otherwise = case PI.tagForMagic (peekMagic bytes) of
      Nothing -> Left ("thawFrozenIr: unknown IR magic: " ++ peekMagic bytes)
      Just tag -> case tag of
        PI.TagCore ->
          thawCheckedFrozen PI.sampleCoreModule bytes PI.FrozenCore
        PI.TagStg ->
          thawCheckedFrozen PI.sampleStgModule bytes PI.FrozenStg
        PI.TagUstg ->
          thawCheckedFrozen PI.sampleUstgModule bytes PI.FrozenUstg
        PI.TagCmm ->
          thawCheckedFrozen PI.sampleCmmModule bytes PI.FrozenCmm
  where
    peekMagic bs = map byteToChar (BS.unpack (BS.take 4 bs))
    byteToChar :: Word8 -> Char
    byteToChar w = chr (fromIntegral w)

-- | FNV-1a 64 fingerprint of the canonical frozen bytes, rendered
-- as zero-padded lowercase hex (16 digits). Pure and total.
frozenIrFingerprint :: PI.FrozenIr -> String
frozenIrFingerprint frozen =
  let digest = Foldable.foldl' step fnvOffsetBasis (BS.unpack (freezeFrozenIr frozen))
      hex = showHex digest ""
  in replicate (16 - length hex) '0' ++ hex
  where
    fnvOffsetBasis :: Word64
    fnvOffsetBasis = 14695981039346656037
    fnvPrime :: Word64
    fnvPrime = 1099511628211
    step :: Word64 -> Word8 -> Word64
    step acc octet = (acc `xor` fromIntegral octet) * fnvPrime

-- | File name for a frozen module next to driver outputs:
-- @\<module\>\<phase extension\>@, e.g. @Sample.bstg@.
frozenIrFileName :: PI.FrozenIr -> FilePath
frozenIrFileName frozen =
  PI.frozenModuleName frozen ++ PI.tagExtension (PI.frozenTag frozen)

-- | Compose a frozen IR into the driver's managed module form.
-- STG lowers directly and USTG via STG (see 'MstgBridge'); Core and
-- Cmm refuse by name: Core must first lower through the phase
-- pipeline (@coreToStg@) and Cmm is the terminal form, so neither
-- may silently enter the managed pipeline here.
frozenIrToMstg :: PI.FrozenIr -> Either String MstgModule
frozenIrToMstg frozen = case frozen of
  PI.FrozenStg sm -> Right (stgToMstgModule sm)
  PI.FrozenUstg um -> Right (stgToMstgModule (ustgToStgModule um))
  PI.FrozenCore _ ->
    Left "frozenIrToMstg: Core IR must lower via coreToStg before driver entry"
  PI.FrozenCmm _ ->
    Left "frozenIrToMstg: Cmm IR is terminal and does not enter the MSTG driver"

-- | One-shot re-entry composition: canonical bytes in, managed
-- module out (used by @ghc | ghc@ style pipe stages).
thawFrozenIrToMstg :: BS.ByteString -> Either String MstgModule
thawFrozenIrToMstg bytes = thawFrozenIr bytes >>= frozenIrToMstg
