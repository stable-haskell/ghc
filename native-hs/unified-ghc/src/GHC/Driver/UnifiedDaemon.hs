-- SPDX-License-Identifier: Apache-2.0
-- | Resident-daemon epoch binding and upstream-GHC compatibility probes.
--
-- Goal 0037 Phase F folds two concerns into the unified @ghc@ binary
-- without touching the frozen @GHC.Driver.Daemon@ contract:
--
-- * Deterministic INV-COMP-008 epoch binding: every resident surface
--   (the stdio supervisor, the @Content-Length@-framed LSP\/DAP
--   loops, and the newline-delimited MCP loop in
--   'GHC.Driver.UnifiedCli') shares one active
--   compiler\/RTS\/CAS epoch fingerprint. A presenting client proves
--   freshness with that exact fingerprint; anything else is rejected
--   fail-closed ('checkPresenter', 'checkRequestEpoch',
--   'handleSupervisorEpoch'). No environment variable carries the
--   binding: the active epoch is embedded at compile time and clients
--   present over CLI operands, supervisor commands, or JSON-RPC
--   @epoch@ fields, so @scripts\/audit_flag_sprawl.py@ stays clean.
-- * Clean upstream-GHC CLI compatibility ('CompatProbe'): @--info@,
--   @--print-libdir@, and @--show-iface FILE@ classify explicitly and
--   forward verbatim to the underlying GHC driver, so their output
--   contracts match standard GHC byte-for-byte by construction.
--   (@--numeric-version@ already forwards through the compile
--   passthrough and is pinned there; @--version@ stays the frozen
--   daemon identity string and is pinned with it.)
--
-- The fingerprint is a deterministic, non-cryptographic binding token
-- (four independent FNV-1a 64-bit lanes over the canonical epoch
-- bytes, rendered as 64 lowercase hex characters so presentershape
-- checks stay uniform). The cryptographic INV-COMP-008 binary binding
-- lives at the process\/socket layer; this module binds the protocol
-- handshake to the epoch value.
-- See Note [Daemon epoch binding].
-- See Note [Upstream-GHC compatibility probes].
module GHC.Driver.UnifiedDaemon
  ( DaemonEpoch (..)
  , activeDaemonEpoch
  , renderDaemonEpoch
  , daemonEpochFingerprint
  , activeDaemonEpochFingerprint
  , isWellFormedFingerprint
  , DaemonEpochError (..)
  , renderDaemonEpochError
  , checkPresenter
  , epochStaleMessage
  , epochMalformedMessage
  , epochErrorCode
  , CompatProbe (..)
  , renderCompatArgv
  , DaemonExt (..)
  , classifyDaemonExt
  , handleSupervisorEpoch
  , checkRequestEpoch
  , WorkerBinding (..)
  , WorkerEpochError (..)
  , renderWorkerEpochError
  , mkWorkerBinding
  , validateWorkerBinding
  , validateWorkerPool
  ) where

import Data.Bits ((.&.), shiftR, xor)
import Data.Char (intToDigit, isHexDigit, isSpace)
import Data.List (isPrefixOf, sort)
import qualified Data.List as List (foldl')
import Data.Word (Word64)

-- Note [Daemon epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The active epoch names the compiler, RTS, and CAS schema the
-- resident daemon was built against:
--
-- * 'daemonCompilerVersion' tracks the pinned GHC series named by the
--   frozen @ghcdVersion@ identity (@GHC 9.14@).
-- * 'daemonRtsVersion' tracks the RTS ABI in the same identity
--   (@RTS 1.0@).
-- * 'daemonCasSchema' tracks the CAS schema tag accepted by the
--   in-process CAS linker (@cas-schema\/1@, the schema spelled by the
--   @--link-cas@ self-check corpus).
--
-- 'renderDaemonEpoch' joins the triple with @:@
-- (@compiler:rts:schema@, mirroring the @UNIFIED_GHC_PKG_EPOCH@ and
-- @UNIFIED_GHC_CAS_EPOCH@ binding shapes); 'daemonEpochFingerprint'
-- hashes those canonical bytes through four independent FNV-1a 64-bit
-- lanes (the primitive is the specified FNV-1a with the standard
-- offset basis @14695981039346656037@ and prime @1099511628211@; lane
-- @i@ hashes the binding bytes suffixed with @:i@) and renders 64
-- lowercase hex characters. Hashing is over 'fromEnum' codepoints;
-- every hashed input is ASCII by construction (fixed constants and
-- validated hex presenters), so the bytes agree on every platform.
--
-- Every resident entry point enforces the same rule: an absent epoch
-- claim proceeds (existing clients keep working), a well-formed
-- claim equal to 'activeDaemonEpochFingerprint' proceeds, and
-- anything else -- malformed shape or stale value -- is rejected
-- fail-closed with 'epochMalformedMessage' or 'epochStaleMessage'
-- ('checkPresenter' for CLI operands and supervisor commands,
-- 'checkRequestEpoch' for JSON-RPC bodies). Rejection never starts a
-- surface and never echoes the presenting bytes beyond the fixed
-- message.
--
-- Note [Upstream-GHC compatibility probes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'CompatProbe' names the upstream-GHC queries the single binary
-- answers in-process by forwarding: @--info@, @--print-libdir@, and
-- @--show-iface FILE@ ('renderCompatArgv' renders the exact argv to
-- forward, so the output contract matches standard GHC
-- byte-for-byte). 'classifyDaemonExt' owns their shapes: exact
-- arities classify, anything else (a missing @--show-iface@ operand,
-- surplus @--info@ operands) fails closed with a @unified-ghc:@
-- diagnostic before any subprocess starts.

-- | The compiler\/RTS\/CAS epoch the resident daemon was built for.
-- See Note [Daemon epoch binding].
data DaemonEpoch = DaemonEpoch
  { epochCompiler :: !String
  , epochRts :: !String
  , epochCasSchema :: !String
  } deriving (Eq, Show)

-- | Compiler series named by the frozen daemon identity.
-- See Note [Daemon epoch binding].
daemonCompilerVersion :: String
daemonCompilerVersion = "9.14"

-- | RTS ABI named by the frozen daemon identity.
-- See Note [Daemon epoch binding].
daemonRtsVersion :: String
daemonRtsVersion = "1.0"

-- | CAS schema tag accepted by the in-process CAS linker.
-- See Note [Daemon epoch binding].
daemonCasSchema :: String
daemonCasSchema = "cas-schema/1"

-- | The epoch this binary serves.
-- See Note [Daemon epoch binding].
activeDaemonEpoch :: DaemonEpoch
activeDaemonEpoch = DaemonEpoch daemonCompilerVersion daemonRtsVersion daemonCasSchema

-- | Canonical epoch bytes (@compiler:rts:schema@).
-- See Note [Daemon epoch binding].
renderDaemonEpoch :: DaemonEpoch -> String
renderDaemonEpoch epoch =
  epochCompiler epoch ++ ":" ++ epochRts epoch ++ ":" ++ epochCasSchema epoch

-- | Deterministic 64-hex binding token for an epoch: four
-- independent FNV-1a 64-bit lanes over the canonical bytes.
-- See Note [Daemon epoch binding].
daemonEpochFingerprint :: DaemonEpoch -> String
daemonEpochFingerprint epoch =
  concatMap lane "1234"
  where
    binding = renderDaemonEpoch epoch
    lane suffix = renderHex16 (fnv1a64 (binding ++ ":" ++ [suffix]))

-- | The fingerprint resident surfaces bind to.
-- See Note [Daemon epoch binding].
activeDaemonEpochFingerprint :: String
activeDaemonEpochFingerprint = daemonEpochFingerprint activeDaemonEpoch

-- | FNV-1a 64-bit over codepoints (ASCII inputs only, by
-- construction). Offset basis and prime are the specified FNV
-- constants; 'Word64' arithmetic wraps mod 2^64 on every platform.
-- See Note [Daemon epoch binding].
fnv1a64 :: String -> Word64
fnv1a64 = List.foldl' step 14695981039346656037
  where
    step :: Word64 -> Char -> Word64
    step hash char = (hash `xor` fromIntegral (fromEnum char)) * 1099511628211

-- | Sixteen lowercase hex digits, zero-padded, high nibble first.
-- See Note [Daemon epoch binding].
renderHex16 :: Word64 -> String
renderHex16 word = map digit [60, 56 .. 0]
  where
    digit :: Int -> Char
    digit shift = intToDigit (fromIntegral ((word `shiftR` shift) .&. 0xF))

-- | Presenter shape: exactly 64 lowercase-or-uppercase hex digits
-- (comparison itself stays byte-exact; see 'checkPresenter').
-- See Note [Daemon epoch binding].
isWellFormedFingerprint :: String -> Bool
isWellFormedFingerprint presenter =
  length presenter == 64 && all isHexDigit presenter

-- | Why a presenting epoch was rejected.
-- See Note [Daemon epoch binding].
data DaemonEpochError
  = EpochMalformed String
  | EpochStale String String
  deriving (Eq, Show)

-- | Render an epoch rejection as a @unified-ghc:@ diagnostic.
-- See Note [Daemon epoch binding].
renderDaemonEpochError :: DaemonEpochError -> String
renderDaemonEpochError err =
  case err of
    EpochMalformed detail ->
      "unified-ghc: malformed epoch fingerprint (" ++ detail ++ "; wants 64 hex characters)"
    EpochStale expected _got ->
      "unified-ghc: stale epoch; refusing (active epoch " ++ expected ++ ")"

-- | Check one presenting fingerprint against the active epoch:
-- malformed shape fails before any comparison, a well-formed
-- mismatch fails as stale, an exact match proceeds.
-- See Note [Daemon epoch binding].
checkPresenter :: DaemonEpoch -> String -> Either DaemonEpochError ()
checkPresenter epoch presenter
  | not (isWellFormedFingerprint presenter) =
      Left (EpochMalformed ("got " ++ show (take 32 presenter)))
  | presenter /= daemonEpochFingerprint epoch =
      Left (EpochStale (daemonEpochFingerprint epoch) presenter)
  | otherwise = Right ()

-- | Fixed JSON-RPC\/supervisor line for a stale epoch claim.
-- See Note [Daemon epoch binding].
epochStaleMessage :: String
epochStaleMessage = "stale epoch; refusing"

-- | Fixed JSON-RPC\/supervisor line for a malformed epoch claim.
-- See Note [Daemon epoch binding].
epochMalformedMessage :: String
epochMalformedMessage = "malformed epoch; refusing"

-- | JSON-RPC server-error code for epoch rejections (a method-shaped
-- request the server refuses for policy reasons, not a malformed
-- envelope).
-- See Note [Daemon epoch binding].
epochErrorCode :: Int
epochErrorCode = -32000

-- | Upstream-GHC queries served by verbatim forwarding.
-- See Note [Upstream-GHC compatibility probes].
data CompatProbe
  = CompatInfo
  | CompatPrintLibdir
  | CompatShowIface FilePath
  deriving (Eq, Show)

-- | The exact argv to forward for a compatibility probe.
-- See Note [Upstream-GHC compatibility probes].
renderCompatArgv :: CompatProbe -> [String]
renderCompatArgv probe =
  case probe of
    CompatInfo -> ["--info"]
    CompatPrintLibdir -> ["--print-libdir"]
    CompatShowIface file -> ["--show-iface", file]

-- | Resident-dispatch extensions owned by this module: epoch-bound
-- daemon queries plus the upstream-GHC compatibility probes. The
-- frozen @GHC.Driver.Daemon@ shapes keep their meaning untouched;
-- 'classifyDaemonExt' only fires on shapes that classifier refuses.
-- See Note [Daemon epoch binding].
-- See Note [Upstream-GHC compatibility probes].
data DaemonExt
  = ExtHealthEpoch String
  | ExtStopStale String
  | ExtCompat CompatProbe
  deriving (Eq, Show)

-- | Classify Phase-F extension argv. 'Nothing' is not an extension
-- shape (callers fall through to the daemon near-miss refusal or the
-- compile passthrough); 'Just (Left diagnostic)' is an extension
-- shape with bad operands, refused fail-closed before anything runs;
-- 'Just (Right ext)' is a well-shaped extension to serve.
-- See Note [Daemon epoch binding].
-- See Note [Upstream-GHC compatibility probes].
classifyDaemonExt :: [String] -> Maybe (Either String DaemonExt)
classifyDaemonExt args =
  case args of
    ["--health", presenter] -> Just (Right (ExtHealthEpoch presenter))
    "--health" : _extra : _more -> Just (Left healthArityDiagnostic)
    ["--stop-stale", presenter] -> Just (Right (ExtStopStale presenter))
    ["--stop-stale"] -> Just (Left "unified-ghc: --stop-stale wants a presenting epoch fingerprint (64 hex characters)")
    "--stop-stale" : _extra : _more -> Just (Left "unified-ghc: --stop-stale takes exactly one presenting epoch fingerprint")
    ["--info"] -> Just (Right (ExtCompat CompatInfo))
    "--info" : _extra : _more -> Just (Left "unified-ghc: --info takes no operands")
    ["--print-libdir"] -> Just (Right (ExtCompat CompatPrintLibdir))
    "--print-libdir" : _extra : _more -> Just (Left "unified-ghc: --print-libdir takes no operands")
    ["--show-iface", file]
      | not (null file) -> Just (Right (ExtCompat (CompatShowIface file)))
      | otherwise -> Just (Left "unified-ghc: --show-iface wants a non-empty interface file")
    ["--show-iface"] -> Just (Left "unified-ghc: --show-iface wants an interface file")
    "--show-iface" : _first : _second : _more -> Just (Left "unified-ghc: --show-iface takes exactly one interface file")
    _other -> Nothing
  where
    healthArityDiagnostic =
      "unified-ghc: --health takes at most one presenting epoch fingerprint"

-- | Answer one supervisor epoch command, if it is one: @epoch@
-- prints the active fingerprint; @handshake FINGERPRINT@ answers
-- @ok@ on a match and a fixed rejection line otherwise (the loop
-- continues: a mismatched client is auto-rejected, never served).
-- 'Nothing' is any other supervisor line (callers run the existing
-- dispatch unchanged). Rejection lines never echo presenting bytes.
-- See Note [Daemon epoch binding].
handleSupervisorEpoch :: [String] -> Maybe String
handleSupervisorEpoch toks =
  case toks of
    ["epoch"] -> Just activeDaemonEpochFingerprint
    ["handshake", presenter] ->
      case checkPresenter activeDaemonEpoch presenter of
        Right () -> Just "ok"
        Left (EpochMalformed _detail) -> Just ("error: " ++ epochMalformedMessage)
        Left (EpochStale _expected _got) -> Just ("error: " ++ epochStaleMessage)
    "handshake" : _other -> Just "error: malformed epoch handshake (wants handshake FINGERPRINT)"
    _other -> Nothing

-- | Gate one JSON-RPC request body on its @epoch@ string field:
-- 'Right' proceeds (absent field, or a field equal to the active
-- fingerprint); 'Left' carries the fixed rejection message for a
-- malformed or stale field. Envelope shape errors keep their own
-- diagnostics downstream: this gate only fires when a literal
-- @"epoch"@ key with colon syntax is present.
-- See Note [Daemon epoch binding].
checkRequestEpoch :: DaemonEpoch -> String -> Either String ()
checkRequestEpoch epoch body =
  case findEpochKey body of
    Nothing -> Right ()
    Just afterKey ->
      case skipEpochColon afterKey of
        Nothing -> Left epochMalformedMessage
        Just value ->
          case readEpochQuoted value of
            Nothing -> Left epochMalformedMessage
            Just presenter ->
              case checkPresenter epoch presenter of
                Left (EpochMalformed _detail) -> Left epochMalformedMessage
                Left (EpochStale _expected _got) -> Left epochStaleMessage
                Right () -> Right ()

-- Minimal JSON readers for the @epoch@ field, mirroring the
-- byte-as-char scanners in 'GHC.Driver.UnifiedCli' (duplicated
-- rather than imported so this module stays dependency-free and the
-- cycle stays acyclic). A quoted @"epoch"@ key can only appear
-- literally outside string values in valid JSON (inner quotes are
-- escaped), so scanning for the literal key is exact on envelopes
-- and fail-closed on garbage.

-- | Text just past the first literal @"epoch"@ key, if present.
findEpochKey :: String -> Maybe String
findEpochKey hay = go hay
  where
    needle = "\"epoch\""
    go [] = Nothing
    go rest@(_ : cs)
      | needle `isPrefixOf` rest = Just (drop (length needle) rest)
      | otherwise = go cs

-- | Skip whitespace, one colon, and whitespace.
skipEpochColon :: String -> Maybe String
skipEpochColon text =
  case dropWhile isSpace text of
    ':' : rest -> Just (dropWhile isSpace rest)
    _other -> Nothing

-- | Read one quoted string value, honouring backslash escapes.
readEpochQuoted :: String -> Maybe String
readEpochQuoted text =
  case text of
    '"' : cs -> scan cs []
    _other -> Nothing
  where
    scan [] _acc = Nothing
    scan ('\\' : c : cs) acc = scan cs (c : acc)
    scan ('\\' : []) _acc = Nothing
    scan ('"' : _cs) acc = Just (reverse acc)
    scan (c : cs) acc = scan cs (c : acc)

-- Note [Worker epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Resident worker processes join the daemon under the same
-- INV-COMP-008 epoch as their supervisor: a 'WorkerBinding' pairs a
-- worker id with the fingerprint it presents and the worker
-- generation it was started against.  'validateWorkerBinding'
-- requires -- in order -- a well-formed fingerprint shape, the
-- current expected generation, and a byte-exact match with
-- 'daemonEpochFingerprint' of the active epoch; anything else is a
-- 'WorkerEpochError'.  'validateWorkerPool' validates every worker
-- and refuses duplicate worker ids, failing the whole pool closed:
-- a pool with one stale worker is never partially admitted, so no
-- stale bytecode or metadata can be served by a surviving worker.
-- See Note [Daemon epoch binding].

-- | One resident worker's epoch presentation: identity, presenting
-- fingerprint, and startup generation.
-- See Note [Worker epoch binding].
data WorkerBinding = WorkerBinding
  { workerId :: !String
  , workerFingerprint :: !String
  , workerGeneration :: !Int
  } deriving (Eq, Show)

-- | Why a worker presentation was rejected.
-- See Note [Worker epoch binding].
data WorkerEpochError
  = WorkerMalformed String
  | WorkerStale String
  | WorkerDuplicateWorker String
  | WorkerStaleGeneration String Int Int
  deriving (Eq, Show)

-- | Render a worker epoch rejection as a @unified-ghc:@ diagnostic.
-- See Note [Worker epoch binding].
renderWorkerEpochError :: WorkerEpochError -> String
renderWorkerEpochError err =
  case err of
    WorkerMalformed detail ->
      "unified-ghc: malformed worker epoch (" ++ detail ++ ")"
    WorkerStale wid ->
      "unified-ghc: stale worker epoch for worker " ++ wid ++ "; refusing"
    WorkerDuplicateWorker wid ->
      "unified-ghc: duplicate worker " ++ wid ++ "; refusing"
    WorkerStaleGeneration wid expected got ->
      "unified-ghc: stale generation for worker " ++ wid
        ++ " (wants " ++ show expected ++ ", got " ++ show got ++ "); refusing"

-- | Bind a worker presentation, refusing empty or whitespace-bearing
-- ids, malformed fingerprint shapes, and negative generations.
-- See Note [Worker epoch binding].
mkWorkerBinding :: String -> String -> Int -> Either WorkerEpochError WorkerBinding
mkWorkerBinding wid presenter generation
  | not validId =
      Left (WorkerMalformed "worker id is empty or carries whitespace")
  | not (isWellFormedFingerprint presenter) =
      Left (WorkerMalformed "fingerprint is not 64 hex characters")
  | generation < 0 =
      Left (WorkerMalformed "generation is negative")
  | otherwise = Right (WorkerBinding wid presenter generation)
  where
    validId = not (null wid) && all (not . isSpace) wid

-- | Validate one worker against the expected epoch and generation.
-- See Note [Worker epoch binding].
validateWorkerBinding
  :: DaemonEpoch -> Int -> WorkerBinding -> Either WorkerEpochError ()
validateWorkerBinding epoch expectedGen binding
  | not (isWellFormedFingerprint (workerFingerprint binding)) =
      Left (WorkerMalformed "fingerprint is not 64 hex characters")
  | workerGeneration binding /= expectedGen =
      Left
        (WorkerStaleGeneration
          (workerId binding) expectedGen (workerGeneration binding))
  | workerFingerprint binding /= daemonEpochFingerprint epoch =
      Left (WorkerStale (workerId binding))
  | otherwise = Right ()

-- | Validate a whole worker pool fail-closed: every worker must
-- pass 'validateWorkerBinding' and worker ids must be unique.  On
-- success the pool is returned in its given order.
-- See Note [Worker epoch binding].
validateWorkerPool
  :: DaemonEpoch -> Int -> [WorkerBinding] -> Either WorkerEpochError [WorkerBinding]
validateWorkerPool epoch expectedGen bindings = do
  mapM_ (validateWorkerBinding epoch expectedGen) bindings
  checkDuplicateWorkers (sort (map workerId bindings))
  return bindings
  where
    checkDuplicateWorkers :: [String] -> Either WorkerEpochError ()
    checkDuplicateWorkers ids = case ids of
      (a : b : rest)
        | a == b -> Left (WorkerDuplicateWorker a)
        | otherwise -> checkDuplicateWorkers (b : rest)
      _ -> Right ()
