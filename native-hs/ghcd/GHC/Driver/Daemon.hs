-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared resident-daemon argv contract for the unified single binary.
--
-- 'classifyDaemonArgs' is the single source of truth for the accepted
-- @ghcd@\/@ghc@ daemon shapes; both the legacy @ghcd@ entrypoint and
-- the unified @ghc@ dispatch ('UnifiedCli') classify through it, so
-- protocol parity is structural rather than copied.
-- See Note [Unified daemon dispatch].
module GHC.Driver.Daemon
  ( ghcdVersion
  , ghcdHealth
  , daemonUsage
  , mcpProtocolVersion
  , DaemonMode (..)
  , classifyDaemonArgs
  , seedsOf
  , backendNames
  , canonicalBackend
    -- * W275 daemon epoch invalidation (INV-COMP-008)
  , DaemonEpochInputs (..)
  , daemonEpochPayload
  , daemonEpochFingerprint
  , validDaemonEpochInputs
  , validDaemonEpochFingerprint
  , checkDaemonEpoch
  , daemonSocketName
  , sha256Hex
  , isStagePipeFlag
  , irPipeStrictBmstg
  , normaliseIrPipeArgs
    -- * W277 -j parallel scheduling / -ddump-hi vocabulary
  , maxParallelJobs
  , parallelJobsOf
  , isParallelFlag
  , isDumpHiFlag
  , scheduleWaves
    -- * W278 -dynamic-too / -haddock-opts / --show-iface vocabulary
  , isDynamicTooFlag
  , dynamicTooSuffix
  , isHaddockOptsFlag
  , haddockOptOf
  , validHaddockOpt
  , isShowIfaceFlag
  , showIfaceOf
    -- * W279 repeated --target accumulation vocabulary
  , multiTargetBackends
  , accumulateTargetSpellings
    -- * W280 -ddump-stg-final / -ddump-mstg vocabulary
  , isDumpMstgFlag
  , isDumpStgFinalFlag
  , dumpFlagArgRefusal
  , dumpStgFinalPresent
  ) where

import Data.Bits (complement, rotateR, shiftR, xor, (.&.), (.|.))
import Data.Char (isControl, isDigit, ord)
import Data.List (isPrefixOf, nub)
import Data.Word (Word32, Word64, Word8)
import Numeric (showHex)

-- Note [Unified daemon dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The accepted daemon argv shapes are exactly one mode flag (@--lsp@,
-- @--dap@, or @--mcp@, the latter additionally accepting any number
-- of @--seed FILE@ pairs) or exactly one probe flag (@--version@,
-- @--health@, or @--self-check@). Anything else (unknown flags, extra
-- positionals, combined modes like @--lsp --dap@, a bare @--seed@
-- without @--mcp@, or a bare @--daemon@ supervisor token) is refused
-- fail-closed: 'classifyDaemonArgs' answers 'Left' with the usage
-- line and the caller exits nonzero without starting any surface.
-- (The bare @--daemon@ supervisor token stays refused pending the
-- Phase-B supervised resident; both entrypoints refuse it identically,
-- so parity holds by construction. See Note [Unified GHC dispatch]
-- in 'UnifiedCli'.)
--
--
-- Note [Seed operands are file names]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @--mcp --seed --dap@ used to classify as 'DaemonMcp' ["--dap"]: the
-- dangling @--seed@ silently swallowed the next flag as a file name, so
-- a typo started the MCP surface and later failed (or worse, read a
-- file literally named @--dap@). 'seedsOf' now refuses an empty
-- operand and any operand starting with @--@; a file with such a name
-- is still reachable as @./--name@. Both entrypoints share this
-- classifier, so parity holds by construction.
--
-- The identity strings below are defined once here: the @--version@,
-- @--health@ and MCP @initialize@ envelopes render byte-identical
-- bytes whichever binary spells them.
--
--
-- Note [Seed operands are well-formed paths]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A seed operand reaches the filesystem. A NUL byte truncates the path
-- at the C boundary (so @a.ws\0evil@ would silently open @a.ws@), and
-- other C0\/DEL control characters corrupt the one-line usage and
-- diagnostic renderings. Operands longer than 'maxSeedOperand' (the
-- common @PATH_MAX@) cannot name a file and are refused before any
-- surface starts. 'validSeedOperand' therefore rejects control
-- characters and over-long operands in addition to the rules in
-- Note [Seed operands are file names].
--
--
-- Note [Seed lists are bounded and duplicate-free]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Each @--seed FILE@ pair loads a workspace file into the MCP surface.
-- Repeating the same operand would load (and index) the file twice and
-- hide a scripting mistake, and an unbounded pair list lets one argv
-- pin arbitrary startup work. 'seedsOf' therefore refuses a repeated
-- operand (compared byte-for-byte; @./a.ws@ and @a.ws@ stay distinct
-- spellings) and more than 'maxSeedCount' pairs, fail-closed, before
-- any surface starts.

-- | Version line printed by @--version@.
ghcdVersion :: String
ghcdVersion = "ghcd 0.1.0.0 (GHC 9.14, JSTG 3.0, RTS 1.0, JVM 25)"

-- | Health line printed by @--health@: the resident surfaces behind
-- the single binary. Deterministic; no surface is started.
ghcdHealth :: String
ghcdHealth = "ghcd health: ok (lsp dap mcp)"

-- | Usage line printed on fail-closed refusal.
daemonUsage :: String
daemonUsage = "usage: ghcd (--lsp | --dap | --mcp [--seed FILE]... | --version | --health | --self-check)"

-- | MCP protocol version spoken by @--mcp@ @initialize@.
mcpProtocolVersion :: String
mcpProtocolVersion = "2025-06-18"

-- Note [W275 unified target dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The canonical backend vocabulary lives here, once, so every door of
-- the unified @exe:ghc@ agrees: the @--backend@\/@--target@ registry
-- probe, resident-mode trailing qualifiers, the @--target=@ compile
-- door, @--make@, and the @--to-target=@ pipe stage all canonicalise
-- through 'canonicalBackend' before any pipeline runs. Before w275
-- the probe table lived in the entrypoint and the compile doors used
-- the pipeline's narrower spelling table, so spellings the probe
-- accepted (@ncg@, @wasm@, @jvm25@, @llvm-phaseB@, the triples) were
-- refused at compile time -- and @ncg@, first-class in @--info@,
-- could not compile at all. 'backendNames' is the canonical registry
-- order; the entrypoint maps @ncg@ onto the host native target (see
-- Note [W275 unified target dispatch] in GhcdMain).
-- See Note [Unified CLI dispatch].

-- | Canonical backend names in registry order.
backendNames :: [String]
backendNames = ["ncg", "llvm", "jvm", "clr", "wasmgc"]

-- | Canonical backend name for a spelling/alias, 'Nothing' if unknown.
-- See Note [W275 unified target dispatch].
canonicalBackend :: String -> Maybe String
canonicalBackend s = case s of
  "ncg" -> Just "ncg"
  "llvm" -> Just "llvm"
  "llvm-bc" -> Just "llvm"
  "llvm-phaseB" -> Just "llvm"
  "jvm" -> Just "jvm"
  "jvm-jar" -> Just "jvm"
  "jvm25" -> Just "jvm"
  "jvm-unknown-java25" -> Just "jvm"
  "clr" -> Just "clr"
  "cil-dll" -> Just "clr"
  "clr10" -> Just "clr"
  "clr-unknown-clr10" -> Just "clr"
  "wasmgc" -> Just "wasmgc"
  "wasm-gc" -> Just "wasmgc"
  "wasm" -> Just "wasmgc"
  "wasm32-unknown-wasmgc" -> Just "wasmgc"
  _other -> Nothing

-- | Classified daemon invocation. 'DaemonMcp' carries the ordered
-- seed files; every other mode carries no operands.
-- See Note [Unified daemon dispatch].
data DaemonMode
  = DaemonLsp
  | DaemonDap
  | DaemonMcp [FilePath]
  | DaemonVersion
  | DaemonHealth
  | DaemonSelfCheck
  deriving (Eq, Show)

-- | Classify raw argv. 'Right' names the in-process mode to serve;
-- 'Left' carries the usage line for a fail-closed refusal.
-- See Note [Unified daemon dispatch].
classifyDaemonArgs :: [String] -> Either String DaemonMode
classifyDaemonArgs ["--lsp"] = Right DaemonLsp
classifyDaemonArgs ["--dap"] = Right DaemonDap
classifyDaemonArgs ("--mcp" : rest) = case seedsOf rest of
  Just seeds -> Right (DaemonMcp seeds)
  Nothing -> Left daemonUsage
classifyDaemonArgs ["--version"] = Right DaemonVersion
classifyDaemonArgs ["--health"] = Right DaemonHealth
classifyDaemonArgs ["--self-check"] = Right DaemonSelfCheck
classifyDaemonArgs _other = Left daemonUsage

-- | Parse @[--seed FILE]...@; 'Nothing' on any other shape (a dangling
-- @--seed@, an unknown flag, or a stray positional).
-- See Note [Unified daemon dispatch].
-- Repeated operands and over-long lists are refused.
-- See Note [Seed lists are bounded and duplicate-free].
seedsOf :: [String] -> Maybe [FilePath]
seedsOf args = do
  seeds <- pairs args
  if length seeds <= maxSeedCount && length (nub seeds) == length seeds
    then Just seeds
    else Nothing
  where
    pairs [] = Just []
    pairs ("--seed" : f : xs)
      | validSeedOperand f = (f :) <$> pairs xs
    pairs _noPair = Nothing

-- | A seed operand must name a well-formed file path.
-- See Note [Seed operands are file names] and
-- Note [Seed operands are well-formed paths].
validSeedOperand :: FilePath -> Bool
validSeedOperand f =
  not (null f)
    && not (isPrefixOf "--" f)
    && not (any isControl f)
    && length f <= maxSeedOperand

-- | Longest accepted seed operand, in characters.
-- See Note [Seed operands are well-formed paths].
maxSeedOperand :: Int
maxSeedOperand = 4096

-- | Most @--seed@ pairs accepted on one command line.
-- See Note [Seed lists are bounded and duplicate-free].
maxSeedCount :: Int
maxSeedCount = 256

-- Note [W275 daemon epoch binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: a resident @exe:ghc@ (--daemon\/--lsp\/--dap\/--mcp)
-- must never serve a warm cache or accept a socket handshake minted
-- under a different compiler, RTS ABI, optimisation tier, or target
-- triple. 'daemonEpochFingerprint' is the SHA-256 (lowercase hex, 64
-- chars) of the length-prefixed canonical 'daemonEpochPayload' over
-- exactly those four inputs, so field-boundary aliasing (@ab@c@ vs
-- @a@bc@) cannot collide. 'checkDaemonEpoch' fails closed on any
-- mismatch or malformed (non-64-lower-hex) presentation, and
-- 'daemonSocketName' derives the per-epoch socket suffix from the
-- fingerprint so a stale daemon's socket is never reused. Pure
-- Haskell SHA-256 here keeps this leaf module dependency-free (base
-- only) for every entrypoint that classifies through it.
-- See Note [W275 daemon epoch binding] at 'checkDaemonEpoch'.

-- | The four inputs binding a daemon epoch. See Note [W275 daemon
-- epoch binding].
data DaemonEpochInputs = DaemonEpochInputs
  { deiCompiler :: !String
  , deiRtsAbi :: !String
  , deiOptTier :: !String
  , deiTargetTriple :: !String
  } deriving (Eq, Show)

-- | Canonical length-prefixed payload. See Note [W275 daemon epoch
-- binding].
daemonEpochPayload :: DaemonEpochInputs -> String
daemonEpochPayload i =
  "ghcd-epoch/v1\n" ++ concatMap field
    [deiCompiler i, deiRtsAbi i, deiOptTier i, deiTargetTriple i]
  where
    field f = show (length f) ++ ":" ++ f ++ "\n"

-- | SHA-256 fingerprint (64 lowercase hex chars) of the epoch inputs.
-- See Note [W275 daemon epoch binding].
daemonEpochFingerprint :: DaemonEpochInputs -> String
daemonEpochFingerprint = sha256Hex . daemonEpochPayload

-- Note [W306 epoch inputs must name a toolchain]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- INV-COMP-008: 'daemonEpochFingerprint' is total, so empty fields
-- mint one well-formed constant fingerprint shared by every
-- weakly-identified daemon (a missing compiler or RTS digest must
-- never key a warm cache). 'validDaemonEpochInputs' requires every
-- field nonempty, bounded, and free of C0/DEL/C1 controls, and
-- 'checkDaemonEpoch' refuses malformed inputs fail-closed even when
-- the presented fingerprint matches their hash. The fingerprint
-- itself stays a pure hash of the payload (oracle-stable).
-- See Note [W306 epoch inputs must name a toolchain].

-- | Epoch inputs name a toolchain iff every field is nonempty,
-- bounded, and control-free. See Note
-- [W306 epoch inputs must name a toolchain].
validDaemonEpochInputs :: DaemonEpochInputs -> Bool
validDaemonEpochInputs i =
  all ok [deiCompiler i, deiRtsAbi i, deiOptTier i, deiTargetTriple i]
  where
    ok f = not (null f) && length f <= 4096
      && all (\c -> let n = ord c in 32 <= n && (n < 127 || 159 < n)) f

-- | A well-formed fingerprint is exactly 64 lowercase hex chars.
validDaemonEpochFingerprint :: String -> Bool
validDaemonEpochFingerprint fp =
  length fp == 64 && all (\c -> ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')) fp

-- | Fail-closed handshake check: 'Right' only when the presented
-- fingerprint is well-formed and equals the expected epoch's.
-- See Note [W275 daemon epoch binding].
checkDaemonEpoch :: DaemonEpochInputs -> String -> Either String ()
checkDaemonEpoch inputs presented
  | not (validDaemonEpochInputs inputs) =
      Left "daemon epoch refused: malformed inputs"
  | not (validDaemonEpochFingerprint presented) =
      Left "daemon epoch refused: malformed fingerprint"
  | presented == daemonEpochFingerprint inputs = Right ()
  | otherwise = Left ("daemon epoch mismatch: presented " ++ presented
      ++ " expected " ++ daemonEpochFingerprint inputs)

-- | Per-epoch socket name: @base@ plus the first 16 fingerprint hex
-- chars; 'Nothing' for a malformed fingerprint or an empty,
-- over-long, or control-bearing base (a corrupt base must never
-- name a socket). See Note [W275 daemon epoch binding] and Note
-- [W306 epoch inputs must name a toolchain].
daemonSocketName :: String -> String -> Maybe String
daemonSocketName base fp
  | validDaemonEpochFingerprint fp && validSocketBase base =
      Just (base ++ "-" ++ take 16 fp)
  | otherwise = Nothing
  where
    validSocketBase b = not (null b) && length b <= 4096
      && all (\c -> let n = ord c in 32 <= n && (n < 127 || 159 < n)) b

-- | Total pure-Haskell SHA-256 of a 'String' (UTF-8 encoded), rendered
-- as 64 lowercase hex chars. See Note [W275 daemon epoch binding].
sha256Hex :: String -> String
sha256Hex = concatMap hex32 . sha256Digest . utf8BytesOf

hex32 :: Word32 -> String
hex32 w = replicate (8 - length s) '0' ++ s
  where s = showHex w ""

utf8BytesOf :: String -> [Word8]
utf8BytesOf = concatMap encodeOrd . map ord
  where
    encodeOrd o
      | o < 0 = [0xEF, 0xBF, 0xBD]
      | o <= 0x7F = [fromIntegral o]
      | o <= 0x7FF = [hi 0xC0 6, cont 0]
      | o <= 0xFFFF = [hi 0xE0 12, cont 6, cont 0]
      | otherwise = [hi 0xF0 18, cont 12, cont 6, cont 0]
      where
        hi b sh = fromIntegral (b .|. ((o `shiftR` sh) .&. 0xFF))
        cont sh = fromIntegral (0x80 .|. ((o `shiftR` sh) .&. 0x3F))

sha256Digest :: [Word8] -> [Word32]
sha256Digest bytes = foldl step initState (chunksOf 64 padded)
  where
    bitLen = fromIntegral (length bytes) * 8 :: Word64
    goLen = [fromIntegral ((bitLen `shiftR` sh) .&. 0xFF) | sh <- [56, 48 .. 0 :: Int]]
    padded = bytes ++ [0x80] ++ replicate zeroes 0 ++ goLen
    zeroes = (55 - length bytes) `mod` 64

initState :: [Word32]
initState =
  [ 0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a
  , 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19 ]

roundConsts :: [Word32]
roundConsts =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5
  , 0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174
  , 0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da
  , 0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967
  , 0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85
  , 0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070
  , 0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3
  , 0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2 ]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = case splitAt n xs of (c, rest) -> c : chunksOf n rest

be32 :: [Word8] -> Word32
be32 = foldl (\acc b -> acc * 256 + fromIntegral b) 0

step :: [Word32] -> [Word8] -> [Word32]
step [] _chunk = initState
step (h0 : h1 : h2 : h3 : h4 : h5 : h6 : h7 : _rest) chunk = finals
  where
    w16 = [be32 (take 4 (drop (4 * i) chunk)) | i <- [0 .. 15]]
    w = w16 ++ [f i | i <- [16 .. 63]]
    f i = s1 (at w (i - 2)) + at w (i - 7) + s0 (at w (i - 15)) + at w (i - 16)
    s0 x = rot x 7 `xor` rot x 18 `xor` (x `shiftR` 3)
    s1 x = rot x 17 `xor` rot x 19 `xor` (x `shiftR` 10)
    rot x n = rotateR x n
    (a, b, c, d, e, f', g, h) = foldl rnd (h0, h1, h2, h3, h4, h5, h6, h7)
      (zip3 [0 .. 63 :: Int] roundConsts w)
    rnd (a', b', c', d', e', f'', g', h') (_i, k, wi) =
      let t1 = h' + big1 e' + ch e' f'' g' + k + wi
          t2 = big0 a' + maj a' b' c'
      in (t1 + t2, a', b', c', d' + t1, e', f'', g')
    big0 x = rot x 2 `xor` rot x 13 `xor` rot x 22
    big1 x = rot x 6 `xor` rot x 11 `xor` rot x 25
    ch x y z = (x .&. y) `xor` (complement x .&. z)
    maj x y z = (x .&. y) `xor` (x .&. z) `xor` (y .&. z)
    finals = zipWith (+) [h0, h1, h2, h3, h4, h5, h6, h7] [a, b, c, d, e, f', g, h]
step hs _chunk = hs

at :: [Word32] -> Int -> Word32
at xs n = case drop n xs of (x : _) -> x; [] -> 0

-- Note [W275 resumable IR pipe spellings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @exe:ghc@ stage pipes compose as @ghc | ghc | ghc@ over serialised
-- IR: @--emit-mstg@ \/ @--emit-bmstg@ are the emit-to-stdout spellings
-- of @--dump-mstg -@ \/ @--dump-bmstg -@, and @--from-bmstg@ is the
-- strict-binary spelling of @--from-mstg@ (stdin @-@\/@=@ forms):
-- 'normaliseIrPipeArgs' rewrites the new spellings onto the shared
-- 'UnifiedMstgPhasePipe.parseStagePipeArgs' door so there is exactly
-- one parser, while 'irPipeStrictBmstg' records that a
-- @--from-bmstg@ token was present so the caller refuses any stdin
-- (or @=@ file) stream without @BMSTG@ magic instead of the
-- auto-detecting text thaw. @-ddump-mstg@ \/ @-ddump-bmstg@ keep
-- their existing dump-to-stdout meaning in that parser. Rewriting
-- stops at @--@: operands after it are file names, never flags.
-- See Note [Unified multi-target / pipe dispatch] in 'GhcdMain'.

-- | Whether a token is a stage-pipe flag (bare or @=@ form).
--
-- See Note [W275 resumable IR pipe spellings].
isStagePipeFlag :: String -> Bool
isStagePipeFlag x =
  x `elem` [ "--from-mstg", "--from-bmstg"
           , "--dump-bmstg", "--dump-mstg"
           , "--emit-mstg", "--emit-bmstg"
           , "-ddump-bmstg", "-ddump-mstg"
           , "-ddump-stg-final", "--ddump-stg-final"
           , "--dump-bmstg-stdout", "--dump-mstg-stdout"
           , "--to-target" ]
    || any (`isPrefixOf` x)
         [ "--from-mstg=", "--from-bmstg="
         , "--dump-bmstg=", "--dump-mstg="
         , "--emit-mstg=", "--emit-bmstg="
         , "--to-target=" ]

-- | Whether argv carries a @--from-bmstg@ token (before @--@).
--
-- See Note [W275 resumable IR pipe spellings].
irPipeStrictBmstg :: [String] -> Bool
irPipeStrictBmstg [] = False
irPipeStrictBmstg ("--" : _rest) = False
irPipeStrictBmstg (a : rest)
  | a == "--from-bmstg" || "--from-bmstg=" `isPrefixOf` a =
      True
  | otherwise = irPipeStrictBmstg rest

-- | Rewrite @--emit-*@ \/ @--from-bmstg@ onto the shared stage
-- parser spellings; total, rewriting stops at @--@.
--
-- See Note [W275 resumable IR pipe spellings].
normaliseIrPipeArgs :: [String] -> [String]
normaliseIrPipeArgs [] = []
normaliseIrPipeArgs ("--" : rest) = "--" : rest
normaliseIrPipeArgs (a : rest) = aliasOf a : normaliseIrPipeArgs rest
  where
    aliasOf x
      | x == "--emit-bmstg" = "--dump-bmstg"
      | x == "--emit-mstg" = "--dump-mstg"
      | x == "--from-bmstg" = "--from-mstg"
      | "--emit-bmstg=" `isPrefixOf` x =
          "--dump-bmstg=" ++ drop (length "--emit-bmstg=") x
      | "--emit-mstg=" `isPrefixOf` x =
          "--dump-mstg=" ++ drop (length "--emit-mstg=") x
      | "--from-bmstg=" `isPrefixOf` x =
          "--from-mstg=" ++ drop (length "--from-bmstg=") x
      | otherwise = x

-- Note [W277 -j parallel scheduling / -ddump-hi]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC parity for the two compile-door flags the unified @exe:ghc@
-- refused before w277 (@-j2@ and @-ddump-hi@ both fell to "unknown
-- flag"): @-j[N]@ caps concurrent module work, bare @-j@ asks for the
-- capability count (callers resolve the @0@ sentinel; this leaf
-- module stays pure and base-only), and @-ddump-hi@ asks for the
-- per-module @GHCD-HI 1@ interfaces on stderr during a compile (the
-- stdout channel carries artifact bytes on the @--target@ door, so
-- dumps never corrupt it). 'scheduleWaves' is the one scheduler both
-- doors share: levelled topological waves of width at most the job
-- count, input order preserved inside a wave, refusing duplicate
-- names, unknown dependencies, and cycles fail-closed. Scheduling
-- changes only when reads run concurrently, never lowering or
-- emission order, so artifacts are byte-identical for every @N@.
-- See Note [W273 -hidir/-odir/--show-iface/--abi-hash] in 'GhcdMain'.

-- | Most concurrent jobs a @-j<N>@ spelling may request.
maxParallelJobs :: Int
maxParallelJobs = 64

-- | Job count of a @-j@ token: 'Nothing' when not a @-j@ token,
-- @Right 0@ for bare @-j@ (auto sentinel), otherwise a refusal for
-- a malformed or out-of-range count. Accepted: @-j@, @-j\<digits\>@,
-- @-j=\<digits\>@. See Note [W277 -j parallel scheduling / -ddump-hi].
parallelJobsOf :: String -> Maybe (Either String Int)
parallelJobsOf "-j" = Just (Right 0)
parallelJobsOf a
  | Just ds <- stripJobsPrefix a =
      if not (null ds) && all isDigit ds
        then let n = foldl (\acc c -> acc * 10 + (ord c - ord '0')) 0 ds
             in if n >= 1 && n <= maxParallelJobs
                  then Just (Right n)
                  else Just (Left ("-j: job count out of range (want 1.."
                    ++ show maxParallelJobs ++ "): " ++ a))
        else Just (Left ("-j: malformed job count: " ++ a))
  | otherwise = Nothing
  where
    stripJobsPrefix x = case stripPrefix "-j=" x of
      Just rest -> Just rest
      Nothing
        | "-j" `isPrefixOf` x && length x > 2 -> Just (drop 2 x)
        | otherwise -> Nothing
    stripPrefix pfx s
      | pfx `isPrefixOf` s = Just (drop (length pfx) s)
      | otherwise = Nothing

-- | Whether a token is @-j@-shaped (well-formed or malformed).
-- See Note [W277 -j parallel scheduling / -ddump-hi].
isParallelFlag :: String -> Bool
isParallelFlag a = case parallelJobsOf a of
  Just _any -> True
  Nothing -> False

-- | Whether a token is the @-ddump-hi@ dump flag (|-ddump-hi| or
-- the @--@ spelling this CLI accepts for other single-dash flags).
-- See Note [W277 -j parallel scheduling / -ddump-hi].
isDumpHiFlag :: String -> Bool
isDumpHiFlag a = a == "-ddump-hi" || a == "--ddump-hi"

-- | Dependency waves for @[(module, localDependencies)]@ in input
-- (topological) order: each wave holds at most @jobs@ modules whose
-- dependencies all landed in earlier waves, input order preserved.
-- Jobs below 1 schedule sequentially. Duplicate names, unknown
-- dependencies, and cycles refuse. Total: every wave is nonempty
-- or the call refuses. See Note [W277 -j parallel scheduling / -ddump-hi].
scheduleWaves :: Int -> [(String, [String])] -> Either String [[String]]
scheduleWaves jobs mods
  | Just dup <- firstDup (map fst mods) =
      Left ("-j: duplicate module in schedule: " ++ dup)
  | Just (m, d) <- firstUnknown = Left ("-j: module " ++ m
      ++ " depends on unknown module " ++ d)
  | otherwise = go [] mods
  where
    width = max 1 jobs
    names = map fst mods
    firstDup = goDup []
      where
        goDup _seen [] = Nothing
        goDup seen (n : ns)
          | n `elem` seen = Just n
          | otherwise = goDup (n : seen) ns
    firstUnknown = case [(m, d) | (m, ds) <- mods, d <- ds, d `notElem` names] of
      (hit : _hits) -> Just hit
      [] -> Nothing
    go _done [] = Right []
    go done remaining =
      let ready = [n | (n, ds) <- remaining, all (`elem` done) ds]
      in if null ready
           then Left ("-j: import cycle among: "
             ++ intercalateComma277 (map fst remaining))
           else let wave = take width ready
                in (wave :) <$> go (done ++ wave)
                     [(n, ds) | (n, ds) <- remaining, n `notElem` wave]
    intercalateComma277 [] = ""
    intercalateComma277 [x] = x
    intercalateComma277 (x : xs) = x ++ "," ++ intercalateComma277 xs

-- Note [W278 -dynamic-too / -haddock-opts / --show-iface parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining GHC flag vocabulary the unified @exe:ghc@ refused
-- before w278: the boolean @-dynamic-too@ (also produce the dynamic
-- companion artifact, named by appending 'dynamicTooSuffix' to the
-- primary artifact path; @=@ forms refuse in the caller, matching
-- pinned @ghc@), the repeatable @-haddock-opts OPT@ (pair and @=@
-- forms; operands are typically haddock flags such as
-- @--show-interface@, so only non-empty and control-free operands
-- are well-formed), and @--show-iface@ queries (pair and @=@ forms;
-- exactly one file, classified here so both entrypoints share the
-- spelling table). See Note [W277 -j parallel scheduling / -ddump-hi]
-- and Note [W278 -dynamic-too/-haddock-opts] in 'GhcdMain'.

-- | Whether a token is the @-dynamic-too@ flag (bare forms only).
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
isDynamicTooFlag :: String -> Bool
isDynamicTooFlag a = a == "-dynamic-too" || a == "--dynamic-too"

-- | Suffix appended to a primary artifact path for its dynamic
-- companion under @-dynamic-too@.
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
dynamicTooSuffix :: String
dynamicTooSuffix = ".dyn"

-- | The @=@ operand of a @-haddock-opts=OPT@ token, if any.
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
haddockOptOf :: String -> Maybe String
haddockOptOf a = case dropPfx "-haddock-opts=" a of
  Just v -> Just v
  Nothing -> dropPfx "--haddock-opts=" a

-- | Whether a token is @-haddock-opts@-shaped (pair flag or @=@ form).
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
isHaddockOptsFlag :: String -> Bool
isHaddockOptsFlag a = a == "-haddock-opts" || a == "--haddock-opts"
  || case haddockOptOf a of
       Just _v -> True
       Nothing -> False

-- | A @-haddock-opts@ operand: nonempty and control-free.
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
validHaddockOpt :: String -> Bool
validHaddockOpt v = not (null v) && not (any isControl v)

-- | The @=@ operand of a @--show-iface=FILE@ token, if any.
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
showIfaceOf :: String -> Maybe String
showIfaceOf a = dropPfx "--show-iface=" a

-- | Whether a token is @--show-iface@-shaped (pair flag or @=@ form).
--
-- See Note [W278 -dynamic-too / -haddock-opts / --show-iface parity].
isShowIfaceFlag :: String -> Bool
isShowIfaceFlag a = a == "--show-iface"
  || case showIfaceOf a of
       Just _fp -> True
       Nothing -> False

-- Note [W280 -ddump-stg-final / -ddump-mstg compile-door parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The remaining dump vocabulary the compile doors refused before
-- w280: the boolean @-ddump-mstg@ and @-ddump-stg-final@ (also the
-- @--@ spellings this CLI accepts). @-ddump-mstg@ is this driver's
-- own dump: on the @--target=@, @--make@ and @-c@ doors each
-- lowered module's canonical text @.mstg@ (@freezeText@ in the
-- caller) goes to stderr -- never stdout, which carries artifact
-- bytes -- exactly like @-ddump-hi@. @-ddump-stg-final@ is the
-- pinned frontend's flag, not ours: the compile doors forward its
-- canonical spelling (once, however often repeated) in the
-- frontend flags, so upstream @doCodeGen@ emits the real Final STG
-- dump to stderr (or the dump file under @-ddump-to-file@) once
-- per module, honouring sibling ppr flags such as
-- @-dsuppress-uniques@. It is never rewritten onto @-ddump-mstg@:
-- 'normaliseIrPipeArgs' does not alias it, and on the stage door
-- 'GhcdMain' pulls the token (deduped, with its sibling frontend
-- flags) out of the pipe argv before the shared stage parser
-- runs, so a @--dump-bmstg -@ stage keeps stdout binary-clean
-- while the Final STG dump rides stderr. As first tokens
-- @-ddump-mstg@ keeps its stage-pipe dump-to-stdout meaning.
-- @=@ forms take no argument and refuse through
-- 'dumpFlagArgRefusal', matching pinned @ghc@. See Note
-- [W280 -ddump-stg-final / -ddump-mstg parity] in 'GhcdMain'.

-- | Whether a token is the @-ddump-mstg@ flag (bare forms only).
--
-- See Note [W280 -ddump-stg-final / -ddump-mstg compile-door parity].
isDumpMstgFlag :: String -> Bool
isDumpMstgFlag a = a == "-ddump-mstg" || a == "--ddump-mstg"

-- | Whether a token is the @-ddump-stg-final@ flag (bare forms only).
--
-- See Note [W280 -ddump-stg-final / -ddump-mstg compile-door parity].
isDumpStgFinalFlag :: String -> Bool
isDumpStgFinalFlag a = a == "-ddump-stg-final" || a == "--ddump-stg-final"

-- | Refusal text for a @-ddump-mstg=ARG@\/@-ddump-stg-final=ARG@
-- token (both boolean flags take no argument), 'Nothing' otherwise.
--
-- See Note [W280 -ddump-stg-final / -ddump-mstg compile-door parity].
dumpFlagArgRefusal :: String -> Maybe String
dumpFlagArgRefusal a
  | "--ddump-stg-final=" `isPrefixOf` a =
      Just ("-ddump-stg-final takes no argument: " ++ a)
  | "-ddump-stg-final=" `isPrefixOf` a =
      Just ("-ddump-stg-final takes no argument: " ++ a)
  | "--ddump-mstg=" `isPrefixOf` a =
      Just ("-ddump-mstg takes no argument: " ++ a)
  | "-ddump-mstg=" `isPrefixOf` a =
      Just ("-ddump-mstg takes no argument: " ++ a)
  | otherwise = Nothing

-- | Whether argv carries a bare @-ddump-stg-final@ token (before
-- @--@, after which tokens are file names).
--
-- See Note [W280 -ddump-stg-final / -ddump-mstg compile-door parity].
dumpStgFinalPresent :: [String] -> Bool
dumpStgFinalPresent [] = False
dumpStgFinalPresent ("--" : _rest) = False
dumpStgFinalPresent (a : rest) =
  isDumpStgFinalFlag a || dumpStgFinalPresent rest

dropPfx :: String -> String -> Maybe String
dropPfx pfx s
  | pfx `isPrefixOf` s = Just (drop (length pfx) s)
  | otherwise = Nothing

-- Note [W279 repeated --target accumulation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The @--make@ door used to keep a single @mkTarget :: Maybe String@,
-- so a second @--target=B@ silently overwrote the first and one
-- invocation could not build a library+binary chain for several
-- targets at once. 'accumulateTargetSpellings' is the shared
-- vocabulary both compile doors' callers resolve through: spellings
-- canonicalise via 'canonicalBackend' (@jvm25@ collapses onto @jvm@),
-- duplicates collapse preserving first-seen order, empty spellings
-- refuse, and @all@ (the pipeline's whole target set, not a backend)
-- is only meaningful alone -- mixing it with any other spelling
-- refuses fail-closed. Spellings the daemon does not know (concrete
-- triples such as @arm64-macho@, or a bogus name) pass through
-- verbatim so the pipeline's refusal names the spelling as written.
-- See Note [W279 repeated --target accumulation] in 'GhcdMain' and
-- Note [W275 unified target dispatch].

-- | The four backends of the stage2 multi-target --make chain, in
-- emission order. See Note [W279 repeated --target accumulation].
multiTargetBackends :: [String]
multiTargetBackends = ["jvm", "llvm", "clr", "wasmgc"]

-- | Accumulate repeated @--target@\/@--backend@ spellings into the
-- deduplicated canonical list (verbatim for unknown spellings).
-- 'Left' on an empty list, an empty spelling, or @all@ combined
-- with any other spelling. See Note [W279 repeated --target
-- accumulation].
accumulateTargetSpellings :: [String] -> Either String [String]
accumulateTargetSpellings [] =
  Left "make: no --target selected (want jvm|llvm|clr|wasmgc|all)"
accumulateTargetSpellings spellings
  | any null spellings =
      Left "make: empty --target spelling refused"
  | "all" `elem` spellings && length spellings > 1 =
      Left "make: --target=all cannot be combined with other --target spellings"
  | otherwise = Right (dedup279 [] spellings)
  where
    canon279 s = case canonicalBackend s of
      Just c -> c
      Nothing -> s
    dedup279 _seen [] = []
    dedup279 seen (s : rest)
      | canon279 s `elem` seen = dedup279 seen rest
      | otherwise = canon279 s : dedup279 (canon279 s : seen) rest
