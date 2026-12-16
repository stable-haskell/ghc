-- SPDX-License-Identifier: Apache-2.0
-- | Shared trust-construction pieces for the native driver CLIs: the
-- established @sha256sum@ digest provider and the installed-schema
-- binding (byte-identity plus pinned-hash plus canonical preflight
-- before parse). Used by the JSTG prototype CLI and the source-to-JAR
-- CLI alike, so the two CLIs reconcile on one binding implementation
-- instead of duplicating it or growing a second pipeline.
--
-- Status: SOURCE ONLY, UNRUN (typecheck owed to a Root strict
-- window). No CLI flags live here; each CLI owns its argv.
module DriverBinding
  ( digestCaps
  , supervisorTerminal
  , shaProvider
  , installedSchemaOf
  , bindSchemaFile
  , readToolRecord
  , isAbsolutePath
  ) where

import BoundedInput (BoundedInput (..), readBoundedInput)
import Capture (DrainOutcome (..))
import Data.Char (chr, ord)
import System.FilePath ((</>))
import InstalledResources
  ( DigestProvider
  , DiscoveredResources (..)
  , InstalledLayout (..)
  , schemaSha256
  )
import Jstg.Json (JVal, parseJson)
import ProcAdapter (ProcOutcome (..), SupervisedRequest (..))
import SupervisedCapture
  ( CaptureCaps (..)
  , CapturedOutcome (..)
  , runCaptured
  )

-- | Small fixed caps for the one-line digest runs: a complete sha256sum
-- line is ~100 bytes plus the supervisor terminal line; anything
-- capped, hit-bound, or undrained refuses loudly.
digestCaps :: CaptureCaps
digestCaps =
  CaptureCaps
    { capStdout = 4096
    , drainStdout = 4096
    , capStderr = 4096
    , drainStderr = 4096
    }

-- | Exact supervisor terminal marker observed on a clean tool run
-- (supervisor protocol; same marker the live harness requires on
-- stderr). A digest run counts only when stderr is EXACTLY this line:
-- anything else means the run did not reach the expected terminal.
supervisorTerminal :: String
supervisorTerminal = "supervisor: tool-terminal si_code si_status 1 0\n"

-- | Lowercase hex predicate hoisted out of the per-run digest-token
-- check: constant time per character with no per-call table allocation.
isHexLowerChar :: Char -> Bool
isHexLowerChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Digest provider over the operator-supplied @sha256sum@: run
-- @sha256sum -- path@ through qualified supervised capture and take
-- the first whitespace-delimited token iff it is exactly 64 lowercase
-- hex characters. Acceptance needs the full conjunction: 'ProcOk',
-- BOTH streams fully drained to EOF with no cap, no hit drain bound
-- and no failure, plus the expected terminal on stderr. Anything less
-- is a 'Left' refusal string, which callers carry as an integrity
-- refusal. No hash is computed in Haskell. The @--@ separator keeps a
-- @-@-leading path from being option-interpreted. Tool paths stay
-- operator-trusted prototype inputs; their pinning is the operator's,
-- not proven here.
shaProvider :: FilePath -> FilePath -> Double -> Double -> FilePath -> IO (Either String String)
shaProvider supervisor shaExe timeoutSecs cpuSecs path = do
  outcome <-
    runCaptured
      (SupervisedRequest supervisor shaExe ["--", path] timeoutSecs cpuSecs timeoutSecs)
      digestCaps
  case (coProc outcome, coStdout outcome, coStderr outcome) of
    (ProcOk, Right out, Right err)
      | doEOF out && doEOF err
      && not (doCapped out) && not (doCapped err)
      && not (doHitDrainBound out) && not (doHitDrainBound err)
      && map (chr . fromIntegral) (doKept err) == supervisorTerminal ->
        case words (map (chr . fromIntegral) (doKept out)) of
          (token : _)
            | length token == 64 && all isHexLowerChar token ->
                return (Right token)
          _ -> return (Left ("sha256sum output malformed for " ++ path))
    _ -> return (Left ("sha256sum run incomplete for " ++ path ++ ": " ++ show outcome))

-- | Installed schema file from discovered layout.
installedSchemaOf :: DiscoveredResources -> FilePath
installedSchemaOf disco = validatorSchema layout
  where
    layout :: InstalledLayout
    layout = discoveredLayout disco

-- | Bind a consumed schema file BEFORE parse\/use, in this order:
--
-- 1. read the caller schema file bounded (unreadable refuses);
-- 2. read the discovered installed schema file bounded (unreadable refuses);
-- 3. require byte-identical contents -- an alternate file without
--    matching bytes refuses here, so a weakened schema can never be
--    validated while borrowing the installed digest;
-- 4. recompute the installed file's digest and require it to equal the
--    pinned 'schemaSha256' (live-harness warm-hash leg; computed, never
--    a caller assertion);
-- 5. parse the consumed text with the ORDINARY 'parseJson'. The schema
--    is ordinary formatted JSON, NOT canonical JSTG, so the canonical
--    lexical gate must not apply; bounds are retained by legs 1-4
--    (byte cap, strict UTF-8, byte equality, pinned digest pin the
--    parsed bytes exactly). The protected schema file is never
--    rewritten or canonicalized, and JSTG document validation
--    elsewhere still goes through the canonical gate.
--
-- Failure at any leg is a caller usage failure ('Left'), never a
-- pipeline stage refusal.
bindSchemaFile :: Integer -> FilePath -> DigestProvider -> FilePath -> IO (Either String JVal)
bindSchemaFile maxBytes schemaPath provider installedSchema = do
  consumed <- readBoundedInput maxBytes schemaPath
  case consumed of
    Left failure -> return (Left ("schema unreadable: " ++ show failure))
    Right got -> do
      installed <- readBoundedInput maxBytes installedSchema
      case installed of
        Left failure ->
          return (Left ("installed schema unreadable: " ++ show failure))
        Right want
          | rawBytes got /= rawBytes want ->
              return
                (Left
                  ("schema file does not match the installed validator schema byte-for-byte; refusing alternate schema"))
          | otherwise -> do
              warm <- provider installedSchema
              case warm of
                Right digest | digest == schemaSha256 -> checkText (decodedText got)
                Right _ ->
                  return
                    (Left
                      ("installed schema digest does not match the pinned schema hash; refusing"))
                Left why ->
                  return (Left ("installed schema digest failed: " ++ why))
  where
    checkText :: String -> IO (Either String JVal)
    checkText text =
      case parseJson text of
        Left err -> return (Left ("schema unparsable: " ++ err))
        Right val -> return (Right val)

-- | Read an installed tool record (@<home>\/libexec\/ghc-jvm\/<name>@,
-- written by the native install target): exactly one absolute path
-- line (interior spaces preserved, one trailing newline stripped).
-- Missing, unreadable, oversized, non-UTF8, blank, relative, or
-- multi-line records refuse loudly -- no PATH search, no guessing,
-- no silent fallback.
-- Note [B3 Driver Sub-B3 Binding Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The one input-size-dependent loop left in this module is the
-- tool-record trailing-newline strip inside 'readToolRecord': it now
-- runs as a single strict left-to-right pass (counting the kept
-- prefix while tracking the trailing carriage-return run) instead of
-- the double-'reverse' traversal. Refusals, kept bytes, and the
-- multi-line rejection are byte-identical.
--
-- No flag, no toggle, no benchmark-name rule: every rule is keyed on
-- list shapes and literal spellings only.

-- | Tool-record cap: records hold one absolute path line, never bulk data.
toolRecordCap :: Integer
toolRecordCap = 4096

-- | A tool-record leaf name: one plain file name, never a path. A
-- separator, an absolute spelling, or a dot segment would let the
-- @\<home\>/libexec/ghc-jvm@ prefix be escaped (via @..@ or an
-- absolute right operand of @</>@), so the record read below could
-- be redirected anywhere on disk. Control characters refuse too:
-- they cannot occur in a written record name and would corrupt logs.
-- See Note [Unified driver bundle CLI path] sibling audits (w311).
validRecordName :: FilePath -> Bool
validRecordName name =
  not (null name)
    && name /= "."
    && name /= ".."
    && all (\c -> c /= '/' && c /= '\\' && ord c >= 32 && ord c /= 127) name

readToolRecord :: FilePath -> FilePath -> IO (Either String FilePath)
readToolRecord home name
  | not (validRecordName name) =
      return (Left ("installed tool record name refused: " ++ show name))
  | otherwise = do
      result <- readBoundedInput toolRecordCap record
      case result of
        Left failure ->
          return
            (Left
              ("installed tool record unreadable: " ++ record ++ ": "
                ++ show failure
                ++ "; reinstall with the native install target"))
        Right input -> return (parseToolRecord record (decodedText input))
  where
    record :: FilePath
    record = home </> "libexec/ghc-jvm" </> name
    parseToolRecord :: FilePath -> String -> Either String FilePath
    parseToolRecord path content =
      case lines stripped of
        -- Exactly one absolute path line: a stripped text still
        -- ending in newline means a blank trailing line (a second
        -- newline), which 'lines' would silently hide; "/" alone
        -- and embedded control characters are not tool paths.
        [l] | isAbsolutePath l
              , length l > 1
              , not (endsWithNewline stripped)
              , all (\c -> ord c >= 32 && ord c /= 127) l -> Right l
        _ ->
          Left
            ("installed tool record must hold exactly one absolute path line: "
              ++ path)
      where
        stripped = stripTrailingNewline content
        endsWithNewline [] = False
        endsWithNewline [c] = c == '\n'
        endsWithNewline (_ : cs) = endsWithNewline cs
    -- | Strip one trailing newline plus any carriage returns
    -- immediately before it, in a single strict left-to-right pass
    -- (no 'reverse' copies). A string not ending in newline is
    -- returned unchanged; lone carriage returns elsewhere are kept.
    -- Byte-identical to the old double-'reverse' shape.
    -- See Note [B3 Driver Sub-B3 Binding Perf].
    stripTrailingNewline :: String -> String
    stripTrailingNewline s = take (keptChars s) s
      where
        keptChars = go (0 :: Int) (0 :: Int) False
        go total crRun lastIsNL [] =
          if lastIsNL then total - 1 - crRun else total
        go total crRun _ ('\r' : cs) =
          let total' = total + 1
              crRun' = crRun + 1
          in total' `seq` crRun' `seq` go total' crRun' False cs
        go total crRun _ ('\n' : cs) =
          let total' = total + 1
          in total' `seq` go total' crRun True cs
        go total _ _ (_ : cs) =
          let total' = total + 1
          in total' `seq` go total' 0 False cs

-- | Absolute POSIX path predicate shared by the driver CLIs.
isAbsolutePath :: FilePath -> Bool
isAbsolutePath (c : _) = c == '/'
isAbsolutePath [] = False
