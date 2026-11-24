-- SPDX-License-Identifier: Apache-2.0
-- | Command-line parser for the unified STG/MSTG driver.
--
-- Covers the stop flags (@-E@/@-c@/@-C@/@-S@), @-prof@, the MSTG/JSTG dump
-- and output flags (@-ddump-mstg-core@, @-ddump-mstg@, @--mstg-out@,
-- @--jstg-out@), input-language selection (@-x@), @--ghc-settings@,
-- @--info@, @--print-libdir@, the daemon mode flags, and the
-- default-closed host-VM FFI capabilities
-- (@-fallow-java-ffi@/@-fno-allow-java-ffi@,
-- @-fallow-clr-ffi@/@-fno-allow-clr-ffi@,
-- @-fallow-js-ffi@/@-fno-allow-js-ffi@). Parsing is pure:
-- 'parseCliFlags' never touches the environment or the filesystem.
module UnifiedCliFlags
  ( StopPhase (..)
  , InputLanguage (..)
  , DaemonMode (..)
  , CliFlags (..)
  , defaultCliFlags
  , parseCliFlags
  ) where

import CliHelpAndCompletions (DriverKind (..), suggestUnknownFlag)

-- | Where a one-shot pipeline stops ('-E'/'-c'/'-C'/'-S').
data StopPhase
  = StopPreprocess
  | StopCompile
  | StopC
  | StopAsm
  deriving (Eq, Show)

-- | Language forced by @-x@ for following positional inputs.
data InputLanguage
  = LangHs
  | LangLhs
  | LangC
  | LangJstg
  | LangMstg
  | LangBmstg
  | LangClass
  | LangJar
  | LangJava
  deriving (Eq, Show)

-- | Daemon driver modes. 'DaemonClient' auto-spawns the server when the
-- socket is cold; 'DaemonNoDaemon' forces a single process.
data DaemonMode
  = DaemonNone
  | DaemonClient
  | DaemonServe
  | DaemonStatus
  | DaemonStop
  | DaemonNoDaemon
  deriving (Eq, Show)

-- | Parsed driver flags. The three host-VM FFI capabilities are
-- default-closed ('False'); each @-fno-allow-*-ffi@ spelling re-closes
-- its capability so a later flag always wins (last-wins, mirroring
-- 'HostVmFfiMain.parseArgs').
data CliFlags = CliFlags
  { flagStop :: Maybe StopPhase
  , flagProf :: Bool
  , flagDumpMstgCore :: Bool
  , flagDumpMstg :: Bool
  , flagMstgOut :: Maybe String
  , flagJstgOut :: Maybe String
  , flagInputLanguage :: Maybe InputLanguage
  , flagGhcSettings :: Maybe FilePath
  , flagInfo :: Bool
  , flagPrintLibdir :: Bool
  , flagDaemon :: DaemonMode
  , flagDaemonSocket :: Maybe FilePath
  , flagOutput :: Maybe FilePath
  , flagInputs :: [FilePath]
  , flagAllowJavaFfi :: Bool
  , flagAllowClrFfi :: Bool
  , flagAllowJsFfi :: Bool
  , flagOptMstg :: Maybe [String]
  , flagLint :: Bool
  }
  deriving (Eq, Show)

-- | Flags as if no argument had been given.
defaultCliFlags :: CliFlags
defaultCliFlags =
  CliFlags
    { flagStop = Nothing
    , flagProf = False
    , flagDumpMstgCore = False
    , flagDumpMstg = False
    , flagMstgOut = Nothing
    , flagJstgOut = Nothing
    , flagInputLanguage = Nothing
    , flagGhcSettings = Nothing
    , flagInfo = False
    , flagPrintLibdir = False
    , flagDaemon = DaemonNone
    , flagDaemonSocket = Nothing
    , flagOutput = Nothing
    , flagInputs = []
    , flagAllowJavaFfi = False
    , flagAllowClrFfi = False
    , flagAllowJsFfi = False
    , flagOptMstg = Nothing
    , flagLint = True
    }

-- | Parse driver arguments. 'Left' carries a human-readable diagnostic;
-- callers exit non-zero on it.
parseCliFlags :: [String] -> Either String CliFlags
parseCliFlags = go defaultCliFlags
  where
    go acc [] = Right acc
    go acc ("-E" : rest) = go acc {flagStop = Just StopPreprocess} rest
    go acc ("-c" : rest) = go acc {flagStop = Just StopCompile} rest
    go acc ("-C" : rest) = go acc {flagStop = Just StopC} rest
    go acc ("-S" : rest) = go acc {flagStop = Just StopAsm} rest
    go acc ("-prof" : rest) = go acc {flagProf = True} rest
    go acc ("-ddump-mstg-core" : rest) = go acc {flagDumpMstgCore = True} rest
    go acc ("-ddump-mstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("-ddump-jstg" : rest) = go acc {flagDumpMstg = True} rest
    go acc ("-dmstg-lint" : rest) = go acc {flagLint = True} rest
    go acc ("-fno-mstg-lint" : rest) = go acc {flagLint = False} rest
    go acc ("--opt-mstg" : val : rest)
      | "-" `isPrefixOf` val || val == "-" = go acc {flagOptMstg = Nothing} (val : rest)
      | otherwise = go acc {flagOptMstg = Just (splitOptPasses val)} rest
    go acc ("--opt-mstg" : rest) = go acc {flagOptMstg = Nothing} rest
    go acc ("--mstg-out" : dir : rest) = go acc {flagMstgOut = Just dir} rest
    go acc ("--jstg-out" : dir : rest) = go acc {flagJstgOut = Just dir} rest
    go acc ("--ghc-settings" : fp : rest) = go acc {flagGhcSettings = Just fp} rest
    go acc ("--socket" : fp : rest) = go acc {flagDaemonSocket = Just fp} rest
    go acc ("-o" : fp : rest) = go acc {flagOutput = Just fp} rest
    go acc ("-x" : lang : rest) =
      case parseInputLanguage lang of
        Just l -> go acc {flagInputLanguage = Just l} rest
        Nothing -> Left ("unknown input language for -x: " ++ lang)
    go acc ("--info" : rest) = go acc {flagInfo = True} rest
    go acc ("--print-libdir" : rest) = go acc {flagPrintLibdir = True} rest
    go acc ("--daemon" : rest) = go acc {flagDaemon = DaemonClient} rest
    go acc ("-fdaemon" : rest) = go acc {flagDaemon = DaemonClient} rest
    go acc ("--daemon-serve" : rest) = go acc {flagDaemon = DaemonServe} rest
    go acc ("--daemon-status" : rest) = go acc {flagDaemon = DaemonStatus} rest
    go acc ("--daemon-stop" : rest) = go acc {flagDaemon = DaemonStop} rest
    go acc ("--stop-daemon" : rest) = go acc {flagDaemon = DaemonStop} rest
    go acc ("--no-daemon" : rest) = go acc {flagDaemon = DaemonNoDaemon} rest
    go acc ("-fallow-java-ffi" : rest) = go acc {flagAllowJavaFfi = True} rest
    go acc ("-fno-allow-java-ffi" : rest) = go acc {flagAllowJavaFfi = False} rest
    go acc ("-fallow-clr-ffi" : rest) = go acc {flagAllowClrFfi = True} rest
    go acc ("-fno-allow-clr-ffi" : rest) = go acc {flagAllowClrFfi = False} rest
    go acc ("-fallow-js-ffi" : rest) = go acc {flagAllowJsFfi = True} rest
    go acc ("-fno-allow-js-ffi" : rest) = go acc {flagAllowJsFfi = False} rest
    go _ ("--mstg-out" : []) = Left "--mstg-out requires a directory argument"
    go _ ("--jstg-out" : []) = Left "--jstg-out requires a directory argument"
    go _ ("--ghc-settings" : []) = Left "--ghc-settings requires a file argument"
    go _ ("--socket" : []) = Left "--socket requires a path argument"
    go _ ("-o" : []) = Left "-o requires an output file argument"
    go _ ("-x" : []) = Left "-x requires a language argument"
    go acc (arg : rest)
      | "--opt-mstg=" `isPrefixOf` arg =
          go acc {flagOptMstg = Just (splitOptPasses (drop (length "--opt-mstg=") arg))} rest
      | "--mstg-out=" `isPrefixOf` arg =
          go acc {flagMstgOut = Just (drop (length "--mstg-out=") arg)} rest
      | "--jstg-out=" `isPrefixOf` arg =
          go acc {flagJstgOut = Just (drop (length "--jstg-out=") arg)} rest
      | "--ghc-settings=" `isPrefixOf` arg =
          go acc {flagGhcSettings = Just (drop (length "--ghc-settings=") arg)} rest
      | "--socket=" `isPrefixOf` arg =
          go acc {flagDaemonSocket = Just (drop (length "--socket=") arg)} rest
      | "--info" `isPrefixOf` arg && arg /= "--info" =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | "-" `isPrefixOf` arg && arg /= "-" =
          Left ("unknown flag: " ++ arg ++ suggestUnknownFlag DriverUnified arg)
      | otherwise = go acc {flagInputs = flagInputs acc ++ [arg]} rest

-- | Parse an @-x@ language name.
parseInputLanguage :: String -> Maybe InputLanguage
parseInputLanguage s = case s of
  "hs" -> Just LangHs
  "lhs" -> Just LangLhs
  "c" -> Just LangC
  "jstg" -> Just LangJstg
  "mstg" -> Just LangMstg
  "bmstg" -> Just LangBmstg
  "class" -> Just LangClass
  "jar" -> Just LangJar
  "java" -> Just LangJava
  _ -> Nothing

-- | Split a comma-separated @--opt-mstg=@ pass list.
splitOptPasses :: String -> [String]
splitOptPasses [] = []
splitOptPasses text =
  let (field, rest) = break (== ',') text
  in field : case rest of
    [] -> []
    (_ : more) -> splitOptPasses more

isPrefixOf :: String -> String -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (p : ps) (x : xs) = p == x && isPrefixOf ps xs
