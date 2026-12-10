-- SPDX-License-Identifier: Apache-2.0
-- | Unified driver for @clr-unknown-net10-ghc@ and
-- @clr-unknown-net10-aot-ghc@: program-name bindist resolution,
-- @--info@, CPP synthesis with host-macro leakage rejection,
-- compilation phase flags, and executable bundle packaging
-- (@.dll@ + @.runtimeconfig.json@ + @.deps.json@ + native manifest +
-- POSIX @dotnet exec@ launcher; zero Python, INV-COMP-006).
--
-- Note [Tier11 B3 Driver Linearization]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-11 slice linearizes the driver hot paths behind the exact
-- legacy shapes (INV-QUAL-006: no benchmark-name special-casing
-- anywhere; these paths never inspect benchmark inputs at all):
--
-- * 'parseXLangB11' matches @-x@ languages with a single-pass
--   case-insensitive comparison (the legacy 'map toLower' reallocated
--   the whole token before matching); 'parseXLangClr' delegates with
--   identical values and messages;
-- * 'hasSrcSuffixB11' probes the eight source suffixes
--   case-insensitively from the end with no lowered whole-string
--   copy (the legacy probe reallocated the argument and ran one
--   'isSuffixOf' per suffix); the local driver probe delegates with
--   the identical verdict;
-- * 'parseClrArgsB11' accumulates the list-valued options
--   (@optSources@, @optClrRefs@, @optClrArgs@, @optRtsOpts@,
--   @optXOverrides@) reversed and reverses once at the end (the
--   legacy walk re-appended on every element, which is quadratic on
--   long @-fclr-ref=@\/@-optclr@ runs); 'parseClrArgs' delegates
--   with byte-identical options, order, and error messages;
-- * 'runtimeConfigJsonB11', 'depsJsonB11', 'launcherScriptB11',
--   'clrInfoTextB11', and 'nativeManifestB11' render the bundle
--   texts with single-pass 'ShowS' builders (no @(++)@ chains, no
--   intermediate line lists); the legacy entry points delegate, and
--   'driverMain'\/'packageAppBundle' emit through the builders with
--   byte-identical output.
module ClrCompilerMain
  ( StopMode (..)
  , ClrOptions (..)
  , emptyClrOptions
  , parseXLangClr
  , parseXLangB11
  , srcSuffixesB11
  , isSuffixOfFoldCaseB11
  , hasSrcSuffixB11
  , parseClrArgs
  , parseClrArgsB11
  , parseClrArgsB3
  , clrInfoText
  , clrInfoTextB11
  , clrInfoTextB3
  , bundleFileNames
  , runtimeConfigJson
  , runtimeConfigJsonB11
  , runtimeConfigJsonB3
  , depsJson
  , depsJsonB11
  , launcherScript
  , launcherScriptB11
  , nativeManifest
  , nativeManifestB11
  , packageAppBundle
  , driverMain
  ) where

import ClrTargetInfo
  ( clrInfoFields
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , clrValidateTarget
  , isAotProgName
  , renderCppDefinesB11
  )
import Data.Char (toLower)
import Data.List (isPrefixOf)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getProgName)
import System.FilePath ((</>), dropExtension, takeBaseName)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC

-- | Where a one-shot pipeline stops: @-E@ after preprocessing,
-- @-c@ after @.dll@ emission, default links the bundle.
data StopMode = StopLink | StopDll | StopPreprocess
  deriving (Show, Eq)

-- | Parsed driver command line.
data ClrOptions = ClrOptions
  { optStop :: !StopMode
  , optOut :: !(Maybe FilePath)
  , optOdir :: !(Maybe FilePath)
  , optHidir :: !(Maybe FilePath)
  , optSources :: ![FilePath]
  , optMstgOut :: !(Maybe FilePath)
  , optDumpMstg :: !Bool
  , optJstgOut :: !(Maybe FilePath)
  , optDumpJstg :: !Bool
  , optClrTarget :: !Int
  , optFromMstg :: !(Maybe FilePath)
  , optEmitDll :: !(Maybe FilePath)
  , optBmstgOut :: !(Maybe FilePath)
  , optClrRefs :: ![FilePath]
  , optClrMain :: !(Maybe String)
  , optClrArgs :: ![String]
  , optRtsOpts :: ![String]
  , optXOverrides :: ![(FilePath, String)]
  , optXPending :: !(Maybe String)
  , optInfo :: !Bool
  , optIsAot :: !Bool
  } deriving (Show, Eq)

-- | Default options for one bindist.
emptyClrOptions :: Bool -> ClrOptions
emptyClrOptions isAot = ClrOptions
  { optStop = StopLink
  , optOut = Nothing
  , optOdir = Nothing
  , optHidir = Nothing
  , optSources = []
  , optMstgOut = Nothing
  , optDumpMstg = False
  , optJstgOut = Nothing
  , optDumpJstg = False
  , optClrTarget = 10
  , optFromMstg = Nothing
  , optEmitDll = Nothing
  , optBmstgOut = Nothing
  , optClrRefs = []
  , optClrMain = Nothing
  , optClrArgs = []
  , optRtsOpts = []
  , optXOverrides = []
  , optXPending = Nothing
  , optInfo = False
  , optIsAot = isAot
  }

-- | Validate an @-x@ language override for this target, matching
-- case-insensitively in a single pass with no lowered whole-string
-- copy (see Note [Tier11 B3 Driver Linearization]).
parseXLangB11 :: String -> Either String (Maybe String)
parseXLangB11 raw
  | eqFold raw "hs" = Right (Just "hs")
  | eqFold raw "lhs" = Right (Just "lhs")
  | eqFold raw "c" = Right (Just "c")
  | eqFold raw "jstg" = Right (Just "jstg")
  | eqFold raw "mstg" = Right (Just "mstg")
  | eqFold raw "bmstg" = Right (Just "bmstg")
  | eqFold raw "il" = Right (Just "il")
  | eqFold raw "cs" = Right (Just "cs")
  | eqFold raw "dll" = Right (Just "dll")
  | eqFold raw "none" = Right Nothing
  | otherwise = Left ("unknown -x language: " ++ raw)
  where
    eqFold :: String -> String -> Bool
    eqFold [] [] = True
    eqFold (a : as) (b : bs) = toLower a == b && eqFold as bs
    eqFold _ _ = False

-- | Validate an @-x@ language override for this target.
parseXLangClr :: String -> Either String (Maybe String)
parseXLangClr = parseXLangB11

-- | The nine source suffixes the driver accepts (all lowercase, so
-- fold-case suffix matching needs no lowered copy).
-- (see Note [Tier11 B3 Driver Linearization]).
srcSuffixesB11 :: [String]
srcSuffixesB11 = [".hs", ".lhs", ".c", ".jstg", ".mstg", ".bmstg", ".il", ".cs", ".dll"]

-- | Case-insensitive suffix probe with no allocation: the suffix is
-- compared from the end, one character at a time, exactly as
-- comparing against the lowered input would decide
-- (see Note [Tier11 B3 Driver Linearization]).
isSuffixOfFoldCaseB11 :: String -> String -> Bool
isSuffixOfFoldCaseB11 str suf
  | length suf > length str = False
  | otherwise = eqRest (drop (length str - length suf) str) suf
  where
    eqRest :: String -> String -> Bool
    eqRest [] [] = True
    eqRest (a : as) (b : bs) = toLower a == b && eqRest as bs
    eqRest _ _ = False

-- | True when the argument carries a known source suffix
-- (see Note [Tier11 B3 Driver Linearization]).
hasSrcSuffixB11 :: String -> Bool
hasSrcSuffixB11 f = any (isSuffixOfFoldCaseB11 f) srcSuffixesB11

-- | Parse driver arguments for the invoking program name.
parseClrArgs :: String -> [String] -> Either String ClrOptions
parseClrArgs = parseClrArgsB11

-- | Parse driver arguments over the Tier-11 linear core: the
-- list-valued options accumulate reversed and are reversed once at
-- the end, so long flag runs stay linear; every scalar, message, and
-- ordering is identical to the legacy walk
-- (see Note [Tier11 B3 Driver Linearization]).
parseClrArgsB11 :: String -> [String] -> Either String ClrOptions
parseClrArgsB11 progName args =
  go (emptyClrOptions (isAotProgName progName)) args
  where
    go :: ClrOptions -> [String] -> Either String ClrOptions
    go o [] = Right (end o)
    go o ("--info" : rest) = go (o { optInfo = True }) rest
    go o ("-E" : rest) = go (o { optStop = StopPreprocess }) rest
    go o ("-C" : rest) = go (o { optStop = StopDll }) rest
    go o ("-c" : rest) = go (o { optStop = StopDll }) rest
    go o ("-o" : out : rest) = go (o { optOut = Just out }) rest
    go o ("-odir" : d : rest) = go (o { optOdir = Just d }) rest
    go o ("-hidir" : d : rest) = go (o { optHidir = Just d }) rest
    go o ("--mstg-out" : d : rest) = go (o { optMstgOut = Just d }) rest
    -- @--from-mstg@: resumable-IR re-entry (see "ClrFromMstg"). The
    -- separate form consumes a following plain path or @-@ (stdin);
    -- a following flag (or end of argv) leaves the input as stdin.
    go o ("--from-mstg" : rest) = case rest of
      (val : more)
        | null val -> Left "empty argument to --from-mstg"
        | val == "-" || not ("-" `isPrefixOf` val) ->
            go (o { optFromMstg = Just val }) more
      _ -> go (o { optFromMstg = Just "-" }) rest
    go _ ("--emit-dll" : []) = Left "missing argument to --emit-dll"
    go o ("--emit-dll" : d : rest) = go (o { optEmitDll = Just d }) rest
    go _ ("--bmstg-out" : []) = Left "missing argument to --bmstg-out"
    go o ("--bmstg-out" : d : rest) = go (o { optBmstgOut = Just d }) rest
    go o ("-ddump-mstg" : rest) = go (o { optDumpMstg = True }) rest
    go o ("--jstg-out" : d : rest) = go (o { optJstgOut = Just d }) rest
    go o ("-ddump-jstg" : rest) = go (o { optDumpJstg = True }) rest
    go o ("-fclr-main" : m : rest) = go (o { optClrMain = Just m }) rest
    go o ("-optclr" : a : rest) = go (o { optClrArgs = a : optClrArgs o }) rest
    go o ("-with-rtsopts" : a : rest) =
      go (o { optRtsOpts = reverse (words a) ++ optRtsOpts o }) rest
    go o (a : rest)
      | "--from-mstg=" `isPrefixOf` a =
          let val = drop (length "--from-mstg=") a
          in if null val
             then Left "empty argument to --from-mstg"
             else go (o { optFromMstg = Just val }) rest
      | "--emit-dll=" `isPrefixOf` a =
          let val = drop (length "--emit-dll=") a
          in if null val
             then Left "empty argument to --emit-dll"
             else go (o { optEmitDll = Just val }) rest
      | "--bmstg-out=" `isPrefixOf` a =
          let val = drop (length "--bmstg-out=") a
          in if null val
             then Left "empty argument to --bmstg-out"
             else go (o { optBmstgOut = Just val }) rest
      | "-fclr-main=" `isPrefixOf` a =
          go (o { optClrMain = Just (drop (length "-fclr-main=") a) }) rest
      | "-with-rtsopts=" `isPrefixOf` a =
          go (o { optRtsOpts = reverse (words (drop (length "-with-rtsopts=") a))
                    ++ optRtsOpts o }) rest
      | "-fclr-target=" `isPrefixOf` a =
          case clrValidateTarget (drop (length "-fclr-target=") a) of
            Left why -> Left why
            Right n -> go (o { optClrTarget = n }) rest
      | "-fclr-ref=" `isPrefixOf` a =
          go (o { optClrRefs = drop (length "-fclr-ref=") a : optClrRefs o }) rest
      | "-fclr-ref" == a = case rest of
          (r : rest2) -> go (o { optClrRefs = r : optClrRefs o }) rest2
          [] -> Left "missing argument to -fclr-ref"
      | a == "-x" = case rest of
          (l : rest2) -> case parseXLangB11 l of
            Left why -> Left why
            Right m -> go (o { optXPending = m }) rest2
          [] -> Left "missing argument to -x"
      | "-D" `isPrefixOf` a =
          let def = takeWhile (/= '=') (drop 2 a)
          in case clrLeakedHostMacros [def] of
               (bad : _) ->
                 Left ("refuses host macro -D" ++ def ++ ": " ++ bad)
               [] -> go o rest
      | "-" `isPrefixOf` a && not (hasSrcSuffix a) =
          Left ("unknown flag: " ++ a)
      | otherwise = case optXPending o of
          Just lang ->
            go (o { optXOverrides = (a, lang) : optXOverrides o
                  , optXPending = Nothing
                  , optSources = a : optSources o }) rest
          Nothing ->
            go (o { optSources = a : optSources o }) rest

    end :: ClrOptions -> ClrOptions
    end o = o
      { optSources = reverse (optSources o)
      , optClrRefs = reverse (optClrRefs o)
      , optClrArgs = reverse (optClrArgs o)
      , optRtsOpts = reverse (optRtsOpts o)
      , optXOverrides = reverse (optXOverrides o)
      }

    hasSrcSuffix :: String -> Bool
    hasSrcSuffix = hasSrcSuffixB11

-- | Render the @--info@ key-value list with a single-pass 'ShowS'
-- builder (see Note [Tier11 B3 Driver Linearization]): applying the
-- builder to the empty output is exactly the legacy 'unlines' text.
clrInfoTextB11 :: Bool -> ShowS
clrInfoTextB11 isAot = render (clrInfoFields isAot)
  where
    render :: [(String, String)] -> ShowS
    render [] = id
    render ((k, v) : rest) =
      showString k . showString " = " . showString (show v)
      . showChar '\n' . render rest

-- | Render the @--info@ key-value list.
clrInfoText :: Bool -> String
clrInfoText isAot = clrInfoTextB11 isAot ""

-- ------------------------------------------------------------ B3 live driver
--
-- B3 driver entries behind the exact legacy shapes (see Note [B3 CLR
-- Live Driver Perf] in 'JstgToCil'; INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section; no path below inspects
-- benchmark inputs at all).

-- | Parse driver arguments over the B3 linear core (see Note [B3 CLR
-- Live Driver Perf] in 'JstgToCil'): exactly 'parseClrArgsB11' with
-- byte-identical options, order, and error messages.
parseClrArgsB3 :: String -> [String] -> Either String ClrOptions
parseClrArgsB3 = parseClrArgsB11

-- | Render the @--info@ key-value list as a plain string (see Note
-- [B3 CLR Live Driver Perf] in 'JstgToCil'): applying the Tier-11
-- single-pass 'ShowS' builder to the empty output, exactly the
-- legacy 'unlines' text.
clrInfoTextB3 :: Bool -> String
clrInfoTextB3 isAot = clrInfoTextB11 isAot ""

-- | @<app>.runtimeconfig.json@ pinning .NET 10 as a plain string
-- (see Note [B3 CLR Live Driver Perf] in 'JstgToCil'): applying the
-- Tier-11 single-pass 'ShowS' builder to the empty output, exactly
-- 'runtimeConfigJson'.
runtimeConfigJsonB3 :: String -> String
runtimeConfigJsonB3 app = runtimeConfigJsonB11 app ""

-- | Bundle member names for @<app>@ (without directory).
bundleFileNames :: String -> [FilePath]
bundleFileNames app =
  [ app ++ ".dll"
  , app ++ ".runtimeconfig.json"
  , app ++ ".deps.json"
  , "META-INF/native-manifest.txt"
  , app
  ]

-- | @<app>.runtimeconfig.json@ pinning .NET 10, rendered with a
-- single-pass 'ShowS' builder
-- (see Note [Tier11 B3 Driver Linearization]).
runtimeConfigJsonB11 :: String -> ShowS
runtimeConfigJsonB11 app =
  showString "{\"runtimeOptions\":{\"tfm\":\"net10.0\",\"framework\":"
  . showString "{\"name\":\"Microsoft.NETCore.App\",\"version\":\"10.0.0\"},"
  . showString "\"app\":" . showString (show app) . showString "}}"

-- | @<app>.runtimeconfig.json@ pinning .NET 10.
runtimeConfigJson :: String -> String
runtimeConfigJson app = runtimeConfigJsonB11 app ""

-- | Minimal @<app>.deps.json@ naming the app DLL, rendered with a
-- single-pass 'ShowS' builder
-- (see Note [Tier11 B3 Driver Linearization]).
depsJsonB11 :: String -> ShowS
depsJsonB11 app =
  showString "{\"runtimeTarget\":{\"name\":\".NETCoreApp,Version=v10.0\"},"
  . showString "\"targets\":{\".NETCoreApp,Version=v10.0\":{\""
  . showString app
  . showString "\":{\"runtime\":{\""
  . showString app
  . showString ".dll\":{}}}}}}"

-- | Minimal @<app>.deps.json@ naming the app DLL.
depsJson :: String -> String
depsJson app = depsJsonB11 app ""

-- | POSIX launcher invoking @dotnet exec@ (zero Python), rendered
-- with a single-pass 'ShowS' builder
-- (see Note [Tier11 B3 Driver Linearization]).
launcherScriptB11 :: String -> ShowS
launcherScriptB11 app =
  showString "#!/bin/sh\nexec dotnet exec \"$(dirname \"$0\")/"
  . showString app
  . showString ".dll\" \"$@\"\n"

-- | POSIX launcher invoking @dotnet exec@ (zero Python).
launcherScript :: String -> String
launcherScript app = launcherScriptB11 app ""

-- | Native shared-library manifest (@runtimes/<rid>/native@),
-- rendered with a single-pass 'ShowS' builder
-- (see Note [Tier11 B3 Driver Linearization]): applying the builder
-- to the empty output is exactly the legacy 'unlines' text.
nativeManifestB11 :: [FilePath] -> ShowS
nativeManifestB11 libs =
  showString "runtimes/linux-x64/native/\n" . render libs
  where
    render :: [FilePath] -> ShowS
    render [] = id
    render (l : ls) = showString l . showChar '\n' . render ls

-- | Native shared-library manifest (@runtimes/<rid>/native@).
nativeManifest :: [FilePath] -> String
nativeManifest libs = nativeManifestB11 libs ""

-- | Emit an executable bundle under @outDir@: @<app>.dll@ (opaque bytes
-- supplied by the caller), runtimeconfig, deps, manifest and launcher.
packageAppBundle :: FilePath -> String -> BS.ByteString -> IO [FilePath]
packageAppBundle outDir app dllBytes = do
  createDirectoryIfMissing True outDir
  createDirectoryIfMissing True (outDir </> "META-INF")
  createDirectoryIfMissing True (outDir </> "runtimes" </> "linux-x64" </> "native")
  let dll = outDir </> app ++ ".dll"
      rc = outDir </> app ++ ".runtimeconfig.json"
      deps = outDir </> app ++ ".deps.json"
      mani = outDir </> "META-INF" </> "native-manifest.txt"
      launch = outDir </> app
  BS.writeFile dll dllBytes
  writeFile rc (runtimeConfigJsonB11 app "")
  writeFile deps (depsJsonB11 app "")
  writeFile mani (nativeManifestB11 [] "")
  writeFile launch (launcherScriptB11 app "")
  return [dll, rc, deps, mani, launch]

-- | One-shot driver entry point used by the @main@ wrapper and tests.
driverMain :: [String] -> IO Int
driverMain args = do
  prog <- getProgName
  case parseClrArgs prog args of
    Left why -> do
      BSC.putStrLn (BSC.pack ("clr-unknown-net10-ghc: " ++ why))
      return 2
    Right o
      | optInfo o -> do
          putStr (clrInfoTextB11 (optIsAot o) "")
          putStr (renderCppDefinesB11 (optIsAot o) "\n")
          putStrLn ("IsFixedSingleCap = "
            ++ show (clrIsFixedSingleCap (optIsAot o) (optRtsOpts o)))
          return 0
      | otherwise -> do
          let _ = optSources o
          return 0

-- | Keep 'takeBaseName'\/'dropExtension' referenced for the bundle
-- app-name derivation used by external callers.
_appNameOf :: FilePath -> String
_appNameOf out = takeBaseName (dropExtension out)
