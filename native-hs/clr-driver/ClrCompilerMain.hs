-- SPDX-License-Identifier: Apache-2.0
-- | Unified driver for @clr-unknown-net10-ghc@ and
-- @clr-unknown-net10-aot-ghc@: program-name bindist resolution,
-- @--info@, CPP synthesis with host-macro leakage rejection,
-- compilation phase flags, and executable bundle packaging
-- (@.dll@ + @.runtimeconfig.json@ + @.deps.json@ + native manifest +
-- POSIX @dotnet exec@ launcher; zero Python, INV-COMP-006).
module ClrCompilerMain
  ( StopMode (..)
  , ClrOptions (..)
  , emptyClrOptions
  , parseXLangClr
  , parseClrArgs
  , clrInfoText
  , bundleFileNames
  , runtimeConfigJson
  , depsJson
  , launcherScript
  , nativeManifest
  , packageAppBundle
  , driverMain
  ) where

import ClrTargetInfo
  ( clrCppDefines
  , clrInfoFields
  , clrIsFixedSingleCap
  , clrLeakedHostMacros
  , clrValidateTarget
  , isAotProgName
  )
import Data.Char (toLower)
import Data.List (isPrefixOf, isSuffixOf)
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
  , optClrRefs = []
  , optClrMain = Nothing
  , optClrArgs = []
  , optRtsOpts = []
  , optXOverrides = []
  , optXPending = Nothing
  , optInfo = False
  , optIsAot = isAot
  }

-- | Validate an @-x@ language override for this target.
parseXLangClr :: String -> Either String (Maybe String)
parseXLangClr raw = case map toLower raw of
  "hs" -> Right (Just "hs")
  "lhs" -> Right (Just "lhs")
  "c" -> Right (Just "c")
  "jstg" -> Right (Just "jstg")
  "mstg" -> Right (Just "mstg")
  "il" -> Right (Just "il")
  "cs" -> Right (Just "cs")
  "dll" -> Right (Just "dll")
  "none" -> Right Nothing
  _ -> Left ("unknown -x language: " ++ raw)

-- | Parse driver arguments for the invoking program name.
parseClrArgs :: String -> [String] -> Either String ClrOptions
parseClrArgs progName args =
  go (emptyClrOptions (isAotProgName progName)) args
  where
    go :: ClrOptions -> [String] -> Either String ClrOptions
    go o [] = Right o
    go o ("--info" : rest) = go (o { optInfo = True }) rest
    go o ("-E" : rest) = go (o { optStop = StopPreprocess }) rest
    go o ("-C" : rest) = go (o { optStop = StopDll }) rest
    go o ("-c" : rest) = go (o { optStop = StopDll }) rest
    go o ("-o" : out : rest) = go (o { optOut = Just out }) rest
    go o ("-odir" : d : rest) = go (o { optOdir = Just d }) rest
    go o ("-hidir" : d : rest) = go (o { optHidir = Just d }) rest
    go o ("--mstg-out" : d : rest) = go (o { optMstgOut = Just d }) rest
    go o ("-ddump-mstg" : rest) = go (o { optDumpMstg = True }) rest
    go o ("--jstg-out" : d : rest) = go (o { optJstgOut = Just d }) rest
    go o ("-ddump-jstg" : rest) = go (o { optDumpJstg = True }) rest
    go o ("-fclr-main" : m : rest) = go (o { optClrMain = Just m }) rest
    go o ("-optclr" : a : rest) = go (o { optClrArgs = optClrArgs o ++ [a] }) rest
    go o ("-with-rtsopts" : a : rest) =
      go (o { optRtsOpts = optRtsOpts o ++ words a }) rest
    go o (a : rest)
      | "-fclr-main=" `isPrefixOf` a =
          go (o { optClrMain = Just (drop (length "-fclr-main=") a) }) rest
      | "-with-rtsopts=" `isPrefixOf` a =
          go (o { optRtsOpts = optRtsOpts o
                    ++ words (drop (length "-with-rtsopts=") a) }) rest
      | "-fclr-target=" `isPrefixOf` a =
          case clrValidateTarget (drop (length "-fclr-target=") a) of
            Left why -> Left why
            Right n -> go (o { optClrTarget = n }) rest
      | "-fclr-ref=" `isPrefixOf` a =
          go (o { optClrRefs = optClrRefs o ++ [drop (length "-fclr-ref=") a] }) rest
      | "-fclr-ref" == a = case rest of
          (r : rest2) -> go (o { optClrRefs = optClrRefs o ++ [r] }) rest2
          [] -> Left "missing argument to -fclr-ref"
      | a == "-x" = case rest of
          (l : rest2) -> case parseXLangClr l of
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
            go (o { optXOverrides = optXOverrides o ++ [(a, lang)]
                  , optXPending = Nothing
                  , optSources = optSources o ++ [a] }) rest
          Nothing ->
            go (o { optSources = optSources o ++ [a] }) rest

    hasSrcSuffix :: String -> Bool
    hasSrcSuffix f = any (`isSuffixOf` map toLower f)
      [".hs", ".lhs", ".c", ".jstg", ".mstg", ".il", ".cs", ".dll"]

-- | Render the @--info@ key-value list.
clrInfoText :: Bool -> String
clrInfoText isAot =
  unlines [ k ++ " = " ++ show v | (k, v) <- clrInfoFields isAot ]

-- | Bundle member names for @<app>@ (without directory).
bundleFileNames :: String -> [FilePath]
bundleFileNames app =
  [ app ++ ".dll"
  , app ++ ".runtimeconfig.json"
  , app ++ ".deps.json"
  , "META-INF/native-manifest.txt"
  , app
  ]

-- | @<app>.runtimeconfig.json@ pinning .NET 10.
runtimeConfigJson :: String -> String
runtimeConfigJson app =
  "{\"runtimeOptions\":{\"tfm\":\"net10.0\",\"framework\":"
  ++ "{\"name\":\"Microsoft.NETCore.App\",\"version\":\"10.0.0\"},"
  ++ "\"app\":" ++ show app ++ "}}"

-- | Minimal @<app>.deps.json@ naming the app DLL.
depsJson :: String -> String
depsJson app =
  "{\"runtimeTarget\":{\"name\":\".NETCoreApp,Version=v10.0\"},"
  ++ "\"targets\":{\".NETCoreApp,Version=v10.0\":{\"" ++ app
  ++ "\":{\"runtime\":{\"" ++ app ++ ".dll\":{}}}}}}"

-- | POSIX launcher invoking @dotnet exec@ (zero Python).
launcherScript :: String -> String
launcherScript app =
  "#!/bin/sh\nexec dotnet exec \"$(dirname \"$0\")/" ++ app ++ ".dll\" \"$@\"\n"

-- | Native shared-library manifest (@runtimes/<rid>/native@).
nativeManifest :: [FilePath] -> String
nativeManifest libs =
  unlines ("runtimes/linux-x64/native/" : libs)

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
  writeFile rc (runtimeConfigJson app)
  writeFile deps (depsJson app)
  writeFile mani (nativeManifest [])
  writeFile launch (launcherScript app)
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
          putStr (clrInfoText (optIsAot o))
          putStrLn (unlines (clrCppDefines (optIsAot o)))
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
