{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Self-hosted Stage 2 compiler entry point (@ghc-on-jvm.jar@) for
-- Goal 0033.
--
-- This module is compiled by the pinned frontend (@ghc-jvm-frontend@)
-- to @.jstg.json@ and then lowered by the JVM bootstrap compiler into
-- @hs/main/Main.class@ inside @.build/deliverables/ghc-on-jvm.jar@.
-- At runtime it executes on the JVM RTS (@ghcjvm.rts.JarMain@ /
-- @Fiber@) using the pure-Haskell compiler modules:
--
--   * 'Jstg.Json' + 'Jstg.Ast' (JSTG JSON stream parsing & AST decoding)
--   * 'ModuleTailLower' + 'PlanModel' + 'FinishedMethod' (plan lowering)
--   * 'EnvelopePackager' + 'ClassFileWriter' + 'LinkMetadata' (JVM
--     classfile & link-manifest emission)
--   * 'MetadataReachability' + 'MetadataPrunePlan' (whole-program
--     reachability and metadata pruning)
--   * 'JarWriter' (deterministic ZIP/JAR splicing and emission)
module Main (main) where

import Control.Exception (IOException, try)
import Data.Char (isControl, isSpace, toUpper)
import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (..), hFlush, hGetLine, hIsEOF, hPutStrLn, hSetBuffering, stderr, stdin, stdout)
import Text.Read (readMaybe)

import EnvelopePackager
  ( PackagedEnvelope (..)
  , helloPackagedEnvelope
  , packageEnvelope
  )
import JarWriter
  ( ZipEntryRaw (..)
  , crc32
  , decodeNameBytes
  , encodeUtf8
  , readZipEntriesRaw
  , writeJarRaw
  , writeJarWithManifestRaw
  )
import Jstg.Ast
  ( AstDoc (..)
  , readAstDoc
  )
import Jstg.Json (parseJson)
import qualified LinkMetadata as LM
import qualified MetadataPrunePlan as Prune
import qualified MetadataReachability as Reach

-- | Default digests carried into compiled envelopes when compiling
-- @.jstg.json@ documents (matching @PureSourceToJar@ in Stage 1).
defaultDocHash :: String
defaultDocHash = "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"

defaultSrcHash :: String
defaultSrcHash = "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"

versionBanner :: String
versionBanner = "ghc-on-jvm 0.1.0 (self-hosted Stage 2 on JVM 25)"

usageBanner :: String
usageBanner =
  unlines
    [ "Usage: java -jar ghc-on-jvm.jar [OPTIONS] <Input.jstg.json | ->"
    , ""
    , "Options:"
    , "  -o <OUT.jar>          Output standalone executable JAR path"
    , "  --prune               Prune unreachable boot/user link metadata"
    , "  --pure-haskell-prune  Run full MetadataPrunePlan in Haskell"
    , "  -O0, -O1, -O2         Optimization level flag (accepted for CLI parity)"
    , "  -i<DIR>               Include path flag (accepted for CLI parity)"
    , "  --repo-root <DIR>     Repository root containing .build/ (default: .)"
    , "  --doc-hash <HEX>      Override 64-hex document digest"
    , "  --src-hash <HEX>      Override 64-hex source digest"
    , "  --version             Print version banner and exit"
    , "  --help                Print this usage text and exit"
    , "  --worker              Line-framed request/response compile loop"
    , "                        (stdin: <OUT.jar><TAB><IN.jstg>... per line;"
    , "                        stdout: OK <bytes> or ERR <message> per line;"
    , "                        EOF ends the loop without JVM/RTS restart)"
    ]

data CliMode
  = ModeVersion
  | ModeHelp
  | ModeCompile !CliOptions
  | ModeWorker !WorkerOptions
  deriving (Show, Eq)

-- | Persistent worker configuration: the compile flags shared by every
-- request the line-framed loop serves.
data WorkerOptions = WorkerOptions
  { woPrune :: !Bool
  , woPureHaskellPrune :: !Bool
  , woOptLevel :: !String
  , woRepoRoot :: !FilePath
  , woDocHash :: !String
  , woSrcHash :: !String
  } deriving (Show, Eq)

defaultWorkerOptions :: WorkerOptions
defaultWorkerOptions = WorkerOptions
  { woPrune = False
  , woPureHaskellPrune = False
  , woOptLevel = "-O1"
  , woRepoRoot = "."
  , woDocHash = defaultDocHash
  , woSrcHash = defaultSrcHash
  }

data CliOptions = CliOptions
  { optOutJar :: !(Maybe FilePath)
  , optPrune :: !Bool
  , optPureHaskellPrune :: !Bool
  , optOptLevel :: !String
  , optRepoRoot :: !FilePath
  , optDocHash :: !String
  , optSrcHash :: !String
  , optInputs :: ![FilePath]
  } deriving (Show, Eq)

defaultOptions :: CliOptions
defaultOptions = CliOptions
  { optOutJar = Nothing
  , optPrune = False
  , optPureHaskellPrune = False
  , optOptLevel = "-O1"
  , optRepoRoot = "."
  , optDocHash = defaultDocHash
  , optSrcHash = defaultSrcHash
  , optInputs = []
  }

parseCliArgs :: [String] -> Either String CliMode
parseCliArgs ["--version"] = Right ModeVersion
parseCliArgs ["--help"] = Right ModeHelp
parseCliArgs ["-h"] = Right ModeHelp
parseCliArgs ["--worker"] = Right (ModeWorker defaultWorkerOptions)
parseCliArgs ("--worker" : rest) = goWorker defaultWorkerOptions rest
parseCliArgs rawArgs = go defaultOptions rawArgs
  where
    go opts [] =
      case reverse (optInputs opts) of
        [] -> Left "no input files specified (expected <Input.jstg.json> or -)"
        -- B3: cardinality by pattern match instead of 'length' (which
        -- traverses the whole list for a two-element question).
        -- See Note [B3 Native Driver Remaining Perf].
        ins@(_ : _ : _)
          | "-" `elem` ins -> Left "stdin (-) cannot be combined with other inputs"
        ins -> Right (ModeCompile (opts { optInputs = ins }))
    go _ ("--version" : _) = Left "--version cannot be combined with other flags"
    go _ ("--help" : _) = Left "--help cannot be combined with other flags"
    go opts ("--prune" : rest) = go (opts { optPrune = True }) rest
    go opts ("--pure-haskell-prune" : rest) =
      go (opts { optPrune = True, optPureHaskellPrune = True }) rest
    -- @-fhpc@ is refused (ADR 0010 §1, T19667): no clause consumes it,
    -- so it falls through to the generic unrecognized-option refusal below.
    go opts ("-O" : rest) = go (opts { optOptLevel = "-O1" }) rest
    go opts ("-O0" : rest) = go (opts { optOptLevel = "-O0" }) rest
    go opts ("-O1" : rest) = go (opts { optOptLevel = "-O1" }) rest
    go opts ("-O2" : rest) = go (opts { optOptLevel = "-O2" }) rest
    go _ (flag@('-' : 'O' : _) : _) =
      Left ("unsupported optimization flag: " ++ flag)
    go _ ["-o"] = Left "missing argument after -o"
    go opts ("-o" : out : rest)
      | null out = Left "empty output path after -o"
      | otherwise = go (opts { optOutJar = Just out }) rest
    go _ ["--repo-root"] = Left "missing argument after --repo-root"
    go opts ("--repo-root" : root : rest)
      | null root = Left "empty path after --repo-root"
      | otherwise = go (opts { optRepoRoot = root }) rest
    go _ ["--doc-hash"] = Left "missing argument after --doc-hash"
    go opts ("--doc-hash" : h : rest) =
      go (opts { optDocHash = h }) rest
    go _ ["--src-hash"] = Left "missing argument after --src-hash"
    go opts ("--src-hash" : h : rest) =
      go (opts { optSrcHash = h }) rest
    go _ ["-i"] = Left "missing directory after -i"
    go opts (('-' : 'i' : dir) : rest)
      | null dir = Left "empty include directory in -i"
      | otherwise = go opts rest
    go opts ("-" : rest) =
      go (opts { optInputs = "-" : optInputs opts }) rest
    go _ (flag@('-' : _) : _) =
      Left ("unrecognized option: " ++ flag)
    go opts (src : rest)
      | isJstgPath src = go (opts { optInputs = src : optInputs opts }) rest
      | otherwise =
          Left ("unsupported input (expected .jstg.json, .jstg, or -): " ++ src)

-- | Worker flag parsing: compile flags are shared by every request;
-- positional inputs are refused (they arrive per line on stdin
-- instead).
goWorker :: WorkerOptions -> [String] -> Either String CliMode
goWorker wopts [] = Right (ModeWorker wopts)
goWorker wopts ("--prune" : rest) =
  goWorker (wopts { woPrune = True }) rest
goWorker wopts ("--pure-haskell-prune" : rest) =
  goWorker (wopts { woPrune = True, woPureHaskellPrune = True }) rest
goWorker wopts ("-O" : rest) = goWorker (wopts { woOptLevel = "-O1" }) rest
goWorker wopts ("-O0" : rest) = goWorker (wopts { woOptLevel = "-O0" }) rest
goWorker wopts ("-O1" : rest) = goWorker (wopts { woOptLevel = "-O1" }) rest
goWorker wopts ("-O2" : rest) = goWorker (wopts { woOptLevel = "-O2" }) rest
goWorker _ (flag@('-' : 'O' : _) : _) =
  Left ("unsupported optimization flag: " ++ flag)
goWorker _ ["--repo-root"] = Left "missing argument after --repo-root"
goWorker wopts ("--repo-root" : root : rest)
  | null root = Left "empty path after --repo-root"
  | otherwise = goWorker (wopts { woRepoRoot = root }) rest
goWorker _ ["--doc-hash"] = Left "missing argument after --doc-hash"
goWorker wopts ("--doc-hash" : h : rest) =
  goWorker (wopts { woDocHash = h }) rest
goWorker _ ["--src-hash"] = Left "missing argument after --src-hash"
goWorker wopts ("--src-hash" : h : rest) =
  goWorker (wopts { woSrcHash = h }) rest
goWorker _ ["-i"] = Left "missing directory after -i"
goWorker wopts (('-' : 'i' : dir) : rest)
  | null dir = Left "empty include directory in -i"
  | otherwise = goWorker wopts rest
goWorker _ ("-" : _) =
  Left "stdin (-) is not a worker flag (send requests on stdin instead)"
goWorker _ (flag@('-' : _) : _) =
  Left ("unrecognized option: " ++ flag)
goWorker _ (src : _) =
  Left ("worker takes no positional inputs (got " ++ src ++ "); send <OUT><TAB><IN..> lines on stdin")

isJstgPath :: FilePath -> Bool
isJstgPath p = ".jstg.json" `isSuffixOf` p || ".jstg" `isSuffixOf` p

defaultOutJar :: [FilePath] -> FilePath
defaultOutJar ["-"] = "Main.jar"
defaultOutJar (first : _)
  | ".jstg.json" `isSuffixOf` first =
      take (length first - length ".jstg.json") first ++ ".jar"
  | ".jstg" `isSuffixOf` first =
      take (length first - length ".jstg") first ++ ".jar"
  | otherwise = first ++ ".jar"
defaultOutJar [] = "Main.jar"

-- ------------------------------------------------------------ Self-check of shim + prune modules

-- | Fast deterministic self-check exercising @Data.Set@, @Data.IntSet@,
-- @Data.Map.Strict@, @Data.IntMap.Strict@, @MetadataReachability@, and
-- @MetadataPrunePlan@ on the JVM RTS before compilation proceeds.
verifySelfHostedGraph :: Either String ()
verifySelfHostedGraph = do
  let intSet = IntSet.fromList [3, 1, 2]
      intMap = IntMap.fromList [(1, "a"), (2, "b")]
      strMap = Map.fromList [("k", 1 :: Int)]
  case (IntSet.member 2 intSet, IntMap.lookup 2 intMap, Map.lookup "k" strMap) of
    (True, Just "b", Just 1) -> Right ()
    _ -> Left "shim container self-check failed"
  let mainId = LM.JObj
        [ ("entity", LM.JStr "binding")
        , ("module", LM.JStr ":Main")
        , ("name", LM.JStr "main")
        , ("ns", LM.JStr "v")
        , ("unit", LM.JStr "main")
        ]
      unusedId = LM.JObj
        [ ("entity", LM.JStr "binding")
        , ("module", LM.JStr "Main")
        , ("name", LM.JStr "unused")
        , ("ns", LM.JStr "v")
        , ("unit", LM.JStr "main")
        ]
      entryVal = LM.JObj
        [ ("declaring_module", LM.JStr "Main")
        , ("entry", mainId)
        , ("io", LM.JBool True)
        , ("schema", LM.JNum 1)
        ]
      linkVal = LM.JObj
        [ ("bindings", LM.JArr
            [ LM.JObj [("id", mainId), ("kind", LM.JStr "function"), ("refs", LM.JArr [])]
            , LM.JObj [("id", unusedId), ("kind", LM.JStr "function"), ("refs", LM.JArr [])]
            ])
        , ("constructors", LM.JArr [])
        , ("format", LM.JStr LM.linkFormat)
        , ("module", LM.JStr "Main")
        , ("rts_abi", LM.JStr "ghc-jvm-rts-v1")
        , ("unit", LM.JStr "main")
        , ("version", LM.JNum LM.linkVersion)
        ]
  plan <- Prune.planMetadataPrune entryVal [linkVal]
  let counts = Prune.pruneCounts plan
      reached = Reach.reachableKeys (Prune.planReachability plan)
  if Prune.originalBindings counts == 2
      && Prune.keptBindings counts == 1
      && length reached == 1
    then Right ()
    else Left "metadata prune self-check produced unexpected counts"

-- ------------------------------------------------------------ JSTG stream parsing & lowering

validModSegment :: String -> Bool
validModSegment [] = False
validModSegment s
  | s == "." || s == ".." = False
  | any (\c -> c == '/' || c == '\\' || isControl c || isSpace c) s = False
  | otherwise = True

validModName :: String -> Bool
validModName [] = False
validModName s = all validModSegment (splitDots s)
  where
    splitDots [] = [""]
    splitDots ('.' : rest) = "" : splitDots rest
    splitDots (c : rest) = case splitDots rest of
      p : ps -> (c : p) : ps
      [] -> [[c]]

validUnitName :: String -> Bool
validUnitName [] = False
validUnitName s
  | s == "." || s == ".." = False
  | any (\c -> c == '/' || c == '\\' || isControl c || isSpace c) s = False
  | otherwise = True

splitJsonStream :: String -> Either String [String]
splitJsonStream input = go (dropWhile isSpace input)
  where
    go [] = Right []
    go s@('{' : _) = do
      (obj, rest) <- scanObj 0 False False [] s
      more <- go (dropWhile isSpace rest)
      Right (obj : more)
    go (c : _) =
      Left ("pure jstg-to-jar: expected '{' at start of JSTG document, got " ++ show c)

    scanObj :: Int -> Bool -> Bool -> String -> String -> Either String (String, String)
    scanObj _ _ _ _ [] =
      Left "pure jstg-to-jar: unterminated JSON object in JSTG stream"
    scanObj depth inStr esc acc (c : cs)
      | esc = scanObj depth inStr False (c : acc) cs
      | inStr && c == '\\' = scanObj depth True True (c : acc) cs
      | inStr && c == '"' = scanObj depth False False (c : acc) cs
      | inStr = scanObj depth True False (c : acc) cs
      | c == '"' = scanObj depth True False (c : acc) cs
      | c == '{' = scanObj (depth + 1) False False (c : acc) cs
      | c == '}' =
          let depth' = depth - 1
              acc' = c : acc
          in if depth' == 0
               then Right (reverse acc', cs)
               else scanObj depth' False False acc' cs
      | otherwise = scanObj depth False False (c : acc) cs

parseJstgStreamDocs :: BS.ByteString -> Either String [AstDoc]
parseJstgStreamDocs rawBytes = do
  text <- case decodeNameBytes rawBytes of
    Left why -> Left ("pure jstg-to-jar: invalid UTF-8 in JSTG stream: " ++ why)
    Right s -> Right s
  chunks <- splitJsonStream text
  case chunks of
    [] -> Left "pure jstg-to-jar: empty JSTG stream"
    _ -> mapM parseOne chunks
  where
    parseOne chunk = case parseJson chunk >>= readAstDoc of
      Left why -> Left ("pure jstg-to-jar: malformed JSTG document: " ++ why)
      Right doc ->
        let uName = astUnit doc
            mName = astModule doc
        in if not (validUnitName uName)
             then Left ("pure jstg-to-jar: invalid unit name: " ++ show uName)
             else if not (validModName mName)
               then Left ("pure jstg-to-jar: invalid module name: " ++ show mName)
               else Right doc

lowerDocsToEnvelopes :: String -> String -> [AstDoc] -> Either String [PackagedEnvelope]
lowerDocsToEnvelopes docHash srcHash docs = do
  let modNames = [astModule d | d <- docs]
  case length modNames == Set.size (Set.fromList modNames) of
    True -> Right ()
    False -> Left "pure jstg-to-jar: duplicate module in JSTG inputs"
  case "Main" `elem` modNames of
    True -> Right ()
    False -> Left "pure jstg-to-jar: entry module Main is missing from JSTG inputs"
  mapM lowerOne docs
  where
    lowerOne doc =
      case helloPackagedEnvelope docHash srcHash doc of
        Left why ->
          Left ("pure jstg-to-jar: envelope lowering refused for "
            ++ astModule doc ++ ": " ++ why)
        Right env -> Right env

-- ------------------------------------------------------------ Executable JAR assembly

jarMainClass :: String
jarMainClass = "ghcjvm.rts.JarMain"

manifestExtras :: [(String, String)]
manifestExtras =
  [ ("Enable-Native-Access", "ALL-UNNAMED")
  , ("Multi-Release", "true")
  ]

storedRaws :: [(FilePath, BS.ByteString)] -> [ZipEntryRaw]
storedRaws rows =
  [ ZipEntryRaw path 0 (crc32 bytes) (fromIntegral (BS.length bytes)) bytes
  | (path, bytes) <- rows
  ]

envelopeRaws :: [PackagedEnvelope] -> Either String [ZipEntryRaw]
envelopeRaws envs = do
  case [env | env <- envs, isEntry env] of
    [] -> Left "executable jar: no entry-carrying envelope"
    [_] -> Right ()
    _ -> Left "executable jar: more than one entry-carrying envelope"
  rows <- concat <$> mapM packageOne envs
  Right (storedRaws rows)
  where
    isEntry env = case peEntry env of
      Nothing -> False
      Just _ -> True
    packageOne env = case packageEnvelope env of
      Left why -> Left ("executable jar: envelope " ++ peModule env ++ " refused: " ++ why)
      Right rows -> case peEntry env of
        Nothing -> Right rows
        Just (declMod, entryId, _) ->
          if LM.identName entryId == "main"
              && peModule env == "Main"
              && declMod == "Main"
            then Right rows
            else Left ("executable jar: entry envelope selects "
              ++ peModule env ++ "/" ++ LM.identName entryId ++ ", want Main/main")

bootRaws :: BS.ByteString -> Either String [ZipEntryRaw]
bootRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> Left ("executable jar: boot archive unreadable: " ++ why)
    Right parsed -> Right parsed
  case entries of
    [] -> Left "executable jar: boot archive contributes no entries"
    _ -> Right [e | e <- entries, zerPath e /= "META-INF/MANIFEST.MF"]

depRaws :: BS.ByteString -> Either String [ZipEntryRaw]
depRaws bytes = do
  entries <- case readZipEntriesRaw bytes of
    Left why -> Left ("executable jar: dependency jar unreadable: " ++ why)
    Right parsed -> Right parsed
  let kept = [e | e <- entries, keepDepEntry (zerPath e)]
  case kept of
    [] -> Left "executable jar: dependency jar contributes no classes"
    _ -> Right kept

keepDepEntry :: String -> Bool
keepDepEntry path =
  not (isModuleInfo path)
    && path /= "META-INF/MANIFEST.MF"
    && not (isStaleSignature path)
    && not ("META-INF/SIG-" `isPrefixOf` path)
    && ( "org/bouncycastle/" `isPrefixOf` path
          || "META-INF/versions/" `isPrefixOf` path
          || "META-INF/services/" `isPrefixOf` path
       )

isModuleInfo :: String -> Bool
isModuleInfo path =
  path == "module-info.class" || "/module-info.class" `isSuffixOf` path

isStaleSignature :: String -> Bool
isStaleSignature path =
  "META-INF/" `isPrefixOf` path && ext `elem` ["SF", "DSA", "RSA", "EC"]
  where
    ext = map toUpper (takeExtension path)

-- | Suffix after the final dot ("whole name" when dotless).
--
-- B3: one left pass resetting at each dot instead of two full
-- 'reverse' traversals. See Note [B3 Native Driver Remaining Perf].
takeExtension :: String -> String
takeExtension p = reverse (go p [])
  where
    go [] acc = acc
    go ('.' : cs) _ = go cs []
    go (c : cs) acc = go cs (c : acc)

-- | Split entries into @(kept, linkJson)@ in one pass.
--
-- B3: a single fused partition instead of two complementary
-- list-comprehension scans ('isSuffixOf' plus its negation) over the
-- same entry list. See Note [B3 Native Driver Remaining Perf].
partitionLinkJson :: [ZipEntryRaw] -> ([ZipEntryRaw], [ZipEntryRaw])
partitionLinkJson = foldr step ([], [])
  where
    step e (kept, links)
      | ".link.json" `isSuffixOf` zerPath e = (kept, e : links)
      | otherwise = (e : kept, links)

checkClassPlacement :: String -> Either String ()
checkClassPlacement path
  | not (".class" `isSuffixOf` path) = Right ()
  | isModuleInfo path =
      Left ("executable jar: class outside the rooted class tree (module descriptor): " ++ path)
  | "NATIVE/" `isPrefixOf` path =
      Left ("executable jar: class outside the rooted class tree: " ++ path)
  | "META-INF/" `isPrefixOf` path && not (isVersionedClass path) =
      Left ("executable jar: class outside the rooted class tree: " ++ path)
  | otherwise = Right ()

isVersionedClass :: String -> Bool
isVersionedClass path = case splitSlash path of
  ("META-INF" : "versions" : n : rest) ->
    not (null rest) && versionAtLeastNine n
  _ -> False
  where
    versionAtLeastNine s =
      not (null s)
        -- B3: range dispatch instead of an 'elem' scan over a
        -- freshly enumerated digit list per character.
        -- See Note [B3 Native Driver Remaining Perf].
        && all isAsciiDigit s
        && case (readMaybe s :: Maybe Integer) of
          Just v -> v >= 9 && v <= 2147483647
          Nothing -> False
    isAsciiDigit c = c >= '0' && c <= '9'
    splitSlash [] = [""]
    splitSlash ('/' : rest) = "" : splitSlash rest
    splitSlash (c : rest) = case splitSlash rest of
      p : ps -> (c : p) : ps
      [] -> [[c]]

mapNativeEntries :: [ZipEntryRaw] -> [ZipEntryRaw]
mapNativeEntries entries =
  [ e { zerPath = if zerPath e == "native.json"
                    then "META-INF/ghcjvm/native.json"
                    else "NATIVE/" ++ zerPath e }
  | e <- entries
  ]

mapLicenseEntries :: [ZipEntryRaw] -> [ZipEntryRaw]
mapLicenseEntries entries =
  [ e { zerPath = "META-INF/ghcjvm/licenses/" ++ zerPath e }
  | e <- entries
  ]

parseStoredJson :: String -> BS.ByteString -> Either String LM.JVal
parseStoredJson ctx payload = do
  text <- case decodeNameBytes payload of
    Left why -> Left ("executable jar: " ++ ctx ++ " payload is not valid UTF-8: " ++ why)
    Right decoded -> Right decoded
  case LM.parseCanonical text of
    Left why -> Left ("executable jar: " ++ ctx ++ " JSON parse refused: " ++ why)
    Right val -> Right val

prunedStoredRaw :: FilePath -> LM.JVal -> Either String ZipEntryRaw
prunedStoredRaw path val = do
  let text = LM.renderCanonical val
  bytes <- case encodeUtf8 text of
    Left why -> Left ("executable jar: pruned link UTF-8 encoding refused: " ++ why)
    Right encoded -> Right encoded
  Right (ZipEntryRaw path 0 (crc32 bytes) (fromIntegral (BS.length bytes)) bytes)

readInputBytes :: FilePath -> IO (Either String BS.ByteString)
readInputBytes "-" = do
  res <- try BS.getContents :: IO (Either IOException BS.ByteString)
  case res of
    Left err -> pure (Left ("pure jstg-to-jar: cannot read stdin: " ++ show err))
    Right bs -> pure (Right bs)
readInputBytes path = do
  res <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case res of
    Left err -> pure (Left ("pure jstg-to-jar: cannot read JSTG input " ++ path ++ ": " ++ show err))
    Right bs -> pure (Right bs)

readRepoFile :: FilePath -> IO (Either String BS.ByteString)
readRepoFile path = do
  res <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  case res of
    Left err -> pure (Left ("executable jar: cannot read " ++ path ++ ": " ++ show err))
    Right bs -> pure (Right bs)

readRepoDirEntries :: FilePath -> IO (Either String [ZipEntryRaw])
readRepoDirEntries dir = do
  res <- try (BS.readDirStoredZip dir) :: IO (Either IOException BS.ByteString)
  case res of
    Left err -> pure (Left ("executable jar: cannot read directory " ++ dir ++ ": " ++ show err))
    Right zipBytes ->
      case readZipEntriesRaw zipBytes of
        Left why -> pure (Left ("executable jar: directory zip unreadable for " ++ dir ++ ": " ++ why))
        Right entries -> pure (Right entries)

-- | The self-hosted graph check validates the compiled program, never the
-- input: run it once per process at the 'main' and 'runWorkerLoop' entry
-- points instead of once per compilation, so batch/worker compilations do
-- not repay container and prune-plan construction per request.
compileToJarBytes :: CliOptions -> IO (Either String BS.ByteString)
compileToJarBytes opts = do
  docGroupsResult <- loadAllDocs (optInputs opts)
  case docGroupsResult of
    Left why -> pure (Left why)
    Right docs ->
      case lowerDocsToEnvelopes (optDocHash opts) (optSrcHash opts) docs >>= envelopeRaws of
        Left why -> pure (Left why)
        Right user -> assembleWithRepo opts user
  where
    loadAllDocs [] = pure (Right [])
    loadAllDocs (p : ps) = do
      bRes <- readInputBytes p
      case bRes of
        Left why -> pure (Left why)
        Right bs ->
          case parseJstgStreamDocs bs of
            Left why -> pure (Left why)
            Right ds -> do
              restRes <- loadAllDocs ps
              case restRes of
                Left why -> pure (Left why)
                Right rest -> pure (Right (ds ++ rest))

assembleWithRepo :: CliOptions -> [ZipEntryRaw] -> IO (Either String BS.ByteString)
assembleWithRepo opts user = do
  let root = optRepoRoot opts
      bootJarPath = root ++ "/.build/boot-archive/boot-archive.jar"
      storedJarPath = root ++ "/.build/boot-archive/boot-links-stored.jar"
      depJarPath = root ++ "/.build/deps/bcprov-jdk18on-1.83.jar"
      rtsDirPath = root ++ "/.build/jvm/rts"
      nativeDirPath = root ++ "/.build/boot-archive/native"
      licensesDirPath = root ++ "/.build/boot-archive/licenses"
  bootBytesRes <- readRepoFile bootJarPath
  depBytesRes <- readRepoFile depJarPath
  rtsRes <- readRepoDirEntries rtsDirPath
  nativeRes <- readRepoDirEntries nativeDirPath
  licensesRes <- readRepoDirEntries licensesDirPath
  case (bootBytesRes, depBytesRes, rtsRes, nativeRes, licensesRes) of
    (Left why, _, _, _, _) -> pure (Left why)
    (_, Left why, _, _, _) -> pure (Left why)
    (_, _, Left why, _, _) -> pure (Left why)
    (_, _, _, Left why, _) -> pure (Left why)
    (_, _, _, _, Left why) -> pure (Left why)
    (Right bootBytes, Right depBytes, Right rtsEntries, Right nativeRaw, Right licensesRaw) -> do
      let nativeEntries = mapNativeEntries nativeRaw
          licenseEntries = mapLicenseEntries licensesRaw
      if not (optPrune opts)
        then pure $ do
          boot <- bootRaws bootBytes
          dep <- depRaws depBytes
          let combined = user ++ boot ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
              paths = map zerPath combined
          case length paths == Set.size (Set.fromList paths) of
            True -> Right ()
            False -> Left "executable jar: duplicate zip entry across assembly sources"
          mapM_ (checkClassPlacement . zerPath) combined
          writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined
        else
          if optPureHaskellPrune opts
            then do
              storedBytesRes <- readRepoFile storedJarPath
              case storedBytesRes of
                Left why -> pure (Left why)
                Right storedBytes ->
                  pure (assemblePrunedPureHaskell bootBytes storedBytes depBytes user rtsEntries nativeEntries licenseEntries)
            else assemblePrunedFast bootBytes storedJarPath depBytes user rtsEntries nativeEntries licenseEntries

assemblePrunedFast
  :: BS.ByteString -> FilePath -> BS.ByteString
  -> [ZipEntryRaw] -> [ZipEntryRaw] -> [ZipEntryRaw] -> [ZipEntryRaw]
  -> IO (Either String BS.ByteString)
assemblePrunedFast bootBytes storedJarPath depBytes user rtsEntries nativeEntries licenseEntries = do
  case writeJarRaw user of
    Left why -> pure (Left ("executable jar: cannot serialize user entries: " ++ why))
    Right userZipBytes -> do
      prunedRes <- try (BS.pruneStoredLinksZip bootBytes storedJarPath userZipBytes)
        :: IO (Either IOException BS.ByteString)
      case prunedRes of
        Left err -> pure (Left ("executable jar: metadata prune refused: " ++ show err))
        Right prunedZipBytes -> pure $ do
          bootEntries <- bootRaws bootBytes
          dep <- depRaws depBytes
          prunedRaws <- readZipEntriesRaw prunedZipBytes
          let (userKept, _) = partitionLinkJson user
              (bootKept, _) = partitionLinkJson bootEntries
              combined = userKept ++ bootKept ++ prunedRaws ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
              paths = map zerPath combined
          case length paths == Set.size (Set.fromList paths) of
            True -> Right ()
            False -> Left "executable jar: duplicate zip entry across pruned assembly sources"
          mapM_ (checkClassPlacement . zerPath) combined
          writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined

assemblePrunedPureHaskell
  :: BS.ByteString -> BS.ByteString -> BS.ByteString
  -> [ZipEntryRaw] -> [ZipEntryRaw] -> [ZipEntryRaw] -> [ZipEntryRaw]
  -> Either String BS.ByteString
assemblePrunedPureHaskell bootBytes storedBytes depBytes user rtsEntries nativeEntries licenseEntries = do
  bootEntries <- bootRaws bootBytes
  storedEntries <- readZipEntriesRaw storedBytes
  dep <- depRaws depBytes
  let storedLinks = [(zerPath e, zerPayload e) | e <- storedEntries]
      (userKept, userLinkEntries) = partitionLinkJson user
      (bootKept, _) = partitionLinkJson bootEntries
      userLinks = [(zerPath e, zerPayload e) | e <- userLinkEntries]
      linkPaths = map fst storedLinks ++ map fst userLinks
      linkPayloads = map snd storedLinks ++ map snd userLinks
  entryVal <- case [zerPayload e | e <- userKept, zerPath e == "META-INF/ghcjvm/entry.json"] of
    [payload] -> parseStoredJson "META-INF/ghcjvm/entry.json" payload
    _ -> Left "executable jar: pruned assembly needs exactly one META-INF/ghcjvm/entry.json"
  linkVals <- mapM (uncurry parseStoredJson) (zip linkPaths linkPayloads)
  plan <- Prune.planMetadataPrune entryVal linkVals
  prunedRaws <- mapM (uncurry prunedStoredRaw) (zip linkPaths (Prune.prunedLinks plan))
  let combined = userKept ++ bootKept ++ prunedRaws ++ rtsEntries ++ dep ++ nativeEntries ++ licenseEntries
  writeJarWithManifestRaw (Just jarMainClass) manifestExtras combined

-- | Maximum worker request line length (1 MiB): longer lines
-- refuse instead of accumulating unbounded input.
maxWorkerLineLen :: Int
maxWorkerLineLen = 1048576

-- | Split a worker request line on tabs.
-- Format: @<OUT.jar>\\t<IN.jstg>[\\t<IN.jstg>...]@.
splitWorkerLine :: String -> [String]
splitWorkerLine [] = [""]
splitWorkerLine s = case break (== '\t') s of
  (field, []) -> [field]
  (field, _ : rest) -> field : splitWorkerLine rest

-- | Single-line refusal text: control characters become spaces and
-- the message is bounded, so one bad request can never break the
-- line framing for the next one.
sanitizeWorkerMsg :: String -> String
sanitizeWorkerMsg = take 1000 . map clean
  where
    clean c
      | isControl c = ' '
      | otherwise = c

-- | Persistent worker request/response loop (Wave 18 Track W18-2a):
-- serve many @.jstg -> .jar@ compilations in one warm process,
-- without JVM\/RTS cold-start per module. Stdin carries one
-- tab-framed request per line; stdout carries one @OK \<bytes>@ or
-- @ERR \<message>@ line per request; EOF ends the loop. A failure in
-- one request never poisons the next: every line compiles through
-- the same 'compileToJarBytes' path as one-shot mode.
runWorkerLoop :: WorkerOptions -> IO ()
runWorkerLoop wopts = do
  case verifySelfHostedGraph of
    Left why -> do
      hPutStrLn stderr ("ghc-on-jvm: self-hosted compiler: " ++ why)
      exitFailure
    Right () -> do
      hSetBuffering stdin LineBuffering
      hSetBuffering stdout LineBuffering
      loop
  where
    loop :: IO ()
    loop = do
      eofRes <- try (hIsEOF stdin) :: IO (Either IOException Bool)
      case eofRes of
        Left _ -> exitSuccess
        Right True -> exitSuccess
        Right False -> do
          lineRes <- try (hGetLine stdin) :: IO (Either IOException String)
          case lineRes of
            Left _ -> exitSuccess
            Right line -> do
              resp <- serveWorkerLine wopts line
              outRes <- try (hPutStrLn stdout resp >> hFlush stdout)
                :: IO (Either IOException ())
              case outRes of
                Left _ -> exitSuccess
                Right () -> loop

-- | Serve one worker request line.
serveWorkerLine :: WorkerOptions -> String -> IO String
serveWorkerLine wopts line
  | length line > maxWorkerLineLen = return "ERR request line too long"
  | otherwise = case splitWorkerLine line of
      [] -> return "ERR empty request"
      [_] -> return "ERR missing inputs"
      (out : inputs)
        | null out -> return "ERR empty output path"
        | any null inputs -> return "ERR empty input path"
        | any (any isControl) (out : inputs) -> return "ERR bad path"
        | not (all isJstgPath inputs) -> return "ERR unsupported input"
        | otherwise -> do
            jarRes <- compileToJarBytes CliOptions
              { optOutJar = Just out
              , optPrune = woPrune wopts
              , optPureHaskellPrune = woPureHaskellPrune wopts
              , optOptLevel = woOptLevel wopts
              , optRepoRoot = woRepoRoot wopts
              , optDocHash = woDocHash wopts
              , optSrcHash = woSrcHash wopts
              , optInputs = inputs
              }
            case jarRes of
              Left why -> return ("ERR " ++ sanitizeWorkerMsg why)
              Right jarBytes -> do
                writeRes <- try (BS.writeFile out jarBytes)
                  :: IO (Either IOException ())
                case writeRes of
                  Left err ->
                    return ("ERR cannot write output: " ++ sanitizeWorkerMsg (show err))
                  Right () -> return ("OK " ++ show (BS.length jarBytes))

main :: IO ()
main = do
  rawArgs <- getArgs
  case parseCliArgs rawArgs of
    Left why -> do
      hPutStrLn stderr ("ghc-on-jvm: " ++ why)
      exitFailure
    Right ModeVersion -> do
      putStrLn versionBanner
      exitSuccess
    Right ModeHelp -> do
      putStr usageBanner
      exitSuccess
    Right (ModeWorker wopts) ->
      runWorkerLoop wopts
    Right (ModeCompile opts) -> do
      let outPath = case optOutJar opts of
            Just p -> p
            Nothing -> defaultOutJar (optInputs opts)
      jarResult <- case verifySelfHostedGraph of
        Left why -> pure (Left ("self-hosted compiler: " ++ why))
        Right () -> compileToJarBytes opts
      case jarResult of
        Left why -> do
          hPutStrLn stderr ("ghc-on-jvm: " ++ why)
          exitFailure
        Right jarBytes -> do
          writeRes <- try (BS.writeFile outPath jarBytes) :: IO (Either IOException ())
          case writeRes of
            Left err -> do
              hPutStrLn stderr ("ghc-on-jvm: cannot write " ++ outPath ++ ": " ++ show err)
              exitFailure
            Right () -> exitSuccess
