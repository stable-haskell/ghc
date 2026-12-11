-- SPDX-License-Identifier: Apache-2.0
-- | Standalone CLI: @artifact-abi-tool stamp | stamp-json | verify | diff | plan-reuse@.
--
-- * @stamp --repo ROOT --wire SCHEMA --epoch LABEL MOD.jstg.json OUT@: stamp
--   a real @.jstg.json@ document with layers extracted from the live
--   @Abi.java@ contract plus the document interface hash, and write the
--   binary envelope.
-- * @stamp-json ...@: same, but writes canonical JSON instead of binary.
-- * @verify ENVELOPE [EXPECTED.json]@: unwrap, verify integrity, and
--   optionally refuse link mismatches against an expected stamp.
-- * @diff A.json B.json@: report per-layer SAME\/DIFFER.
-- * @plan-reuse --repo ROOT --wire SCHEMA --epoch LABEL DIR@: scan a
--   directory of @.jstg.json@ modules and compare legacy vs @--reuse-abi@
--   rebuild counts under a changed compiler binary hash.
module Main (main) where

import qualified AbiReusePlanner as Planner
import qualified ArtifactAbi as ABI
import qualified Data.ByteString as B
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Jstg.Ast as Ast
import qualified RepoAbiExtractor as Ext
import System.Directory (listDirectory)
import System.Environment (getArgs, getProgName)
import System.Exit (exitFailure)
import System.FilePath (takeExtension, (</>))
import System.IO (hPutStrLn, stderr)

-- | Parsed @stamp@\/@plan-reuse@ options.
data StampOptions = StampOptions
  { optRepo :: FilePath
  , optWire :: String
  , optEpoch :: String
  } deriving (Show)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("stamp" : rest) -> do
      (options, positional) <- parseStampOptions rest
      case positional of
        [input, output] -> runStamp options input output False
        _ -> usageFail
    ("stamp-json" : rest) -> do
      (options, positional) <- parseStampOptions rest
      case positional of
        [input, output] -> runStamp options input output True
        _ -> usageFail
    ("verify" : envelope : rest) -> runVerify envelope rest
    ("diff" : first : second : _) -> runDiff first second
    ("plan-reuse" : rest) -> do
      (options, positional) <- parseStampOptions rest
      case positional of
        [dir] -> runPlanReuse options dir
        _ -> usageFail
    _ -> usageFail

-- | Parse @--repo\/--wire\/--epoch@ flags; remaining args are positional.
parseStampOptions :: [String] -> IO (StampOptions, [String])
parseStampOptions args = go args defaultOptions []
  where
    defaultOptions = StampOptions { optRepo = ".", optWire = "jstg-2.2", optEpoch = "epoch-zero" }
    go [] options positional = return (options, reverse positional)
    go ("--repo" : root : rest) options positional =
      go rest (options { optRepo = root }) positional
    go ("--wire" : schema : rest) options positional =
      go rest (options { optWire = schema }) positional
    go ("--epoch" : epoch : rest) options positional =
      go rest (options { optEpoch = epoch }) positional
    go (flag : _) _ _
      | hasPrefix "--" flag = do
          hPutStrLn stderr ("unknown flag: " ++ flag)
          exitFailure
    go (positional : rest) options positionals =
      go rest options (positional : positionals)
    -- Single-pass prefix test: the old version ran 'length', then
    -- 'take', then '(==)' (three traversals of the prefix).
    hasPrefix [] _ = True
    hasPrefix _ [] = False
    hasPrefix (p : ps) (c : cs) = p == c && hasPrefix ps cs

-- | Usage text, hoisted out of the failure path so it is built
-- once per process instead of per call.
usageLines :: [String]
usageLines =
  [ "  stamp --repo ROOT --wire SCHEMA --epoch LABEL IN.jstg.json OUT"
  , "  stamp-json --repo ROOT --wire SCHEMA --epoch LABEL IN.jstg.json OUT.json"
  , "  verify ENVELOPE [EXPECTED.json]"
  , "  diff A.json B.json"
  , "  plan-reuse --repo ROOT --wire SCHEMA --epoch LABEL DIR"
  ]

-- | Print usage and exit non-zero.
usageFail :: IO a
usageFail = do
  prog <- getProgName
  hPutStrLn stderr ("usage: " ++ prog ++ " stamp|stamp-json|verify|diff|plan-reuse ...");
  mapM_ (hPutStrLn stderr) usageLines
  exitFailure

-- | Parse a backend lane flag.
parseBackend :: String -> IO ABI.TargetBackend
parseBackend name = case name of
  "jvm25" -> return ABI.TargetJvm25
  "clr10" -> return ABI.TargetClr10
  "llvmbc" -> return ABI.TargetLlvmBc
  "native-arm64" -> return ABI.TargetNativeArm64
  "native-x86_64" -> return ABI.TargetNativeX86_64
  "native-arm32" -> return ABI.TargetNativeArm32
  _ -> do
    hPutStrLn stderr ("unknown backend: " ++ name)
    exitFailure

-- | Load live calling\/RTS layer hashes for a backend from @Abi.java@.
loadLiveLayers ::
  StampOptions
  -> ABI.TargetBackend
  -> IO (B.ByteString, B.ByteString)
loadLiveLayers options _backend = do
  parsed <- Ext.readAbiJavaAt (optRepo options)
  case parsed of
    -- Fail closed (INV-COMP-008): a fabricated fallback descriptor hash
    -- is a forged fingerprint. An unreadable or unparseable Abi.java
    -- contract refuses to stamp or plan instead of inventing layers.
    Left err -> hPutStrLn stderr ("refusing to stamp: " ++ err) >> exitFailure
    Right consts ->
      return
        ( Ext.extractCallingAndClosure consts
        , Ext.extractRtsAndPrimop consts
        )

-- | Stamp one document (binary envelope or canonical JSON).
runStamp :: StampOptions -> FilePath -> FilePath -> Bool -> IO ()
runStamp options input output asJson = do
  parsed <- Ext.readAstDocFile input
  doc <- case parsed of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right doc -> return doc
  backend <- parseBackend "jvm25"
  (calling, rts) <- loadLiveLayers options backend
  let abi =
        Ext.stampDocAbi
          (ABI.TargetProfileId "ghc-9.14" backend ABI.Bits64 ABI.ProfilePure)
          (ABI.wireSchemaHash (optWire options))
          calling
          rts
          doc
          (ABI.epochOf (optEpoch options))
  if asJson
    then writeFile output (ABI.artifactAbiToJson abi)
    else case ABI.wrapArtifactWithAbi abi (ABI.utf8Bytes (show doc)) of
      Left err -> hPutStrLn stderr err >> exitFailure
      Right envelope -> B.writeFile output envelope

-- | Verify one envelope, optionally against an expected stamp.
runVerify :: FilePath -> [String] -> IO ()
runVerify envelope extra = do
  bytes <- B.readFile envelope
  case ABI.unwrapArtifactWithAbi bytes of
    Left err -> hPutStrLn stderr err >> exitFailure
    Right (abi, _) -> case extra of
      [] -> putStrLn ("OK " ++ ABI.artifactAbiToJson abi)
      (expectedPath : _) -> do
        content <- readFile expectedPath
        case ABI.artifactAbiFromJson content of
          Left err -> hPutStrLn stderr err >> exitFailure
          Right expected -> case ABI.checkLinkCompatible expected abi of
            Left mismatch ->
              hPutStrLn
                stderr
                ( "REFUSED "
                    ++ ABI.mismatchLayer mismatch
                    ++ ": "
                    ++ ABI.mismatchDetail mismatch
                )
                >> exitFailure
            Right () -> putStrLn ("OK " ++ ABI.artifactAbiToJson abi)

-- | Report per-layer SAME\/DIFFER between two JSON stamps.
runDiff :: FilePath -> FilePath -> IO ()
runDiff firstPath secondPath = do
  firstContent <- readFile firstPath
  secondContent <- readFile secondPath
  first <- case ABI.artifactAbiFromJson firstContent of
    Left err -> hPutStrLn stderr ("left: " ++ err) >> exitFailure
    Right abi -> return abi
  second <- case ABI.artifactAbiFromJson secondContent of
    Left err -> hPutStrLn stderr ("right: " ++ err) >> exitFailure
    Right abi -> return abi
  report "target" (show (ABI.abiTarget first) == show (ABI.abiTarget second))
  report "wire" (ABI.abiWireSchemaHash first == ABI.abiWireSchemaHash second)
  report "calling" (ABI.abiCallingAndClosureHash first == ABI.abiCallingAndClosureHash second)
  report "rts" (ABI.abiRtsAndPrimopHash first == ABI.abiRtsAndPrimopHash second)
  report "interface" (ABI.abiExportedInterfaceHash first == ABI.abiExportedInterfaceHash second)
  report "epoch" (ABI.abiBackendEpoch first == ABI.abiBackendEpoch second)
  where
    report layer same = putStrLn (layer ++ ": " ++ (if same then "SAME" else "DIFFER"))

-- | Content fingerprint of a document's SCC digests: identical documents
-- share an H_sem under any scan order or file name, and distinct
-- documents never collide by index coincidence.
hsemOf :: Ast.AstDoc -> B.ByteString
hsemOf doc =
  ABI.hashText
    (concatMap (\(label, digest) -> label ++ ":" ++ ABI.toHex digest ++ ";") (Ext.sccDigestsOf doc))

-- | Scan a directory and compare legacy vs reuse rebuild counts. Fails
-- closed (INV-COMP-008) when any scanned module does not parse: a
-- partial scan planned as a complete one is a silent fingerprint hole.
runPlanReuse :: StampOptions -> FilePath -> IO ()
runPlanReuse options dir = do
  entries <- listDirectory dir
  -- Sorted scan order: module identities and content digests below must
  -- not depend on filesystem enumeration order.
  let modules = sort [dir </> entry | entry <- entries, takeExtension entry == ".json"]
  results <- mapM Ext.readAstDocFile modules
  let failures = [err | Left err <- results]
  case failures of
    [] -> return ()
    _ -> do
      mapM_ (hPutStrLn stderr . ("refusing to plan-reuse: " ++)) failures
      exitFailure
  let okDocs = [doc | Right doc <- results]
  backend <- parseBackend "jvm25"
  (calling, rts) <- loadLiveLayers options backend
  let target = ABI.TargetProfileId "ghc-9.14" backend ABI.Bits64 ABI.ProfilePure
      indexed = zip [0 :: Int ..] okDocs
      modName index = "boot-mod-" ++ show index
      abiOf doc =
        Ext.stampDocAbi
          target
          (ABI.wireSchemaHash (optWire options))
          calling
          rts
          doc
          ABI.epochZero
      cache =
        Map.fromList
          [ ( modName index
              , Planner.CachedArtifact
                  { Planner.caModule = modName index
                  , Planner.caArtifactAbi = abiOf doc
                  , Planner.caHsem = hsemOf doc
                  , Planner.caHmstg = ABI.hashText (show doc)
                  , Planner.caBackendEpoch = ABI.epochZero
                  , Planner.caCompilerBinaryHash = "old-ghc-binary"
                  }
              )
            | (index, doc) <- indexed
            ]
      graph =
        Planner.DependencyGraph
          (Map.fromList [(modName index, []) | (index, _) <- indexed])
      iface = Map.map (ABI.abiExportedInterfaceHash . Planner.caArtifactAbi) cache
      newStamp =
        Planner.CompilerBuildStamp
          { Planner.cbCompilerBinaryHash = "new-ghc-binary"
          , Planner.cbTarget = target
          , Planner.cbWireSchemaHash = ABI.wireSchemaHash (optWire options)
          , Planner.cbCallingAndClosureHash = calling
          , Planner.cbRtsAndPrimopHash = rts
          , Planner.cbPerModuleInterface = iface
          , Planner.cbBackendEpoch = ABI.epochOf (optEpoch options)
          }
      legacy = Planner.planRebuild Planner.ModeStrictLegacy newStamp cache graph
      reuse = Planner.planRebuild Planner.ModeReuseAbi newStamp cache graph
  putStrLn ("modules: " ++ show (Map.size cache))
  putStrLn ("legacy-recompile: " ++ show (Planner.planRecompileCount legacy))
  putStrLn ("reuse-recompile: " ++ show (Planner.planRecompileCount reuse))
  putStrLn ("reuse-reused: " ++ show (Planner.planReusedCount reuse))
  -- 'keysSet' reads the key set directly instead of materializing a
  -- list and re-inserting it into a set.
  putStrLn ("boot-set-size: " ++ show (Set.size (Map.keysSet cache)))
