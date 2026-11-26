-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused real-filesystem tests of the PUBLIC collection-sidecar writer.
-- Run the compiled Check with ONE absolute caller-owned writable output
-- parent. It exclusively creates a child and uses the existing bracket /
-- removeDirectoryRecursive IO-test setup; no checkout or preexisting child
-- is reused. The caller supervises CPU/memory/wall time and denies network.
--
-- Depends on SourceToJar's frozen public seams in 417b24a25ccc711cd620dfb031e5a90b361abed9
-- (SourceToJar.hs SHA256 ee3d3861ed761de34b044520640547a3344df274635d35cf1165bdc153e99a6b),
-- and opaque PlanPair APIs from cebd068b. Import the actual modules; never
-- copy a writer or substitute a stub. This file's base predates that driver
-- commit: the assembled build must include it and the existing full imports.
--
-- Twenty-six controls:6 path +2 setup +6 fresh/exclusive +1 Unicode +
-- 5 single-object +4 plural-object +1 missing-parent +1 owned-cleanup.
-- Existing single file/dir/link/dangling/mode000 objects MUST refuse without
-- creating a plural sidecar; plural O_EXCL collisions preserve their objects.
-- Exact canonical UTF-8 bytes have no added BOM/newline. No tools are launched.
-- This does NOT prove final JAR replay/atomic publication or races with an
-- unowned concurrent writer. Compile and IO execution remain UNRUN until
-- Root's assembled, leased strict Check batch; no runtime result is invented.
module Main (main) where

import Control.Exception (IOException, bracket, try)
import Data.Bits ((.&.))
import Data.List (sort)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Jstg.Json (JVal (..), parseJson)
import PlanCollection (PlanPair, encodePlanPair, makePlanPair, pairPlans)
import PlanModel
import SourceToJar (planCollectionSidecarFor, writePlanPairSidecar)
import System.Directory
  ( createDirectory, doesDirectoryExist, listDirectory, removeDirectoryRecursive )
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>), isAbsolute)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stderr, stdout, hPutStrLn)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files
  ( FileStatus, createSymbolicLink, deviceID, fileID, fileMode, getSymbolicLinkStatus, isDirectory
  , isRegularFile, isSymbolicLink, readSymbolicLink, setFileMode )

type Check = (String, Bool)

declaredCount :: Int
declaredCount = 26

base :: String -> String -> Plan
base name label = Plan worker (MethodRef "hs/main/Main" label) doc src
  exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2,
   OLLoad 2,OLStore 4,OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
  (Admission worker doc src planGate)
  where
    worker = WorkerIdent "main" "Main" name "v"
    doc = replicate 64 'a'
    src = replicate 64 'b'

first, second :: Plan
first = base "first" "b2"
second = base "second" "b10"

pair :: PlanPair
pair = requirePair [second, first]

requirePair :: [Plan] -> PlanPair
requirePair plans = case makePlanPair plans of
  Right value -> value
  Left why -> error ("invalid test pair: " ++ why)

encoded :: PlanPair -> String
encoded value = case encodePlanPair value of
  Right text -> text
  Left why -> error ("opaque test pair encoding failed: " ++ why)

-- Independent OUTER lexical expectation. These two encodePlan texts are
-- ASCII: Haskell's string show escapes only their quotes/backslashes, exactly
-- the collection JSON-string grammar. Unicode has a separate strict leg.
expectedText :: String
expectedText = "{\"method_plan_collection_schema\":1,\"plans\":["
  ++ show (encodePlan first) ++ "," ++ show (encodePlan second) ++ "]}"

utf8 :: String -> BS.ByteString
utf8 = Encoding.encodeUtf8 . Text.pack

refused :: Either String () -> Bool
refused (Left why) = not (null why)
refused (Right ()) = False

absent :: FilePath -> IO Bool
absent path = do
  status <- try (getSymbolicLinkStatus path) :: IO (Either IOException FileStatus)
  case status of
    Right _ -> return False
    Left err | isDoesNotExistError err -> return True
             | otherwise -> ioError err

pureChecks :: [Check]
pureChecks =
  [("path with spaces",planCollectionSidecarFor "/owned stage/jstg/Main.jstg.json"
      == "/owned stage/jstg/Main.plans.json")
  ,("distinct per document",planCollectionSidecarFor "/owned/Dep.jstg.json" == "/owned/Dep.plans.json")
  ,("nonstandard suffix appends",planCollectionSidecarFor "/owned/notes.txt" == "/owned/notes.txt.plans.json")
  ,("suffix must be terminal",planCollectionSidecarFor "/owned/Main.jstg.json.extra"
      == "/owned/Main.jstg.json.extra.plans.json")
  ,("directory suffix untouched",planCollectionSidecarFor "/owned.jstg.json/Main.jstg.json"
      == "/owned.jstg.json/Main.plans.json")
  ,("only final repeated suffix replaced",planCollectionSidecarFor "/owned/Main.jstg.json.jstg.json"
      == "/owned/Main.jstg.json.plans.json")
  ,("setup has valid sorted members",all ((== Right ()) . validatePlan) [first, second]
      && pairPlans pair == [first, second])
  ,("independent canonical outer bytes",encoded pair == expectedText)]

freshLeg :: FilePath -> IO [Check]
freshLeg root = do
  let dir = root </> "fresh pair with spaces"
      doc = dir </> "Main.jstg.json"
      plural = dir </> "Main.plans.json"
      single = dir </> "Main.plan.json"
      replacement = requirePair [base "different valid worker" "b2", second]
  createDirectory dir
  written <- writePlanPairSidecar doc pair
  bytes <- BS.readFile plural
  noSingle <- absent single
  again <- writePlanPairSidecar doc replacement
  kept <- BS.readFile plural
  entries <- listDirectory dir
  return
    [("fresh exclusive creation",written == Right ())
    ,("exact canonical UTF8 no BOM or newline",bytes == utf8 expectedText)
    ,("exact unchanged member strings",parseJson (Text.unpack (Encoding.decodeUtf8 bytes))
        == Right (JObj [("method_plan_collection_schema",JNum "1"),
                       ("plans",JArr [JStr (encodePlan first),JStr (encodePlan second)])]))
    ,("no single sidecar created",noSingle)
    ,("different valid pair cannot overwrite",encoded replacement /= expectedText
        && refused again && kept == bytes)
    ,("only plural artifact created",entries == ["Main.plans.json"])]

unicodeLeg :: FilePath -> IO Check
unicodeLeg root = do
  let dir = root </> "unicode"
      value = requirePair [base "lambda λ face 😀 / quote\" backslash\\" "b2",second]
      expected = utf8 (encoded value)
  createDirectory dir
  written <- writePlanPairSidecar (dir </> "Main.jstg.json") value
  bytes <- BS.readFile (dir </> "Main.plans.json")
  return ("strict raw scalar Unicode bytes",written == Right () && bytes == expected
    && utf8 "λ" `BS.isInfixOf` bytes && utf8 "😀" `BS.isInfixOf` bytes
    && Encoding.decodeUtf8' bytes == Right (Text.pack (encoded value)))

data ObjectKind = Regular | Directory | Link | Dangling | Unreadable deriving (Eq,Show)

collisionCases :: [(String,Bool,ObjectKind)]
collisionCases =
  [("single file",True,Regular),("single directory",True,Directory)
  ,("single symlink",True,Link),("single dangling symlink",True,Dangling)
  ,("single mode000 file",True,Unreadable)
  ,("plural file",False,Regular),("plural directory",False,Directory)
  ,("plural symlink",False,Link),("plural dangling symlink",False,Dangling)]

-- Literal independent sidecar names prevent a common wrong derivation in
-- writer+test from satisfying the collision legs. Every target is owned.
collisionLeg :: FilePath -> (String,Bool,ObjectKind) -> IO Check
collisionLeg root (label, singleObject, kind) = do
  let dir = root </> label
      doc = dir </> "Main.jstg.json"
      blockedName = if singleObject then "Main.plan.json" else "Main.plans.json"
      blocked = dir </> blockedName
      other = dir </> (if singleObject then "Main.plans.json" else "Main.plan.json")
      target = dir </> "target.bin"
      child = blocked </> "kept.bin"
      sentinel = BS.pack [0,10,255,65]
  createDirectory dir
  case kind of
    Regular -> BS.writeFile blocked sentinel
    Directory -> createDirectory blocked >> BS.writeFile child sentinel
    Link -> BS.writeFile target sentinel >> createSymbolicLink target blocked
    Dangling -> createSymbolicLink target blocked
    Unreadable -> BS.writeFile blocked sentinel >> setFileMode blocked 0o000
  before <- getSymbolicLinkStatus blocked
  result <- writePlanPairSidecar doc pair
  status <- getSymbolicLinkStatus blocked
  preserved <- case kind of
    Regular -> do
      bytes <- BS.readFile blocked
      return (isRegularFile status && bytes == sentinel)
    Directory -> do
      bytes <- BS.readFile child
      entries <- listDirectory blocked
      return (isDirectory status && entries == ["kept.bin"] && bytes == sentinel)
    Link -> do
      spelling <- readSymbolicLink blocked
      bytes <- BS.readFile target
      return (isSymbolicLink status && spelling == target && bytes == sentinel)
    Dangling -> do
      spelling <- readSymbolicLink blocked
      noTarget <- absent target
      return (isSymbolicLink status && spelling == target && noTarget)
    Unreadable -> do
      let modeUnchanged = fileMode status .&. 0o777 == 0
      setFileMode blocked 0o600
      bytes <- BS.readFile blocked
      return (isRegularFile status && modeUnchanged && bytes == sentinel)
  noOther <- absent other
  entries <- listDirectory dir
  let unchangedObject = fileID before == fileID status && deviceID before == deviceID status
        && fileMode before == fileMode status
      expectedEntries = blockedName : ["target.bin" | kind == Link]
  return (label ++ " refuses and preserves object",refused result && preserved && noOther
    && unchangedObject && sort entries == sort expectedEntries)

missingParentLeg :: FilePath -> IO Check
missingParentLeg root = do
  let missing = root </> "no such parent"
  result <- writePlanPairSidecar (missing </> "Main.jstg.json") pair
  noParent <- absent missing
  return ("missing parent refuses without creating directories",refused result && noParent)

ioChecks :: FilePath -> IO [Check]
ioChecks root = do
  fresh <- freshLeg root
  unicode <- unicodeLeg root
  collisions <- mapM (collisionLeg root) collisionCases
  missing <- missingParentLeg root
  return (fresh ++ [unicode] ++ collisions ++ [missing])

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  case args of
    [parent] | isAbsolute parent -> do
      parentExists <- doesDirectoryExist parent
      if not parentExists then usage else do
        let owned = parent </> "source-to-jar-pair-sidecar-check"
        -- createDirectory is exclusive: an acquisition failure never enters
        -- cleanup and never removes an existing directory or symlink.
        checks <- bracket (createDirectory owned >> return owned)
          removeDirectoryRecursive ioChecks
        removed <- absent owned
        let allChecks = pureChecks ++ checks ++ [("owned output removed",removed)]
            failures = [label | (label,ok) <- allChecks, not ok]
        mapM_ (\(label,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ label)) allChecks
        if length allChecks /= declaredCount || not (null failures)
          then do
            hPutStrLn stderr ("SourceToJarPairSidecarCheck failed: " ++ show failures
              ++ "; actual controls=" ++ show (length allChecks))
            exitFailure
          else putStrLn ("SourceToJarPairSidecarCheck: " ++ show declaredCount ++ " controls passed")
    _ -> usage
  where
    usage = hPutStrLn stderr "usage: SourceToJarPairSidecarCheck ABSOLUTE_OWNED_OUTPUT_PARENT" >> exitFailure
