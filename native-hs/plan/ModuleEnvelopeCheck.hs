-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the native finished-module envelope
-- producer: the real Hello fixture admits to five methods with the
-- pinned tables, entry record and manifest rows, every method
-- matches its committed tail vector field-wise (the vectors pin a
-- synthetic source marker, so the source hash is compared against
-- the real input file digest instead), the envelope bytes carry
-- canonical sorted key order, and each refusal axis fails loudly:
-- a non-Hello inventory, a missing @:Main.main@ entry, an
-- admission-breaking byte tamper, an admission-preserving byte
-- tamper that no longer matches the carried digest, a dead-end
-- closure (still declined fail-closed by the narrow Hello tail
-- lane), a dead-end external (admitted: a bottoming callee is an
-- ordinary callable), a constructor tag disagreeing with its tycon
-- table, and an oversize input. The document-driven
-- admission route is pinned alongside the Hello path: a duplicated
-- inventory refuses as an invalid document at the admission gate,
-- and a document whose declared operators leave the admitted triple
-- selects the generic collection route and refuses as an
-- unsupported shape (refusal propagation: no envelope either way).
-- Reads the fixture document (first @argv@ entry, else the
-- repo-root-relative default below) and a source file (second
-- entry; without one a fixed synthetic source is hashed from
-- memory like any real input) through the bounded reader, hashing
-- the exact snapshot bytes that are parsed, plus the committed
-- tail vectors (third entry, else the default below); no vectors
-- or oracles are touched and no JVM execution happens. An optional
-- @--write-envelope PATH@ pair emits the actual envelope JSON
-- bytes to the caller-given path after every check passes, so
-- Root chains real Haskell bytes into the Java consumer (no
-- independently invented cross-language fixture).
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Control.Monad (unless)
import Data.IORef (IORef, newIORef, readIORef)
import Data.Char (ord)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod
  , InfoKind (Function, Thunk)
  , encodeFinishedMethod
  , fmBinding
  , fmCode
  , fmDescriptor
  , fmDocHash
  , fmInfos
  , fmMaxLocals
  , fmName
  , fmOwner
  , fmSrcHash
  , miKind
  , parseFinishedMethod
  )
import GHC.Clock (getMonotonicTime)
import Jstg.Ast
  ( AstArg (..)
  , AstBind (..)
  , AstBinder (..)
  , AstConstructor (..)
  , AstDoc (..)
  , AstExternal (..)
  , AstIdent (..)
  , AstItem (..)
  , AstLiteral (CharLiteral)
  , AstRhs (..)
  , AstRep (..)
  , ConstructorLayout (..)
  , Entity (..)
  , astConstructors
  , astExternals
  , astItems
  , binderIdent
  , readAstDoc
  )
import Jstg.Json (JVal (..), parseJson)
import ModuleCollection (binaryOwner)
import PlanModel (renderJson)
import ModuleEnvelope
  ( CloseEvidence (..)
  , Envelope (..)
  , EnvelopeRefusal (..)
  , LibraryEnvelope (..)
  , classifyAbandonedWriteClose
  , classifyCloseOutcome
  , encodeEnvelope
  , encodeLibraryEnvelope
  , encodeMainGroupInfo
  , hashFileBytes
  , hashInputArgs
  , hashInputArgsObserved
  , hashInputText
  , hashTotalMicros
  , maxInputBytes
  , produceEnvelope
  , produceEnvelopeNative
  , produceHelperEnvelope
  , readBoundedFile
  , refusalMessage
  )
import ModuleProduce (staticCharLiteral)
import ModuleScaffold
  ( expectedBindings
  , expectedDataBindings
  , expectedImports
  , expectedStatics
  , moduleIdentity
  , trNameSIdentity
  , voidIdentity
  )
import ModuleTailLower (tailDescriptor, tailMaxLocals, tailOwner)
import System.Directory (findExecutable, getTemporaryDirectory, removeFile)
import System.IO.Error (mkIOError, resourceVanishedErrorType)
import System.Environment (getArgs)
import System.Timeout (timeout)
import System.IO
  ( IOMode (WriteMode)
  , hClose
  , hPutStr
  , hSetEncoding
  , hSetNewlineMode
  , noNewlineTranslation
  , openFile
  , openTempFile
  , utf8
  )

main :: IO ()
main = do
  argv <- getArgs
  (positionals, mOut) <- extractWriteMode argv
  (docPath, srcPathM, vectorDir) <- case positionals of
    [] -> pure (defaultDoc, Nothing, defaultVectorDir)
    [doc] -> pure (doc, Nothing, defaultVectorDir)
    [doc, src] -> pure (doc, Just src, defaultVectorDir)
    [doc, src, dir] -> pure (doc, Just src, dir)
    _ -> ioError (userError ("usage: " ++ usageText))
  tool <- resolveTool
  (docText, docDigest) <- readAndHash tool docPath "doc"
  srcDigest <- case srcPathM of
    Just path -> snd <$> readAndHash tool path "source"
    Nothing -> hashText tool scratchSource "synthetic source"
  raw <- case parseJson docText of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right value -> pure value
  doc <- case readAstDoc raw of
    Left why -> ioError (userError ("hello fixture refused: " ++ why))
    Right parsed -> pure parsed
  env <- case produceEnvelope docDigest srcDigest doc of
    Left refusal -> ioError (userError ("envelope refused: " ++ refusalMessage refusal))
    Right produced -> pure produced
  positive env docDigest srcDigest vectorDir
  externalStaticKindControls doc docDigest srcDigest
  refusalRows doc docText docDigest srcDigest
  staticCharControls doc docDigest srcDigest
  multiProducerRows tool doc raw docDigest srcDigest
  nativeArgsModuleControls tool
  nativeLocalImportControls tool
  codecControls tool docText
  digestFailureControls
  case mOut of
    Nothing -> pure ()
    Just path -> writeEnvelopeBytes path (encodeEnvelope env)
  putStrLn "ModuleEnvelopeCheck: focused checks passed"

-- | Accepted invocation: three optional positionals plus one
-- optional @--write-envelope PATH@ pair in any position.
usageText :: String
usageText = "module-envelope-check [DOC [SRC [VECTORDIR]]] [--write-envelope PATH]"

-- | Split an optional @--write-envelope PATH@ pair out of the
-- argument list. Any other shape refuses with usage.
extractWriteMode :: [String] -> IO ([String], Maybe FilePath)
extractWriteMode argv = go argv [] Nothing
  where
    go [] positionals mOut = pure (reverse positionals, mOut)
    go ("--write-envelope" : path : rest) positionals Nothing
      | not (null path) = go rest positionals (Just path)
    go ("--write-envelope" : _) _ _ =
      ioError (userError ("usage: " ++ usageText))
    go (arg : rest) positionals mOut = go rest (arg : positionals) mOut

-- | Read one input through the bounded reader and hash the exact
-- snapshot bytes that were read: one open feeds both the parse
-- and the digest, so the carried digests are same-byte proof.
readAndHash :: FilePath -> FilePath -> String -> IO (String, String)
readAndHash tool path ctx = do
  outcome <- readBoundedFile path
  text <- case outcome of
    Left why -> ioError (userError ("input refused (" ++ ctx ++ " " ++ path ++ "): " ++ why))
    Right body -> pure body
  digest <- hashText tool text ctx
  pure (text, digest)

-- | Digest snapshot bytes through the pinned tool over stdin.
hashText :: FilePath -> String -> String -> IO String
hashText tool text ctx = do
  outcome <- hashInputText tool text
  case outcome of
    Left why -> ioError (userError ("digest refused (" ++ ctx ++ "): " ++ why))
    Right digest -> pure digest

-- | Emit the actual envelope bytes for Root to chain into the
-- Java consumer: explicit UTF-8, no trailing newline, matching
-- the CLI file bytes exactly. Runs only after every check above
-- passed, so a refusal never emits bytes.
writeEnvelopeBytes :: FilePath -> String -> IO ()
writeEnvelopeBytes path text = do
  outcome <- try (bracket (openFile path WriteMode) hClose writeBody)
    :: IO (Either IOException ())
  case outcome of
    Left err -> ioError (userError ("cannot write envelope bytes to " ++ path ++ ": " ++ show err))
    Right () -> pure ()
  where
    writeBody handle = hSetEncoding handle utf8 >> hPutStr handle text

defaultDoc :: FilePath
defaultDoc = "tests/e2e/fixtures-finished-method/hello-main.jstg.json"

defaultVectorDir :: FilePath
defaultVectorDir = "tests/e2e/fixtures-finished-method/hello-tail-methods"

-- | The actual installed local-module acceptance sources and their pinned
-- frontend snapshots. Main owns no CAF; Greeting owns its string CAF. Both
-- travel through the native producer, with exact cross-module identities.
nativeLocalImportControls :: FilePath -> IO ()
nativeLocalImportControls tool = do
  (entryRaw, entryDoc, entryDigest, entrySource) <- load "Main"
  (helperRaw, helperDoc, helperDigest, helperSource) <- load "Greeting"
  entry <- case produceEnvelopeNative entryDigest entrySource entryRaw entryDoc of
    Left refusal -> ioError (userError ("local Main refused: " ++ refusalMessage refusal))
    Right env -> pure env
  helper <- case produceHelperEnvelope helperDigest helperSource helperRaw helperDoc of
    Left refusal -> ioError (userError ("local Greeting refused: " ++ refusalMessage refusal))
    Right env -> pure env
  let greeting = LM.Identity "binding" "main" "Greeting" "greeting" "v" Nothing Nothing
      main1 = LM.Identity "binding" "main" "Main" "main1" "v" Nothing Nothing
      entryMethods = envMethods entry
      helperMethods = libMethods helper
  assert "local Main has a validated function-only method population"
    (not (null entryMethods) && all functionInfo entryMethods)
  assert "local Main carries no fake own CAF binding"
    (all ((/= LM.KindCaf) . LM.bindingKind) (envBindings entry))
  assert "local Main binds the actual imported Greeting CAF"
    (LM.StaticEntry greeting "caf" `elem` envStaticRows entry)
  assert "local Main runtime imports contain only its called functions in source order"
    (map LM.identName (envImports entry) == ["hPutStr2", "runMainIO1"])
  assert "local Main import arities remain logical while representations are physical"
    (map (\imp -> (LM.importArity imp, LM.importArgReps imp)) (envImportRows entry)
      == [(4, ["lifted", "lifted", "lifted"]), (2, ["lifted"])])
  assert "local Greeting runtime imports contain only unpackCString#"
    (map LM.identName (libImports helper) == ["unpackCString#"])
  assert "local Main main1 retains Greeting reachability"
    (case [row | row <- envBindings entry, LM.bindingId row == main1] of
      [row] -> greeting `elem` LM.bindingRefs row
      _ -> False)
  assert "local Main erases void# from imports and statics"
    (voidIdentity `notElem` envImports entry && voidIdentity `notElem` envStatics entry)
  assert "local Greeting retains exactly its real CAF"
    (case [row | row <- libBindings helper, LM.bindingKind row == LM.KindCaf] of
      [row] -> LM.bindingId row == greeting
      _ -> False)
  assert "local Greeting has one THUNK method"
    (length [info | method <- helperMethods, info <- fmInfos method, miKind info == Thunk] == 1)
  assert "local method provenance binds each exact document and source"
    (all (\m -> fmDocHash m == entryDigest && fmSrcHash m == entrySource) entryMethods
      && all (\m -> fmDocHash m == helperDigest && fmSrcHash m == helperSource) helperMethods)
  where
    functionInfo method = case fmInfos method of
      [info] -> miKind info == Function
      _ -> False
    load name = do
      let base = "tests/e2e/fixtures-finished-method/native-local-import/" ++ name
      (text, digest) <- readAndHash tool (base ++ ".jstg.json") ("local " ++ name ++ " document")
      (_, sourceDigest) <- readAndHash tool (base ++ ".hs") ("local " ++ name ++ " source")
      raw <- case parseJson text of
        Left why -> ioError (userError why)
        Right value -> pure value
      doc <- case readAstDoc raw of
        Left why -> ioError (userError why)
        Right value -> pure value
      pure (raw, doc, digest, sourceDigest)

-- | Preserve the installed CLI's actual generated program-arguments
-- document as an envelope regression. Its source contains one
-- recursive singleton group (the recursive list worker) and
-- reentrant workers with explicitly empty result representation
-- lists. Both are admitted as known shapes; envelope construction
-- then reports the separate nested-case boundary without changing
-- the source or falling back to another producer.
nativeArgsModuleControls :: FilePath -> IO ()
nativeArgsModuleControls tool = do
  (docText, docDigest) <- readAndHash tool nativeArgsDoc "args module document"
  (_, srcDigest) <- readAndHash tool nativeArgsSource "args module source"
  raw <- case parseJson docText of
    Left why -> ioError (userError ("args fixture refused: " ++ why))
    Right value -> pure value
  doc <- case readAstDoc raw of
    Left why -> ioError (userError ("args fixture refused: " ++ why))
    Right parsed -> pure parsed
  let recursiveGroups = [binds | AstBindGroup True binds <- astItems doc]
  assert "args fixture retains exactly one recursive singleton group"
    (case recursiveGroups of
      [[AstBind binder (AstClosure "reentrant" _ _ (_ : _) _ (Just []) Nothing)]] ->
        topName binder == "main2"
      _ -> False)
  case produceEnvelopeNative docDigest srcDigest raw doc of
    Left refusal -> assert "args metadata reaches the distinct nested-case producer boundary"
      (isUnsupported (Left refusal)
        && "nested case is outside the producer scope" `isInfixOf` refusalMessage refusal)
    Right env -> do
      assert "args fixture envelope declares Main" (envEntryModule env == "Main")
      assert "args fixture envelope keeps emitted bindings in source identity order"
        (map LM.bindingId (envBindings env) == map topId (astItems doc))
      let main2 = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
          worker = LM.Identity "binding" "main" "Main" "$wmain" "v" Nothing Nothing
      assert "args recursive worker keeps a self-reference"
        (case [row | row <- envBindings env, LM.bindingId row == main2] of
          [row] -> main2 `elem` LM.bindingRefs row
          _ -> False)
      assert "args void worker keeps its explicit empty result reps"
        (case [row | row <- envBindings env, LM.bindingId row == worker] of
          [row] -> LM.bindingResultReps row == Just []
          _ -> False)
  where
    nativeArgsDoc = "tests/e2e/fixtures-finished-method/native-args/Main.jstg.json"
    nativeArgsSource = "tests/e2e/fixtures-finished-method/native-args/Main.hs"
    topName binder = case binderIdent binder of
      AstIdent _ _ _ _ name _ _ -> name
    topId item = case item of
      AstString binder _ -> binderIdentity binder
      AstBindGroup _ (AstBind binder _ : _) -> binderIdentity binder
      _ -> error "args fixture has a top-level item without a binder"
    binderIdentity binder = case binderIdent binder of
      AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordinal ->
        LM.Identity "binding" unit modul name ns (fmap fromInteger ordinal) parent
      _ -> error "args fixture binder is not a named binding"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _ = False

isUnsupported :: Either EnvelopeRefusal a -> Bool
isUnsupported (Left (UnsupportedShape _)) = True
isUnsupported _ = False

isInvalid :: Either EnvelopeRefusal a -> Bool
isInvalid (Left (InvalidDocument _)) = True
isInvalid _ = False

-- Test-only tool lookup: the CLI under test takes the pinned tool
-- explicitly, but this pure check has no install record, so it
-- resolves @sha256sum@ from PATH and fails loudly when absent.
resolveTool :: IO FilePath
resolveTool = do
  tool <- findExecutable "sha256sum"
  case tool of
    Nothing -> ioError (userError "digest refused: sha256sum is not available on PATH")
    Just exe -> pure exe

-- | Digest of a file written by this check (a tampered snapshot):
-- the check wrote the exact bytes, so hashing the path binds
-- them; parsed snapshots instead hash the bytes they were read
-- as (see 'readAndHash').
mustHash :: FilePath -> IO String
mustHash path = do
  tool <- resolveTool
  outcome <- hashFileBytes tool path
  case outcome of
    Left why -> ioError (userError ("digest refused: " ++ why))
    Right digest -> pure digest

-- | Fixed synthetic source, hashed from memory like any real
-- input. Documented as synthetic (mirroring the vector
-- source-marker precedent): the digest binds the exact bytes the
-- envelope was built with, never an in-memory claim about a file.
scratchSource :: String
scratchSource =
  "module Main where\n\nmain :: IO ()\nmain = putStrLn \"Hello JVD!\"\n"

writeTempFile :: String -> String -> IO FilePath
writeTempFile template content = do
  tmp <- getTemporaryDirectory
  (path, handle) <- openTempFile tmp template
  hSetEncoding handle utf8
  hSetNewlineMode handle noNewlineTranslation
  hPutStr handle content
  hClose handle
  pure path

-- | Replace every occurrence of a nonempty needle. Callers pass
-- literals known to occur; a no-op replacement fails its row
-- through the accompanying inequality assertion.
replace :: String -> String -> String -> String
replace _ _ [] = []
replace needle replacement text@(first : rest)
  | needle `isPrefixOf` text = replacement ++ replace needle replacement (drop (length needle) text)
  | otherwise = first : replace needle replacement rest

positive :: Envelope -> String -> String -> FilePath -> IO ()
positive env docDigest srcDigest vectorDir = do
  assert "envelope doc hash equals the doc file digest" (envDocHash env == docDigest)
  assert "envelope source hash equals the source file digest" (envSrcHash env == srcDigest)
  assert "envelope admits five methods" (length (envMethods env) == 5)
  assert "envelope methods are b0..b4 in order"
    (map fmName (envMethods env) == ["b0", "b1", "b2", "b3", "b4"])
  assert "envelope bindings follow the five tail targets"
    (map fmBinding (envMethods env) == expectedBindings)
  mapM_ checkMethod (envMethods env)
  assert "envelope carries the callable triple" (envImports env == expectedImports)
  assert "envelope carries the statics quadruple" (envStatics env == expectedStatics)
  assert "envelope carries the six data bindings in order"
    (envDataBindings env == expectedDataBindings)
  assert "envelope entry is :Main.main" (envEntry env == entryIdent)
  assert "envelope entry declares Main" (envEntryModule env == "Main")
  assert "envelope entry label is 4" (envEntryLabel env == 4)
  assert "envelope manifest carries eleven bindings" (length (envBindings env) == 11)
  assert "envelope manifest carries three imports" (length (envImportRows env) == 3)
  assert "envelope manifest carries four statics" (length (envStaticRows env) == 4)
  assert "envelope manifest carries three constructors" (length (envCtors env) == 3)
  assert "envelope manifest carries three static defs" (length (envStaticDefs env) == 3)
  assert "envelope manifest rows match the admitted document" (envBindings env == expectedRows)
  assert "envelope import rows match the admitted calls" (envImportRows env == expectedImportRows)
  assert "envelope static rows pin the table" (envStaticRows env == expectedStaticRows)
  assert "envelope static kinds mirror staticVal"
    (map LM.staticEntryKind (envStaticRows env) == ["addr", "caf", "caf", "binding"])
  assert "envelope constructors match the declaration" (envCtors env == expectedCtors)
  assert "envelope static defs match the document cells" (envStaticDefs env == expectedStaticDefs)
  checkMain3Bytes env
  mapM_ (checkVector vectorDir srcDigest) (envMethods env)
  checkEnvelopeOrder (encodeEnvelope env)
  checkMainGroupEncoding

-- | Static kinds for external references follow the exact source
-- declaration. A nullary thunk is a CAF; a positive-arity thunk and
-- an ordinary function remain bindings. The constructor worker row
-- in the primary fixture remains pinned independently by
-- 'expectedStaticRows'.
externalStaticKindControls :: AstDoc -> String -> String -> IO ()
externalStaticKindControls doc docDigest srcDigest = do
  (_, stdout, _, _) <- pure staticQuad
  thunkEnv <- produce (setExternal stdout 0 "thunk")
  functionEnv <- produce (setExternal stdout 2 "thunk")
  ordinaryEnv <- produce (setExternal stdout 0 "function")
  let missingExternal = doc
        { astExternals = filter ((/= Just stdout) . globalIdentity . externalIdent)
            (astExternals doc) }
  assert ("external nullary thunk is a CAF: " ++ show (staticKind thunkEnv stdout))
    (staticKind thunkEnv stdout == Just "caf")
  assert ("external positive-arity thunk is a binding: " ++ show (staticKind functionEnv stdout))
    (staticKind functionEnv stdout == Just "binding")
  assert ("external nullary function is a binding: " ++ show (staticKind ordinaryEnv stdout))
    (staticKind ordinaryEnv stdout == Just "binding")
  assert "missing external declaration still refuses"
    (isLeft (produceEnvelope docDigest srcDigest missingExternal))
  where
    produce candidate = case produceEnvelope docDigest srcDigest candidate of
      Left refusal -> ioError (userError ("external static control refused: " ++ refusalMessage refusal))
      Right env -> pure env
    setExternal target arity lifecycle = doc
      { astExternals = map update (astExternals doc) }
      where
        update ext@(AstExternal ident _ _ details reps deadEnd)
          | globalIdentity ident == Just target =
              AstExternal ident arity lifecycle details reps deadEnd
          | otherwise = ext
    globalIdentity ident = case ident of
      AstIdent BindingEntity (Just unit) (Just modul) ns name parent ordinal ->
        Just (LM.Identity "binding" unit modul name ns (fmap fromInteger ordinal) parent)
      AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ordinal ->
        Just (LM.Identity "constructor" unit modul name ns (fmap fromInteger ordinal) parent)
      _ -> Nothing
    externalIdent (AstExternal ident _ _ _ _ _) = ident
    staticKind env ident =
      LM.staticEntryKind <$> case [row | row <- envStaticRows env, LM.staticEntryId row == ident] of
        [row] -> Just row
        _ -> Nothing

checkMethod :: FinishedMethod -> IO ()
checkMethod method = do
  assert ("method owner " ++ fmName method) (fmOwner method == tailOwner)
  assert ("method descriptor " ++ fmName method) (fmDescriptor method == tailDescriptor)
  assert ("method max_locals " ++ fmName method) (fmMaxLocals method == tailMaxLocals)

entryIdent :: LM.Identity
entryIdent = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing

valueIdent :: String -> LM.Identity
valueIdent name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

checkMain3Bytes :: Envelope -> IO ()
checkMain3Bytes env =
  case [bytes | binding <- envBindings env
              , LM.identName (LM.bindingId binding) == "main3"
              , Just bytes <- [LM.bindingBytes binding]] of
    ["48656c6c6f204a564d21"] -> pure ()
    _ -> ioError (userError "main3 address bytes are not the captured Hello payload")

-- | The committed vectors pin the real document digest but a
-- synthetic source marker, so every field except the source hash
-- must agree exactly, while the produced source hash must equal
-- the real input file digest the vector deliberately differs from.
checkVector :: FilePath -> String -> FinishedMethod -> IO ()
checkVector vectorDir srcDigest method = do
  let tag = fmName method
  raw <- readFile (vectorDir ++ "/" ++ tag ++ ".json")
  expected <- case parseFinishedMethod raw of
    Left why -> ioError (userError (tag ++ ": vector refused: " ++ why))
    Right parsed -> pure parsed
  assert (tag ++ ": binding") (fmBinding method == fmBinding expected)
  assert (tag ++ ": owner") (fmOwner method == fmOwner expected)
  assert (tag ++ ": name") (fmName method == fmName expected)
  assert (tag ++ ": descriptor") (fmDescriptor method == fmDescriptor expected)
  assert (tag ++ ": max_locals") (fmMaxLocals method == fmMaxLocals expected)
  assert (tag ++ ": doc_sha256") (fmDocHash method == fmDocHash expected)
  assert (tag ++ ": infos") (fmInfos method == fmInfos expected)
  assert (tag ++ ": code") (fmCode method == fmCode expected)
  assert (tag ++ ": source pins the input file digest") (fmSrcHash method == srcDigest)
  assert (tag ++ ": vector keeps its synthetic source marker")
    (fmSrcHash expected /= fmSrcHash method)
  assert (tag ++ ": vector re-encodes byte-identically") (encodeFinishedMethod expected == raw)

callTriple :: (LM.Identity, LM.Identity, LM.Identity)
callTriple = case expectedImports of
  [unpack, hPutStr2, runMainIO] -> (unpack, hPutStr2, runMainIO)
  _ -> error "ModuleEnvelopeCheck: expectedImports is not the callable triple"

staticQuad :: (LM.Identity, LM.Identity, LM.Identity, LM.Identity)
staticQuad = case expectedStatics of
  [main3, stdout, main2, true] -> (main3, stdout, main2, true)
  _ -> error "ModuleEnvelopeCheck: expectedStatics is not the statics quadruple"

trueCtorIdent :: LM.Identity
trueCtorIdent =
  LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "True" "d" Nothing Nothing

addrRow :: LM.Identity -> String -> LM.Binding
addrRow ident bytes = LM.Binding
  { LM.bindingId = ident
  , LM.bindingRefs = []
  , LM.bindingKind = LM.KindAddr
  , LM.bindingLabel = Nothing
  , LM.bindingArity = Nothing
  , LM.bindingArgReps = Nothing
  , LM.bindingResultReps = Nothing
  , LM.bindingBytes = Just bytes
  , LM.bindingRefusal = Nothing
  }

-- | A CAF row carries no @result_reps@: the writer omits them.
cafRow :: LM.Identity -> Int -> [LM.Identity] -> LM.Binding
cafRow ident label refs = LM.Binding
  { LM.bindingId = ident
  , LM.bindingRefs = refs
  , LM.bindingKind = LM.KindCaf
  , LM.bindingLabel = Just label
  , LM.bindingArity = Nothing
  , LM.bindingArgReps = Nothing
  , LM.bindingResultReps = Nothing
  , LM.bindingBytes = Nothing
  , LM.bindingRefusal = Nothing
  }

funRow :: LM.Identity -> Int -> [LM.Identity] -> [String] -> [String] -> LM.Binding
funRow ident label refs args result = LM.Binding
  { LM.bindingId = ident
  , LM.bindingRefs = refs
  , LM.bindingKind = LM.KindFunction
  , LM.bindingLabel = Just label
  , LM.bindingArity = Just 1
  , LM.bindingArgReps = Just args
  , LM.bindingResultReps = Just result
  , LM.bindingBytes = Nothing
  , LM.bindingRefusal = Nothing
  }

staticRow :: LM.Identity -> [LM.Identity] -> LM.Binding
staticRow ident refs = LM.Binding
  { LM.bindingId = ident
  , LM.bindingRefs = refs
  , LM.bindingKind = LM.KindStatic
  , LM.bindingLabel = Nothing
  , LM.bindingArity = Nothing
  , LM.bindingArgReps = Nothing
  , LM.bindingResultReps = Nothing
  , LM.bindingBytes = Nothing
  , LM.bindingRefusal = Nothing
  }

-- | All eleven manifest binding rows in document order. VOID
-- formals flatten to no physical words (the arity stays logical)
-- and the erased @void#@ value names no reference.
expectedRows :: [LM.Binding]
expectedRows =
  [ addrRow (valueIdent "$trModule2") "4d61696e"
  , addrRow (valueIdent "$trModule4") "6d61696e"
  , addrRow (valueIdent "main3") "48656c6c6f204a564d21"
  , cafRow (valueIdent "main2") 0 [unpack, valueIdent "main3"]
  , funRow (valueIdent "main1") 1 [hPutStr2, stdout, valueIdent "main2", trueVal] [] ["lifted"]
  , funRow (valueIdent "main") 2 [valueIdent "main1"] [] ["lifted"]
  , funRow (valueIdent "main4") 3 [runMainIO, valueIdent "main1"] [] ["lifted"]
  , funRow entryIdent 4 [valueIdent "main4"] [] ["lifted"]
  , staticRow (valueIdent "$trModule3") [trNameSIdentity, valueIdent "$trModule4"]
  , staticRow (valueIdent "$trModule1") [trNameSIdentity, valueIdent "$trModule2"]
  , staticRow (valueIdent "$trModule") [moduleIdentity, valueIdent "$trModule3", valueIdent "$trModule1"]
  ]
  where
    (unpack, hPutStr2, runMainIO) = callTriple
    (_, stdout, _, trueVal) = staticQuad

expectedImportRows :: [LM.Import]
expectedImportRows =
  [ LM.Import unpack 1 ["addr"] (Just ["lifted"])
  , LM.Import hPutStr2 4 ["lifted", "lifted", "lifted"] (Just ["lifted"])
  , LM.Import runMainIO 2 ["lifted"] (Just ["lifted"])
  ]
  where
    (unpack, hPutStr2, runMainIO) = callTriple

-- | The four manifest statics with their @staticVal@ kinds: address
-- bytes ride @addr@, the imported nullary thunk and own THUNK cell
-- ride @caf@, and the nullary constructor value rides @binding@.
expectedStaticRows :: [LM.StaticEntry]
expectedStaticRows =
  [ LM.StaticEntry main3 "addr"
  , LM.StaticEntry stdout "caf"
  , LM.StaticEntry main2 "caf"
  , LM.StaticEntry true "binding"
  ]
  where
    (main3, stdout, main2, true) = staticQuad

expectedCtors :: [LM.Constructor]
expectedCtors =
  [ LM.Constructor moduleIdentity 1 ["lifted", "lifted"]
  , LM.Constructor trNameSIdentity 1 ["addr"]
  , LM.Constructor trueCtorIdent 2 []
  ]

expectedStaticDefs :: [LM.StaticDef]
expectedStaticDefs =
  [ LM.StaticDef (valueIdent "$trModule3") trNameSIdentity
      [LM.ArgStatic (valueIdent "$trModule4") "addr"]
  , LM.StaticDef (valueIdent "$trModule1") trNameSIdentity
      [LM.ArgStatic (valueIdent "$trModule2") "addr"]
  , LM.StaticDef (valueIdent "$trModule") moduleIdentity
      [ LM.ArgStatic (valueIdent "$trModule3") "binding"
      , LM.ArgStatic (valueIdent "$trModule1") "binding"
      ]
  ]

-- | The group provenance wire contract: rows carry sorted keys with
-- the full owner identity, and @sat_labels@ is omitted (not null)
-- when the sat list is empty, so Main envelopes stay byte-identical
-- while helper sat groups project their private action labels.
checkMainGroupEncoding :: IO ()
checkMainGroupEncoding = do
  bare <- expectObj "main group row" (renderJson (encodeMainGroupInfo (moduleIdentity, [20, 21], [])))
  assert "main group row key order" (map fst bare == ["labels", "owner"])
  sat <- expectObj "main group sat row" (renderJson (encodeMainGroupInfo (moduleIdentity, [3, 4], [4])))
  assert "main group sat row key order" (map fst sat == ["labels", "owner", "sat_labels"])

checkEnvelopeOrder :: String -> IO ()
checkEnvelopeOrder text = do
  kvs <- expectObj "envelope" text
  assert "envelope top-level key order" (map fst kvs == topKeys)
  manifest <- lookupKey kvs "manifest" >>= expectObjAt "envelope.manifest"
  assert "envelope manifest key order" (map fst manifest == manifestKeys)
  bindings <- lookupKey manifest "bindings" >>= expectArrAt "envelope.manifest.bindings"
  assert "envelope manifest bindings length" (length bindings == 11)
  checkRowAt "envelope string row" ["bytes", "id", "kind", "refs"] bindings 0
  checkRowAt "envelope caf row" ["id", "kind", "label", "refs"] bindings 3
  checkRowAt "envelope function row"
    ["arg_reps", "arity", "id", "kind", "label", "refs", "result_reps"] bindings 4
  checkRowAt "envelope static row" ["id", "kind", "refs"] bindings 8
  imports <- lookupKey manifest "imports" >>= expectArrAt "envelope.manifest.imports"
  assert "envelope manifest imports length" (length imports == 3)
  importRow <- firstRowAt "envelope.manifest.imports" imports
  checkKeysAt "envelope import row" ["arg_reps", "arity", "id", "result_reps"] importRow
  defs <- lookupKey manifest "static_defs" >>= expectArrAt "envelope.manifest.static_defs"
  assert "envelope manifest static defs length" (length defs == 3)
  defRow <- firstRowAt "envelope.manifest.static_defs" defs
  checkKeysAt "envelope static def" ["args", "con", "id"] defRow
  defObj <- expectObjAt "envelope.manifest.static_defs[0]" defRow
  defArgsVal <- lookupKey defObj "args"
  defArgs <- expectArrAt "envelope.manifest.static_defs[0].args" defArgsVal
  defArgRow <- firstRowAt "envelope.manifest.static_defs[0].args" defArgs
  checkKeysAt "envelope static arg" ["kind", "static"] defArgRow
  statics <- lookupKey manifest "statics" >>= expectArrAt "envelope.manifest.statics"
  assert "envelope manifest statics length" (length statics == 4)
  staticEntryRow <- firstRowAt "envelope.manifest.statics" statics
  checkKeysAt "envelope static entry" ["id", "kind"] staticEntryRow
  ctors <- lookupKey manifest "constructors" >>= expectArrAt "envelope.manifest.constructors"
  assert "envelope manifest constructors length" (length ctors == 3)
  ctorRow <- firstRowAt "envelope.manifest.constructors" ctors
  checkKeysAt "envelope constructor" ["field_reps", "id", "tag"] ctorRow
  entry <- lookupKey kvs "entry" >>= expectObjAt "envelope.entry"
  assert "envelope entry key order" (map fst entry == ["declaring_module", "id"])
  entryId <- lookupKey entry "id" >>= expectObjAt "envelope.entry.id"
  assert "envelope entry id key order" (map fst entryId == ["entity", "module", "name", "ns", "unit"])
  where
    topKeys =
      ["class", "coverage", "data_bindings", "doc_sha256", "entry", "entry_label"
      , "envelope_schema", "imports", "manifest", "methods", "module", "owner"
      , "profile", "source_sha256", "statics", "unit"]
    manifestKeys = ["bindings", "constructors", "imports", "static_defs", "statics"]
    firstRowAt :: String -> [JVal] -> IO JVal
    firstRowAt ctx rows = case rows of
      row : _ -> pure row
      [] -> ioError (userError ("envelope manifest unexpectedly empty: " ++ ctx))

expectObj :: String -> String -> IO [(String, JVal)]
expectObj ctx text = case parseJson text of
  Left why -> ioError (userError (ctx ++ ": envelope output is not JSON: " ++ why))
  Right (JObj kvs) -> pure kvs
  Right _ -> ioError (userError (ctx ++ ": envelope output is not an object"))

expectObjAt :: String -> JVal -> IO [(String, JVal)]
expectObjAt _ (JObj kvs) = pure kvs
expectObjAt ctx _ = ioError (userError ("expected object at " ++ ctx))

expectArrAt :: String -> JVal -> IO [JVal]
expectArrAt _ (JArr values) = pure values
expectArrAt ctx _ = ioError (userError ("expected array at " ++ ctx))

lookupKey :: [(String, JVal)] -> String -> IO JVal
lookupKey kvs key = case lookup key kvs of
  Just value -> pure value
  Nothing -> ioError (userError ("missing key \"" ++ key ++ "\""))

checkKeysAt :: String -> [String] -> JVal -> IO ()
checkKeysAt ctx want item = do
  kvs <- expectObjAt ctx item
  assert (ctx ++ " key order") (map fst kvs == want)

-- | Total strict row selection: pattern-matched walk with total
-- cases. A missing row fails loudly instead of crashing.
rowAt :: Int -> [a] -> Maybe a
rowAt n xs
  | n < 0 = Nothing
  | otherwise = go n xs
 where
  go _ [] = Nothing
  go 0 (row : _) = Just row
  go k (_ : ys) = let k' = k - 1 in k' `seq` go k' ys

checkRowAt :: String -> [String] -> [JVal] -> Int -> IO ()
checkRowAt ctx want rows n = case rowAt n rows of
  Just row -> checkKeysAt ctx want row
  Nothing -> ioError (userError (ctx ++ " is missing row " ++ show n))

refusalRows :: AstDoc -> String -> String -> String -> IO ()
refusalRows doc docText docDigest srcDigest = do
  let items = astItems doc
  assert "fixture carries eleven items" (length items == 11)
  assert "non-Hello inventory refuses"
    (isLeft (produceEnvelope docDigest srcDigest (doc { astItems = items ++ items })))
  assert "recursive constructor statics remain outside the envelope scope"
    (isUnsupported (produceEnvelope docDigest srcDigest recursiveStaticDoc))
  assert "recursive CAFs remain outside the envelope scope"
    (isUnsupported (produceEnvelope docDigest srcDigest recursiveCafDoc))
  assert "multi-binding recursive groups remain outside the envelope scope"
    (isUnsupported (produceEnvelope docDigest srcDigest recursiveMultiDoc))
  assert "duplicated inventory refuses at the admission gate as an invalid document"
    (isInvalid (produceEnvelope docDigest srcDigest (doc { astItems = items ++ items })))
  assert "off-triple operators select the collection route, not the Hello path"
    (isUnsupported (produceEnvelope docDigest srcDigest offTripleDoc))
  assert "off-triple collection refusal is not an invalid document"
    (not (isInvalid (produceEnvelope docDigest srcDigest offTripleDoc)))
  assert "fixture carries exactly one :Main.main item"
    (length (filter isEntryItem items) == 1)
  assert "missing :Main.main refuses"
    (isLeft (produceEnvelope docDigest srcDigest (doc { astItems = filter (not . isEntryItem) items })))
  let broken = replace "\"name\":\"main3\"" "\"name\":\"mainX\"" docText
  assert "admission-breaking tamper changes the input" (broken /= docText)
  brokenDoc <- case parseJson broken >>= readAstDoc of
    Left why -> ioError (userError ("tampered fixture failed to parse: " ++ why))
    Right parsed -> pure parsed
  assert "renamed string binding refuses"
    (isLeft (produceEnvelope docDigest srcDigest brokenDoc))
  let tampered = replace main3Bytes main3BytesTampered docText
  assert "admission-preserving tamper changes the input" (tampered /= docText)
  tamperedDoc <- case parseJson tampered >>= readAstDoc of
    Left why -> ioError (userError ("byte-tampered fixture failed to parse: " ++ why))
    Right parsed -> pure parsed
  tamperedEnv <- case produceEnvelope docDigest srcDigest tamperedDoc of
    Left refusal -> ioError (userError ("admission-preserving tamper refused admission: " ++ refusalMessage refusal))
    Right produced -> pure produced
  tamperedPath <- writeTempFile "tampered.jstg.json" tampered
  tamperedDigest <- mustHash tamperedPath
  assert "tampered bytes no longer match the carried digest"
    (tamperedDigest /= envDocHash tamperedEnv)
  removeFile tamperedPath
  let deadClosure = replace "\"ccs\":\"caf\",\"free\":[]" "\"ccs\":\"caf\",\"dead_end\":true,\"free\":[]" docText
  assert "dead-end closure tamper changes the input" (deadClosure /= docText)
  deadClosureDoc <- case parseJson deadClosure >>= readAstDoc of
    Left why -> ioError (userError ("dead-end fixture failed to parse: " ++ why))
    Right parsed -> pure parsed
  -- The envelope gate admits a dead-end closure (a bottoming
  -- closure still executes its body when entered), but this narrow
  -- Hello tail lane only lowers the exact demo shape, so it still
  -- declines the flagged closure fail-closed at tail selection.
  assert "dead-end closure body stays outside the Hello tail shape"
    (isLeft (produceEnvelope docDigest srcDigest deadClosureDoc))
  let deadExternal = replace "{\"arity\":1,\"details\":\"other\"" "{\"arity\":1,\"dead_end\":true,\"details\":\"other\"" docText
  assert "dead-end external tamper changes the input" (deadExternal /= docText)
  deadExternalDoc <- case parseJson deadExternal >>= readAstDoc of
    Left why -> ioError (userError ("dead-end external fixture failed to parse: " ++ why))
    Right parsed -> pure parsed
  -- A bottoming callee (such as GHC.Internal.Err.error) is an
  -- ordinary callable with proven arity and representations.
  _ <- case produceEnvelope docDigest srcDigest deadExternalDoc of
    Left refusal -> ioError (userError ("dead-end external refused admission: " ++ refusalMessage refusal))
    Right _ -> pure ()
  assert "dead-end external admits" (isRight (produceEnvelope docDigest srcDigest deadExternalDoc))
  let badTag = replace "\"rep_arity\":0,\"tag\":2" "\"rep_arity\":0,\"tag\":3" docText
  assert "tag tamper changes the input" (badTag /= docText)
  badTagDoc <- case parseJson badTag >>= readAstDoc of
    Left why -> ioError (userError ("tag-tampered fixture failed to parse: " ++ why))
    Right parsed -> pure parsed
  assert "constructor tag disagreeing with its tycon refuses"
    (isLeft (produceEnvelope docDigest srcDigest badTagDoc))
  assert "constructor tag disagreement is an invalid document"
    (isInvalid (produceEnvelope docDigest srcDigest badTagDoc))
  assert "unboxed layout declines as unsupported"
    (isUnsupported (produceEnvelope docDigest srcDigest (unboxedDoc doc)))
  assert "unboxed layout is not an invalid document"
    (not (isInvalid (produceEnvelope docDigest srcDigest (unboxedDoc doc))))
  assert "call result contradiction refuses"
    (isLeft (produceEnvelope docDigest srcDigest (contradictResultDoc doc)))
  assert "call result contradiction is an invalid document"
    (isInvalid (produceEnvelope docDigest srcDigest (contradictResultDoc doc)))
  assert "call result contradiction is not a scope decline"
    (not (isUnsupported (produceEnvelope docDigest srcDigest (contradictResultDoc doc))))
  bigPath <- writeTempFile "oversize.doc" (replicate ((fromInteger maxInputBytes :: Int) + 1) 'x')
  bigOutcome <- readBoundedFile bigPath
  assert "oversize input refuses" (isLeft bigOutcome)
  removeFile bigPath
  where
    main3Bytes = "\"bytes\":\"48656c6c6f204a564d21\""
    main3BytesTampered = "\"bytes\":\"48656c6c6f204a564d22\""
    recursiveStaticDoc = doc { astItems = map markStaticRecursive (astItems doc) }
    markStaticRecursive (AstBindGroup False [AstBind binder rhs@AstConRhs{}]) =
      AstBindGroup True [AstBind binder rhs]
    markStaticRecursive item = item
    recursiveCafDoc = doc { astItems = map markCafRecursive (astItems doc) }
    markCafRecursive (AstBindGroup False [AstBind binder rhs@AstClosure{}])
      | closureUpdate rhs == "updatable" = AstBindGroup True [AstBind binder rhs]
    markCafRecursive item = item
    recursiveMultiDoc = case mergeSingletons (astItems doc) of
      Just changed -> doc { astItems = changed }
      Nothing -> doc
    mergeSingletons (AstBindGroup False [first] : AstBindGroup False [second] : rest) =
      Just (AstBindGroup True [first, second] : rest)
    mergeSingletons (item : rest) = (item :) <$> mergeSingletons rest
    mergeSingletons [] = Nothing
    -- One fewer declared external than the admitted triple: the
    -- document's actual operators no longer select the exact join,
    -- so the envelope must take the generic collection route and
    -- refuse there (unsupported shape, never an invalid document).
    offTripleDoc = doc { astExternals = drop 1 (astExternals doc) }

-- | Static character literals admit in the envelope's own static
-- tables (See Note [Static char literal] in ModuleProduce): the
-- shared decoder maps BMP, supplementary and NUL spellings to their
-- codepoint words and refuses malformed spellings fail-closed, and
-- a fixture static cell re-argued with a codepoint word still
-- admits end to end, so the envelope and producer tables agree.
-- The lane admits the literal kind, never a name.
staticCharControls :: AstDoc -> String -> String -> IO ()
staticCharControls doc docDigest srcDigest = do
  assert "envelope BMP char decodes to its codepoint" (staticCharLiteral "97" == Right 97)
  assert "envelope supplementary char decodes to its codepoint" (staticCharLiteral "128512" == Right 128512)
  assert "envelope NUL char decodes to zero" (staticCharLiteral "0" == Right 0)
  assert "envelope out-of-range codepoint refuses" (isLeft (staticCharLiteral "1114112"))
  assert "envelope unparseable char spelling refuses" (isLeft (staticCharLiteral "nope"))
  assert "char static rewrite changes the document" (charStaticDoc /= doc)
  case produceEnvelope docDigest srcDigest charStaticDoc of
    Left refusal -> ioError (userError ("char static envelope refused: " ++ refusalMessage refusal))
    Right _ -> pure ()
  assert "out-of-range char static refuses" (isLeft (produceEnvelope docDigest srcDigest badCharStaticDoc))
  assert "out-of-range char static stays outside the envelope scope"
    (isUnsupported (produceEnvelope docDigest srcDigest badCharStaticDoc))
  assert "out-of-range char static is not an invalid document"
    (not (isInvalid (produceEnvelope docDigest srcDigest badCharStaticDoc)))
  where
    charStaticDoc = doc { astItems = rewriteFirst [AstLitArg (CharLiteral "97")] (astItems doc) }
    badCharStaticDoc = doc { astItems = rewriteFirst [AstLitArg (CharLiteral "1114112")] (astItems doc) }
    rewriteFirst _ [] = []
    rewriteFirst args (AstBindGroup False [AstBind binder (AstConRhs ccs con _ ticks)] : rest) =
      AstBindGroup False [AstBind binder (AstConRhs ccs con args ticks)] : rest
    rewriteFirst args (item : rest) = item : rewriteFirst args rest

-- | Multi-producer vectors: the single-doc legacy path stays
-- identical through both entry points, a missing entry still
-- refuses, an exact-join helper refuses as out-of-scope (never a
-- forged entry), an entry-carrying helper refuses as multiple-entry,
-- and an entryless helper library admits with the entry keys omitted
-- from the wire.
multiProducerRows :: FilePath -> AstDoc -> JVal -> String -> String -> IO ()
multiProducerRows tool doc raw docDigest srcDigest = do
  nativeEnv <- case produceEnvelopeNative docDigest srcDigest raw doc of
    Left refusal -> ioError (userError ("legacy native envelope refused: " ++ refusalMessage refusal))
    Right produced -> pure produced
  entryEnv <- case produceEnvelope docDigest srcDigest doc of
    Left refusal -> ioError (userError ("legacy typed envelope refused: " ++ refusalMessage refusal))
    Right produced -> pure produced
  assert "single-doc legacy is identical through both entry points" (nativeEnv == entryEnv)
  assert "single-doc legacy bytes are identical through both entry points"
    (encodeEnvelope nativeEnv == encodeEnvelope entryEnv)
  assert "missing entry refuses without an entry triple" (isLeft (produceEnvelope docDigest srcDigest noEntryDoc))
  assert "missing entry is a scope decline, not a contradiction"
    (isUnsupported (produceEnvelope docDigest srcDigest noEntryDoc))
  assert "exact-join helper refuses out-of-scope"
    (isUnsupported (produceHelperEnvelope docDigest srcDigest raw doc))
  assert "exact-join helper refusal is not a contradiction"
    (not (isInvalid (produceHelperEnvelope docDigest srcDigest raw doc)))
  case produceHelperEnvelope docDigest srcDigest raw doc of
    Left refusal -> assert "exact-join helper names the exact triple"
      ("exact" `isInfixOf` refusalMessage refusal)
    Right _ -> ioError (userError "exact-join helper admitted")
  assert "entry-carrying helper refuses as multiple-entry"
    (isUnsupported (produceHelperEnvelope docDigest srcDigest raw offTripleDoc))
  case produceHelperEnvelope docDigest srcDigest raw offTripleDoc of
    Left refusal -> assert "multiple-entry refusal names multiple-entry"
      ("multiple-entry" `isInfixOf` refusalMessage refusal)
    Right _ -> ioError (userError "entry-carrying helper admitted")
  assert "crafted recorded-root helper refuses as multiple-entry"
    (isUnsupported (produceHelperEnvelope docDigest srcDigest raw craftedRootDoc))
  case produceHelperEnvelope docDigest srcDigest raw craftedRootDoc of
    Left refusal -> assert "crafted recorded-root refusal names multiple-entry"
      ("multiple-entry" `isInfixOf` refusalMessage refusal)
    Right _ -> ioError (userError "crafted recorded-root helper admitted")
  libraryPositive tool srcDigest raw
  where
    items = astItems doc
    noEntryDoc = doc { astItems = filter (not . isEntryItem) items }
    offTripleDoc = doc { astExternals = drop 1 (astExternals doc) }
    -- A helper carrying an explicitly built compiler-recorded root
    -- (entity @binding@, unit @main@, module @:Main@, name @main@,
    -- namespace @v@, unnumbered, runnable reentrant closure): the
    -- helper entry gate must refuse it as multiple-entry, exactly as
    -- it refuses the fixture's own entry above. The off-triple
    -- externals force the collection route, and the entry right-hand
    -- side is the fixture's own runnable root body, so the gate stays
    -- pinned to the recorded identity shape instead of to whatever
    -- the fixture happens to carry.
    craftedRootDoc = doc
      { astExternals = drop 1 (astExternals doc)
      , astItems = map graftRoot items
      }
    graftRoot item@(AstBindGroup False [AstBind _ rhs])
      | isEntryItem item = AstBindGroup False [AstBind genuineRootBinder rhs]
    graftRoot item = item
    genuineRootBinder = AstBinder
      (AstIdent BindingEntity (Just "main") (Just ":Main") "v" "main" Nothing Nothing)
      [AstRep "lifted"]
      (Just True)

-- | Entryless library positive: the fixture projected onto its
-- address-bytes string and its single CAF cell (one import, no
-- constructors) is a library the helper route admits. The projection
-- renders back to JSON text and asserts the parse round-trip, so the
-- carried digest binds the exact bytes that were parsed.
libraryPositive :: FilePath -> String -> JVal -> IO ()
libraryPositive tool srcDigest raw = do
  libRaw <- case withoutEntryItems raw of
    Nothing -> ioError (userError "library projection kept its helpers")
    Just filtered -> pure filtered
  let libText = renderJVal libRaw
  case parseJson libText of
    Left why -> ioError (userError ("library text refused: " ++ why))
    Right back -> assert "library text round-trips" (back == libRaw)
  libDoc <- case readAstDoc libRaw of
    Left why -> ioError (userError ("library fixture refused: " ++ why))
    Right parsed -> pure parsed
  libDigest <- hashText tool libText "library document"
  lib <- case produceHelperEnvelope libDigest srcDigest libRaw libDoc of
    Left refusal -> ioError (userError ("library helper refused: " ++ refusalMessage refusal))
    Right produced -> pure produced
  assert "library admits one method" (length (libMethods lib) == 1)
  assert "library method is b0" (map fmName (libMethods lib) == ["b0"])
  assert "library method binds the helper cell" (map fmBinding (libMethods lib) == [cellIdent])
  assert "library method owner is the module owner" (all (== binaryOwner "main" "Main") (map fmOwner (libMethods lib)))
  assert "library carries the helper digest" (libDocHash lib == libDigest)
  assert "library carries the source digest" (libSrcHash lib == srcDigest)
  assert "library imports name the unpack import" (unpackIdent `elem` libImports lib)
  assert "library statics name the cell and bytes" (cellIdent `elem` libStatics lib && bytesIdent `elem` libStatics lib)
  assert "library statics carry no void" (voidIdentity `notElem` libStatics lib)
  assert "library data bindings are the address bytes" (libDataBindings lib == [bytesIdent])
  assert "library manifest carries two bindings" (length (libBindings lib) == 2)
  case libBindings lib of
    [libAddrRow, libCafRow] -> do
      assert "library address row carries the payload bytes"
        (LM.bindingBytes libAddrRow == Just "48656c6c6f204a564d21")
      assert "library rows kind addr then caf"
        ([LM.bindingKind libAddrRow, LM.bindingKind libCafRow] == [LM.KindAddr, LM.KindCaf])
      assert "library cell row labels the cell zero" (LM.bindingLabel libCafRow == Just 0)
      assert "library cell row references the import and bytes"
        (unpackIdent `elem` LM.bindingRefs libCafRow && bytesIdent `elem` LM.bindingRefs libCafRow)
    _ -> ioError (userError "library manifest is not the address plus cell rows")
  kvs <- expectObj "library envelope" (encodeLibraryEnvelope lib)
  assert "library top-level key order" (map fst kvs == libTopKeys)
  assert "library omits the entry keys" (lookup "entry" kvs == Nothing && lookup "entry_label" kvs == Nothing)
  assert "library wire carries no nulls" (all (not . hasNull . snd) kvs)
  schema <- lookupKey kvs "envelope_schema"
  assert "library wire stays schema 1" (schema == JNum "1")
  manifest <- lookupKey kvs "manifest" >>= expectObjAt "library envelope.manifest"
  assert "library manifest key order" (map fst manifest == manifestKeys)
  bindings <- lookupKey manifest "bindings" >>= expectArrAt "library envelope.manifest.bindings"
  assert "library manifest bindings length" (length bindings == 2)
  checkRowAt "library address row" ["bytes", "id", "kind", "refs"] bindings 0
  checkRowAt "library cell row" ["id", "kind", "label", "refs"] bindings 1
  methods <- lookupKey kvs "methods" >>= expectArrAt "library envelope.methods"
  assert "library wire carries one method" (length methods == 1)
  where
    cellIdent = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing
    bytesIdent = LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing
    unpackIdent = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing
    libTopKeys =
      ["class", "coverage", "data_bindings", "doc_sha256", "envelope_schema"
      , "imports", "manifest", "methods", "module", "owner", "profile"
      , "source_sha256", "statics", "unit"]
    manifestKeys = ["bindings", "constructors", "imports", "static_defs", "statics"]

-- | Project a document value onto its library shape: keep the
-- address-bytes string and the single CAF cell, keep the single
-- import they use, and drop constructors. Exactly nine bindings must
-- go, or the projection fails loudly instead of testing a skewed
-- document.
withoutEntryItems :: JVal -> Maybe JVal
withoutEntryItems (JObj kvs) = case (lookup "bindings" kvs, lookup "externals" kvs) of
  (Just (JArr bindings), Just (JArr externals)) ->
    let keptBindings = [binding | binding <- bindings, isKeptBinding binding]
        keptExternals = [ext | ext <- externals, isUnpackExternal ext]
        replaceKept ("bindings", _) = ("bindings", JArr keptBindings)
        replaceKept ("externals", _) = ("externals", JArr keptExternals)
        replaceKept ("constructors", _) = ("constructors", JArr [])
        replaceKept ("tycons", _) = ("tycons", JArr [])
        replaceKept kv = kv
    in if length keptBindings == 2 && length bindings - length keptBindings == 9 && length keptExternals == 1
      then Just (JObj (map replaceKept kvs))
      else Nothing
  _ -> Nothing
withoutEntryItems _ = Nothing

-- | The two kept bindings: the @main3@ address string and the
-- @main2@ CAF cell.
isKeptBinding :: JVal -> Bool
isKeptBinding (JObj kvs) = case lookup "binder" kvs of
  Just (JObj binder) -> case lookup "id" binder of
    Just (JObj ident) ->
      lookup "module" ident == Just (JStr "Main")
        && (lookup "name" ident == Just (JStr "main3") || lookup "name" ident == Just (JStr "main2"))
    _ -> False
  Just _ -> False
  Nothing -> case lookup "binds" kvs of
    Just (JArr (JObj bind : _)) -> case lookup "binder" bind of
      Just (JObj binder) -> case lookup "id" binder of
        Just (JObj ident) ->
          lookup "module" ident == Just (JStr "Main") && lookup "name" ident == Just (JStr "main2")
        _ -> False
      _ -> False
    _ -> False
isKeptBinding _ = False

-- | The single kept external: the @unpackCString#@ import the kept
-- cell calls.
isUnpackExternal :: JVal -> Bool
isUnpackExternal (JObj kvs) = case lookup "id" kvs of
  Just (JObj ident) -> lookup "name" ident == Just (JStr "unpackCString#")
  _ -> False
isUnpackExternal _ = False

-- | Render a document value back to JSON text. Object key order and
-- array order are preserved; strings escape quote, backslash and
-- control characters. The positive asserts the parse round-trip, so
-- a rendering gap fails loudly instead of testing skewed bytes.
renderJVal :: JVal -> String
renderJVal JNull = "null"
renderJVal (JBool True) = "true"
renderJVal (JBool False) = "false"
renderJVal (JNum text) = text
renderJVal (JStr text) = '"' : concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c
      | c < ' ' = "\\u" ++ hex4 (ord c)
      | otherwise = [c]
    hex4 n = [hex (n `div` 4096), hex ((n `div` 256) `mod` 16), hex ((n `div` 16) `mod` 16), hex (n `mod` 16)]
    hex d
      | d < 10 = toEnum (fromEnum '0' + d)
      | otherwise = toEnum (fromEnum 'a' + d - 10)
renderJVal (JArr values) = "[" ++ intercalate "," (map renderJVal values) ++ "]"
renderJVal (JObj kvs) = "{" ++ intercalate "," [renderJVal (JStr key) ++ ":" ++ renderJVal value | (key, value) <- kvs] ++ "}"

-- | The wire carries no nulls: library envelopes omit absent
-- entry keys instead of nulling them.
hasNull :: JVal -> Bool
hasNull JNull = True
hasNull (JArr values) = any hasNull values
hasNull (JObj kvs) = any (hasNull . snd) kvs
hasNull _ = False

-- | The compiler-recorded whole-program entry item: the singleton
-- group binding @main@ in the @:Main@ module.
isEntryItem :: AstItem -> Bool
isEntryItem item = case item of
  AstBindGroup False [AstBind binder _] ->
    identName (binderIdent binder) == "main"
      && identModule (binderIdent binder) == Just ":Main"
  _ -> False

-- | First constructor with an unboxed layout: well-formed but outside
-- the envelope scope, so the producer must decline it as
-- @UnsupportedShape@ (exit 1), never as @InvalidDocument@.
unboxedDoc :: AstDoc -> AstDoc
unboxedDoc doc = case astConstructors doc of
  [] -> doc
  (AstConstructor cid tycon tag repArity _ : rest) ->
    doc { astConstructors = AstConstructor cid tycon tag repArity (UnboxedLayout "tuple") : rest }

-- | The @unpackCString#@ external declaration with a disagreeing
-- result spelling: the admitted @main2@ closure still replays
-- @[lifted]@ at its call site, so the call result no longer matches
-- the external declaration (the unpackCString# shape) and the
-- document contradicts itself, refusing as @InvalidDocument@
-- (exit 3), never as a scope decline. The closures are preserved
-- exactly, so the Hello admission gate still admits and the import
-- gate is the one that refuses: mutating a closure instead would
-- trip the closure-shape gate first as @UnsupportedShape@ and never
-- reach the intended production gate.
contradictResultDoc :: AstDoc -> AstDoc
contradictResultDoc doc = doc { astExternals = map contradict (astExternals doc) }
  where
    contradict ext@(AstExternal ident arity lf details _ deadEnd)
      | identName ident == "unpackCString#" =
          AstExternal ident arity lf details (Just [AstRep "addr", AstRep "lifted"]) deadEnd
      | otherwise = ext

-- | Byte-exactness of the bounded reader plus digest agreement on
-- inputs the admission path never exercises: CRLF framing survives
-- the reader (no newline translation), hashes identically from the
-- file and from the snapshot, and still admits with the CRLF
-- snapshot's own digest; a UTF-8 multibyte sample round-trips
-- byte-exactly with agreeing digests; and a multibyte payload over
-- the 1MiB byte cap refuses even though its character count fits,
-- pinning the cap as bytes, not characters.
codecControls :: FilePath -> String -> IO ()
codecControls tool docText = do
  let crlf = "\r\n" ++ docText ++ "\r\n"
  assert "CRLF framing differs from the fixture bytes" (crlf /= docText)
  crlfPath <- writeTempFile "crlf.jstg.json" crlf
  crlfSnapshot <- mustRead crlfPath
  assert "CRLF bytes survive the bounded reader" (crlfSnapshot == crlf)
  crlfFileDigest <- mustHash crlfPath
  crlfSnapDigest <- hashText tool crlfSnapshot "crlf snapshot"
  assert "CRLF snapshot digest agrees with the file digest"
    (crlfSnapDigest == crlfFileDigest)
  crlfDoc <- case parseJson crlfSnapshot >>= readAstDoc of
    Left why -> ioError (userError ("CRLF fixture refused to parse: " ++ why))
    Right parsed -> pure parsed
  crlfEnv <- case produceEnvelope crlfFileDigest crlfFileDigest crlfDoc of
    Left refusal -> ioError (userError ("CRLF fixture refused admission: " ++ refusalMessage refusal))
    Right produced -> pure produced
  assert "CRLF envelope carries the CRLF file digest" (envDocHash crlfEnv == crlfFileDigest)
  removeFile crlfPath
  let sample = "caf\xE9 \x263A \x1D11E\n"
  samplePath <- writeTempFile "utf8.bin" sample
  sampleSnapshot <- mustRead samplePath
  assert "multibyte bytes survive the bounded reader" (sampleSnapshot == sample)
  sampleFileDigest <- mustHash samplePath
  sampleSnapDigest <- hashText tool sampleSnapshot "multibyte snapshot"
  assert "multibyte snapshot digest agrees with the file digest"
    (sampleSnapDigest == sampleFileDigest)
  removeFile samplePath
  heavyPath <- writeTempFile "heavy.bin" (replicate 350000 '\x263A')
  heavyOutcome <- readBoundedFile heavyPath
  assert "byte cap counts bytes, not characters" (isLeft heavyOutcome)
  removeFile heavyPath
  where
    mustRead path = do
      outcome <- readBoundedFile path
      case outcome of
        Left why -> ioError (userError ("codec control refused to read " ++ path ++ ": " ++ why))
        Right body -> pure body

-- | Digest-transport controls over the pinned tool and owned
-- children. Positive: the stdin-pipe digest agrees with the file
-- digest on the same bytes (independent transports, same tool,
-- same bytes), and empty stdin hashes. Negative: a missing or
-- failing tool refuses. Boundary: empty stdin digests, and exactly
-- 64 non-hex characters refuse as malformed (length alone never
-- admits). A succeeding nonconsumer with no output refuses as
-- malformed under the output cap; a consumer echoing non-hex
-- refuses as malformed; a flooding child hits the bounded-output
-- cap instead of filling memory; a never-reading child hits the
-- bounded-write deadline on a pipe-buffer-busting input (2MB over
-- any kernel pipe buffer, not a 5-byte probe) instead of hanging;
-- a silent child hits the bounded-read deadline instead of parking
-- on the whole-stage backstop; a one-byte stall refuses on the read
-- deadline promptly (forcing only the first list constructor parks
-- it on the stage backstop); and outer cancellations interrupt
-- write-parked and read-parked exchanges promptly with the pipes
-- closed and the child reconciled before delivery. Resistance uses
-- genuinely TERM-immune single-process children (@trap '' TERM@
-- plus @exec@: the owned pid IS the payload, so a confirmed reap is
-- true liveness with no orphanable grandchild behind it). Bare
-- @yes@ dies on SIGTERM and never exercises resistance, so it
-- probes only the output cap and the write deadline, never
-- escalation. The resistant rows: a trapped flooder refuses as
-- unbounded output with a confirmed reap inside the advertised
-- total; a trapped silent nonconsumer refuses on the read deadline
-- with a confirmed reap inside the advertised total (the rewritten
-- liveness regression: an unknown or leaked cleanup fails its row
-- loudly instead of passing on a follow-up pong, and the retired
-- non-exec sleeper, which forks an orphanable grandchild that
-- single-pid escalation cannot cover, is never asserted as
-- passing); a trapped one-byte stall refuses on the read deadline
-- promptly; a resistant never-reader refuses on the write deadline
-- with a confirmed reap; and outer cancellations of write-parked
-- and read-parked resistant exchanges land promptly with the
-- ORIGINAL child reaped. Every refusal row requires its exact
-- honesty note: all rows carry the confirmed-reap note, each with
-- the ORIGINAL child independently awaited through its spawn probe.
-- (The retired unknown note for the obedient never-reader was an
-- implementation-derived expectation, not a native-oracle one: the
-- close-only release genuinely certifies both pipe ends — the
-- write end carries no buffered bytes by construction and the
-- read end is never flushed — so the reaped child plus completed
-- releases is the proven stronger cleanup, asserted with the same
-- original probe.) A follow-up
-- healthy digest after each row is pipe hygiene only, never
-- liveness evidence (it cannot prove a prior child gone).
-- Cancellation rows go further: they assert the ORIGINAL child gone
-- through the reaped probe the exchange recorded at spawn,
-- independently of any follow-up digest; a leaked or unknown
-- cleanup fails its row loudly instead of passing on a pong.
-- Hygiene rows close the loop: a healthy exchange reaps its
-- ORIGINAL child through its own probe (the real positive);
-- the note gates are pinned both ways against the exact
-- production literals (reaped accepts only the confirmed-reap
-- note, unknown accepts only the unknown note, so an unknown or
-- a refusal is NEVER a cleanup-PASS); and a missing tool
-- records no probe, with its await failing loudly.
digestFailureControls :: IO ()
digestFailureControls = do
  shaTool <- resolveTool
  agreePath <- writeTempFile "agree.bin" "probe"
  agreeFileDigest <- mustHash agreePath
  agreePipe <- hashInputText shaTool "probe"
  case agreePipe of
    Left why -> ioError (userError ("piped digest refused: " ++ why))
    Right pipeDigest ->
      assert "piped digest agrees with the file digest" (pipeDigest == agreeFileDigest)
  removeFile agreePath
  emptyOutcome <- hashInputText shaTool ""
  case emptyOutcome of
    Left why -> ioError (userError ("empty stdin digest refused: " ++ why))
    Right emptyDigest ->
      assert "empty stdin digest is 64 lowercase hex" (isLowerHex64 emptyDigest)
  missing <- hashInputText "/nonexistent/sha256sum-missing" "probe"
  assert "missing digest tool refuses" (isLeft missing)
  pong shaTool
  falseTool <- findExecutable "false"
  falseExe <- case falseTool of
    Nothing -> ioError (userError "digest control needs false on PATH")
    Just exe -> pure exe
  failing <- hashInputText falseExe "probe"
  assert "failing digest child refuses" (isLeft failing)
  pong shaTool
  trueTool <- findExecutable "true"
  trueExe <- case trueTool of
    Nothing -> ioError (userError "digest control needs true on PATH")
    Just exe -> pure exe
  nonconsumer <- hashInputText trueExe "probe"
  assert "succeeding nonconsumer with no output refuses as malformed" (isLeft nonconsumer)
  pong shaTool
  catTool <- findExecutable "cat"
  catExe <- case catTool of
    Nothing -> ioError (userError "digest control needs cat on PATH")
    Just exe -> pure exe
  echoed <- hashInputText catExe "probe"
  assert "consumer echoing non-hex refuses as malformed" (isLeft echoed)
  pong shaTool
  hexLike <- hashInputText catExe (replicate 64 'g')
  assert "64 non-hex characters refuse as malformed, not unbounded" (isLeft hexLike)
  pong shaTool
  yesTool <- findExecutable "yes"
  yesExe <- case yesTool of
    Nothing -> ioError (userError "digest control needs yes on PATH")
    Just exe -> pure exe
  shTool <- findExecutable "sh"
  shExe <- case shTool of
    Nothing -> ioError (userError "digest control needs sh on PATH")
    Just exe -> pure exe
  flooded <- hashInputText yesExe "probe"
  case flooded of
    Left why -> do
      assert "flooding child refuses bounded instead of filling memory"
        ("sha256sum output exceeds the bound" `isInfixOf` why)
      requireReaped "flooding child" why
    Right _ -> ioError (userError "flooding child unexpectedly produced a digest")
  pong shaTool
  floodCell <- newIORef Nothing
  floodStart <- getMonotonicTime
  resistantFlood <- hashInputArgsObserved shExe ["-c", "trap '' TERM; exec yes"] "probe" floodCell
  floodEnd <- getMonotonicTime
  case resistantFlood of
    Left why -> do
      assert "TERM-resistant flooder refuses as unbounded output"
        ("sha256sum output exceeds the bound" `isInfixOf` why)
      requireReaped "TERM-resistant flooder" why
      awaitOriginalReaped "TERM-resistant flooder" floodCell
      assert "TERM-resistant flooder reaps inside the advertised total"
        ((floodEnd - floodStart) < totalSecs)
    Right _ -> ioError (userError "TERM-resistant flooder unexpectedly produced a digest")
  pong shaTool
  blockedCell <- newIORef Nothing
  blocked <- hashInputArgsObserved yesExe [] (replicate 2000000 'x') blockedCell
  case blocked of
    Left why -> do
      assert "never-reading child refuses the bounded write instead of hanging"
        ("sha256sum pipe write timed out" `isInfixOf` why)
      -- The TERM-obedient child is reaped AND both pipe ends come
      -- back from a completed close-only release (never a passing
      -- positive: the exchange still refuses above), while the
      -- probe confirms the ORIGINAL child itself is gone.
      requireReaped "never-reading child" why
      awaitOriginalReaped "never-reading child" blockedCell
    Right _ -> ioError (userError "never-reading child unexpectedly produced a digest")
  pong shaTool
  neverCell <- newIORef Nothing
  resistantBlocked <- hashInputArgsObserved shExe ["-c", "trap '' TERM; exec sleep 30"] (replicate 2000000 'x') neverCell
  case resistantBlocked of
    Left why -> do
      assert "TERM-resistant never-reader refuses on the write deadline"
        ("sha256sum pipe write timed out" `isInfixOf` why)
      requireReaped "TERM-resistant never-reader" why
      awaitOriginalReaped "TERM-resistant never-reader" neverCell
    Right _ -> ioError (userError "TERM-resistant never-reader unexpectedly produced a digest")
  pong shaTool
  writeCell <- newIORef Nothing
  start <- getMonotonicTime
  cancelled <- timeout 1000000 (hashInputArgsObserved yesExe [] (replicate 2000000 'x') writeCell)
  end <- getMonotonicTime
  assert "outer cancellation interrupts the parked exchange" (cancelled == Nothing)
  assert "cancellation lands promptly, not after the stage budget" ((end - start) < 5.0)
  -- Independent liveness: the probe names the ORIGINAL owned child
  -- recorded at spawn, never a follow-up digest.
  awaitOriginalReaped "write-parked cancellation" writeCell
  pong shaTool
  cancelCell <- newIORef Nothing
  cancelStart <- getMonotonicTime
  cancelledResistant <- timeout 1000000 (hashInputArgsObserved shExe ["-c", "trap '' TERM; exec yes"] (replicate 2000000 'x') cancelCell)
  cancelEnd <- getMonotonicTime
  assert "outer cancellation interrupts the resistant parked exchange" (cancelledResistant == Nothing)
  assert "resistant cancellation lands promptly" ((cancelEnd - cancelStart) < 5.0)
  awaitOriginalReaped "resistant write-parked cancellation" cancelCell
  pong shaTool
  stallStart <- getMonotonicTime
  oneByteStall <- hashInputArgs shExe ["-c", "printf x; exec sleep 30"] "probe"
  stallEnd <- getMonotonicTime
  case oneByteStall of
    Left why -> do
      assert "one-byte stall refuses on the read deadline, not the stage backstop"
        ("sha256sum pipe read timed out" `isInfixOf` why)
      requireReaped "one-byte stall" why
      assert "one-byte stall refuses promptly, not after the exchange budget"
        ((stallEnd - stallStart) < 5.0)
    Right _ -> ioError (userError "one-byte stall unexpectedly produced a digest")
  pong shaTool
  stallCell <- newIORef Nothing
  stallResStart <- getMonotonicTime
  resistantStall <- hashInputArgsObserved shExe ["-c", "trap '' TERM; printf x; exec sleep 30"] "probe" stallCell
  stallResEnd <- getMonotonicTime
  case resistantStall of
    Left why -> do
      assert "resistant one-byte stall refuses on the read deadline, not the stage backstop"
        ("sha256sum pipe read timed out" `isInfixOf` why)
      requireReaped "resistant one-byte stall" why
      awaitOriginalReaped "resistant one-byte stall" stallCell
      assert "resistant one-byte stall refuses promptly, not after the exchange budget"
        ((stallResEnd - stallResStart) < 5.0)
    Right _ -> ioError (userError "resistant one-byte stall unexpectedly produced a digest")
  pong shaTool
  sleepTool <- findExecutable "sleep"
  sleepExe <- case sleepTool of
    Nothing -> ioError (userError "digest control needs sleep on PATH")
    Just exe -> pure exe
  silentStart <- getMonotonicTime
  silent <- hashInputArgs sleepExe ["30"] "probe"
  silentEnd <- getMonotonicTime
  case silent of
    Left why -> do
      assert "silent nonconsumer refuses on the read deadline"
        ("sha256sum pipe read timed out" `isInfixOf` why)
      requireReaped "silent nonconsumer" why
      assert "silent cleanup lands within the advertised total"
        ((silentEnd - silentStart) < totalSecs)
    Right _ -> ioError (userError "silent nonconsumer unexpectedly produced a digest")
  pong shaTool
  silentCell <- newIORef Nothing
  unknownStart <- getMonotonicTime
  resistantSilent <- hashInputArgsObserved shExe ["-c", "trap '' TERM; exec sleep 30"] "probe" silentCell
  unknownEnd <- getMonotonicTime
  case resistantSilent of
    Left why -> do
      assert "TERM-resistant nonconsumer refuses on the read deadline"
        ("sha256sum pipe read timed out" `isInfixOf` why)
      requireReaped "TERM-resistant nonconsumer" why
      awaitOriginalReaped "TERM-resistant nonconsumer" silentCell
      assert "resistant cleanup lands within the advertised total"
        ((unknownEnd - unknownStart) < totalSecs)
    Right _ -> ioError (userError "TERM-resistant nonconsumer unexpectedly produced a digest")
  pong shaTool
  readCell <- newIORef Nothing
  readStart <- getMonotonicTime
  cancelledRead <- timeout 1000000 (hashInputArgsObserved sleepExe ["30"] "probe" readCell)
  readEnd <- getMonotonicTime
  assert "outer cancellation interrupts the read-parked exchange" (cancelledRead == Nothing)
  assert "read-parked cancellation lands promptly" ((readEnd - readStart) < 5.0)
  awaitOriginalReaped "read-parked cancellation" readCell
  pong shaTool
  stallCancelCell <- newIORef Nothing
  stallCancelStart <- getMonotonicTime
  cancelledStall <- timeout 1000000 (hashInputArgsObserved shExe ["-c", "trap '' TERM; printf x; exec sleep 30"] "probe" stallCancelCell)
  stallCancelEnd <- getMonotonicTime
  assert "outer cancellation interrupts the read-parked resistant exchange" (cancelledStall == Nothing)
  assert "read-parked resistant cancellation lands promptly" ((stallCancelEnd - stallCancelStart) < 5.0)
  awaitOriginalReaped "read-parked resistant cancellation" stallCancelCell
  pong shaTool
  healthyCell <- newIORef Nothing
  healthy <- hashInputArgsObserved shaTool [] "probe" healthyCell
  case healthy of
    Left why -> ioError (userError ("healthy digest refused: " ++ why))
    Right digest -> do
      assert "healthy digest is 64 lowercase hex" (isLowerHex64 digest)
      awaitOriginalReaped "healthy digest" healthyCell
  pong shaTool
  reapedAccepts <- try (requireReaped "meta" "probe (digest child reaped)") :: IO (Either IOException ())
  assert "reaped gate accepts the confirmed-reap note" (not (isLeft reapedAccepts))
  reapedRejects <- try (requireReaped "meta" "probe (cleanup unknown: digest child not reaped)") :: IO (Either IOException ())
  assert "reaped gate rejects the unknown note: unknown is never cleanup-PASS" (isLeft reapedRejects)
  unknownAccepts <- try (requireUnknown "meta" "probe (cleanup unknown: digest child not reaped)") :: IO (Either IOException ())
  assert "unknown gate accepts the unknown note" (not (isLeft unknownAccepts))
  unknownRejects <- try (requireUnknown "meta" "probe (digest child reaped)") :: IO (Either IOException ())
  assert "unknown gate rejects the reaped note" (isLeft unknownRejects)
  -- Failed releases prove nothing about the device release (pinned
  -- base: NoBuffering writes synchronously; with an empty buffer an
  -- 'hClose' exception can be the device-close failure itself, and a
  -- flush failure can mask the device-close failure), so production
  -- maps every failed close to unresolved. This pins the exact
  -- production mapping ('classifyCloseOutcome'), including the
  -- vanished-reader failure that must never count as proven release.
  assert "completed release is the only clean close"
    (classifyCloseOutcome (Just (Right ())) == ClosedClean)
  let vanished = mkIOError resourceVanishedErrorType "hClose" Nothing Nothing :: IOException
  assert "vanished-reader failure on close is unresolved, never proven release"
    (classifyCloseOutcome (Just (Left vanished)) == CloseUnresolved)
  assert "unrelated close failure is unresolved"
    (classifyCloseOutcome (Just (Left (userError "boom"))) == CloseUnresolved)
  assert "timed-out close is unresolved"
    (classifyCloseOutcome Nothing == CloseUnresolved)
  -- Failed write-end disposal after a write timeout proves nothing
  -- about the device release either — except the one report the
  -- production path can make: with a CONFIRMED reap the vanished
  -- reader is the expected dead-pipe report (the recipient is gone,
  -- so the abandoned bytes are undeliverable). This pins the exact
  -- production mapping ('classifyAbandonedWriteClose') both ways, so
  -- a genuine un-reaped release or a wedged flush is NEVER a
  -- cleanup-PASS.
  assert "completed abandoned write-end release is clean"
    (classifyAbandonedWriteClose (Just (Right ())) True == ClosedClean)
  assert "completed abandoned write-end release is clean without a reap"
    (classifyAbandonedWriteClose (Just (Right ())) False == ClosedClean)
  let vanishedWrite = mkIOError resourceVanishedErrorType "hClose" Nothing Nothing :: IOException
  assert "vanished-reader failure with a confirmed reap is a completed release"
    (classifyAbandonedWriteClose (Just (Left vanishedWrite)) True == ClosedClean)
  assert "vanished-reader failure without a reap stays unresolved"
    (classifyAbandonedWriteClose (Just (Left vanishedWrite)) False == CloseUnresolved)
  assert "unrelated failure with a confirmed reap stays unresolved"
    (classifyAbandonedWriteClose (Just (Left (userError "boom"))) True == CloseUnresolved)
  assert "timed-out abandoned write-end release stays unresolved"
    (classifyAbandonedWriteClose Nothing True == CloseUnresolved)
  pong shaTool
  unspawnedCell <- newIORef Nothing
  unspawned <- hashInputArgsObserved "/nonexistent/sha256sum-missing" [] "probe" unspawnedCell
  case unspawned of
    Left _ -> do
      cellState <- readIORef unspawnedCell
      case cellState of
        Nothing -> pure ()
        Just _ -> ioError (userError "missing tool unexpectedly recorded a child probe")
      unspawnedAwait <- try (awaitOriginalReaped "unspawned digest child" unspawnedCell) :: IO (Either IOException ())
      assert "unspawned probe never passes as reaped" (isLeft unspawnedAwait)
    Right _ -> ioError (userError "missing tool unexpectedly produced a digest")
  pong shaTool
  probePath <- writeTempFile "probe.bin" "probe"
  failingFile <- hashFileBytes falseExe probePath
  assert "file digest with a failing tool refuses" (isLeft failingFile)
  missingFile <- hashFileBytes "/nonexistent/sha256sum-missing" probePath
  assert "file digest with a missing tool refuses" (isLeft missingFile)
  removeFile probePath
  where
    -- Owned-child cleanup evidence for one refusal path: a real
    -- digest must still succeed, so held pipes fail loudly instead
    -- of leaking into later rows. This is hygiene only, never
    -- liveness evidence: a healthy digest cannot prove a prior
    -- child gone.
    pong healthyTool = do
      probe <- hashInputText healthyTool "probe"
      assert "digest exchange stays healthy after a refused child" (not (isLeft probe))
    -- A reaped cleanup is never a passing positive on its own: the
    -- row must already have refused above, and the note only proves
    -- the owned child did not leak. A leaked or unknown cleanup
    -- fails its row loudly here instead of passing on a pong.
    requireReaped ctx why
      | "(digest child reaped)" `isInfixOf` why = pure ()
      | otherwise = ioError (userError (ctx ++ " leaked its child: " ++ why))
    -- An unclean cleanup (any I/O failure on signal, close or reap)
    -- is an honest unknown, never a claimed reap: the row must
    -- carry the unknown note instead of the reaped one.
    requireUnknown ctx why
      | "(cleanup unknown" `isInfixOf` why = pure ()
      | otherwise = ioError (userError (ctx ++ " hid its cleanup outcome: " ++ why))
    -- Independently await the ORIGINAL digest child through the
    -- reaped probe the exchange recorded at spawn: no follow-up
    -- digest is consulted, so a healthy pong cannot mask a prior
    -- leak. Fails loudly when the child was never spawned or is
    -- still unreaped after a bounded wait.
    awaitOriginalReaped :: String -> IORef (Maybe (IO Bool)) -> IO ()
    awaitOriginalReaped ctx cell = do
      probeM <- readIORef cell
      probe <- case probeM of
        Just p -> pure p
        Nothing -> ioError (userError (ctx ++ ": digest child was never spawned"))
      go probe (20 :: Int)
      where
        go p 0 = do
          reaped <- p
          unless reaped (ioError (userError (ctx ++ " leaked its child: original digest child still unreaped")))
        go p n = do
          reaped <- p
          unless reaped (threadDelay 100000 >> go p (n - 1))
    -- The advertised whole-stage bound in seconds, read off the
    -- production bound itself so the budget control cannot drift
    -- from what the stage promises.
    totalSecs = fromIntegral hashTotalMicros / 1000000.0
    isLowerHex64 text = length text == 64 && all isLowerHex text
    isLowerHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
