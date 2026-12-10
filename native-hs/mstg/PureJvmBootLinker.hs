-- SPDX-License-Identifier: Apache-2.0
-- | Pure in-process multi-module boot linker for the JVM target
-- (w267-06): compiles real multi-module Haskell programs
-- (@Main.hs@ importing a local ADT\/closure @Lib.hs@) through
-- @StgToMstg -> MstgOpt -> MstgToJvmClass@ and links them to one
-- self-contained runnable @.jar@, entirely inside the running
-- Haskell process. No Java compiler subprocess and no external
-- compiler, @java@, @javac@, or @jar@ tool runs at link time
-- ('INV-COMP-006'); the only toolchain call is the pinned GHC 9.14
-- library driven in-process by 'compileHsToMstg' ('INV-COMP-001').
--
-- The link is strict ('linkCompiledJarStrict'): an empty or
-- duplicate module set, a home import absent from the set (an
-- unlinked external module), or an entry naming no top-level binder
-- refuses deterministically with no jar bytes, rather than emitting
-- a jar that stubs the missing module and misbehaves at run time.
-- Multi-constructor ADTs (recursive @Tree@, @Maybe@, lists),
-- local closures and partial applications, and @Int#@\/@Word#@
-- arithmetic ride the shared pipeline: 'mergeForLink' unboxes the
-- @Int@ entry and nullary tops, @MstgToJvmClass@ lowers tags, @Pap@
-- nodes and primop lanes to verified @ClassFile v69@ bytes, and the
-- JVM leg packs and re-verifies the jar before any byte leaves.
--
-- Recursive and mutually recursive closures, higher-order
-- combinators (function arguments, returned closures), pure and
-- IO exceptions (@error@, @raiseIO#@ under @catch#@), and shared
-- or self-referential CAFs (@ones = 1 : ones@) link through the
-- same strict path (w271-s9a): multi-nullary constructors such as
-- @Bool@ ride distinct empty data classes, top-level free lists
-- resolve constructor captures, arity-0 tops load one shared
-- blackhole-tolerant thunk, lifted @Int@ entries print through
-- the boxed-@Integer@ path, and @error@ throws a genuine
-- @HsExn@ the @catch#@ table can observe.
module PureJvmBootLinker
  ( LinkSpec (..)
  , defaultLinkSpec
  , LinkStats (..)
  , linkModulesJar
  , unsupportedPrimopReason
  , resolveBootEntry
  , compileLinkJar
  , nonClosedReason
  , canonicaliseJarBytes
  , manifestMainClass
  , deterministicJarStamp
  ) where

import qualified Data.ByteString as BS
import Data.List (intercalate, isPrefixOf, nub, sort, sortBy)
import Data.Ord (comparing)
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig
  , compileHsToMstg
  , defaultLinkEntry
  , linkCompiledJarStrict
  )
import MstgAst
  ( MstgAlt (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgOp (..)
  , MstgRhs (..)
  , binderIdent
  , miName
  )
import JarWriter
  ( ZipEntryRaw (..)
  , decodeNameBytes
  , readZipEntriesRaw
  , writeJarWithManifestRaw
  )

-- | Link configuration: the strict entry binder name and whether
-- the merged unit must pass the MSTG lint at link time.
data LinkSpec = LinkSpec
  { lsEntry :: String
  , lsLint :: Bool
  } deriving (Eq, Show)

-- | Default spec: strict entry, no link lint (the per-module lint
-- already ran inside 'compileHsToMstg' when configured there).
defaultLinkSpec :: String -> LinkSpec
defaultLinkSpec entry = LinkSpec {lsEntry = entry, lsLint = False}

-- | What one successful link joined: module count plus the stable,
-- sorted module names, so receipts are deterministic.
data LinkStats = LinkStats
  { lsModules :: Int
  , lsModuleNames :: [String]
  , lstEntry :: String
  } deriving (Eq, Show)

-- | Refuse a module set that cannot link closed, before any
-- lowering: empty, duplicate-named, or importing a home module that
-- is not in the set. The import check itself lives in
-- 'linkCompiledJarStrict'; this preflight only names the failure
-- class deterministically for callers that link pre-compiled units.
nonClosedReason :: [CompiledModule] -> Maybe String
nonClosedReason [] = Just "pure-link: no input modules"
nonClosedReason mods
  | not (null dupes) =
      Just ("pure-link: duplicate module(s): " ++ intercalate ", " dupes)
  | not (null missing) =
      Just ("pure-link: unlinked external module(s): " ++ intercalate ", " missing)
  | otherwise = Nothing
  where
    names = map cmName mods
    dupes = [n | n <- nub names, length (filter (== n) names) > 1]
    missing = nub [imp | m <- mods, (imp, _) <- cmImports m, imp `notElem` names]

-- | Link already-compiled modules to verified runnable jar bytes.
-- The entry must name a top-level binder of the merged unit and
-- every recorded home import must be present in the set; both
-- failures are deterministic refusals with no bytes returned.
linkModulesJar :: LinkSpec -> [CompiledModule] -> Either String (BS.ByteString, LinkStats)
linkModulesJar spec mods = case nonClosedReason mods of
  Just why -> Left why
  Nothing -> case unsupportedPrimopReason mods of
    Just why -> Left why
    Nothing -> do
      -- Canonical module order first ('INV-TEST-004'): merge order, and
      -- therefore class content order, must not follow caller file order.
      let ordered = sortBy (comparing cmName) mods
      jar0 <- linkCompiledJarStrict (lsLint spec) (lsEntry spec) ordered
      jar <- canonicaliseJarBytes jar0
      Right (jar, LinkStats (length mods) (sort (map cmName mods)) (lsEntry spec))

-- | Primops whose JVM lowering is a stub, a silent default, or a
-- non-terminating retry loop (see Note [W274 Unsupported Concurrency
-- Primops]): '@forkIO@' children never run (@fork#@ discards its
-- action), '@atomicModifyIORef''@ spins forever (the CAS lowering
-- compares the current payload against the /new/ boxed value by
-- identity, so it can never succeed), '@casMutVar#'@ always reports
-- failure, and '@tryPutMVar#'@\/'@isEmptyMVar#'@ mis-lower their flag
-- lane (@HsMVar@ cast to @Integer@ at run time). Emitting a jar for
-- these programs would hang or crash instead of failing, so the
-- linker refuses them deterministically with no jar bytes.
unsupportedPrimops :: [String]
unsupportedPrimops =
  [ "atomicModifyMutVar2#", "atomicModifyMutVar_#", "atomicSwapMutVar#"
  , "casMutVar#", "fork#", "forkOn#", "isEmptyMVar#", "tryPutMVar#"
  ]

-- | Refuse a module set using an unsupported primop (see
-- 'unsupportedPrimops'), naming every offending primop sorted.
unsupportedPrimopReason :: [CompiledModule] -> Maybe String
unsupportedPrimopReason mods = case hits of
    [] -> Nothing
    _ -> Just ("pure-link: unsupported primop(s) on JVM lane: "
          ++ intercalate ", " hits
          ++ " (forkIO/atomicModify/cas/tryPut/isEmptyMVar lower to stubs or hangs; rewrite without them)")
  where
    hits = nub (sort [n | m <- mods, n <- modulePrimops (cmOptimized m), n `elem` unsupportedPrimops])

-- | Every primop name occurring in one module's items.
modulePrimops :: MstgModule -> [String]
modulePrimops mm = concatMap itemPrimops (mstgItems mm)
  where
    itemPrimops (MBindGroup _ binds) = concatMap bindPrimops binds
    itemPrimops (MStringItem _ _) = []
    bindPrimops (MstgBind _ rhs) = rhsPrimops rhs
    rhsPrimops (MClosure _ _ _ _ body _ _) = exprPrimops body
    rhsPrimops (MConRhs _ _ _ _) = []
    rhsPrimops (MThunk e) = exprPrimops e
    rhsPrimops (MSingleEntry e) = exprPrimops e
    rhsPrimops (MSelector _ _ _) = []
    altPrimops (MstgAlt _ _ e) = exprPrimops e
    exprPrimops (MOp op _ _ _) = [opName op]
    exprPrimops (MCase e _ _ alts) = exprPrimops e ++ concatMap altPrimops alts
    exprPrimops (MLet _ binds e) = concatMap bindPrimops binds ++ exprPrimops e
    exprPrimops (MLetNoEscape _ binds e) = concatMap bindPrimops binds ++ exprPrimops e
    exprPrimops (MTick _ e) = exprPrimops e
    exprPrimops (MSpeculativeEval _ e1 e2) = exprPrimops e1 ++ exprPrimops e2
    exprPrimops (MTmcLoop _ _ e _ _ _) = exprPrimops e
    exprPrimops (MSimdCountedLoop _ _ _ e) = exprPrimops e
    exprPrimops (MChargeBytes _ e) = exprPrimops e
    exprPrimops (MApp _ _) = []
    exprPrimops (MVar _) = []
    exprPrimops (MLit _) = []
    exprPrimops (MCon _ _) = []
    exprPrimops (MDirectCall _ _ _) = []
    exprPrimops (MPureRecCall _ _ _ _) = []
    exprPrimops (MUnboxedReturn _ _) = []
    exprPrimops (MAllocCon _ _ _) = []
    exprPrimops (MAllocSelector _ _ _) = []
    exprPrimops (MManagedSlice _ _ _) = []
    exprPrimops (MRegionVirtualCon _ _) = []
    exprPrimops (MMakeHaskellWeak _ _ _) = []
    opName (MPrimOp n) = n
    opName (MPrimCall n _) = n
    opName (MForeignDynamic n _) = n
    opName (MForeignStatic n _ _ _) = n

-- | Fixed ZIP stamp of every canonical jar: DOS date @1980-01-01@,
-- time @00:00:00@ (word pair @0x0021@\/@0x0000@, as 'JarWriter' stamps).
deterministicJarStamp :: (Int, Int)
deterministicJarStamp = (0x0021, 0x0000)

jarManifestName :: String
jarManifestName = "META-INF/MANIFEST.MF"

-- | Extract the single @Main-Class@ value from manifest payload bytes:
-- CRLF lines, space-continuation unfolded per the JAR spec. Missing,
-- empty, or duplicated @Main-Class@ refuses (fail closed).
manifestMainClass :: BS.ByteString -> Either String String
manifestMainClass bytes = do
  text <- decodeNameBytes bytes
  case [drop (length ("Main-Class:" :: String)) l | l <- logicalLines text, "Main-Class:" `isPrefixOf` l] of
    [value] | not (null (trim value)) -> Right (trim value)
    [] -> Left "deterministic-jar: manifest carries no Main-Class"
    _ -> Left "deterministic-jar: manifest carries duplicate Main-Class"
  where
    trim = reverse . dropWhile (`elem` " \r") . reverse . dropWhile (`elem` " \r")
    logicalLines t = go (map (filter (/= '\r')) (lines t)) []
      where
        go [] acc = reverse acc
        go (l : rest) acc = case rest of
          (next : more) | " " `isPrefixOf` next -> go ((l ++ drop 1 next) : more) acc
          _ -> go rest (l : acc)

-- | Rewrite jar bytes into the one canonical byte shape
-- ('INV-TEST-004'): manifest first carrying its extracted
-- @Main-Class@, remaining entries ascending by path, every entry
-- STORED\/raw payload preserved, DOS stamp fixed at
-- 'deterministicJarStamp' (1980-01-01 00:00:00). Refuses jars with
-- no manifest, no\/duplicate @Main-Class@, no payload entries, or
-- duplicate entry names (the raw writer refuses the last). Repeated
-- builds of the same program are byte-identical regardless of
-- input module order or wall-clock time.
canonicaliseJarBytes :: BS.ByteString -> Either String BS.ByteString
canonicaliseJarBytes bytes = do
  entries <- readZipEntriesRaw bytes
  let (manifests, payloads) = partitionJarEntries entries
  mainClass <- case manifests of
    [m] -> manifestMainClass (zerPayload m)
    [] -> Left "deterministic-jar: jar carries no META-INF/MANIFEST.MF"
    _ -> Left "deterministic-jar: jar carries duplicate manifests"
  if null payloads
    then Left "deterministic-jar: jar carries no payload entries"
    else writeJarWithManifestRaw (Just mainClass) [] payloads
  where
    partitionJarEntries = foldr step ([], [])
      where
        step e (ms, ps) = if zerPath e == jarManifestName then (e : ms, ps) else (ms, e : ps)

-- | Top-level occurrence names bound by one optimized module, in
-- module order (the linker's own copy of the pipeline's scan).
bootTopNames :: MstgModule -> [String]
bootTopNames mm =
  [miName (binderIdent binder) | item <- mstgItems mm, MstgBind binder _ <- itemBinds item]
  where
    itemBinds (MBindGroup _ binds) = binds
    itemBinds _ = []

-- | Default JVM boot entry for a closed module set with no explicit
-- @--entry@: a bound @entry@ binder wins over @main@. The JVM leg
-- enters a nullary @Int@ binder and prints it ('emitJarBytes'), so
-- the pipeline default (@main@ when bound) selects the @IO ()@
-- action and the link refuses with @entry main arity mismatch@,
-- even though @entry@ is bound. Boot-archive imports (@Data.List@,
-- @Data.Maybe@, \u2026) resolve through the pinned externals, so only
-- home binders decide the entry here. Without a bound @entry@ this
-- is exactly 'defaultLinkEntry' (fail-closed on binder-less sets).
resolveBootEntry :: [CompiledModule] -> Either String String
resolveBootEntry mods
  | "entry" `elem` tops = Right "entry"
  | otherwise = defaultLinkEntry (map cmOptimized mods)
  where
    tops = concatMap bootTopNames (map cmOptimized mods)

-- | Compile real @.hs@ sources in-process ('compileHsToMstg') and
-- link them with 'linkModulesJar': the one-call path from
-- multi-module Haskell source to a standalone runnable @.jar@.
compileLinkJar :: InTreeConfig -> [FilePath] -> LinkSpec
               -> IO (Either String (BS.ByteString, LinkStats))
compileLinkJar cfg files spec = do
  compiled <- compileHsToMstg cfg files
  pure (compiled >>= linkModulesJar spec)

{-
Note [W274 Unsupported Concurrency Primops]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The JVM lane lowers the cell primops used by sequential
@IORef@\/@MVar@ programs (@newMutVar#@, @readMutVar#@,
@writeMutVar#@, @newMVar#@, @putMVar#@, @takeMVar#@,
@tryTakeMVar#@) over real volatile carriers, and those programs
link and run (w274-s9b triad: 127, matching native GHC). Four
concurrency primop families have no honest lowering yet:

* @fork#@\/@forkOn#@ (@forkIO@) lower to the verified zero stub:
  the child action is evaluated and discarded, so a handshake
  through an empty 'MVar' observes a null payload.
* @atomicModifyMutVar2#@\/@atomicModifyMutVar_#@
  (@atomicModifyIORef'@) retry on @casMutVar#@, whose lowering
  identity-compares the current payload with the /new/ boxed
  value; boxed payloads never match, so the loop never ends.
  @atomicSwapMutVar#@ falls through to the type-default stub.
* @tryPutMVar#'s flag lane and @isEmptyMVar#@ (through the base
  wrappers) cast the @HsMVar@ carrier itself to @Integer@.

'unsupportedPrimopReason' refuses these eight primops at link
time with no jar bytes, deterministically, instead of emitting
a jar that hangs ('atomicModifyIORef''), crashes with a null
payload (@forkIO@ handshake), or crashes with a carrier cast
(@tryPutMVar@\/@isEmptyMVar@). The check is a total scan of
the optimized modules' 'MOp' nodes, so it fires identically
for fresh @.hs@ compiles and resumed @.bmstg@ units.
-}
