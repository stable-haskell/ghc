-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
-- | Pure-Haskell multi-module @.hs@ \/ @.mstg@ \/ @.bmstg@ to
-- @ClassFile v69@ linker and executable @.jar@ assembler.
--
-- 'linkWorkloadJar' links user\/workload 'MstgModule's against the
-- cached or on-demand 'JvmBootArchiveLower' boot modules (or a
-- selective reachable boot-module closure of them) plus the embedded
-- @bridge\/rt@ classes from 'JvmPureRtsGen', stamping @Main-Class@,
-- @Class-Path@ and fat-JAR entries deterministically. Manifest
-- digests use 'MstgCasHasher' (CommonCrypto\/OpenSSL SHA-256):
-- SHA-256 is never hand-rolled here.
--
-- 'compileHsToMstg' compiles @.hs@ sources in memory through the
-- pinned GHC API with an @stgToCmmHook@ calling
-- 'StgToMstg.exportMstgModule' directly (the @--jstg-only@ route: no
-- code generation, empty Cmm). 'runJarLive' executes the linked jar
-- on live Java 25, never passing @-Xverify:none@. Zero @Codegen.java@,
-- zero @javac@, zero @jar@ CLI, zero Python ('INV-COMP-006').
--
-- Remote build (example; run via @scripts\/remote_ssh.sh@, never
-- locally):
--
-- @
-- GHC=...\/ghc; $GHC --make -O1 -Wall -Werror -threaded -rtsopts \\
--   -hide-all-packages -package base -package bytestring \\
--   -package containers -package directory -package filepath \\
--   -package process -package ghc -package ghc-boot \\
--   -inative-hs\/driver \\
--   -inative-hs\/mstg \\
--   -inative-hs\/codegen -inative-hs\/jstg \\
--   -inative-hs\/jstg \\
--   -main-is Main native-hs\/driver\/PureJvmSuiteRunner.hs \\
--   -outputdir ... -o ...\/ghc-pure-jvm-suite
-- @
module PureJvmBootLinker
  ( BootLinkSpec (..)
  , BootLinkStats (..)
  , defaultBootLinkSpec
  , linkWorkloadJar
  , linkWorkloadJarOpt
  , prepareEntrySlice
  , linkSlicedJar
  , manifestFor
  , manifestDigest
  , contentDigest
  , reachableBootModules
  , optimizeMstg
  , GhcToolchain (..)
  , compileHsToMstg
  , JavaRun (..)
  , runJarLive
  , buildNativeOracle
  , checkClassFileV69
  , countClassMethods
  , jarEntries
  , findManifest
  , manifestHeaders
  , manifestMainClass
  , loadBootModules
  , bootAbiMajor
  , checkBootAbi
  , checkBootEpoch
  , checkDuplicateBootModules
  , checkMstgTargets
  , strictSum
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Data.Bits ((.|.), shiftL)
import Data.Char (isHexDigit, isSpace)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (intercalate, partition, sort, sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word16, Word32)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeBaseName, takeExtension)
import System.Process (proc, readCreateProcessWithExitCode)
import System.Timeout (timeout)

import qualified GHC as G
import GHC.Driver.Env (hsc_all_home_unit_ids, hsc_hooks, hsc_logger)
import qualified GHC.Driver.Make as Make
import GHC.Driver.Messager (Messager, batchMsg, batchMultiMsg)
import GHC.Driver.Hooks (Hooks (..))
import GHC.Driver.Monad (getSession, modifySession)
import GHC.Driver.Pipeline (runPhase)
import GHC.Driver.Pipeline.Phases (PhaseHook (..), TPhase (..))
import GHC.Driver.Session
  ( DynFlags (..)
  , GeneralFlag (..)
  , gopt_set
  )
import GHC.Platform (Platform)
import GHC.StgToCmm.Config (stgToCmmOmitIfPragmas, stgToCmmPlatform, stgToCmmThisModule)
import GHC.StgToCmm.Closure (mkConLFInfo, mkLFReEntrant, mkLFStringLit, mkLFThunk)
import GHC.StgToCmm.Layout (mkArgDescr)
import GHC.StgToCmm.Types (LambdaFormInfo (..), ModuleLFInfos)
import GHC.Types.Basic (TopLevelFlag (TopLevel))
import GHC.Types.Id (Id, idName, idType)
import GHC.Types.Name.Env (mkNameEnv)
import GHC.Types.SrcLoc (noLoc)
import GHC.Types.Unique.Supply (initUniqSupply)
import GHC.Types.Var.Set (isEmptyDVarSet)
import GHC.Unit.Module (moduleName, moduleNameString)
import GHC.Stg.Syntax (CgStgRhs, CgStgTopBinding, GenStgBinding (..), GenStgRhs (..), GenStgTopBinding (..))
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (assertPpr)
import GHC.Version (cProjectVersion)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Types.Error (isEmptyMessages, mkUnknownDiagnostic)
import GHC.Types.SourceError (throwErrors)

import Jstg.Ast (AstDoc, astModule)
import MstgAst (MstgModule (..), MstgIdent (..), MstgBinder (..), MstgArg (..), MstgAlt (..), MstgAltCon (..), MstgExpr (..), MstgRhs (..), MstgBind (..), MstgItem (..), MstgDataCon (..), MstgTyCon (..), MstgExternal (..), MstgRep (..), freeVarsRhsSet, jvm25Profile)
import MstgBridge (toJstgDoc)
import MstgCodec (thawBinary, thawText)
import MstgLint (LintError (..), lintModule)
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToJvmClass (JvmProgram (..), jvmCompileModules)
import qualified MstgCasHasher as Cas
import JarWriter (ZipEntryRaw (..), crc32, readZipEntriesRaw, writeJarWithManifestRaw)
import StgToMstg (StgInput (..), exportMstgModule)

-- ---------------------------------------------------------------------------
-- Entry-slice link stage: merge, normalize, unbox, prune
-- ---------------------------------------------------------------------------
--
-- These mirror @StgMultiTargetPipeline@ exactly (same semantics, same
-- fail-closed errors) but live here so the pure-JVM suite keeps its
-- narrow build closure: importing that module would drag the CIL and
-- native codegen backends (and their include dirs) into every
-- @ghc-pure-jvm-suite@ build.

-- | Merge modules (e.g. @WorkLib@ + @WorkMain@) into a single closed
-- module. Items, data constructors, tycons and externals
-- concatenate; externals that resolve to a home top-level binder in
-- the merged scope are dropped (uses address the home binder first),
-- as are duplicate constructor, tycon and external rows. Name
-- collisions are deliberately tolerated here: GHC emits synthetic
-- same-named binders (e.g. the @:Main@ program @main@ next to the
-- user's @Main.main@) that dead-code pruning removes before any
-- backend sees the module. The merged module keeps the first
-- module's unit, name, target, header and advisory rows.
mergeMstgModules :: [MstgModule] -> Either String MstgModule
mergeMstgModules [] = Left "link: no input modules"
mergeMstgModules mms@(first : _) = do
  let tops = [(binderIdent b, b) | mm <- mms, item <- mstgItems mm, b <- boundBindersOf item]
      topSet = Set.fromList [ident | (ident, _) <- tops]
      externals =
        [ e
        | mm <- mms
        , e@(MstgExternal ident _ _ _ _ _) <- mstgExternals mm
        , ident `Set.notMember` topSet
        ]
      cons = dedupeOn conIdent (concatMap mstgDataCons mms)
      tycons = dedupeOn tyconIdent (concatMap mstgTyCons mms)
  Right
    ( first
        { mstgItems = concatMap mstgItems mms
        , mstgDataCons = cons
        , mstgTyCons = tycons
        , mstgExternals = dedupeOn extIdent externals
        }
    )
  where
    boundBindersOf (MBindGroup _ binds) = [b | MstgBind b _ <- binds]
    boundBindersOf (MStringItem _ _) = []
    conIdent (MstgDataCon ident _ _ _ _) = ident
    tyconIdent (MstgTyCon ident _) = ident
    extIdent (MstgExternal ident _ _ _ _ _) = ident

-- | Fail closed when two distinct top-level identities share one
-- binder name in the module the backends will see: every backend keys
-- its symbol table by name, so survivors of pruning can never link
-- ambiguously. Runs after 'pruneDeadFromEntry', never at merge time,
-- so GHC-synthesized same-named binders that pruning removes (e.g.
-- the @:Main@ program @main@ shadowing the user's @Main.main@) do not
-- fail the link.
checkUniqueTopNames :: MstgModule -> Either String ()
checkUniqueTopNames mm = case collidingNames [(ident, ident) | ident <- tops] of
  (name : _) -> Left ("link: top-level name collision after pruning: " ++ name)
  [] -> Right ()
  where
    tops = [binderIdent b | item <- mstgItems mm, MstgBind b _ <- bindsOf item]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []

-- | Names claimed by two distinct identities: every backend keys its
-- symbol table by binder name, so these can never link.
--
-- B3: groups accumulate member sets directly (linear in the binder
-- count). The old 'fromListWith (++)' shape re-appended per name and
-- rebuilt a set per group afterwards.
collidingNames :: [(MstgIdent, MstgIdent)] -> [String]
collidingNames pairs =
  [ name
  | (name, idents) <- Map.toList groups
  , Set.size idents > 1
  ]
  where
    groups = Map.fromListWith Set.union [(miName ident, Set.singleton ident) | (ident, _) <- pairs]

-- | First occurrence wins; order-preserving.
dedupeOn :: Ord k => (a -> k) -> [a] -> [a]
dedupeOn key = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | key x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert (key x) seen) xs

-- | Move default alternatives last in every @MCase@ in the module.
-- GHC STG prints @__DEFAULT@ first, but STG tries it after all
-- specific alternatives (native execution proves it); every backend
-- requires the default last. The rewrite is semantics-preserving:
-- specific arms match exactly the same values in the same order, and
-- the default still catches precisely the unmatched remainder.
-- Runs before lint\/optimize\/emit so every consumer sees one shape.
normalizeAltOrder :: MstgModule -> MstgModule
normalizeAltOrder mm = mm {mstgItems = map normItem (mstgItems mm)}
  where
    normItem (MBindGroup rec binds) = MBindGroup rec (map normBind binds)
    normItem item = item
    normBind (MstgBind b rhs) = MstgBind b (normRhs rhs)
    normRhs = \case
      MClosure u c free args body ty dd -> MClosure u c free args (normExpr body) ty dd
      MThunk body -> MThunk (normExpr body)
      MSingleEntry body -> MSingleEntry (normExpr body)
      r -> r
    normAlt (MstgAlt con bs body) = MstgAlt con bs (normExpr body)
    isDefault (MstgAlt MDefaultAlt _ _) = True
    isDefault _ = False
    -- Note [B3 Native Driver Boot Perf]: one partition pass keeps
    -- specific arms ahead of the default arms (the old two-filter
    -- spelling scanned every alternative twice). Order and
    -- normalization are unchanged.
    defaultsLast alts = map normAlt specific ++ map normAlt defaults
      where
        (specific, defaults) = partition (not . isDefault) alts
    normExpr = \case
      MCase scrut b ty alts -> MCase (normExpr scrut) b ty (defaultsLast alts)
      MLet rec binds body -> MLet rec (map normBind binds) (normExpr body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map normBind binds) (normExpr body)
      MTick s body -> MTick s (normExpr body)
      MSpeculativeEval n fast fallback -> MSpeculativeEval n (normExpr fast) (normExpr fallback)
      MTmcLoop hole input nil cons fun tl -> MTmcLoop hole input (normExpr nil) cons fun tl
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (normExpr body)
      MChargeBytes n body -> MChargeBytes n (normExpr body)
      e -> e

-- | Rewrite the named entry when it is a 0-argument closure whose
-- result position evaluates to a boxed @I#@: the unwrapping pushes
-- through result cases, @let@\/tick wrappers, a direct @I#@
-- construction, and one beta step through a called non-recursive
-- closure (GHC floats shared result continuations into @$j@ join
-- points and @let@\/saturation bindings), and every unwrapped arm
-- becomes the bare @arg@ with the binder and result reps reset to
-- @int@. Total and fail-soft: any other shape is returned unchanged
-- (prune and the backends then fail closed with their honest errors).
--
-- Rationale: GHC rejects top-level unlifted bindings, so real Haskell
-- sources can only offer @entry :: Int = I# \<unboxed kernel\>@, which
-- STG keeps as a @case \<kernel\> of v -> I# v@ thunk. Every backend
-- invokes the entry as an integer-returning function, so the pipeline
-- performs exactly this one unwrapping. @I#@ is pure boxing: dropping
-- it preserves the value. When @-O1@ constant-folds the whole kernel
-- to a literal, STG keeps a static @I# lit@ constructor application
-- instead of a closure; that constant is rewritten to the equivalent
-- 0-argument closure so prune and the backends see one entry shape.
-- Inlining is sound here because the entry body evaluates at most
-- once: duplicating a thunk into one result arm cannot duplicate work
-- or observably disturb sharing.
unboxIntEntry :: String -> MstgModule -> MstgModule
unboxIntEntry entry mm = case entryBinders of
  [target] -> mm {mstgItems = map (unboxItem target) (mstgItems mm)}
  _ -> mm
  where
    entryBinders =
      [ binder
      | item <- mstgItems mm
      , MBindGroup _ binds <- [item]
      , MstgBind binder _ <- binds
      , miName (binderIdent binder) == entry
      ]
    unboxItem target (MBindGroup rec binds) = MBindGroup rec (map (unboxBind target) binds)
    unboxItem _ item = item
    unboxBind target b@(MstgBind binder rhs)
      | binderIdent binder == binderIdent target = case rhs of
          MClosure u c free [] body _ dd -> case unboxBody (startEnv target) Set.empty body of
            Just body' -> MstgBind (binder {binderReps = [MstgRep "int"]}) (MClosure u c free [] body' (Just [MstgRep "int"]) dd)
            Nothing -> b
          MConRhs _ con [arg] _
            | miName con == "I#" ->
                -- The constant is already evaluated: drop the pure
                -- @I#@ boxing exactly as 'unboxBody' does for result
                -- cases, leaving the bare literal (or variable) as the
                -- integer-returning body. Keeping the 'MCon' here
                -- would allocate the @Izh@ data object, which the
                -- @Integer@-unboxing entry path cannot cast back.
                MstgBind (binder {binderReps = [MstgRep "int"]})
                  (MClosure "updatable" "caf" [] [] (argToExpr arg) (Just [MstgRep "int"]) Nothing)
          _ -> b
      | otherwise = b
    -- The entry itself is never inlined: a self reference stops the
    -- search exactly as an unknown shape does.
    startEnv target = Map.delete (binderIdent target) (safeTopEnv mm)
    unboxBody env vis = unboxResult env vis
    -- Push the unwrapping through the result position: a result case
    -- unboxes when every arm does, wrappers recurse, a direct @I#@
    -- construction unwraps, and a variable or call in result position
    -- inlines one beta step through a known non-recursive closure and
    -- keeps unwrapping. Anything else (in particular a genuinely
    -- lifted result) fails soft so prune and the backends refuse
    -- honestly. The visited set bounds the search on recursive
    -- bindings.
    unboxResult env vis = \case
      MCase s b ty alts
        | not (null alts)
        , Just alts' <- mapM (unboxArmResult env vis) alts ->
            Just (MCase s b ty alts')
      MLet rec binds body ->
        MLet rec binds <$> unboxResult (extendSafe rec binds env) vis body
      MLetNoEscape rec binds body ->
        MLetNoEscape rec binds <$> unboxResult (extendSafe rec binds env) vis body
      MTick s body -> MTick s <$> unboxResult env vis body
      MCon con [arg]
        | miName con == "I#" -> Just (argToExpr arg)
      MVar f
        | Just rhs <- Map.lookup f env
        , f `Set.notMember` vis
        , MClosure _ _ _ [] body _ _ <- rhs ->
            unboxResult env (Set.insert f vis) body
      MApp f args
        | Just rhs <- Map.lookup f env
        , f `Set.notMember` vis
        , Just body <- applyClosed rhs args ->
            unboxResult env (Set.insert f vis) body
      _ -> Nothing
    unboxArmResult env vis (MstgAlt con bs body) = MstgAlt con bs <$> unboxResult env vis body
    -- Binders safe to inline into the entry result position:
    -- non-recursive bindings whose right-hand side never mentions the
    -- binder itself.
    safeTopEnv m = Map.fromList
      [ (binderIdent b, rhs)
      | item <- mstgItems m
      , MBindGroup rec binds <- [item]
      , not rec
      , MstgBind b rhs <- binds
      , binderIdent b `Set.notMember` freeVarsRhsSet rhs
      ]
    extendSafe rec binds env
      | rec = env
      | otherwise = foldr add env binds
      where
        add (MstgBind b rhs) acc
          | binderIdent b `Set.member` freeVarsRhsSet rhs = acc
          | otherwise = Map.insert (binderIdent b) rhs acc
    -- One beta step for a call to a known closure: substitute the
    -- atomic actuals for the formals, refusing closed (rather than
    -- capturing) when a formal or an actual variable is rebound inside
    -- the body.
    applyClosed (MClosure _ _ _ params body _ _) args
      | length params == length args
      , let sub = [(binderIdent p, a) | (p, a) <- zip params args]
      , let bound = boundIdentsExpr body
      , not (any (`Set.member` bound) (map fst sub))
      , not (any (`Set.member` bound) [v | (_, MVarArg v) <- sub]) =
          Just (substArgs sub body)
    applyClosed _ _ = Nothing
    -- Every binder position in an expression, for the capture guard.
    boundIdentsExpr :: MstgExpr -> Set.Set MstgIdent
    boundIdentsExpr = go Set.empty
      where
        go :: Set.Set MstgIdent -> MstgExpr -> Set.Set MstgIdent
        go acc = \case
          MCase s b _ alts -> goAlts (Set.insert (binderIdent b) (go acc s)) alts
            where
              -- Explicit strict tail walk over the alternatives (no
              -- list-walk combinators): each arm extends the binder set in turn,
              -- forcing the accumulator to WHNF every step.
              goAlts a [] = a
              goAlts a (MstgAlt _ bs r : rest) =
                let a' = go (foldr (Set.insert . binderIdent) a bs) r
                 in a' `seq` goAlts a' rest
          MLet _ binds r -> goBinds acc binds r
          MLetNoEscape _ binds r -> goBinds acc binds r
          MTick _ r -> go acc r
          MSpeculativeEval _ f b -> go (go acc f) b
          MTmcLoop h _ n _ _ _ -> go (Set.insert (binderIdent h) acc) n
          MSimdCountedLoop _ i _ r -> go (Set.insert (binderIdent i) acc) r
          MChargeBytes _ r -> go acc r
          _ -> acc
        goBinds acc binds r = go (foldr (Set.insert . binderIdent . bindBinder) acc binds) r
          where bindBinder (MstgBind b _) = b
    -- Substitute atomic actuals for variables; capture is excluded by
    -- 'applyClosed', so binders need no renaming on the way down.
    substArgs :: [(MstgIdent, MstgArg)] -> MstgExpr -> MstgExpr
    substArgs sub = go
      where
        goArg (MVarArg v) = case lookup v sub of
          Just a -> a
          Nothing -> MVarArg v
        goArg l = l
        goVar v = case lookup v sub of
          Just (MVarArg v') -> MVar v'
          Just (MLitArg l) -> MLit l
          Nothing -> MVar v
        goRhs (MClosure u c f as r ty dd) = MClosure u c f as (go r) ty dd
        goRhs (MConRhs cc con as dd) = MConRhs cc con (map goArg as) dd
        goRhs (MThunk r) = MThunk (go r)
        goRhs (MSingleEntry r) = MSingleEntry (go r)
        goRhs (MSelector n con a) = MSelector n con (goArg a)
        goBind (MstgBind b r) = MstgBind b (goRhs r)
        goAlt (MstgAlt con bs r) = MstgAlt con bs (go r)
        go = \case
          MApp f as -> MApp f (map goArg as)
          MVar v -> goVar v
          MLit l -> MLit l
          MCon c as -> MCon c (map goArg as)
          MOp op as reps ty -> MOp op (map goArg as) reps ty
          MCase s b ty alts -> MCase (go s) b ty (map goAlt alts)
          MLet rec bs r -> MLet rec (map goBind bs) (go r)
          MLetNoEscape rec bs r -> MLetNoEscape rec (map goBind bs) (go r)
          MTick s r -> MTick s (go r)
          MDirectCall f as reps -> MDirectCall f (map goArg as) reps
          MPureRecCall f as n reps -> MPureRecCall f (map goArg as) n reps
          MUnboxedReturn c as -> MUnboxedReturn c (map goArg as)
          MAllocCon pm c as -> MAllocCon pm c (map goArg as)
          MAllocSelector n c a -> MAllocSelector n c (goArg a)
          MSpeculativeEval n f b -> MSpeculativeEval n (go f) (go b)
          MRegionVirtualCon c as -> MRegionVirtualCon c (map goArg as)
          MTmcLoop h i n c e t -> MTmcLoop h (goArg i) (go n) c e t
          MManagedSlice a o l -> MManagedSlice (goArg a) (goArg o) (goArg l)
          MSimdCountedLoop n i b r -> MSimdCountedLoop n i (goArg b) (go r)
          MMakeHaskellWeak k v f -> MMakeHaskellWeak (goArg k) (goArg v) (fmap goArg f)
          MChargeBytes n r -> MChargeBytes n (go r)
    argToExpr (MVarArg i) = MVar i
    argToExpr (MLitArg l) = MLit l

-- | Prune a merged module down to the entry-reachable slice: the named
-- entry binder plus every top-level binding it transitively references,
-- the referenced constructors\/tycons\/externals, and the string items
-- the reachable slice references. Everything else -- GHC-generated
-- @$tc*\/@$trModule*@ metadata, unrelated top-level code such as an
-- @IO@ @main@ when the entry is a pure numeric worker, unreferenced
-- string rodata (outside the JVM runnable subset), and unreferenced
-- externals -- is dropped, so pure numeric\/ADT programs lower cleanly.
-- Exactly one top-level binder must carry the entry name; the entry
-- right-hand side must be a closure (every backend invokes it as a
-- function).
pruneDeadFromEntry :: String -> MstgModule -> Either String MstgModule
pruneDeadFromEntry entry mm = do
  entryIdent <- case [ident | (ident, _) <- topBinds, miName ident == entry] of
    [] ->
      Left
        ( "prune: unknown entry "
            ++ entry
            ++ " (top-level: "
            -- B3: linear sorted-unique over a member set; the old
            -- 'sort (nub ...)' shape compared every pair of names.
            ++ intercalate ", " (Set.toAscList (Set.fromList [miName ident | (ident, _) <- topBinds]))
            ++ ")"
        )
    [ident] -> Right ident
    _ -> Left ("prune: ambiguous entry name across modules: " ++ entry)
  case Map.lookup entryIdent rhsByIdent of
    Just (MClosure {}) -> Right ()
    Just _ -> Left ("prune: entry right-hand side is not a function: " ++ entry)
    Nothing -> Left ("prune: entry has no right-hand side: " ++ entry)
  let reach = reachablePrune topSet rhsByIdent entryIdent
      reachCons = Set.unions [conIdentsOfPrune rhs | (ident, rhs) <- topBinds, ident `Set.member` reach]
      keepBind ident = ident `Set.member` reach
      -- Every identity the reachable slice mentions, including string
      -- rodata binders (never in 'topSet', so reachability ignores them).
      allFree = Set.unions [freeVarsRhsSet rhs | (ident, rhs) <- topBinds, ident `Set.member` reach]
      keepStr ident = ident `Set.member` allFree
      items =
        [ group
        | item <- mstgItems mm
        , group <- pruneItem keepBind keepStr item
        ]
      conSet = Set.fromList [con | MstgDataCon con _ _ _ _ <- mstgDataCons mm, con `Set.member` reachCons]
      tyconSet = Set.fromList [tc | MstgDataCon _ tc _ _ _ <- mstgDataCons mm, tc `Set.member` reachConsTcs conSet]
      -- Externals the reachable slice actually mentions: 'reach' only
      -- ever holds top-level binders (the fixpoint intersects with
      -- 'topSet'), so deriving the set from 'reach' alone keeps
      -- nothing; compiler-conjured values such as the @Unit# (##)@
      -- void passed to pattern-match @fail@ would be dropped and the
      -- backend would refuse the slice with @unbound variable@.
      extSet = Set.fromList [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm, ident `Set.member` allFree]
  Right
    ( mm
        { mstgItems = items
        , mstgDataCons = [dc | dc@(MstgDataCon con _ _ _ _) <- mstgDataCons mm, con `Set.member` conSet]
        , mstgTyCons = [tc | tc@(MstgTyCon ident _) <- mstgTyCons mm, ident `Set.member` tyconSet]
        , mstgExternals = [e | e@(MstgExternal ident _ _ _ _ _) <- mstgExternals mm, ident `Set.member` extSet]
        }
    )
  where
    topBinds = [(ident, rhs) | item <- mstgItems mm, MstgBind binder rhs <- bindsOf item, let ident = binderIdent binder]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []
    topSet = Set.fromList [ident | (ident, _) <- topBinds]
    rhsByIdent = Map.fromList topBinds
    reachConsTcs cons = Set.fromList [tc | MstgDataCon con tc _ _ _ <- mstgDataCons mm, con `Set.member` cons]
    pruneItem keep _ (MBindGroup rec binds) =
      let kept = [MstgBind b rhs | MstgBind b rhs <- binds, keep (binderIdent b)]
       in [MBindGroup rec kept | not (null kept)]
    pruneItem _ keepStr (MStringItem b s) = [MStringItem b s | keepStr (binderIdent b)]

-- | Fixpoint of top-level binders reachable from the entry through
-- 'freeVarsRhsSet' (locals never intersect the top set, so they are
-- ignored here).
reachablePrune :: Set.Set MstgIdent -> Map.Map MstgIdent MstgRhs -> MstgIdent -> Set.Set MstgIdent
-- B3: worklist fixpoint over the frontier only (linear in the
-- reachable slice). The old shape re-derived every known binder's
-- dependencies per round, which is quadratic in the slice depth.
reachablePrune topSet rhss entry = go Set.empty [entry]
  where
    go done [] = done
    go done (ident : pending)
      | ident `Set.member` done = go done pending
      -- Note [B3 Native Driver Boot Perf]: the frontier grows by a
      -- single ascending fold ('Set.foldr'), never via an
      -- intermediate 'toList' plus re-scan. Visit order is unchanged.
      | otherwise = go (Set.insert ident done) (Set.foldr (:) pending (deps ident))
    deps ident = case Map.lookup ident rhss of
      Nothing -> Set.empty
      Just rhs -> Set.intersection (freeVarsRhsSet rhs) topSet

-- | Constructor identities referenced by one right-hand side (tycons
-- resolve through the constructor table in 'pruneDeadFromEntry').
conIdentsOfPrune :: MstgRhs -> Set.Set MstgIdent
conIdentsOfPrune = \case
  MClosure _ _ _ _ body _ _ -> conIdentsOfExprPrune body
  MConRhs _ con args _ -> Set.insert con (Set.unions (map conIdentsOfArgPrune args))
  MThunk body -> conIdentsOfExprPrune body
  MSingleEntry body -> conIdentsOfExprPrune body
  MSelector _ con scrut -> Set.insert con (conIdentsOfArgPrune scrut)

conIdentsOfExprPrune :: MstgExpr -> Set.Set MstgIdent
conIdentsOfExprPrune = \case
  MApp _ _ -> Set.empty
  MVar _ -> Set.empty
  MLit _ -> Set.empty
  MCon con args -> Set.insert con (Set.unions (map conIdentsOfArgPrune args))
  MOp _ _ _ _ -> Set.empty
  MCase scrut _ _ alts ->
    Set.unions (conIdentsOfExprPrune scrut : [Set.unions (conIdentsOfAlt alt) | alt <- alts])
  MLet _ binds body -> Set.unions (conIdentsOfExprPrune body : [conIdentsOfPrune rhs | MstgBind _ rhs <- binds])
  MLetNoEscape _ binds body -> Set.unions (conIdentsOfExprPrune body : [conIdentsOfPrune rhs | MstgBind _ rhs <- binds])
  MTick _ body -> conIdentsOfExprPrune body
  MDirectCall _ _ _ -> Set.empty
  MPureRecCall _ _ _ _ -> Set.empty
  MUnboxedReturn con args -> Set.insert con (Set.unions (map conIdentsOfArgPrune args))
  MAllocCon _ con args -> Set.insert con (Set.unions (map conIdentsOfArgPrune args))
  MAllocSelector _ con scrut -> Set.insert con (conIdentsOfArgPrune scrut)
  MSpeculativeEval _ fast fallback -> Set.union (conIdentsOfExprPrune fast) (conIdentsOfExprPrune fallback)
  MRegionVirtualCon con args -> Set.insert con (Set.unions (map conIdentsOfArgPrune args))
  MTmcLoop _ _ nil con _ _ -> Set.insert con (conIdentsOfExprPrune nil)
  MManagedSlice _ _ _ -> Set.empty
  MSimdCountedLoop _ _ _ body -> conIdentsOfExprPrune body
  MMakeHaskellWeak _ _ _ -> Set.empty
  MChargeBytes _ body -> conIdentsOfExprPrune body
  where
    conIdentsOfAlt (MstgAlt MDefaultAlt _ rhs) = [conIdentsOfExprPrune rhs]
    conIdentsOfAlt (MstgAlt (MLitAlt _) _ rhs) = [conIdentsOfExprPrune rhs]
    conIdentsOfAlt (MstgAlt (MDataAlt con) _ rhs) = [Set.insert con (conIdentsOfExprPrune rhs)]

conIdentsOfArgPrune :: MstgArg -> Set.Set MstgIdent
conIdentsOfArgPrune (MVarArg _) = Set.empty
conIdentsOfArgPrune (MLitArg _) = Set.empty

-- ---------------------------------------------------------------------------
-- Link specification and statistics
-- ---------------------------------------------------------------------------

-- | Inputs for one executable link: entry spelling plus manifest stamps.
data BootLinkSpec = BootLinkSpec
  { blsEntry :: String
  -- ^ Entry spelled @Module.func@ (for example @"Main.main"@).
  , blsClassPath :: [String]
  -- ^ Optional @Class-Path@ entries (fat-JAR references).
  , blsExtraManifest :: [(String, String)]
  -- ^ Extra manifest headers beyond @Main-Class@, @Class-Path@,
  -- @Mstg-Entry@ and @Mstg-Content-SHA256@.
  } deriving (Eq, Show)

-- | Default link spec for an entry; no class path, no extras.
defaultBootLinkSpec :: String -> BootLinkSpec
defaultBootLinkSpec entry = BootLinkSpec entry [] []

-- | Deterministic link statistics for telemetry.
data BootLinkStats = BootLinkStats
  { blsClasses :: Int
  , blsMethods :: Int
  , blsClassBytes :: Int
  , blsJarBytes :: Int
  , blsBootModulesTotal :: Int
  , blsBootModulesLinked :: Int
  , blsMainClass :: String
  , blsManifestDigest :: String
  , blsClassNames :: [String]
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Deterministic manifest and digests (MstgCasHasher SHA-256)
-- ---------------------------------------------------------------------------

-- | SHA-256 hex digest of bytes via 'MstgCasHasher' (CommonCrypto on
-- @aarch64-darwin@, OpenSSL elsewhere). Never hand-rolled.
manifestDigest :: BS.ByteString -> String
manifestDigest = Cas.hashToHex . Cas.hashRaw

-- | Deterministic content digest over sorted @(class-name, bytes)@
-- pairs: names encoded as ASCII plus raw class bytes.
contentDigest :: [(String, BS.ByteString)] -> String
contentDigest classes = manifestDigest (BS.concat parts)
  where
    parts = [BSC.pack name <> bytes | (name, bytes) <- sortOn fst classes]

-- | Manifest extras for a link: @Mstg-Entry@ plus the content digest,
-- merged with caller extras (caller wins on key collision, keeping a
-- single value per header).
manifestFor :: BootLinkSpec -> [(String, BS.ByteString)] -> [(String, String)]
manifestFor spec classes =
  nubKeys ([("Mstg-Entry", blsEntry spec), ("Mstg-Content-SHA256", contentDigest classes)]
    ++ classPathHeader ++ blsExtraManifest spec)
  where
    classPathHeader = case blsClassPath spec of
      [] -> []
      cps -> [("Class-Path", unwords cps)]
    nubKeys = go Set.empty
    go _ [] = []
    go seen ((k, v) : rest)
      | k `Set.member` seen = go seen rest
      | otherwise = (k, v) : go (Set.insert k seen) rest

-- | Merge user modules entry-first, then normalize, unbox the @Int@
-- entry and prune to the entry slice (mirroring
-- 'StgMultiTargetPipeline'): merge, 'normalizeAltOrder',
-- 'unboxIntEntry', 'pruneDeadFromEntry', then the top-name collision
-- check. 'MstgOpt' (see 'linkWorkloadJarOpt') always runs on this
-- pruned slice, never on the raw merged modules, so it optimizes the
-- unboxed-int entry slice without choking on unreferenced @$tc*@ or
-- @IO@ @main@ bindings and without rewriting @I#@ before
-- 'unboxIntEntry' sees it.
prepareEntrySlice :: BootLinkSpec -> [MstgModule] -> Either String MstgModule
prepareEntrySlice spec userMods = do
  (entryMod, entryFun) <- splitLinkEntry (blsEntry spec)
  merged <- mergeMstgModules (entryModuleFirst entryMod userMods)
  let normed = normalizeAltOrder merged
      unboxed = unboxIntEntry entryFun normed
  pruned <- pruneDeadFromEntry entryFun unboxed
  case checkUniqueTopNames pruned of
    Left err -> Left err
    Right () -> pure pruned

-- | Lower one prepared entry slice plus the reachable boot closure
-- (see 'reachableBootModules', seeded from the slice) through
-- 'jvmCompileModules' with one shared global table plus embedded
-- @bridge\/rt@ classes, then assemble the executable jar.
linkSlicedJar :: BootLinkSpec -> MstgModule -> [MstgModule] -> Either String (BS.ByteString, BootLinkStats)
linkSlicedJar spec pruned bootMods = do
  let reached = reachableBootModules [pruned] bootMods
  docs <- mapM toJstgDoc (pruned : reached)
  prog <- jvmCompileModules (sortDocs docs) (blsEntry spec) []
  let classes = sortOn fst (jvmClassesOf prog)
  methods <- mapM countClassMethods (map snd classes)
  let extras = manifestFor spec classes
      raws = [ZipEntryRaw (name ++ ".class") 0 (crc32 bytes) (fromIntegral (BS.length bytes)) bytes
             | (name, bytes) <- classes]
  jar <- writeJarWithManifestRaw (Just (blsMainClassOf prog)) extras raws
  let stats = BootLinkStats
        { blsClasses = length classes
        , blsMethods = strictSum methods
        , blsClassBytes = strictSum (map (BS.length . snd) classes)
        , blsJarBytes = BS.length jar
        , blsBootModulesTotal = length bootMods
        , blsBootModulesLinked = length reached
        , blsMainClass = blsMainClassOf prog
        , blsManifestDigest = contentDigest classes
        , blsClassNames = map fst classes
        }
  Right (jar, stats)
  where
    jvmClassesOf = jvmClasses
    blsMainClassOf = dotMain . jvmMainClass
    dotMain = map (\c -> if c == '/' then '.' else c)

-- | Link user modules against boot modules into an executable jar at
-- the given 'MstgOpt' pass count (@0@ is the identity): refuse
-- cross-target and duplicate inputs first (see Note [W199 Pure JVM
-- Boot Linker Hardening]), then prepare the entry slice, optimize the
-- pruned slice, and emit. 'linkWorkloadJar' is the 0-pass entry point.
linkWorkloadJarOpt :: Int -> BootLinkSpec -> [MstgModule] -> [MstgModule] -> Either String (BS.ByteString, BootLinkStats)
linkWorkloadJarOpt opt spec userMods bootMods = do
  checkMstgTargets userMods
  checkDuplicateBootModules bootMods
  pruned <- prepareEntrySlice spec userMods
  optimized <- optimizeMstg opt pruned
  linkSlicedJar spec optimized bootMods

-- | 0-pass link: prepare the entry slice and emit it unoptimized.
linkWorkloadJar :: BootLinkSpec -> [MstgModule] -> [MstgModule] -> Either String (BS.ByteString, BootLinkStats)
linkWorkloadJar = linkWorkloadJarOpt 0

-- | Sort key keeping document order deterministic for the joint
-- user+boot lowering (mirrors @compileBootArchive@ ordering).
sortDocs :: [AstDoc] -> [AstDoc]
sortDocs = sortOn astModule

-- | Split a @Module.func@ entry spelling at the last dot for the
-- merge\/prune stage (mirrors 'MstgToJvmClass' entry handling).
splitLinkEntry :: String -> Either String (String, String)
splitLinkEntry entry =
  case break (== '.') (reverse entry) of
    (revFun, '.' : revMod)
      | not (null revFun) && not (null revMod) ->
          Right (reverse revMod, reverse revFun)
    _ -> Left ("link: entry must be spelled Module.func, got " ++ entry)

-- | Order user modules entry-module-first (stable otherwise) so the
-- merged module carries the entry module's name for @toJstgDoc@.
--
-- B3: single-pass stable partition (linear); the old double
-- comprehension traversed the module list twice.
entryModuleFirst :: String -> [MstgModule] -> [MstgModule]
entryModuleFirst entryMod mods =
  let (entry, rest) = partition ((== entryMod) . mstgName) mods
   in entry ++ rest

-- Note [W199 Pure JVM Boot Linker Hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B1 hardens the pure-JVM link boundary fail-closed across four
-- dimensions the pipeline previously trusted silently:
--
-- * ABI: 'bootAbiMajor' pins @ClassFile@ major 69 (Java 25);
--   'checkBootAbi' refuses any other major instead of emitting an
--   unloadable class file (emission itself is guarded by
--   'checkClassFileV69').
-- * Epoch: 'checkBootEpoch' refuses empty or mismatched
--   compiler-epoch stamps (INV-COMP-008), so a stale boot archive can
--   never link silently against fresh workload modules.
-- * Duplicate modules: 'checkDuplicateBootModules' refuses two boot
--   modules sharing one 'mstgName' instead of shadowing one silently;
--   'linkWorkloadJarOpt' runs it before linking.
-- * Invalid targets: 'checkMstgTargets' refuses empty, unknown, and
--   mixed 'mstgTarget' spellings; unknown ids never fall back
--   silently here (unlike 'targetProfileFor'); 'linkWorkloadJarOpt'
--   runs it before linking.
--
-- Every strict walk below is an explicit tail recursion forcing its
-- accumulator every step (so GHC 9.8.4 and 9.14 agree); every validator
-- is total and pure, and every refusal carries its reason.

-- | Strict integer sum via explicit tail recursion: space-tight, and the
-- spelling keeps GHC 9.8.4 and 9.14 in agreement.
-- See Note [W199 Pure JVM Boot Linker Hardening].
strictSum :: [Int] -> Int
strictSum xs = goStrictSum 0 xs
  where
    goStrictSum acc [] = acc
    goStrictSum acc (y : ys) =
      let acc' = acc + y
       in acc' `seq` goStrictSum acc' ys

-- | Pinned @ClassFile@ major version (Java 25) this linker emits.
-- See Note [W199 Pure JVM Boot Linker Hardening].
bootAbiMajor :: Int
bootAbiMajor = 69

-- | Refuse any class major other than 'bootAbiMajor' fail-closed.
-- See Note [W199 Pure JVM Boot Linker Hardening].
checkBootAbi :: Int -> Either String ()
checkBootAbi major
  | major == bootAbiMajor = Right ()
  | otherwise =
      Left
        ( "link: ABI mismatch: want ClassFile major "
            ++ show bootAbiMajor
            ++ ", got "
            ++ show major
            ++ " (refusing rather than emitting an unloadable class file)"
        )

-- | Refuse empty or mismatched compiler-epoch stamps fail-closed
-- (INV-COMP-008): a stale boot archive never links silently.
-- See Note [W199 Pure JVM Boot Linker Hardening].
checkBootEpoch :: String -> String -> Either String ()
checkBootEpoch live pinned
  | null live =
      Left
        "link: empty live compiler epoch (refusing rather than linking against an unstamped toolchain)"
  | null pinned =
      Left
        "link: empty pinned compiler epoch (refusing rather than linking against an unstamped toolchain)"
  | not (all isHexDigit live) =
      Left
        "link: malformed live compiler epoch (want hex digits, refusing rather than linking against an unstamped toolchain)"
  | not (all isHexDigit pinned) =
      Left
        "link: malformed pinned compiler epoch (want hex digits, refusing rather than linking against an unstamped toolchain)"
  | live == pinned = Right ()
  | otherwise =
      Left
        ( "link: epoch mismatch: live "
            ++ live
            ++ " differs from pinned "
            ++ pinned
            ++ " (refusing rather than linking stale boot modules)"
        )

-- | Refuse two boot modules sharing one name fail-closed.
-- See Note [W199 Pure JVM Boot Linker Hardening].
checkDuplicateBootModules :: [MstgModule] -> Either String ()
checkDuplicateBootModules mods = case dupes of
  [] -> Right ()
  (name : _) ->
    Left
      ( "link: duplicate boot module: "
          ++ name
          ++ " enters the link twice (refusing rather than shadowing one silently)"
      )
  where
    dupes = Map.keys (Map.filter (> 1) counts)
    counts :: Map.Map String Int
    -- Explicit strict tail walk (no list-walk combinators), value-identical to
    -- the old strict left walk with the same step.
    counts = goCounts Map.empty mods
    goCounts acc [] = acc
    goCounts acc (mm : rest) =
      let acc' = Map.insertWith (+) (mstgName mm) 1 acc
       in acc' `seq` goCounts acc' rest

-- | Valid managed-target spellings for this linker.
-- See Note [W199 Pure JVM Boot Linker Hardening].
validLinkTargets :: [String]
validLinkTargets = ["jvm25", "clr10", "llvm-phaseB", "wasmgc"]

-- | Refuse empty, unknown, and mixed 'mstgTarget' spellings
-- fail-closed: unknown ids never fall back silently.
-- See Note [W199 Pure JVM Boot Linker Hardening].
checkMstgTargets :: [MstgModule] -> Either String ()
checkMstgTargets [] = Left "link: no input modules"
checkMstgTargets mods
  | any (null . mstgTarget) mods =
      Left
        "link: module with empty target (refusing rather than assuming jvm25)"
  | otherwise = case badTargets of
      (bad : _) ->
        Left
          ( "link: invalid target: "
              ++ bad
              ++ " is not a managed profile (refusing rather than falling back silently)"
          )
      [] -> case distinctTargets (map mstgTarget mods) of
        [_single] -> Right ()
        (first : second : _) ->
          Left
            ( "link: cross-target object mismatch: input modules disagree on MSTG target "
                ++ first
                ++ " vs "
                ++ second
                ++ " (refusing rather than mixing objects across ABI profiles)"
            )
        [] -> Left "link: no input modules"
  where
    badTargets = [mstgTarget mm | mm <- mods, mstgTarget mm `notElem` validLinkTargets]
    -- Explicit strict tail walk (no list-walk combinators), value-identical:
    -- first occurrence wins, order-preserving.
    distinctTargets xs = goDistinct [] xs
    goDistinct acc [] = acc
    goDistinct acc (t : rest)
      | t `elem` acc = goDistinct acc rest
      | otherwise =
          let acc' = acc ++ [t]
           in acc' `seq` goDistinct acc' rest

-- ---------------------------------------------------------------------------
-- Selective reachable boot-module closure
-- ---------------------------------------------------------------------------

-- | All identifiers mentioned anywhere in a module: externals,
-- constructor\/tycon tables, and every binder, variable, constructor
-- and operation argument inside items.
moduleIdents :: MstgModule -> [MstgIdent]
moduleIdents mm =
  [ ei | MstgExternal ei _ _ _ _ _ <- mstgExternals mm ]
  ++ [ ci | MstgDataCon ci _ _ _ _ <- mstgDataCons mm ]
  ++ [ ti | MstgTyCon ti _ <- mstgTyCons mm ]
  ++ concatMap itemIdents (mstgItems mm)

-- | Identifiers inside one top-level item.
itemIdents :: MstgItem -> [MstgIdent]
itemIdents (MStringItem b _) = [binderIdent b]
itemIdents (MBindGroup _ binds) = concatMap bindIdents binds

-- | Identifiers inside one binding.
bindIdents :: MstgBind -> [MstgIdent]
bindIdents (MstgBind b rhs) = binderIdent b : rhsIdents rhs

-- | Identifiers inside one right-hand side.
rhsIdents :: MstgRhs -> [MstgIdent]
rhsIdents (MClosure _ _ free args body _ _) =
  free ++ map binderIdent args ++ exprIdents body
rhsIdents (MConRhs _ ci args _) = ci : argIdents args
rhsIdents (MThunk e) = exprIdents e
rhsIdents (MSingleEntry e) = exprIdents e
rhsIdents (MSelector _ i a) = i : argIdents [a]

-- | Identifiers inside one expression.
exprIdents :: MstgExpr -> [MstgIdent]
exprIdents (MApp f args) = f : argIdents args
exprIdents (MVar v) = [v]
exprIdents (MLit _) = []
exprIdents (MCon c args) = c : argIdents args
exprIdents (MOp _ args _ ret) = argIdents args ++ maybe [] (: []) ret
exprIdents (MCase s b _ alts) = exprIdents s ++ [binderIdent b] ++ concatMap altIdents alts
exprIdents (MLet _ binds e) = concatMap bindIdents binds ++ exprIdents e
exprIdents (MLetNoEscape _ binds e) = concatMap bindIdents binds ++ exprIdents e
exprIdents (MTick _ e) = exprIdents e
exprIdents (MDirectCall f args _) = f : argIdents args
exprIdents (MPureRecCall f args _ _) = f : argIdents args
exprIdents (MUnboxedReturn f args) = f : argIdents args
exprIdents (MAllocCon _ c args) = c : argIdents args
exprIdents (MAllocSelector _ c a) = c : argIdents [a]
exprIdents (MSpeculativeEval _ a b) = exprIdents a ++ exprIdents b
exprIdents (MRegionVirtualCon c args) = c : argIdents args
exprIdents (MTmcLoop b a e f g h) = binderIdent b : argIdents [a] ++ exprIdents e ++ [f, g, h]
exprIdents (MManagedSlice a b c) = argIdents [a, b, c]
exprIdents (MSimdCountedLoop _ b a e) = binderIdent b : argIdents [a] ++ exprIdents e
exprIdents (MMakeHaskellWeak a b mc) = argIdents ([a, b] ++ maybe [] (: []) mc)
exprIdents (MChargeBytes _ e) = exprIdents e

-- | Identifiers inside one case alternative.
altIdents :: MstgAlt -> [MstgIdent]
altIdents (MstgAlt con binders e) =
  conIdent con ++ map binderIdent binders ++ exprIdents e
  where
    conIdent MDefaultAlt = []
    conIdent (MDataAlt c) = [c]
    conIdent (MLitAlt _) = []

-- | Identifiers inside call arguments.
argIdents :: [MstgArg] -> [MstgIdent]
argIdents = concatMap go
  where
    go (MVarArg v) = [v]
    go (MLitArg _) = []

-- | Module names referenced by a module (excluding its own name).
referencedModules :: MstgModule -> Set.Set String
referencedModules mm = Set.fromList
  [ m
  | ident <- moduleIdents mm
  , Just m <- [miModule ident]
  , m /= mstgName mm
  ]

-- | Select the boot modules reachable from user modules: seeds are the
-- boot modules named by user references; the closure follows
-- boot-to-boot references to a fixpoint. Output preserves boot input
-- order. With no references the closure is empty (user-only link).
reachableBootModules :: [MstgModule] -> [MstgModule] -> [MstgModule]
reachableBootModules userMods bootMods = filter wanted bootMods
  where
    byName = Map.fromList [(mstgName mm, mm) | mm <- bootMods]
    seeds = Set.unions (map referencedModules userMods)
    wanted mm = mstgName mm `Set.member` closure
    closure = go seeds Set.empty
    go frontier done
      | Set.null frontier = done
      | otherwise =
          let done' = Set.union done frontier
              next = Set.unions
                [ referencedModules mm
                | name <- Set.toList frontier
                , Just mm <- [Map.lookup name byName]
                ] `Set.difference` done'
          in go next done'

-- ---------------------------------------------------------------------------
-- ClassFile v69 verification and method counting (pure Haskell)
-- ---------------------------------------------------------------------------

-- | Big-endian @u2@ at an absolute offset, bounds-checked.
getU16 :: BS.ByteString -> Int -> Either String Int
getU16 bs off
  | off >= 0 && off + 2 <= BS.length bs =
      let hi = fromIntegral (BS.index bs off) :: Int
          lo = fromIntegral (BS.index bs (off + 1)) :: Int
      in Right ((hi `shiftL` 8) .|. lo)
  | otherwise = Left "class parser: out of bounds"

-- | Big-endian @u4@ at an absolute offset, bounds-checked.
getU32 :: BS.ByteString -> Int -> Either String Word32
getU32 bs off
  | off >= 0 && off + 4 <= BS.length bs =
      let b0 = fromIntegral (BS.index bs off) :: Word32
          b1 = fromIntegral (BS.index bs (off + 1)) :: Word32
          b2 = fromIntegral (BS.index bs (off + 2)) :: Word32
          b3 = fromIntegral (BS.index bs (off + 3)) :: Word32
      in Right ((b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3)
  | otherwise = Left "class parser: out of bounds"

-- | Check @ClassFile@ magic (@0xCAFEBABE@) and major version 69
-- (Java 25). Returns the @(minor, major)@ pair on success.
checkClassFileV69 :: BS.ByteString -> Either String (Int, Int)
checkClassFileV69 bs = do
  magic <- getU32 bs 0
  unless (magic == 0xCAFEBABE) (Left "class parser: bad magic")
  minor <- getU16 bs 4
  major <- getU16 bs 6
  unless (major == 69) (Left ("class parser: want major 69, got " ++ show major))
  Right (minor, major)

-- | Size of one constant-pool entry body (excluding the tag byte),
-- plus whether it occupies two pool slots (@Long@\/@Double@).
cpEntrySize :: Word16 -> BS.ByteString -> Int -> Either String (Int, Bool)
cpEntrySize tag bs off = case tag of
  1 -> do
    len <- getU16 bs off
    Right (2 + len, False)
  3 -> Right (4, False)
  4 -> Right (4, False)
  5 -> Right (8, True)
  6 -> Right (8, True)
  7 -> Right (2, False)
  8 -> Right (2, False)
  9 -> Right (4, False)
  10 -> Right (4, False)
  11 -> Right (4, False)
  12 -> Right (4, False)
  15 -> Right (3, False)
  16 -> Right (2, False)
  17 -> Right (4, False)
  18 -> Right (4, False)
  19 -> Right (2, False)
  20 -> Right (2, False)
  _ -> Left ("class parser: unknown constant pool tag " ++ show tag)

-- | Offset just past the constant pool; fails closed on any
-- malformed entry.
skipConstantPool :: BS.ByteString -> Either String Int
skipConstantPool bs = do
  count <- getU16 bs 8
  unless (count >= 1) (Left "class parser: bad constant pool count")
  go 10 (count - 1)
  where
    go off 0 = Right off
    go off remaining = do
      unless (off < BS.length bs) (Left "class parser: truncated constant pool")
      let tag = fromIntegral (BS.index bs off) :: Word16
      (size, wide) <- cpEntrySize tag bs (off + 1)
      let remaining' = if wide then remaining - 2 else remaining - 1
      unless (remaining' >= 0) (Left "class parser: bad constant pool width")
      if remaining' == 0
        then Right (off + 1 + size)
        else go (off + 1 + size) remaining'

-- | Skip one field or method record (access+name+descriptor+attrs).
skipMember :: BS.ByteString -> Int -> Either String Int
skipMember bs off = do
  nAttrs <- getU16 bs (off + 6)
  go (off + 8) nAttrs
  where
    go o 0 = Right o
    go o n = do
      len <- getU32 bs (o + 2)
      go (o + 6 + fromIntegral len) (n - 1)

-- | Count the methods declared in a @ClassFile v69@ image by walking
-- the constant pool, interfaces, fields, and method records with
-- fixed offsets. Fails closed on truncation or unknown pool tags.
countClassMethods :: BS.ByteString -> Either String Int
countClassMethods bs = do
  _ <- checkClassFileV69 bs
  afterPool <- skipConstantPool bs
  nIfaces <- getU16 bs (afterPool + 6)
  let fieldsCountOff = afterPool + 8 + 2 * nIfaces
  nFields <- getU16 bs fieldsCountOff
  afterFields <- walkMembers bs (fieldsCountOff + 2) nFields
  nMethods <- getU16 bs afterFields
  _ <- walkMembers bs (afterFields + 2) nMethods
  Right nMethods
  where
    walkMembers _ o 0 = Right o
    walkMembers b o n = skipMember b o >>= \o' -> walkMembers b o' (n - 1)

-- ---------------------------------------------------------------------------
-- Jar inspection helpers
-- ---------------------------------------------------------------------------

-- | Raw entries of a jar archive.
jarEntries :: BS.ByteString -> Either String [ZipEntryRaw]
jarEntries = readZipEntriesRaw

-- | The manifest payload of a jar, if present.
findManifest :: BS.ByteString -> Either String (Maybe BS.ByteString)
findManifest jar = do
  entries <- jarEntries jar
  case [zerPayload e | e <- entries, zerPath e == "META-INF/MANIFEST.MF"] of
    [payload] -> Right (Just payload)
    [] -> Right Nothing
    _ -> Left "jar inspector: duplicate manifest"

-- | Unfold manifest continuation lines (a leading space appends to
-- the previous line) and split into @(name, value)@ headers. A
-- continuation extends the header currently being read, so a folded
-- 64-hex @Mstg-Content-SHA256@ value reassembles byte-identically.
manifestHeaders :: BS.ByteString -> [(String, String)]
manifestHeaders payload = reverse (flush cur acc)
  where
    -- Explicit strict tail walk over the manifest lines (no list-walk
    -- combinators), value-identical to the old strict left walk.
    (cur, acc) = goLines (Nothing, []) (BSC.lines payload)
    goLines st [] = st
    goLines st (raw : rest) =
      let st' = step st raw
       in st' `seq` goLines st' rest
    flush Nothing held = held
    flush (Just kv) held = kv : held
    step (curLine, held) raw =
      case stripCR (BSC.unpack raw) of
        "" -> (curLine, held)
        ' ' : cont -> case curLine of
          Just (k, v) -> (Just (k, v ++ cont), held)
          Nothing -> (curLine, held)
        line -> case break (== ':') line of
          (k, ':' : v) -> (Just (trim k, trim v), flush curLine held)
          _ -> (curLine, held)
    stripCR s = reverse (dropWhile (== '\r') (reverse s))
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Load up to @cap@ decoded boot-archive modules (@.bmstg@ binary
-- or @.mstg@ text) found recursively under a directory, sorted by
-- path for determinism. A missing directory decodes to @[]@ (the
-- caller falls back to the embedded boot probe module); undecodable
-- files fail closed.
loadBootModules :: FilePath -> Int -> IO (Either String [MstgModule])
loadBootModules dir cap
  | null dir = pure (Right [])
  | otherwise = do
      exists <- doesDirectoryExist dir
      if not exists
        then pure (Right [])
        else do
          files <- sort <$> collect dir
          let wanted = take cap files
          decoded <- mapM decodeOne wanted
          pure (sequence decoded)
  where
    collect d = do
      entries <- listDirectory d
      fmap concat (mapM (visit d) entries)
    visit d e = do
      let p = d </> e
      isDir <- doesDirectoryExist p
      if isDir
        then collect p
        else pure [p | takeExtension p == ".bmstg" || takeExtension p == ".mstg"]
    decodeOne path = do
      bytes <- BS.readFile path
      pure (case takeExtension path of
        ".bmstg" -> thawBinary bytes
        _ -> thawText bytes)

-- | The @Main-Class@ header of a jar manifest.
manifestMainClass :: BS.ByteString -> Either String String
manifestMainClass jar = do
  mPayload <- findManifest jar
  case mPayload of
    Nothing -> Left "jar inspector: no manifest"
    Just payload -> case lookup "Main-Class" (manifestHeaders payload) of
      Just cls -> Right cls
      Nothing -> Left "jar inspector: no Main-Class header"

-- ---------------------------------------------------------------------------
-- In-memory GHC.StgToMstg compilation
-- ---------------------------------------------------------------------------

-- | Pinned-GHC toolchain configuration for in-memory compilation.
data GhcToolchain = GhcToolchain
  { gtLibdir :: FilePath
  -- ^ Absolute GHC @libdir@ (from @ghc --print-libdir@).
  , gtOpt :: String
  -- ^ STG optimisation level argument (@-O0@\/@-O1@\/@-O2@).
  } deriving (Eq, Show)

-- | One-line rendering of a lint error.
lintText :: LintError -> String
lintText err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- | Run the shared 6-pass 'defaultPipeline' ('passCount' 0 is the
-- identity) under the JVM profile; fails closed on lint errors.
optimizeMstg :: Int -> MstgModule -> Either String MstgModule
optimizeMstg 0 mm = Right mm
optimizeMstg _ mm = case runMstgPipeline (defaultOptEnv jvm25Profile) defaultPipeline mm of
  Right m -> Right m
  Left errs -> Left ("mstg opt: " ++ unwords (map lintText errs))

-- | Compile @.hs@ sources (written by the caller under @tmpRoot@)
-- in memory: one 'G.runGhc' session whose @stgToCmmHook@ calls
-- 'exportMstgModule' directly on the codegen-input STG and returns
-- empty Cmm (the @--jstg-only@ route). Returns @(module-name,
-- 'MstgModule')@ pairs. Fails closed on any GHC, lint, or missing
-- module error.
compileHsToMstg :: GhcToolchain -> FilePath -> [(FilePath, String)] -> IO (Either String [(String, MstgModule)])
compileHsToMstg tc tmpRoot sources = do
  createDirectoryIfMissing True tmpRoot
  let objDir = tmpRoot </> "obj"
      hiDir = tmpRoot </> "hi"
  createDirectoryIfMissing True objDir
  createDirectoryIfMissing True hiDir
  forM_ sources $ \(rel, content) -> writeFile (tmpRoot </> rel) content
  let files = [tmpRoot </> rel | (rel, _) <- sources]
      wanted = [takeBaseName rel | (rel, _) <- sources]
  outcome <- try (G.runGhc (Just (gtLibdir tc)) $ do
    env0 <- getSession
    df0 <- G.getSessionDynFlags
    (df1, _leftover, _warns) <- G.parseDynamicFlags (hsc_logger env0) df0 (map noLoc [gtOpt tc, "-no-link", "-i" ++ tmpRoot])
    liftIO (initUniqSupply (initialUnique df1) (uniqueIncrement df1))
    let df2 = df1 { objectDir = Just objDir, hiDir = Just hiDir }
    _ <- G.setSessionDynFlags (gopt_set df2 Opt_ForceRecomp)
    targets <- mapM (\f -> G.guessTarget f Nothing Nothing) files
    G.setTargets targets
    installNoAsmPhaseHook
    pending <- liftIO (newIORef [])
    failures <- liftIO (newIORef [])
    installSuiteHook pending failures
    messager <- batchMessager
    (depErrs, graph) <- G.depanalE mkUnknownDiagnostic (Just messager) [] False
    res <- Make.load' Make.noIfaceCache G.LoadAllTargets mkUnknownDiagnostic (Just messager) graph
    unless (isEmptyMessages depErrs) (throwErrors (GhcDriverMessage <$> depErrs))
    held <- liftIO (readIORef pending)
    failed <- liftIO (readIORef failures)
    pure (res, held, failed)
    ) :: IO (Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])]))
  pure (finishLoad wanted outcome)

-- | Neutralize downstream native object/assembler phases since STG was
-- already lowered in memory (zero external @clang@\/@as@\/@ld@ spawns).
installNoAsmPhaseHook :: G.Ghc ()
installNoAsmPhaseHook = do
  env <- getSession
  let prior = runPhaseHook (hsc_hooks env)
      runPrior :: TPhase a -> IO a
      runPrior tp = case prior of
        Nothing -> runPhase tp
        Just (PhaseHook h) -> h tp
      hooked :: TPhase a -> IO a
      hooked tp = case tp of
        T_LlvmOpt _ _ f -> pure f
        T_LlvmLlc _ _ f -> pure f
        T_LlvmMangle _ _ f -> pure f
        T_LlvmAs _ _ _ _ f -> pure f
        T_As _ _ _ _ f -> pure f
        T_MergeForeign _ _ f _ -> pure f
        _ -> runPrior tp
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {runPhaseHook = Just (PhaseHook hooked)}})

-- | Interpret one 'G.runGhc' outcome fail-closed.
finishLoad :: [String] -> Either SomeException (G.SuccessFlag, [(String, MstgModule)], [(String, [String])]) -> Either String [(String, MstgModule)]
finishLoad _ (Left ex) = Left ("ghc: " ++ show ex)
finishLoad wanted (Right (res, held, failed))
  | not (G.succeeded res) = Left "ghc: load failed"
  | not (null failed) = Left ("ghc: module failures: " ++ unwords (map fst failed))
  | not (null missing) = Left ("ghc: no MSTG module for: " ++ unwords missing)
  | otherwise = Right held
  where
    missing = [w | w <- wanted, w `notElem` map fst held]

-- | Install the suite's @stgToCmmHook@: direct lowering plus
-- 'lintModule', recording successes and failures.
installSuiteHook :: IORef [(String, MstgModule)] -> IORef [(String, [String])] -> G.Ghc ()
installSuiteHook pending failures =
  modifySession (\e -> e {hsc_hooks = (hsc_hooks e) {stgToCmmHook = Just hook}})
  where
    hook cfg _ipm tycons _ccs binds = do
      let this = stgToCmmThisModule cfg
          name = moduleNameString (moduleName this)
          sinput = StgInput
            { siModule = this
            , siOpt = "-O1"
            , siOptFlags = []
            , siGhcVersion = cProjectVersion
            , siFrontendVersion = "pure-jvm-suite-wo53"
            , siTyCons = tycons
            , siBinds = binds
            }
      liftIO (case exportMstgModule jvm25Profile sinput of
        Left msgs -> modifyIORef' failures ((name, msgs) :)
        Right mm -> case lintModule mm of
          Left errs -> modifyIORef' failures ((name, map lintText errs) :)
          Right () -> modifyIORef' pending ((name, mm) :))
      pure (if stgToCmmOmitIfPragmas cfg then mkNameEnv [] else stgLFInfos (stgToCmmPlatform cfg) binds)

-- | The batch progress messager 'G.load' uses.
batchMessager :: G.Ghc Messager
batchMessager = do
  env <- getSession
  pure (if Set.size (hsc_all_home_unit_ids env) > 1 then batchMultiMsg else batchMsg)

-- | The module's LFInfo derived from the actual post-STG bindings
-- (mirrors @StgToMstgDriver.stgLFInfos@).
stgLFInfos :: Platform -> [CgStgTopBinding] -> ModuleLFInfos
stgLFInfos platform = mkNameEnv . concatMap lfInfos
  where
    lfInfos (StgTopLifted (StgNonRec binder rhs)) = [(idName binder, stgRhsLFInfo platform binder rhs)]
    lfInfos (StgTopLifted (StgRec pairs)) =
      [(idName binder, stgRhsLFInfo platform binder rhs) | (binder, rhs) <- pairs]
    lfInfos (StgTopStringLit binder _) = [(idName binder, mkLFStringLit)]

-- | LFInfo for one right-hand side (mirrors @StgToMstgDriver@).
stgRhsLFInfo :: Platform -> Id -> CgStgRhs -> LambdaFormInfo
stgRhsLFInfo platform binder rhs = case rhs of
  StgRhsClosure fvs _ update args _ _ ->
    assertPpr (isEmptyDVarSet fvs) (text "fvs:" <+> ppr fvs) $
      if null args
        then mkLFThunk (idType binder) TopLevel [] update
        else mkLFReEntrant TopLevel [] args (mkArgDescr platform args)
  StgRhsCon _ con _ _ _ _ -> mkConLFInfo con

-- ---------------------------------------------------------------------------
-- Live execution and the native oracle
-- ---------------------------------------------------------------------------

-- | Outcome of one live @java@ execution.
data JavaRun = JavaRun
  { jrExit :: ExitCode
  , jrStdout :: String
  , jrStderr :: String
  } deriving (Eq, Show)

-- | Run a linked jar live on Java 25 as @java -cp JAR MAINCLASS@,
-- writing the jar bytes to the caller-owned @jarPath@ first.
-- Verification is never disabled: @-Xverify:none@ is never passed.
runJarLive :: FilePath -> FilePath -> BS.ByteString -> String -> IO (Either String JavaRun)
runJarLive java jarPath jarBytes mainClass = do
  BS.writeFile jarPath jarBytes
  result <- timeout (120 * 1000000)
    (readCreateProcessWithExitCode (proc java ["-cp", jarPath, mainClass]) "")
  pure (case result of
    Nothing -> Left "java: timed out after 120s"
    Just (code, out, err) -> Right (JavaRun code out err))

-- | Compile the workload sources natively (@ghc --make -O1@) and run
-- the binary: the independent differential oracle ('INV-TEST-001').
-- Returns the exact observed stdout.
buildNativeOracle :: FilePath -> FilePath -> [(FilePath, String)] -> String -> IO (Either String String)
buildNativeOracle ghc workdir sources mainModule = do
  createDirectoryIfMissing True workdir
  forM_ sources $ \(rel, content) -> writeFile (workdir </> rel) content
  let outBin = workdir </> "oracle-bin"
      objDir = workdir </> "oracle-obj"
  createDirectoryIfMissing True objDir
  let mainFile = workdir </> mainModule ++ ".hs"
  (code, _out, err) <- readCreateProcessWithExitCode
    (proc ghc (["--make", "-O1", "-i" ++ workdir, "-main-is", mainModule, "-outputdir", objDir, "-o", outBin, mainFile])) ""
  case code of
    ExitFailure _ -> pure (Left ("native ghc failed: " ++ err))
    ExitSuccess -> do
      (rcode, rout, rerr) <- readCreateProcessWithExitCode (proc outBin []) ""
      case rcode of
        ExitSuccess -> pure (Right rout)
        ExitFailure n -> pure (Left ("native oracle exited " ++ show n ++ ": " ++ rerr))
