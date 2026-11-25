-- SPDX-License-Identifier: Apache-2.0
-- | Canonical multi-backend ahead-of-time compiler (@Track F@ slice).
--
-- Compiles one canonical @benchmarks\/suite\/@ @.hs@ program (plus its
-- @BenchmarkHarness@ support module) through the real in-tree pipeline:
--
-- @GHC 9.14 -> StgToMstg -> MstgLint -> MstgOpt -> CilDllWriter \/ MstgToWasmGc \/ Bitstream@
--
-- via 'InTreeMstgPipeline.compileHsToMstg' (which runs the STG export,
-- per-module 'MstgLint', and the default 6-pass 'MstgOpt' pipeline) and
-- then merges every home module into one closed link unit
-- ('mergeForLink') and emits runnable @.dll@ \/ @.wasm@ \/ @.bc@ bytes
-- ('emitDllBytes' \/ 'emitWasmBytes' \/ 'emitBcBytes').
--
-- This module owns no lowering: it only wires the shared pipeline. It
-- stays disjoint from @native-hs\/mstg-backend-bridge@ and
-- @native-hs\/mstg-ir\/MstgOpt.hs@ (callers, never copies).
--
-- Exit status: @0@ success; @2@ usage error; @3@ honest
-- @unsupported-canonical-gap@ (the canonical source uses a feature the
-- target refuses; machine-readable @CANONICAL_COMPILE_UNSUPPORTED@
-- line on stdout); @1@ any other failure.
module Main (main) where

import Control.Monad (when)
import Data.Char (isAlphaNum)
import Data.List (isPrefixOf, sortBy)
import Data.Ord (comparing)
import System.Environment (getArgs, getProgName)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing)

import MstgAst
  ( MstgAlt (..)
  , MstgAltCon (..)
  , MstgAltType (..)
  , MstgArg (..)
  , MstgBind (..)
  , MstgBinder (..)
  , MstgDataCon (..)
  , MstgExternal (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgModule (..)
  , MstgRhs (..)
  , MstgTyCon (..)
  , MstgExpr (..)
  )

import CilDllWriter (writeRuntimeConfig)
import InTreeMstgPipeline
  ( CompiledModule (..)
  , InTreeConfig (..)
  , InTreeTarget (..)
  , compileHsToMstg
  , defaultInTreeConfig
  , emitBcBytes
  , emitDllBytes
  , emitWasmBytes
  , mergeForLink
  )

-- | Parsed driver flags.
data CanOpts = CanOpts
  { coTarget :: InTreeTarget
  , coTargetName :: String
  , coSource :: FilePath
  , coHarnessDir :: FilePath
  , coOut :: FilePath
  , coWorkDir :: FilePath
  , coEntry :: String
  , coGhcArgs :: [String]
  , coNoVerifyCommute :: Bool
  , coLibdir :: Maybe FilePath
  } deriving (Eq, Show)

defaultCanOpts :: CanOpts
defaultCanOpts = CanOpts
  { coTarget = TargetClr10
  , coTargetName = "clr"
  , coSource = ""
  , coHarnessDir = ""
  , coOut = ""
  , coWorkDir = ""
  , coEntry = "main"
  , coGhcArgs = []
  , coNoVerifyCommute = False
  , coLibdir = Nothing
  }

-- | Exactly the Track F target spellings (fail closed; the in-tree
-- @jvm25@\/@clr10@ aliases are refused so receipts always name the WO
-- target).
parseCanTarget :: String -> Either String (InTreeTarget, String)
parseCanTarget name = case name of
  "clr" -> Right (TargetClr10, name)
  "wasmgc" -> Right (TargetWasmGc, name)
  "llvm-pb" -> Right (TargetLlvmPhaseB, name)
  _ -> Left ("unknown --target: " ++ name ++ " (want clr|wasmgc|llvm-pb)")

-- | Parse flags; unknown flags are refused (fail closed, never defaulted).
parseCanOpts :: [String] -> Either String CanOpts
parseCanOpts = go defaultCanOpts
  where
    go opts [] = Right opts
    go opts ("--target" : v : rest) = case parseCanTarget v of
      Right (t, n) -> go (opts {coTarget = t, coTargetName = n}) rest
      Left err -> Left err
    go opts ("--source" : v : rest) = go (opts {coSource = v}) rest
    go opts ("--harness-dir" : v : rest) = go (opts {coHarnessDir = v}) rest
    go opts ("--out" : v : rest) = go (opts {coOut = v}) rest
    go opts ("--workdir" : v : rest) = go (opts {coWorkDir = v}) rest
    go opts ("--entry" : v : rest) = go (opts {coEntry = v}) rest
    go opts ("--ghc-arg" : v : rest) = go (opts {coGhcArgs = coGhcArgs opts ++ [v]}) rest
    go opts ("--no-verify-commute" : rest) = go (opts {coNoVerifyCommute = True}) rest
    go opts ("--libdir" : v : rest) = go (opts {coLibdir = Just v}) rest
    go _ (flag : _)
      | "--" `isPrefixOf` flag = Left ("unknown flag: " ++ flag)
      | otherwise = Left ("unexpected positional argument: " ++ flag)

checkCanOpts :: CanOpts -> Either String CanOpts
checkCanOpts opts
  | null (coSource opts) = Left "missing required --source <Main.hs>"
  | null (coHarnessDir opts) = Left "missing required --harness-dir <dir>"
  | null (coOut opts) = Left "missing required --out <artifact>"
  | null (coWorkDir opts) = Left "missing required --workdir <dir>"
  | otherwise = Right opts

usage :: String -> String
usage prog =
  "usage: " ++ prog ++ " --target clr|wasmgc|llvm-pb --source Main.hs\n"
  ++ "       --harness-dir benchmarks/harness --out OUT --workdir DIR\n"
  ++ "       [--entry main] [--ghc-arg ARG]... [--libdir DIR] [--no-verify-commute]"

-- | Report an honest pipeline/backend refusal on stdout for machine
-- parsing, with detail on stderr for humans.
reportUnsupported :: String -> String -> IO a
reportUnsupported stage reason = do
  putStrLn ("CANONICAL_COMPILE_UNSUPPORTED stage=" ++ stage ++ " reason=" ++ flat reason)
  hPutStrLn stderr ("canonical-multibackend-compile: unsupported-canonical-gap at " ++ stage ++ ": " ++ reason)
  exitWith (ExitFailure 3)
  where
    flat = map (\c -> if c == '\n' then ' ' else c)

main :: IO ()
main = do
  prog <- getProgName
  argv <- getArgs
  case parseCanOpts argv >>= checkCanOpts of
    Left err -> do
      hPutStrLn stderr ("canonical-multibackend-compile: " ++ err)
      hPutStrLn stderr (usage prog)
      exitWith (ExitFailure 2)
    Right opts -> runCompile opts

runCompile :: CanOpts -> IO ()
runCompile opts = do
  let workDir = coWorkDir opts
      baseCfg = defaultInTreeConfig workDir
      cfg = baseCfg
        { itcLibdir = coLibdir opts
        , itcTarget = coTarget opts
        , itcEntry = coEntry opts
        , itcGhcArgs = ["-O2", "-i" ++ coHarnessDir opts, "-i" ++ takeDirectory (coSource opts)]
            ++ coGhcArgs opts
        , itcVerifyCommute = not (coNoVerifyCommute opts)
        }
  hPutStrLn stderr ("canonical-multibackend-compile: target=" ++ coTargetName opts
    ++ " source=" ++ coSource opts
    ++ " entry=" ++ coEntry opts)
  eres <- compileHsToMstg cfg [coSource opts]
  case eres of
    Left errs ->
      reportUnsupported "pipeline" errs
    Right [] ->
      reportUnsupported "pipeline" "no home modules captured"
    Right mods -> do
      let bodies = map cmOptimized mods
          disambiguated = disambiguateTopBinders (coEntry opts) bodies
          renamed = countRenamed bodies disambiguated
      case mergeForLink False (coEntry opts) disambiguated of
        Left err -> reportUnsupported "link" err
        Right linked -> do
          ebytes <- case coTarget opts of
            TargetClr10 -> pure (emitDllBytes linked)
            TargetWasmGc -> pure (emitWasmBytes linked (coEntry opts))
            TargetLlvmPhaseB -> pure (emitBcBytes linked (coEntry opts))
            TargetJvm25 -> pure (Left "canonical-multibackend-compile: jvm25 is not a Track F target (want clr|wasmgc|llvm-pb)")
          case ebytes of
            Left err -> reportUnsupported "emit-target" err
            Right bytes -> do
              createDirectoryIfMissing True (takeDirectory (coOut opts))
              BS.writeFile (coOut opts) bytes
              when (coTarget opts == TargetClr10) $
                writeFile (coOut opts ++ ".runtimeconfig.json")
                  (writeRuntimeConfig "CanonicalMultibackend")
              when (BS.length bytes == 0) $ do
                hPutStrLn stderr "canonical-multibackend-compile: emitted empty artifact"
                exitWith (ExitFailure 1)
              putStrLn ("CANONICAL_COMPILE_OK target=" ++ coTargetName opts
                ++ " modules=" ++ show (length mods)
                ++ " renamed=" ++ show renamed
                ++ " out=" ++ coOut opts
                ++ " bytes=" ++ show (BS.length bytes))

-- ---------------------------------------------------------------------------
-- Deterministic module-qualified worker disambiguation
-- ---------------------------------------------------------------------------

-- | Rename every top-level value binder that does not carry the link
-- entry's occurrence name, qualifying it by @(unit, module, unique)@ so
-- GHC-distinct same-named binders (e.g. harness loop workers @$lgo1@,
-- @$lgo3@, or a @go@ worker repeated across modules) never share the
-- bare binder name that every backend keys its symbol table by.
--
-- * Binders whose 'miName' equals the link entry keep their bare name:
--   'pruneDeadFromEntry' (inside 'mergeForLink') resolves the entry by
--   occurrence name, including GHC's @:Main@-module wrapper rule, so
--   renaming the entry would break linking, not fix it. Entry-named
--   binders that survive pruning still fail closed downstream, as before.
-- * References are rewritten by EXACT 'MstgIdent' match over the whole
--   link unit (binders, bodies, closure free-variable rows, externals,
--   constructor\/tycon rows). Module-local binders carry no
--   unit\/module and RTS\/prim externals never appear as map keys, so
--   both are untouched; cross-module uses resolve because a use and its
--   binder are the same 'globalId' identity. Internal (non-external)
--   workers cannot be referenced across modules, so no fallback keying
--   is needed or attempted: unmapped identities stay as-is (fail closed).
-- * Deterministic: same input modules always produce same output names.
disambiguateTopBinders :: String -> [MstgModule] -> [MstgModule]
disambiguateTopBinders entry mms =
  map (renameModule renameMap) mms
  where
    renameMap = buildRenameMap entry mms

-- | Count renamed top-level binders (forensics for the @renamed=@ line).
countRenamed :: [MstgModule] -> [MstgModule] -> Int
countRenamed before after =
  length [ () | (mm0, mm1) <- zip before after, ident <- topIdents mm1
         , ident `notElem` topIdents mm0 ]
  where
    topIdents mm = [binderIdent b | item <- mstgItems mm, MstgBind b _ <- bindsOfItem item]
    bindsOfItem (MBindGroup _ binds) = binds
    bindsOfItem _ = []

-- | Build the exact-match rename map for the whole link unit. Fresh
-- names are qualified by @(namespace, unit, module, ordinal)@; a final
-- deterministic de-duplication pass appends @__cN@ if two distinct
-- identities ever produce the same spelling (fail safe, never merge).
buildRenameMap :: String -> [MstgModule] -> Map.Map MstgIdent MstgIdent
buildRenameMap entry mms = Map.fromList (dedupeFresh renamed)
  where
    tops =
      [ ident
      | mm <- mms
      , item <- mstgItems mm
      , MstgBind binder _ <- bindsOfItem item
      , let ident = binderIdent binder
      , miName ident /= entry
      ]
    bindsOfItem (MBindGroup _ binds) = binds
    bindsOfItem _ = []
    -- Stable per-identity index within its (unit, module, ns, parent,
    -- name) group; covers ordinal-less external identities sharing one
    -- occurrence name in a module.
    groupKey ident =
      (miUnit ident, miModule ident, miNamespace ident, miParent ident, miName ident)
    ranked =
      concatMap rankGroup (groupSorted tops)
    groupSorted =
      Map.elems . Map.fromListWith (++) . map (\ident -> (groupKey ident, [ident]))
    rankGroup idents =
      zip (sortBy (comparing show) idents) [0 :: Int ..]
    renamed =
      [ (ident, ident {miName = freshName ident idx})
      | (ident, idx) <- ranked
      ]
    -- Deterministic de-duplication of fresh spellings: singletons keep
    -- their spelling; a group sharing one spelling gets @__cN@ suffixes
    -- in old-identity order (fail safe, never merged).
    dedupeFresh pairs = concatMap fixGroup (Map.toList bySpelling)
      where
        bySpelling =
          Map.fromListWith (++)
            [(miName new, [(old, new)]) | (old, new) <- pairs]
        fixGroup (_, [(old, new)]) = [(old, new)]
        fixGroup (_, olds) =
          [ (old, new {miName = miName new ++ "__c" ++ show n})
          | (n, (old, new)) <- zip [1 :: Int ..] (sortBy (comparing (show . fst)) olds)
          ]
    freshName ident idx =
      sym (miName ident) ++ "__" ++ sym (miNamespace ident)
        ++ maybe "" (("__p" ++) . sym) (miParent ident)
        ++ "_" ++ sym (maybe "nounit" id (miUnit ident))
        ++ "_" ++ sym (maybe "nomod" id (miModule ident))
        ++ "_u" ++ maybe (show idx) show (miOrdinal ident)
    sym = map (\c -> if isAlphaNum c || c == '$' then c else '_')

-- | Apply an exact-match rename map to every identity in a module:
-- binders, bodies, closure free-variable rows, and externals (so
-- home-resolving externals still match their renamed binders at merge).
-- Unmapped identities pass through unchanged.
renameModule :: Map.Map MstgIdent MstgIdent -> MstgModule -> MstgModule
renameModule ren mm = mm
  { mstgDataCons = map renameDataCon (mstgDataCons mm)
  , mstgTyCons = map renameTyCon (mstgTyCons mm)
  , mstgExternals = map renameExternal (mstgExternals mm)
  , mstgItems = map renameItem (mstgItems mm)
  }
  where
    r = renameIdent ren
    renameBinder (MstgBinder ident reps ex) = MstgBinder (r ident) reps ex
    renameArg (MVarArg ident) = MVarArg (r ident)
    renameArg lit = lit
    renameAltCon MDefaultAlt = MDefaultAlt
    renameAltCon (MDataAlt con) = MDataAlt (r con)
    renameAltCon (MLitAlt lit) = MLitAlt lit
    renameAltType MPolyAlt = MPolyAlt
    renameAltType (MMultiAlt n) = MMultiAlt n
    renameAltType (MAlgAlt con) = MAlgAlt (r con)
    renameAltType (MPrimAlt rep) = MPrimAlt rep
    renameAlt (MstgAlt con binders body) =
      MstgAlt (renameAltCon con) (map renameBinder binders) (renameExpr body)
    renameBind (MstgBind binder rhs) = MstgBind (renameBinder binder) (renameRhs rhs)
    renameRhs (MClosure upd ccs free args body reps dd) =
      MClosure upd ccs (map r free) (map renameBinder args) (renameExpr body) reps dd
    renameRhs (MConRhs tag con args layout) =
      MConRhs tag (r con) (map renameArg args) layout
    renameRhs (MThunk body) = MThunk (renameExpr body)
    renameRhs (MSingleEntry body) = MSingleEntry (renameExpr body)
    renameRhs (MSelector n con scrut) = MSelector n (r con) (renameArg scrut)
    renameItem (MBindGroup rec binds) = MBindGroup rec (map renameBind binds)
    renameItem (MStringItem binder bytes) = MStringItem (renameBinder binder) bytes
    renameDataCon (MstgDataCon con ty tag arity layout) =
      MstgDataCon (r con) (r ty) tag arity layout
    renameTyCon (MstgTyCon con tags) =
      MstgTyCon (r con) [(r c, t) | (c, t) <- tags]
    renameExternal (MstgExternal ident arity lambda details reps dead) =
      MstgExternal (r ident) arity lambda details reps dead
    renameExpr expr = case expr of
      MApp fun args -> MApp (r fun) (map renameArg args)
      MVar ident -> MVar (r ident)
      MLit lit -> MLit lit
      MCon con args -> MCon (r con) (map renameArg args)
      MOp op args reps tycon -> MOp op (map renameArg args) reps (fmap r tycon)
      MCase scrut binder ty alts ->
        MCase (renameExpr scrut) (renameBinder binder) (renameAltType ty) (map renameAlt alts)
      MLet rec binds body ->
        MLet rec (map renameBind binds) (renameExpr body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (map renameBind binds) (renameExpr body)
      MTick name body -> MTick name (renameExpr body)
      MDirectCall fun args reps -> MDirectCall (r fun) (map renameArg args) reps
      MPureRecCall fun args depth reps ->
        MPureRecCall (r fun) (map renameArg args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn (r con) (map renameArg args)
      MAllocCon pub con args -> MAllocCon pub (r con) (map renameArg args)
      MAllocSelector n con scrut -> MAllocSelector n (r con) (renameArg scrut)
      MSpeculativeEval n fast slow ->
        MSpeculativeEval n (renameExpr fast) (renameExpr slow)
      MRegionVirtualCon con args -> MRegionVirtualCon (r con) (map renameArg args)
      MTmcLoop hole input nil cons fun tl ->
        MTmcLoop (renameBinder hole) (renameArg input) (renameExpr nil)
          (r cons) (r fun) (r tl)
      MManagedSlice owner off len ->
        MManagedSlice (renameArg owner) (renameArg off) (renameArg len)
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n (renameBinder idx) (renameArg bound) (renameExpr body)
      MMakeHaskellWeak key val fin ->
        MMakeHaskellWeak (renameArg key) (renameArg val) (fmap renameArg fin)
      MChargeBytes n body -> MChargeBytes n (renameExpr body)

-- | Exact-match rename of one identity (unmapped passes through).
renameIdent :: Map.Map MstgIdent MstgIdent -> MstgIdent -> MstgIdent
renameIdent ren ident = Map.findWithDefault ident ident ren
