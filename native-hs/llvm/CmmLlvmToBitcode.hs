-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
-- | Direct Cmm-to-LLVM-bitcode lowering (Slice A2).
--
-- This module replaces the @GHC.CmmToLlvm.Ppr@ / @GHC.Llvm.Ppr@ textual
-- path and the @llvm-as@ subprocess: it runs GHC 9.14's in-memory
-- producers ('GHC.CmmToLlvm.Data.genLlvmData' and
-- 'GHC.CmmToLlvm.CodeGen.genLlvmProc') inside 'GHC.CmmToLlvm.Base.LlvmM'
-- with a @\/dev\/null@ sink for the textual render, then lowers the
-- resulting @GHC.Llvm@ syntax trees to 'LlvmBitcodeAst.LlvmModule' and
-- serializes deterministic @.bc@ bytes with
-- 'LlvmBitcodeWriter.encodeModule'.
--
-- Deliberately dropped (conservative-correct, documented):
--
-- * TBAA and instruction metadata ('MExpr' wrappers and @!llvm.module.flags@):
--   dropping metadata only loses optimization hints, never correctness.
--
-- * @GHC.Llvm@ type aliases (@%name = type ...@): dead in the
--   opaque-pointer world; every 'LMPointer' collapses to 'TyPtr'.
--
-- Loud failures (never triggered by GHC 9.14's own 'CodeGen', verified
-- by source inspection): 'Malloc', 'Asm', 'CallM', @x86_fp80@/@fp128@
-- floats, and callees that are neither global functions nor local
-- function pointers (mirroring GHC's own @ppCall@, which accepts
-- exactly those two shapes). Landing pads, invokes and resumes do
-- not exist in 'GHC.Llvm.Syntax' at all.
module CmmLlvmToBitcode
  ( cmmStreamToBitcode
  , cmmStreamToBitcodeThin
  , writeCmmBitcode
  , bitcodeSummary
  , supportedCallConv
  , requireSupportedCallConv
  , lowerCallConv
  , lowerCallConvChecked
  , requireCastShape
  , lowerType
  , tailOf
  , requireThinLabel
  , lowerLit
  , lowerLitChecked
  , ForeignCallKind (..)
  , classifyForeignTarget
  , scanForeignCalls
  , requireWellFormedTriple
  , CmmSyncHook (..)
  , classifyCmmSyncHook
  , cmmSyncHookLabel
  , cmmSyncHookBlocks
  , requireCmmSyncHook
  , syncHookOfLabel
  , scanSyncHooks
  , CmmAtomicPrimop (..)
  , classifyCmmAtomicPrimop
  , cmmAtomicPrimopOrdering
  , requireCmmAtomicPrimop
  , atomicAlignOfVar
  , CmmVectorOp (..)
  , CmmVectorCat (..)
  , CmmVectorPrimop (..)
  , classifyCmmVectorPrimop
  , requireCmmVectorPrimop
  , requireSimd128VectorType
  ) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)

import Control.Monad (forM, forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Writer.Strict (WriterT, runWriterT, tell)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Word (Word64)
import System.IO (IOMode (WriteMode), hClose, openBinaryFile)

-- Note [W214 GHC 9.8/9.14 Compat]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'PINNED_GHC' falls back to GHC 9.8.4 where the pinned 9.14 toolchain
-- is absent, so this module compiles under both compilers while the
-- lowering itself stays compiler-agnostic. Only the GHC-API embedding
-- differs across the 9.10 boundary:
--
-- * the LLVM version bounds live in 'GHC.CmmToLlvm.Version' on 9.10+
--   but in 'GHC.CmmToLlvm.Config' on 9.8;
-- * 'LlvmM' is a 'UniqDSMT IO' transformer stack on 9.10+ (entered
--   with a 'DUniqSupply', streams hoisted with 'liftUDSMT') but a
--   plain 'IO'-based monad with a 'MonadUnique' instance on 9.8
--   (no supply threading, streams run in 'IO', hoisted with Base's
--   'liftIO');
-- * 'CgStream' (9.10+) is 'Stream (UniqDSMT IO)'; on 9.8 the Cmm
--   pipeline streams are 'Stream IO';
-- * 'LiveGlobalRegUses' (9.10+) is 'LiveGlobalRegs' on 9.8;
-- * 'mapLookup' (9.10+) is 'lookupFact' on 9.8.
--
-- The 9.8 entry points keep the 9.14 signatures (taking a supply for
-- shape parity) and ignore it: uniques come from 'LlvmM's
-- 'MonadUnique' instance there.
import qualified GHC.Cmm as C
import qualified GHC.Cmm.Expr as CE
import qualified GHC.Cmm.Dataflow.Block as DB
import qualified GHC.Cmm.Node as CN
import qualified GHC.Types.ForeignCall as FC
import qualified GHC.Builtin.PrimOps as PrimOp
import qualified GHC.Cmm.CLabel as CL
import GHC.Cmm.CLabel (CLabel, externallyVisibleCLabel)
#if __GLASGOW_HASKELL__ >= 910
import GHC.Cmm.Dataflow.Label (mapLookup)
#else
import GHC.Cmm.Dataflow.Label (Label, LabelMap, lookupFact)
#endif
import GHC.Cmm.Type (Length, Width, cIntWidth, widthInBits)
import GHC.CmmToLlvm.Base
  ( LlvmM, runLlvm, ghcInternalFunctions, generateExternDecls
  , aliasify, funInsert, llvmFunTy, llvmFunSig, llvmFunArgs
  , llvmFunSection, llvmStdFunAttrs, strCLabel_llvm
  , getConfig, getPlatform
#if __GLASGOW_HASKELL__ >= 910
  , liftUDSMT
#else
  , liftIO
#endif
  , setUniqMeta, getMetaUniqueId, withClearVars, getUsedVars
#if __GLASGOW_HASKELL__ >= 910
  , LiveGlobalRegUses
#else
  , LiveGlobalRegs
#endif
  )
import GHC.CmmToLlvm.CodeGen (genLlvmProc)
import GHC.CmmToLlvm.Config
  ( LlvmCgConfig (..), LlvmConfig (..), LlvmTarget (..))
import GHC.CmmToLlvm.Data (genLlvmData, genData)
import GHC.CmmToLlvm.Regs (stgTBAA)
import GHC.Utils.Panic (panic)
#if __GLASGOW_HASKELL__ >= 910
import GHC.CmmToLlvm.Version (supportedLlvmVersionLowerBound)
#else
import GHC.CmmToLlvm.Config (supportedLlvmVersionLowerBound)
#endif
import qualified GHC.Data.Stream as Stream
import GHC.Data.FastString (unpackFS)
import GHC.Platform (Platform, platformWordSizeInBytes)
#if __GLASGOW_HASKELL__ >= 910
import GHC.StgToCmm.CgUtils (CgStream, fixStgRegisters)
#else
import GHC.StgToCmm.CgUtils (fixStgRegisters)
#endif
import GHC.Types.Unique (Unique, getKey, getUnique)
#if __GLASGOW_HASKELL__ >= 910
import GHC.Types.Unique.DSM (DUniqSupply)
#else
import GHC.Types.Unique.Supply (UniqSupply)
#endif
import GHC.Utils.BufHandle (bFlush, newBufHandle)
import GHC.Utils.Logger (Logger)
import qualified GHC.Llvm as G

#if __GLASGOW_HASKELL__ < 910
-- See Note [W214 GHC 9.8/9.14 Compat]: 9.8 spellings of APIs that were
-- renamed or restructured on the 9.10+ path.
type CgStream = Stream.Stream IO
type DUniqSupply = UniqSupply
type LiveGlobalRegUses = LiveGlobalRegs
mapLookup :: Label -> LabelMap a -> Maybe a
mapLookup = lookupFact
#endif

-- ---------------------------------------------------------------------------
-- * Entry points
-- ---------------------------------------------------------------------------

-- | Run GHC's in-memory LLVM producers over a 'RawCmmGroup' stream and
-- lower the result to a bitcode AST plus deterministic @.bc@ bytes.
-- The stream's return value is preserved. No @.ll@ text is produced
-- and no external tool is spawned. The ThinLTO summary block is off.
cmmStreamToBitcode
  :: String -> Logger -> LlvmCgConfig -> DUniqSupply
  -> CgStream C.RawCmmGroup a
  -> IO (a, LlvmModule, ByteString)
cmmStreamToBitcode = cmmStreamToBitcodeThin False

-- | Like 'cmmStreamToBitcode' with an explicit ThinLTO summary switch.
-- The 'String' is the module label recorded as the bitcode
-- @SOURCE_FILENAME@. It must be non-empty whenever the ThinLTO
-- summary is on: LLVM readers only register the module in the summary
-- index when a source filename is present, and a missing registration
-- crashes @llvm-dis@/@opt@ in @getThisModule@. The label is the GHC
-- module name (not an absolute path), keeping emission deterministic.
cmmStreamToBitcodeThin
  :: Bool -> String -> Logger -> LlvmCgConfig -> DUniqSupply
  -> CgStream C.RawCmmGroup a -> IO (a, LlvmModule, ByteString)
-- '_dus' is threaded into 'runLlvm' on 9.10+ and ignored on 9.8
-- (see Note [W214 GHC 9.8/9.14 Compat]); the underscore spelling
-- keeps '-Wunused-matches' quiet on both.
cmmStreamToBitcodeThin thin srcLabel logger cfg _dus stream = do
  case requireThinLabel thin srcLabel of
    Right () -> return ()
    Left e -> die e
  h <- openBinaryFile "/dev/null" WriteMode
  bufh <- newBufHandle h
  let ver = fromMaybe supportedLlvmVersionLowerBound (llvmCgLlvmVersion cfg)
#if __GLASGOW_HASKELL__ >= 910
  ((r, shells, datas, extGlobals, usedVars), _dus') <-
    runLlvm logger cfg ver bufh _dus $ do
#else
  -- See Note [W214 GHC 9.8/9.14 Compat]: 9.8's 'runLlvm' takes no
  -- supply ('LlvmM' draws uniques from its 'MonadUnique' instance).
  (r, shells, datas, extGlobals, usedVars) <-
    runLlvm logger cfg ver bufh $ do
#endif
      ghcInternalFunctions
      seedTbaaMeta
      -- Collect structured declarations (never rendered: the BufHandle
      -- points at @/dev/null@ and 'renderLlvm' output is discarded).
      (r, (shells, datas)) <-
#if __GLASGOW_HASKELL__ >= 910
        runWriterT (Stream.consume stream (lift . liftUDSMT) collectGroup)
#else
        -- See Note [W214 GHC 9.8/9.14 Compat]: 9.8 streams run in
        -- 'IO', hoisted with Base's 'liftIO'.
        runWriterT (Stream.consume stream (lift . liftIO) collectGroup)
#endif
      -- Extern declarations and @llvm.used@ roots, after every group
      -- so forward references resolve against all definitions,
      -- exactly like 'llvmCodeGen''.
      (extGlobals, _extTys) <- generateExternDecls
      usedVars <- getUsedVars
      return (r, shells, datas, extGlobals, usedVars)
  bFlush bufh
  hClose h
  let modul = lowerModule (llvmCgPlatform cfg) cfg thin srcLabel datas shells
                extGlobals usedVars
  let bs = encodeModule modul
  return (r, modul, bs)

-- | Like 'cmmStreamToBitcodeThin' but also writes the @.bc@ file.
writeCmmBitcode
  :: FilePath -> Bool -> String -> Logger -> LlvmCgConfig -> DUniqSupply
  -> CgStream C.RawCmmGroup a -> IO (a, LlvmModule, ByteString)
writeCmmBitcode path thin srcLabel logger cfg dus stream = do
  (r, modul, bs) <- cmmStreamToBitcodeThin thin srcLabel logger cfg dus stream
  BS.writeFile path bs
  return (r, modul, bs)

-- | One-line-per-item summary for @-ddump-bitcode@: byte size and
-- symbol/block inventories. Pure and deterministic.
bitcodeSummary :: LlvmModule -> ByteString -> String
bitcodeSummary m bs = emitLines (hdrS : map funcLineS (modFuncs m)) ""
  where
    -- See Note [B3 LLVM Core Perf]: every line is a 'ShowS'
    -- difference list (right-nested composition, no intermediate
    -- strings) instead of a left-nested @(++)@ chain, applied once
    -- per line; the emitted bytes are identical to 'unlines'.
    ndef = length [ f | f <- modFuncs m, funBody f /= Nothing ]
    emitLines [] = id
    emitLines (l : ls) = l . showChar '\n' . emitLines ls
    hdrS =
      showString "bitcode " . shows (BS.length bs) . showString " bytes;"
        . showString " globals " . shows (length (modGlobals m))
        . showString " aliases " . shows (length (modAliases m))
        . showString " functions " . shows (length (modFuncs m))
        . showString " defined " . shows ndef
        . (if modThinLtoSummary m then showString " thinlto" else id)
    funcLineS f =
      showString " func " . showString (funName f) . showChar ' '
        . shows (maybe 0 length (funBody f)) . showString " blocks "
        . shows (sum (map (length . blockInsts) (maybe [] id (funBody f))))
        . showString " insts"

-- ---------------------------------------------------------------------------
-- * Collection inside LlvmM (mirrors llvmGroupLlvmGens/cmmDataLlvmGens)
-- ---------------------------------------------------------------------------

-- | Writer accumulation: lowered procedure shells plus raw data chunks
-- (globals with their type-alias lists, kept for forward-declaration
-- types such as intrinsics).
type Collect = ([ProcShell], [([G.LMGlobal], [G.LlvmType])])

-- | Shell of one procedure: everything needing 'LlvmM' is resolved;
-- body lowering is pure (see 'lowerProc').
data ProcShell = ProcShell
  { psName    :: !String
  , psLink    :: !G.LlvmLinkageType
  , psDecl    :: !G.LlvmFunctionDecl
  , psArgNames :: ![String]
  , psSection :: !(Maybe String)
  , psAlign   :: !(Maybe Int)
  , psPrefix  :: !(Maybe (G.LlvmType, G.LlvmStatic))
  , psBlocks  :: ![C.GenBasicBlock G.LlvmStatement]
  }

-- | Consume one 'RawCmmGroup', running the real producers and keeping
-- their structured output.
collectGroup :: C.RawCmmGroup -> WriterT Collect LlvmM ()
collectGroup group = do
  -- Fail closed on unsupported foreign calls before any lowering
  -- (see Note [W275-10c FFI and Nursery Bounds]).
  either die return (scanForeignCalls group)
  -- @foreign import prim@ is a plain call to a C function label;
  -- refuse it here, where 'strCLabel_llvm' resolves the name, but
  -- keep the @stg_*@ nursery/stack slow paths it shares the shape
  -- with (verified: @stg_gc_unpt_r1@ passes, @prim_add@ refuses).
  forM_ (primCallLabels group) $ \lbl -> do
    nm <- lift (strCLabel_llvm lbl)
    case "stg_" `isPrefixOf` unpackFS nm of
      True -> return ()
      False -> die ("prim foreign call refused: call to C function "
                    ++ unpackFS nm
                    ++ " (foreign import prim) is not lowered in this lane")
  -- Register procedure entry types first so intra-module forward
  -- references resolve, exactly like 'llvmGroupLlvmGens'.
  let split (C.CmmData s d) = return (Just (s, d))
      split (C.CmmProc h entry live g) = do
        let lbl = case mapLookup (C.g_entry g) h of
                    Just (C.CmmStaticsRaw infoLbl _) -> infoLbl
                    _ -> entry
        lml <- strCLabel_llvm lbl
        funInsert lml =<< llvmFunTy live
        return Nothing
  cdata <- lift (fmap catMaybes (mapM split group))
  -- Data chunks (info tables, closures, strings).
  forM_ cdata $ \(s, d) -> do
    (gs, ts) <- lift (genLlvmData (s, d))
    lift $ forM_ gs $ \(G.LMGlobal v _) -> case v of
      G.LMGlobalVar l ty _ _ _ _ -> funInsert l ty
      _ -> return ()
    gs' <- lift (concat <$> mapM aliasify gs)
    tell ([], [(gs', ts)])
  -- Procedures (with STG register fixing, like 'cmmLlvmGen').
  platform <- lift getPlatform
  forM_ group $ \decl -> case decl of
    C.CmmProc _ _ _ _ -> do
      let fixed = fixStgRegisters platform decl
      llvmBC <- lift (withClearVars (genLlvmProc fixed))
      forM_ llvmBC $ \bdecl -> case bdecl of
        C.CmmProc minfo entry live (C.ListGraph blks) -> do
          shell <- lift (lowerProcShell minfo entry live blks)
          tell ([shell], [])
        C.CmmData _ lmdatas ->
          -- Forward-declaration tops (intrinsics, foreign callees).
          tell ([], lmdatas)
    _ -> return ()

-- | Resolve everything 'LlvmM'-bound for one procedure: name, linkage,
-- signature, argument names, section, alignment and prefix data.
lowerProcShell
  :: Maybe C.RawCmmStatics -> CLabel -> LiveGlobalRegUses
  -> [C.GenBasicBlock G.LlvmStatement] -> LlvmM ProcShell
lowerProcShell minfo entry live blks = do
  cfg <- getConfig
  platform <- getPlatform
  let lbl = case minfo of
              Nothing -> entry
              Just (C.CmmStaticsRaw infoLbl _) -> infoLbl
      link = if externallyVisibleCLabel lbl
             then G.ExternallyVisible else G.Internal
  name <- strCLabel_llvm lbl
  decl <- llvmFunSig live lbl link
  let argVars = llvmFunArgs platform live
  argNames <- forM argVars $ \v -> case v of
    G.LMNLocalVar n _ -> return (unpackFS n)
    _ -> die ("llvmFunArgs returned a non-local var")
  let sect = fmap unpackFS (llvmFunSection cfg (G.decName decl))
  prefix <- case minfo of
    Nothing -> return Nothing
    Just (C.CmmStaticsRaw _ statics) -> do
      ss <- mapM genData statics
      let ty = G.LMStruct (map G.getStatType ss)
      -- Comment statics cannot occur here ('genData' never makes
      -- them); drop defensively rather than crashing the whole unit.
      return (Just (ty, G.LMStaticStruc (filterComments ss) ty))
  return ProcShell
    { psName = unpackFS name
    , psLink = link
    , psDecl = decl
    , psArgNames = argNames
    , psSection = sect
    , psAlign = Just (platformWordSizeInBytes platform)
    , psPrefix = prefix
    , psBlocks = blks
    }

-- | Populate the TBAA metadata environment so 'genLoad'/'genStore'
-- (which look up per-unique metadata ids) do not fail. The nodes
-- themselves are never rendered: metadata is dropped on lowering.
seedTbaaMeta :: LlvmM ()
seedTbaaMeta = forM_ stgTBAA $ \(u, _name, _parent) -> do
  i <- getMetaUniqueId
  setUniqMeta u i

-- | Drop comment statics from aggregates (never produced by 'genData',
-- filtered defensively so a stray comment cannot shift indices).
filterComments :: [G.LlvmStatic] -> [G.LlvmStatic]
filterComments = filter (not . isComment)
  where
    isComment (G.LMComment _) = True
    isComment _ = False

-- | Fail loudly with a namespaced message. Lowering bugs must never
-- silently emit corrupt bitcode.
die :: String -> a
die msg = panic ("CmmLlvmToBitcode: " ++ msg)

-- ---------------------------------------------------------------------------
-- * Pure module lowering
-- ---------------------------------------------------------------------------

-- | Assemble the output module. Data globals keep stream order, then
-- extern declarations, then the synthesized @llvm.used@ root; aliases
-- follow the same order; functions are the five GHC internal
-- declarations, forward-declared callees, then procedure bodies.
lowerModule
  :: Platform -> LlvmCgConfig -> Bool -> String
  -> [([G.LMGlobal], [G.LlvmType])]
  -> [ProcShell] -> [G.LMGlobal] -> [G.LlvmVar]
  -> LlvmModule
lowerModule platform cfg thin srcLabel datas shells extGlobals usedVars =
  LlvmModule
    { modTriple = llvmCgLlvmTarget cfg
    , modDataLayout = layoutFor (llvmCgLlvmTarget cfg) (llvmCgLlvmConfig cfg)
    , modSourceFile = srcLabel
    , modGlobals = dataGlobals ++ extLowered ++ usedGlobal
    , modAliases = dataAliases ++ procAliases
    , modFuncs = internalDecls platform ++ fwdDecls ++ procFuncs
    , modThinLtoSummary = thin
    }
  where
    garbage = llvmCgFillUndefWithGarbage cfg
    (dataGlobals, dataAliases) =
      splitEithers (map (lowerDataGlobal garbage) (concatMap fst datas))
    fwdDecls = concatMap (mapMaybe lowerFwdType . snd) datas
    (procFuncs, procAliases) = unzip (map (lowerProc garbage) shells)
    extLowered = map (lowerExtern garbage) extGlobals
    usedGlobal = maybe [] (: []) (lowerUsedVars usedVars)

-- | Data layout for the target triple, mirroring 'llvmHeader'.
layoutFor :: String -> LlvmConfig -> String
layoutFor target config =
  case requireWellFormedTriple target of
    Left e -> die e
    Right () -> case lookup target (llvmTargets config) of
      Just t -> lDataLayout t
      Nothing -> die ("no LLVM data layout for target " ++ show target)

-- | The five declarations 'ghcInternalFunctions' inserts into every
-- GHC-produced module (C library helpers plus @newSpark@). They are
-- rendered to @/dev/null@ during collection, so re-emit them here.
internalDecls :: Platform -> [LlvmFunc]
internalDecls platform =
  [ decl "memcmp" cint [ptr, ptr, word]
  , decl "memcpy" ptr [ptr, ptr, word]
  , decl "memmove" ptr [ptr, ptr, word]
  , decl "memset" ptr [ptr, word, word]
  , decl "newSpark" word [ptr, ptr]
  ]
  where
    word = TyInt (platformWordSizeInBytes platform * 8)
    cint = TyInt (widthInBits (cIntWidth platform))
    ptr = TyPtr
    decl n ret args = LlvmFunc
      { funName = n
      , funLinkage = LExternal
      , funVisibility = VDefault
      , funCallConv = CCC
      , funRetType = ret
      , funParams = map (, []) args
      , funRetAttrs = []
      , funAttrs = []
      , funSection = Nothing
      , funAlign = Nothing
      , funUnnamedAddr = UANone
      , funPrefixData = Nothing
      , funBody = Nothing
      }

-- | Forward-declaration types from declaration tops (intrinsics such
-- as @llvm.memcpy@, foreign C callees). Type aliases are dead in the
-- opaque-pointer world and are dropped.
lowerFwdType :: G.LlvmType -> Maybe LlvmFunc
lowerFwdType ty = case ty of
  G.LMFunction d -> Just LlvmFunc
    { funName = unpackFS (G.decName d)
    , funLinkage = lowerLinkage (G.funcLinkage d)
    , funVisibility = VDefault
    , funCallConv = lowerCallConv (G.funcCc d)
    , funRetType = lowerType (G.decReturnType d)
    , funParams = [ (lowerType t, map lowerParamAttr as)
                  | (t, as) <- G.decParams d ]
    , funRetAttrs = []
    , funAttrs = []
    , funSection = Nothing
    , funAlign = G.funcAlign d
    , funUnnamedAddr = UANone
    , funPrefixData = Nothing
    , funBody = Nothing
    }
  G.LMAlias _ -> Nothing
  _ -> die ("unexpected forward-declaration type: " ++ show (ppTy ty))

-- | Extern data declarations from 'generateExternDecls': i8 globals
-- referenced before (or without) a definition.
lowerExtern :: Bool -> G.LMGlobal -> LlvmGlobal
lowerExtern garbage g@(G.LMGlobal v mv) = case (v, mv) of
  (G.LMGlobalVar n ty link sect align _, Nothing) ->
    LlvmGlobal
      { globName = unpackFS n
      , globLinkage = lowerLinkage link
      , globVisibility = VDefault
      , globIsConst = False
      , globType = case ty of
          G.LMPointer t -> lowerType t
          _ -> die ("extern global without pointer type: " ++ unpackFS n)
      , globInit = Nothing
      , globSection = fmap unpackFS sect
      , globAlign = align
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
  _ -> case lowerDataGlobal garbage g of
    Right g' -> g'
    Left _ -> die "extern alias unexpected in extern decls"

-- | The @llvm.used@ appending root over section-kept data globals,
-- mirroring 'cmmUsedLlvmGens' (@appending@, @llvm.metadata@ section).
lowerUsedVars :: [G.LlvmVar] -> Maybe LlvmGlobal
lowerUsedVars vars
  | null names = Nothing
  | otherwise = Just LlvmGlobal
      { globName = "llvm.used"
      , globLinkage = LAppending
      , globVisibility = VDefault
      , globIsConst = True
      , globType = TyArray (fromIntegral (length names)) TyPtr
      , globInit = Just (ConstArray
          [ ConstBitCast TyPtr (ConstGlobalAddr n) | n <- names ])
      , globSection = Just "llvm.metadata"
      , globAlign = Nothing
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
  where
    -- Ordered deduplication keeps emission deterministic.
    names = dedup [ unpackFS n | G.LMGlobalVar n _ _ _ _ _ <- vars ]

-- | Split 'Either's without importing 'Data.Either.partitionEithers'
-- (kept local to avoid another dependency edge).
splitEithers :: [Either a b] -> ([b], [a])
splitEithers = foldr go ([], [])
  where
    go (Left a) (bs, as) = (bs, a : as)
    go (Right b) (bs, as) = (b : bs, as)

-- | Ordered deduplication.
--
-- Note [B6 strict dedup]: the seen-set is forced at every element, so
-- long global lists cannot stack suspended 'Map.insert' thunks behind
-- the traversal; deduplication stays flat in memory as well as linear
-- in time.
dedup :: Ord a => [a] -> [a]
dedup = go Map.empty
  where
    go !_ [] = []
    go !seen (x : xs)
      | Map.member x seen = go seen xs
      | otherwise = x : go (Map.insert x () seen) xs

-- ---------------------------------------------------------------------------
-- * Globals and aliases
-- ---------------------------------------------------------------------------

-- | Lower one data global: 'Alias'-marked variables become 'LlvmAlias'
-- (the @$def@ / forward-alias scheme from 'aliasify'), everything
-- else becomes 'LlvmGlobal'.
lowerDataGlobal :: Bool -> G.LMGlobal -> Either LlvmAlias LlvmGlobal
lowerDataGlobal garbage (G.LMGlobal v mv) = case v of
  G.LMGlobalVar n ty link sect align c -> case c of
    G.Alias -> Left LlvmAlias
      { aliasName = unpackFS n
      , aliasLinkage = lowerLinkage link
      , aliasVisibility = VDefault
      , aliasType = case ty of
          G.LMPointer t -> lowerType t
          G.LMAlias (_, t) -> lowerType t
          _ -> die ("alias without pointer type: " ++ unpackFS n)
      , aliasTarget = case mv of
          Just s -> aliasTargetOf (unpackFS n) s
          Nothing -> die ("alias without target: " ++ unpackFS n)
      , aliasUnnamedAddr = UANone
      }
    _ -> Right LlvmGlobal
      { globName = unpackFS n
      , globLinkage = lowerLinkage link
      , globVisibility = VDefault
      , globIsConst = c == G.Constant
      , globType = case mv of
          Just s -> lowerType (G.getStatType (dropComment s))
          Nothing -> die ("defined global without value: " ++ unpackFS n)
      , globInit = case mv of
          Just s -> Just (lowerStatic garbage (dropComment s))
          Nothing -> die ("defined global without value: " ++ unpackFS n)
      , globSection = fmap unpackFS sect
      , globAlign = align
      , globUnnamedAddr = UANone
      , globAttrs = []
      }
  _ -> die "global is not a global variable"
  where
    dropComment (G.LMComment _) = die "stray comment static in defined global"
    dropComment s = s

-- | Resolve an alias target through (possibly bitcast-wrapped) static
-- pointers to the aliasee's name.
aliasTargetOf :: String -> G.LlvmStatic -> String
aliasTargetOf _ (G.LMStaticPointer (G.LMGlobalVar t _ _ _ _ _)) = unpackFS t
aliasTargetOf _ (G.LMBitc s _) = aliasTargetOf "" s
aliasTargetOf n _ = die ("alias without pointer target: " ++ n)

-- ---------------------------------------------------------------------------
-- * Type, linkage, convention and attribute lowering
-- ---------------------------------------------------------------------------

-- | Collapse every 'LMPointer' to opaque 'TyPtr' and resolve named
-- aliases to their underlying type.
lowerType :: G.LlvmType -> LlvmType
lowerType ty = case ty of
  -- See Note [W194-08 Fail-Closed Cmm Boundaries]: absurd widths
  -- would feed @2 ^ w@ denominators downstream that exhaust memory.
  G.LMInt w
    | w < 1 -> die ("integer type with non-positive width: " ++ show w)
    | w > maxLowerWidth ->
        die ("integer type with absurd width: " ++ show w)
    | otherwise -> TyInt w
  G.LMFloat -> TyFloat
  G.LMDouble -> TyDouble
  G.LMFloat80 -> die "x86_fp80 has no opaque-pointer bitcode type"
  G.LMFloat128 -> die "fp128 has no opaque-pointer bitcode type"
  G.LMPointer _ -> TyPtr
  G.LMArray n t -> TyArray (fromIntegral n) (lowerType t)
  G.LMVector n t -> TyVector (fromIntegral n) (lowerType t)
  G.LMLabel -> TyLabel
  G.LMVoid -> TyVoid
  G.LMStruct ts -> TyStruct True (map lowerType ts)
  G.LMStructU ts -> TyStruct False (map lowerType ts)
  G.LMAlias (_, t) -> lowerType t
  G.LMMetadata -> TyMetadata
  G.LMFunction d -> TyFun (lowerType (G.decReturnType d))
    [ lowerType t | (t, _) <- G.decParams d ]
    (G.decVarargs d == G.VarArgs)

-- | Debug tag for failure messages (GHC's 'LlvmType' has no 'Show').
ppTy :: G.LlvmType -> String
ppTy G.LMFloat80 = "x86_fp80"
ppTy G.LMFloat128 = "fp128"
ppTy (G.LMFunction _) = "<function>"
ppTy (G.LMPointer _) = "<pointer>"
ppTy (G.LMArray _ _) = "<array>"
ppTy (G.LMVector _ _) = "<vector>"
ppTy (G.LMStruct _) = "<struct>"
ppTy (G.LMStructU _) = "<structU>"
ppTy (G.LMAlias _) = "<alias>"
ppTy _ = "<scalar>"

lowerLinkage :: G.LlvmLinkageType -> Linkage
lowerLinkage l = case l of
  G.Internal -> LInternal
  G.LinkOnce -> LLinkOnceAny
  G.Weak -> LWeakAny
  G.Appending -> LAppending
  G.ExternWeak -> LExternalWeak
  G.ExternallyVisible -> LExternal
  G.External -> LExternal
  G.Private -> LPrivate

-- | Total lowering of GHC conventions to lane conventions, WITHOUT
-- the support check. Only 'lowerCallConv' and 'lowerCallConvChecked'
-- may call this: every other lowering call site funnels through
-- them, so an exotic numeric id can never reach the writer silently
-- (see Note [W194-08 Fail-Closed Cmm Boundaries]).
lowerCallConvTotal :: G.LlvmCallConvention -> CallConv
lowerCallConvTotal c = case c of
  G.CC_Ccc -> CCC
  G.CC_Fastcc -> CCFast
  G.CC_Coldcc -> CCOther 9
  G.CC_Ghc -> CCGhc
  G.CC_Ncc n -> CCOther n
  G.CC_X86_Stdcc -> CCOther 64

-- | Lowering with the support check: exotic numeric conventions die
-- loudly instead of reaching the writer (which emits them verbatim
-- into bitcode @opt -passes=verify@ rejects). Every lowering call
-- site ('lowerFwdType', 'lowerProc', 'lowerCall') funnels through
-- here (see Note [W194-08 Fail-Closed Cmm Boundaries]).
lowerCallConv :: G.LlvmCallConvention -> CallConv
lowerCallConv c =
  let cc = lowerCallConvTotal c
  in case requireSupportedCallConv cc of
    Right () -> cc
    Left e -> die e

-- Note [W185-09 Supported Calling Conventions]:
-- the bitcode writer only accepts the conventions LLVM 21 documents
-- for this lane: @ccc@ (0), @fastcc@ (8), @coldcc@ (9), @ghccc@
-- (10), @tailcc@ (18) and @x86_stdcc@ (64). Any other numeric id has
-- no writer encoding and no LLVM verifier meaning here, so it fails
-- closed at the lowering boundary (See Note [W185-09 Bitcode
-- Refusals]) instead of emitting a convention @opt -passes=verify@
-- would reject. The same predicate backs the 'LlvmIrQualityAudit'
-- 'BadCallConv' leg, so lowering and audit agree exactly.
--
-- Note [W185-09 Bitcode Refusals]:
-- every new validator in this module returns @Either String@ and the
-- entry point turns @Left@ into 'die': malformed input never becomes
-- silent bitcode (See Note [W185-09 Supported Calling Conventions]).

-- Note [W194-08 Fail-Closed Cmm Boundaries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The lowering boundary must never emit a module the writer cannot
-- encode or @opt -passes=verify@ would reject. Three shapes used to
-- pass through silently and are now refused loudly ('die', like every
-- other lowering impossibility in this module):
--
-- * exotic numeric calling conventions ('G.CC_Ncc' outside the
--   writer-supported set): 'lowerCallConv' refuses them, closing the
--   last unchecked path (the 'lowerCallConvChecked' helper already
--   refused, but the three lowering call sites used the unchecked
--   mapping);
-- * narrowing float literals whose IEEE-754 class changes
--   (finite 'Double' overflowing to 'Float' infinity):
--   'lowerLitChecked' refuses the conversion instead of silently
--   changing a finite literal into an infinite one (NaN and
--   infinities round-trip exactly and stay accepted; in-range
--   values round to nearest, per IEEE-754, and stay accepted);
-- * absurd integer widths (non-positive, or past
--   'maxLowerWidth'): 'lowerType' and 'maskTo' refuse them instead
--   of feeding @2 ^ w@ denominators that would exhaust memory.
--   Real GHC 9.14 output uses at most 128-bit integers, two orders
--   of magnitude below the bound.
--
-- The bounds mirror 'BitcodeOpt.maxFoldWidth' (the optimizer refuses
-- to fold the same absurd widths); the convention predicate mirrors
-- 'BitcodeOpt.optSupportedCallConv'. The triad probe asserts both
-- pairs agree, so drift fails the suite, not the user.

-- | Largest integer width accepted from Cmm types and literals (see
-- Note [W194-08 Fail-Closed Cmm Boundaries]).
maxLowerWidth :: Int
maxLowerWidth = 65536

-- | Largest stack-alloca element count accepted from GHC's codegen
-- (see Note [W275-10c FFI and Nursery Bounds]). Real spill-slot
-- allocas are single-digit; the bound only refuses absurd counts
-- that would wrap the emitted @i32@ literal.
maxAllocaCount :: Integer
maxAllocaCount = 16777216

-- | Whether a lowered convention has a writer encoding in this lane.
supportedCallConv :: CallConv -> Bool
supportedCallConv CCC = True
supportedCallConv CCFast = True
supportedCallConv CCGhc = True
supportedCallConv CCTail = True
supportedCallConv (CCOther n) = n == 9 || n == 64

-- | Fail closed on conventions without a writer encoding.
requireSupportedCallConv :: CallConv -> Either String ()
requireSupportedCallConv cc
  | supportedCallConv cc = Right ()
  | otherwise = Left ("unsupported calling convention: " ++ show cc)

-- | Total lowering followed by the support check: exotic GHC numeric
-- conventions ('G.CC_Ncc' outside the supported set) are refused
-- instead of reaching the writer.
lowerCallConvChecked :: G.LlvmCallConvention -> Either String CallConv
lowerCallConvChecked gcc =
  let cc = lowerCallConvTotal gcc
  in case requireSupportedCallConv cc of
    Right () -> Right cc
    Left e -> Left e

-- | The ThinLTO summary index only registers the module when a source
-- filename is present; a missing label crashes @llvm-dis@/@opt@ in
-- @getThisModule@. Refuse @thin=True@ with an empty label.
requireThinLabel :: Bool -> String -> Either String ()
requireThinLabel thin srcLabel
  | thin && null srcLabel =
      Left "thinlto summary requires a non-empty SOURCE_FILENAME label"
  | otherwise = Right ()

-- Note [W275-10c FFI and Nursery Bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'genLlvmProc' lowers every foreign-call shape it is handed, including
-- dynamic ccall through a runtime 'FunPtr' and @foreign import prim@,
-- whose marshaling (indirect trampoline / primcall register passing)
-- this lane does not model: both used to reach the writer silently.
-- 'scanForeignCalls' now runs on the 'RawCmmGroup' before lowering and
-- refuses them loudly ('die', like every other lowering impossibility):
--
-- * static @ccall@ (safe/interruptible: 'CN.CmmForeignCall', which
--   'genLlvmProc' brackets with the nursery save/suspend/resume
--   sequence; unsafe: 'CN.CmmUnsafeForeignCall', direct) to a label
--   literal is accepted, as is @capi@ to a label literal;
-- * a foreign target whose expression is not a label literal is a
--   dynamic call and is refused;
-- * 'FC.PrimCallConv', stdcall and javascript conventions are refused,
--   as is @foreign import prim@ in the shape it actually reaches this
--   seam: a plain 'CN.CmmCall' to an externally visible C function
--   label that is not an id label (no foreign-call node, no marshaling
--   bracket). The @stg_*@ nursery/stack slow paths share that shape
--   and pass by name; callish primops ('CN.PrimTarget', including the
--   suspend/resume bracket of safe calls) are not foreign imports and
--   keep lowering via 'genLlvmProc'.
--
-- Ordinary Haskell closure calls and the @stg_gc_*@/@newCAF@ heap- and
-- stack-overflow slow paths are plain 'CN.CmmCall' nodes, not foreign
-- calls: they pass the scan untouched and keep lowering as calls to
-- their RTS slow-path entries (the nursery fast path stays the inline
-- @Hp@ bump + @HpLim@ check emitted by STG). The stack-alloca bound in
-- 'lowerExpr' caps the one unbounded allocation-sized literal this
-- lowering emits. The resolved target triple is likewise pinned:
-- 'requireWellFormedTriple' refuses empty/malformed triples at the
-- driver and in 'layoutFor' instead of emitting a module whose triple
-- clang would silently override.

-- | Static foreign-call safety class accepted by this lane.
data ForeignCallKind = StaticSafeForeign | StaticUnsafeForeign
  deriving (Eq, Show)

-- | Classify one foreign target. The 'Bool' is @True@ for the safe /
-- interruptible node ('CN.CmmForeignCall', bracketed by
-- 'genLlvmProc' with suspend/resume) and @False@ for the unsafe node.
classifyForeignTarget :: Bool -> CN.ForeignTarget -> Either String ForeignCallKind
classifyForeignTarget _ (CN.PrimTarget _op) =
  -- Callish primops (incl. the suspend/resume bracket 'genLlvmProc'
  -- emits around safe calls) are lowered to named calls there;
  -- the mask/@MVar#@ sync primops reach this lane as RTS-label
  -- calls instead (See Note [W276 Cmm Mask and MVar Sync Hooks]).
  -- They are
  -- not foreign prim imports. The prim-import shape is the
  -- 'CN.CmmCall' to a foreign label refused in 'scanForeignCalls'.
  Right StaticUnsafeForeign
classifyForeignTarget isSafe (CN.ForeignTarget expr (CN.ForeignConvention conv _ _ _)) =
  case conv of
    FC.CCallConv -> staticKind
    FC.CApiConv -> staticKind
    FC.PrimCallConv ->
      Left "prim foreign call refused: foreign import prim is not lowered in this lane"
    FC.StdCallConv ->
      Left "stdcall foreign call refused: only static ccall/capi targets are supported in this lane"
    FC.JavaScriptCallConv ->
      Left "javascript foreign call refused: only static ccall/capi targets are supported in this lane"
  where
    staticKind = case expr of
      CE.CmmLit (CE.CmmLabel _) ->
        Right (if isSafe then StaticSafeForeign else StaticUnsafeForeign)
      _ -> Left "dynamic foreign call refused: callee is not a static label in this lane"

-- | Scan one raw group for unsupported foreign calls (see
-- Note [W275-10c FFI and Nursery Bounds]). Ordinary and slow-path
-- 'CN.CmmCall' nodes are not foreign calls and pass untouched.
scanForeignCalls :: C.RawCmmGroup -> Either String ()
scanForeignCalls group = mapM_ checkDecl group
  where
    checkDecl (C.CmmProc _ _ _ g) = mapM_ checkBlock (C.toBlockList g)
    checkDecl (C.CmmData _ _) = Right ()
    -- A whole 'C.CmmBlock' is closed/closed, so 'DB.BlockCC' is its
    -- only constructor: entry (C/O), middle (O/O, via
    -- 'DB.blockToList') and closing (O/C: foreign calls live here).
    checkBlock (DB.BlockCC n rest close) =
      checkNode n *> mapM_ checkNode (DB.blockToList rest) *> checkNode close
    checkNode (CN.CmmForeignCall {CN.tgt = t}) = () <$ classifyForeignTarget True t
    checkNode (CN.CmmUnsafeForeignCall t _ _) = () <$ classifyForeignTarget False t
    checkNode _ = Right ()

-- | Labels of plain 'CN.CmmCall' nodes that target an externally
-- visible C function label which is not an id label: the shape
-- @foreign import prim@ takes at this seam (verified: @prim_add@),
-- but also the RTS nursery/stack slow paths (@stg_gc_unpt_r1@, ...).
-- 'collectGroup' resolves each name in 'LlvmM' and refuses all but
-- the @stg_*@ slow paths (and libc functions, 'CL.isLibcFun').
primCallLabels :: C.RawCmmGroup -> [CLabel]
primCallLabels group = concatMap checkDecl group
  where
    checkDecl (C.CmmProc _ _ _ g) = concatMap checkBlock (C.toBlockList g)
    checkDecl (C.CmmData _ _) = []
    checkBlock (DB.BlockCC n rest close) =
      checkNode n ++ concatMap checkNode (DB.blockToList rest) ++ checkNode close
    checkNode (CN.CmmCall {CN.cml_target = CE.CmmLit (CE.CmmLabel lbl)})
      | CL.isCFunctionLabel lbl && externallyVisibleCLabel lbl
        && not (CL.isIdLabel lbl) && not (CL.isLibcFun lbl) = [lbl]
      | otherwise = []
    checkNode _ = []

-- Note [W276 Cmm Mask and MVar Sync Hooks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At the Cmm seam the masking and @MVar#@ primops have already
-- been lowered by STG-to-Cmm to calls of their RTS entry points
-- (@stg_maskAsyncExceptionszh@, @stg_takeMVarzh@ and kin, reached
-- as 'CL.mkRtsPrimOpLabel' labels), not as MSTG primop spellings:
-- 'genLlvmProc' lowers those named calls through, so this lane
-- must classify the @PrimOp@ (equivalently, its RTS label), never
-- the spelling. The table here is the Cmm mirror of See Note
-- [W276 MVar Wait and Wake Hooks] in 'MstgToLlvm' and See Note
-- [W276 Explicit Mask Frames] there: 'classifyCmmSyncHook' maps
-- only the eight GHC primops below ('Nothing' for every other
-- primop, never a silent default), 'syncHookOfLabel' is the same
-- table keyed by RTS label for the group scan, and
-- 'scanSyncHooks' collects the hook labels those primops lower
-- to, in traversal order, from the label-call nodes of a raw
-- group (the same walk 'scanForeignCalls' performs). Blocking
-- waits (@takeMVar#\/@readMVar#@ on an empty cell) and blocking
-- wakes (@putMVar#@ on a full cell) are the only hooks that can
-- suspend the thread: 'cmmSyncHookBlocks' pins exactly that set,
-- and 'requireCmmSyncHook' fails closed on any primop outside
-- the table.

-- | One Cmm synchronization primop shape (mask frame or @MVar#@
-- wait\/wake lane).
data CmmSyncHook
  = CmmSyncMask
  | CmmSyncUnmask
  | CmmSyncMVarWait
  | CmmSyncMVarWake
  | CmmSyncMVarTry
  | CmmSyncMVarNew
  deriving (Eq, Show)

-- | Classify one Cmm primop; 'Nothing' for any primop outside the
-- mask\/@MVar#@ table.
classifyCmmSyncHook :: PrimOp.PrimOp -> Maybe CmmSyncHook
classifyCmmSyncHook PrimOp.MaskAsyncExceptionsOp = Just CmmSyncMask
classifyCmmSyncHook PrimOp.UnmaskAsyncExceptionsOp = Just CmmSyncUnmask
classifyCmmSyncHook PrimOp.TakeMVarOp = Just CmmSyncMVarWait
classifyCmmSyncHook PrimOp.ReadMVarOp = Just CmmSyncMVarWait
classifyCmmSyncHook PrimOp.PutMVarOp = Just CmmSyncMVarWake
classifyCmmSyncHook PrimOp.TryPutMVarOp = Just CmmSyncMVarWake
classifyCmmSyncHook PrimOp.TryTakeMVarOp = Just CmmSyncMVarTry
classifyCmmSyncHook PrimOp.NewMVarOp = Just CmmSyncMVarNew
classifyCmmSyncHook _ = Nothing

-- | RTS hook label for one classified sync primop: the explicit
-- mask frames of See Note [W276 Explicit Mask Frames] and the
-- shared wait\/wake hooks of See Note [W276 MVar Wait and Wake
-- Hooks].
cmmSyncHookLabel :: CmmSyncHook -> String
cmmSyncHookLabel CmmSyncMask = "mstg.mask.frame"
cmmSyncHookLabel CmmSyncUnmask = "mstg.unmask.frame"
cmmSyncHookLabel CmmSyncMVarWait = "mstg.mvar.wait"
cmmSyncHookLabel CmmSyncMVarWake = "mstg.mvar.wake"
cmmSyncHookLabel CmmSyncMVarTry = "mstg.mvar.tryTake"
cmmSyncHookLabel CmmSyncMVarNew = "mstg.mvar.new"

-- | Whether the hook can block the thread: a wait on an empty cell
-- and a @putMVar#@ wake on a full cell suspend; the mask frames,
-- the @tryTakeMVar#@ attempt and allocation never do.
cmmSyncHookBlocks :: CmmSyncHook -> Bool
cmmSyncHookBlocks CmmSyncMVarWait = True
cmmSyncHookBlocks CmmSyncMVarWake = True
cmmSyncHookBlocks _ = False

-- | Fail-closed classification naming the caller: any primop
-- outside the mask\/@MVar#@ table refuses with the site name and
-- the primop, instead of passing silently as an ordinary call.
requireCmmSyncHook :: String -> PrimOp.PrimOp -> Either String CmmSyncHook
requireCmmSyncHook site op = case classifyCmmSyncHook op of
  Just hook -> Right hook
  Nothing -> Left ("CmmLlvmToBitcode: " ++ site
    ++ ": primop outside the mask/MVar sync table")

-- | Classify an RTS primop label: 'Just' for exactly the
-- mask\/@MVar#@ entry points ('CL.mkRtsPrimOpLabel' of the eight
-- table primops), 'Nothing' for every other label.
syncHookOfLabel :: CLabel -> Maybe CmmSyncHook
syncHookOfLabel lbl = lookup lbl syncLabelTable
  where
    syncLabelTable =
      [ (CL.mkRtsPrimOpLabel PrimOp.MaskAsyncExceptionsOp, CmmSyncMask)
      , (CL.mkRtsPrimOpLabel PrimOp.UnmaskAsyncExceptionsOp, CmmSyncUnmask)
      , (CL.mkRtsPrimOpLabel PrimOp.TakeMVarOp, CmmSyncMVarWait)
      , (CL.mkRtsPrimOpLabel PrimOp.ReadMVarOp, CmmSyncMVarWait)
      , (CL.mkRtsPrimOpLabel PrimOp.PutMVarOp, CmmSyncMVarWake)
      , (CL.mkRtsPrimOpLabel PrimOp.TryPutMVarOp, CmmSyncMVarWake)
      , (CL.mkRtsPrimOpLabel PrimOp.TryTakeMVarOp, CmmSyncMVarTry)
      , (CL.mkRtsPrimOpLabel PrimOp.NewMVarOp, CmmSyncMVarNew)
      ]

-- | RTS hook labels of every mask\/@MVar#@ primop call node in a
-- raw group, in traversal order (the 'DB.BlockCC' walk
-- 'scanForeignCalls' uses): plain 'CN.CmmCall' nodes and foreign
-- call nodes whose target is the primop's RTS label. Other
-- targets and ordinary calls contribute nothing.
scanSyncHooks :: C.RawCmmGroup -> [String]
scanSyncHooks group = concatMap checkDecl group
  where
    checkDecl (C.CmmProc _ _ _ g) = concatMap checkBlock (C.toBlockList g)
    checkDecl (C.CmmData _ _) = []
    checkBlock (DB.BlockCC n rest close) =
      checkNode n ++ concatMap checkNode (DB.blockToList rest) ++ checkNode close
    checkNode (CN.CmmCall {CN.cml_target = CE.CmmLit (CE.CmmLabel lbl)}) =
      hookOf lbl
    checkNode (CN.CmmForeignCall {CN.tgt = CN.ForeignTarget
      (CE.CmmLit (CE.CmmLabel lbl)) _}) = hookOf lbl
    checkNode (CN.CmmUnsafeForeignCall (CN.ForeignTarget
      (CE.CmmLit (CE.CmmLabel lbl)) _) _ _) = hookOf lbl
    checkNode _ = []
    hookOf = maybe [] (pure . cmmSyncHookLabel) . syncHookOfLabel

-- Note [W277 Cmm Atomic Primops seq_cst]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At the Cmm seam 'atomicModifyMutVar#', 'casMutVar#',
-- 'atomicReadIntArray#' and 'atomicWriteIntArray#' have already
-- become Cmm atomic operations, which GHC's LLVM code generator
-- spells as 'G.AtomicRMW', 'G.CmpXChg' and 'G.ALoad' expressions;
-- 'lowerExpr' is where they land in this lane. The Haskell atomic
-- primops are sequentially consistent, so that lane now emits
-- @seq_cst@ unconditionally (strengthening is conservative-
-- correct, as with the unordered-to-monotonic promotion in
-- 'lowerOrdering') at system scope with the operand's natural
-- alignment ('atomicAlignOfVar') instead of no alignment. The
-- table here is the Cmm mirror of See Note [W277 Atomic Primops
-- seq_cst] in 'MstgToLlvm': 'classifyCmmAtomicPrimop' maps the
-- five GHC primops below ('Nothing' for every other primop),
-- 'cmmAtomicPrimopOrdering' pins their shared @seq_cst@ ordering,
-- and 'requireCmmAtomicPrimop' fails closed outside the table.
-- Note 'atomicReadIntArray#'\/@'atomicWriteIntArray#'@ are the
-- @Int@-element byte-array primops ('AtomicReadByteArrayOp_Int'
-- \/ 'AtomicWriteByteArrayOp_Int') in GHC 9.14.

-- | One Cmm atomic primop shape (the @seq_cst@ lane).
data CmmAtomicPrimop
  = CmmAtomicModifyMutVar
  | CmmAtomicCasMutVar
  | CmmAtomicReadIntArray
  | CmmAtomicWriteIntArray
  deriving (Eq, Show)

-- | Classify one Cmm primop; 'Nothing' for any primop outside
-- the atomic table.
classifyCmmAtomicPrimop :: PrimOp.PrimOp -> Maybe CmmAtomicPrimop
classifyCmmAtomicPrimop PrimOp.AtomicModifyMutVar_Op =
  Just CmmAtomicModifyMutVar
classifyCmmAtomicPrimop PrimOp.AtomicModifyMutVar2Op =
  Just CmmAtomicModifyMutVar
classifyCmmAtomicPrimop PrimOp.CasMutVarOp = Just CmmAtomicCasMutVar
classifyCmmAtomicPrimop PrimOp.AtomicReadByteArrayOp_Int =
  Just CmmAtomicReadIntArray
classifyCmmAtomicPrimop PrimOp.AtomicWriteByteArrayOp_Int =
  Just CmmAtomicWriteIntArray
classifyCmmAtomicPrimop _ = Nothing

-- | The shared ordering of the atomic primops: every one is
-- sequentially consistent ('AOSeqCst'), on both the success and
-- failure edges of a compare-exchange.
cmmAtomicPrimopOrdering :: CmmAtomicPrimop -> AtomicOrdering
cmmAtomicPrimopOrdering _ = AOSeqCst

-- | Fail-closed classification naming the caller: any primop
-- outside the atomic table refuses with the site name.
requireCmmAtomicPrimop :: String -> PrimOp.PrimOp
  -> Either String CmmAtomicPrimop
requireCmmAtomicPrimop site op = case classifyCmmAtomicPrimop op of
  Just primop -> Right primop
  Nothing -> Left ("CmmLlvmToBitcode: " ++ site
    ++ ": primop outside the seq_cst atomic table")

-- | Natural alignment in bytes of an atomic operand variable:
-- integers scale by width, pointers and doubles are one word,
-- floats one half-word; anything else refuses loudly instead of
-- emitting an unaligned atomic access.
atomicAlignOfVar :: G.LlvmVar -> Int
atomicAlignOfVar v = case G.getVarType v of
  G.LMInt 64 -> 8
  G.LMInt 32 -> 4
  G.LMInt 16 -> 2
  G.LMInt 8 -> 1
  G.LMPointer _ -> 8
  G.LMDouble -> 8
  G.LMFloat -> 4
  ty -> die ("no atomic alignment for operand type: " ++ show (ppTy ty))

-- Note [W279 Cmm 128-bit Vector Primops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At the Cmm seam the 128-bit SIMD primops arrive as GHC vector
-- primops ('PrimOp.VecAddOp' and siblings carry a
-- 'PrimOp.PrimOpVecCat', a lane 'Length' and an element 'Width'),
-- and vector values as 'G.LMVector' types. The table here is the
-- Cmm mirror of See Note [W279 Vector/SIMD and Sub-Word Memory
-- Ops] in 'MstgToLlvm': 'classifyCmmVectorPrimop' accepts only
-- add\/sub\/mul\/div\/negate\/broadcast at exactly 128 total bits
-- (lane count times element width), 'Nothing' for wider
-- vectors (@DoubleX4@ \/ @Int32X8@), non-vector primops, and
-- zero\/negative lane counts. 'requireSimd128VectorType' pins the
-- same boundary on 'G.LMVector' types, returning the lane count
-- and the lowered element type. Wider GHC vectors still lower
-- through 'lowerType' unchanged; this lane simply declines to
-- claim them.

-- | One 128-bit Cmm vector primop shape.
data CmmVectorOp
  = CmmVecAdd
  | CmmVecSub
  | CmmVecMul
  | CmmVecDiv
  | CmmVecNegate
  | CmmVecBroadcast
  deriving (Eq, Show)

-- | Vector element category (local mirror: GHC's
-- 'PrimOp.PrimOpVecCat' has no 'Eq'\/'Show').
data CmmVectorCat = CmmVecInt | CmmVecWord | CmmVecFloat
  deriving (Eq, Show)

cmmVectorCatOf :: PrimOp.PrimOpVecCat -> CmmVectorCat
cmmVectorCatOf cat = case cat of
  PrimOp.IntVec -> CmmVecInt
  PrimOp.WordVec -> CmmVecWord
  PrimOp.FloatVec -> CmmVecFloat

-- | A classified 128-bit vector primop: category, lane count and
-- element width (total width is always 128 bits).
data CmmVectorPrimop = CmmVectorPrimop
  { cvOp    :: !CmmVectorOp
  , cvCat   :: !CmmVectorCat
  , cvCount :: !Length
  , cvWidth :: !Width
  } deriving (Eq, Show)

mkCmmVectorPrimop :: CmmVectorOp -> PrimOp.PrimOpVecCat
  -> Length -> Width -> Maybe CmmVectorPrimop
mkCmmVectorPrimop op cat n w
  | n >= 1 && n * widthInBits w == 128 =
      Just (CmmVectorPrimop op (cmmVectorCatOf cat) n w)
  | otherwise = Nothing

-- | Classify one Cmm primop; 'Just' only for a 128-bit vector
-- add\/sub\/mul\/div\/negate\/broadcast.
classifyCmmVectorPrimop :: PrimOp.PrimOp -> Maybe CmmVectorPrimop
classifyCmmVectorPrimop op = case op of
  PrimOp.VecAddOp cat n w -> mkCmmVectorPrimop CmmVecAdd cat n w
  PrimOp.VecSubOp cat n w -> mkCmmVectorPrimop CmmVecSub cat n w
  PrimOp.VecMulOp cat n w -> mkCmmVectorPrimop CmmVecMul cat n w
  PrimOp.VecDivOp cat n w -> mkCmmVectorPrimop CmmVecDiv cat n w
  PrimOp.VecNegOp cat n w -> mkCmmVectorPrimop CmmVecNegate cat n w
  PrimOp.VecBroadcastOp cat n w -> mkCmmVectorPrimop CmmVecBroadcast cat n w
  _ -> Nothing

-- | Fail-closed classification naming the caller: any primop
-- outside the 128-bit vector table refuses with the site name.
requireCmmVectorPrimop :: String -> PrimOp.PrimOp
  -> Either String CmmVectorPrimop
requireCmmVectorPrimop site op = case classifyCmmVectorPrimop op of
  Just primop -> Right primop
  Nothing -> Left ("CmmLlvmToBitcode: " ++ site
    ++ ": primop outside the 128-bit vector table")

-- | Validate a GHC vector type as a 128-bit SIMD lane, returning
-- the lane count and lowered element type. Non-vector types,
-- non-128 totals and non-scalar elements refuse.
requireSimd128VectorType :: G.LlvmType -> Either String (Word64, LlvmType)
requireSimd128VectorType (G.LMVector n t)
  | n >= 1 && toInteger n * toInteger bits == 128 =
      Right (fromIntegral n, lowerType t)
  | otherwise = Left ("CmmLlvmToBitcode: vector type is not 128-bit: <"
      ++ show n ++ " x " ++ ppTy t ++ ">")
  where
    bits = case t of
      G.LMInt w -> w
      G.LMFloat -> 32
      G.LMDouble -> 64
      _ -> 0
requireSimd128VectorType t =
  Left ("CmmLlvmToBitcode: not a vector type: " ++ ppTy t)

-- | A resolved LLVM target triple stays pinned only when it is
-- structurally a triple: at least three non-empty, whitespace-free
-- dash-separated fields (arch-vendor-os, optionally with a fourth
-- environment field). Anything else (empty, truncated, padded) is
-- refused instead of reaching the writer / clang override.
requireWellFormedTriple :: String -> Either String ()
requireWellFormedTriple t
  | length parts >= 3 && all okPart parts = Right ()
  | otherwise = Left ("malformed LLVM target triple: " ++ show t)
  where
    parts = splitDash t
    okPart p = not (null p) && all (\c -> c /= ' ' && c /= '\t') p
    splitDash = go
      where
        go [] = [""]
        go ('-' : cs) = "" : go cs
        go (c : cs) = case go cs of
          (h : rest) -> (c : h) : rest
          [] -> [[c]]

lowerParamAttr :: G.LlvmParamAttr -> LlvmAttr
lowerParamAttr a = case a of
  G.NoAlias -> ANoAlias
  G.NoCapture -> ACapturesNone
  G.ZeroExt -> AZeroExt
  G.SignExt -> ASignExt
  _ -> die "unsupported parameter attribute on function type"

lowerFuncAttr :: G.LlvmFuncAttr -> LlvmAttr
lowerFuncAttr a = case a of
  G.NoUnwind -> ANounwind
  G.NoReturn -> ANoreturn
  G.ReadNone -> AReadNone
  G.ReadOnly -> AReadOnly
  G.AlwaysInline -> AAlwaysInline
  G.NoInline -> ANoInline
  _ -> die "unsupported function attribute on call"

-- ---------------------------------------------------------------------------
-- * Procedures
-- ---------------------------------------------------------------------------

-- | Resolution context for one function: argument positions, block
-- names and the 'ValTmp' index of every result-producing assignment.
data Ctx = Ctx
  { ctxProc :: !String
  , ctxArgs :: !(Map String Int)
  , ctxBlocks :: !(Map Word64 String)
  , ctxLocals :: !(Map Word64 Int)
  , ctxNamedLocals :: !(Map String Int)
  , ctxGarbage :: !Bool
  }

-- | Failure message with procedure context.
ctxDie :: Ctx -> String -> a
ctxDie ctx msg = die (ctxProc ctx ++ ": " ++ msg)

-- | 'Unique' map key ('Unique' itself has no 'Ord' instance).
ukey :: Unique -> Word64
ukey = getKey

-- | Lower one procedure shell to a definition plus its plain-name
-- alias (@name$def@ defined, @name@ aliasing it, mirroring GHC).
lowerProc :: Bool -> ProcShell -> (LlvmFunc, LlvmAlias)
lowerProc garbage shell = (func, alias)
  where
    defName = psName shell ++ "$def"
    -- One naming pass (Note [B3 single naming pass]): block names are
    -- needed both for the label map and for the bodies, so they are
    -- computed once and shared instead of traversed twice.
    named = [ (getUnique bid, "bb" ++ show (getKey (getUnique bid)), ss)
            | C.BasicBlock bid ss <- psBlocks shell ]
    bodies = [ (nm, ss) | (_, nm, ss) <- named ]
    ctx0 = Ctx
      { ctxProc = psName shell
      , ctxArgs = Map.fromList (zip (psArgNames shell) [0..])
      , ctxBlocks = Map.fromList
          [ (ukey u, nm) | (u, nm, _) <- named ]
      , ctxLocals = Map.empty
      , ctxNamedLocals = Map.empty
      , ctxGarbage = garbage
      }
    -- Phase A: number every result-producing assignment, in emission
    -- order across all blocks. The count must match the writer's
    -- notion of result-producing instructions exactly. Both
    -- unique-based ('LMLocalVar', from 'mkLocalVar') and named
    -- ('LMNLocalVar', the @*_Var@ register spill slots from
    -- 'lmGlobalRegVar', which are 'alloca'-defined like any local)
    -- assignments share one numbering.
    --
    -- Note [B6 strict numbering]: the accumulator triple is forced at
    -- every statement, so a long procedure cannot stack suspended
    -- '(n + 1)' and 'Map.insert' thunks: numbering stays flat in
    -- memory as well as linear in time.
    (locals, namedLocals) = numbering bodies
    numbering bs = (\(_, mu, mn) -> (mu, mn)) (goBlocks (0, Map.empty, Map.empty) bs)
    -- Total: explicit strict recursion over blocks (replaces the former
    -- fold site with identical left-to-right strict traversal order).
    goBlocks !acc [] = acc
    goBlocks acc (b : rest) =
      let acc' = goBlock acc b in acc' `seq` goBlocks acc' rest
    goBlock acc (_, ss) = goStmts acc ss
    -- Total: explicit strict recursion over statements (replaces the former
    -- fold site with identical left-to-right strict traversal order).
    goStmts !acc [] = acc
    goStmts acc (s : rest) =
      let acc' = goStmt acc s in acc' `seq` goStmts acc' rest
    goStmt (!n, !mu, !mn) s = case defOf s of
      Just (Left u) -> (n + 1, Map.insert (ukey u) n mu, mn)
      Just (Right nm) -> (n + 1, mu, Map.insert nm n mn)
      Nothing -> (n, mu, mn)
    ctx = ctx0 { ctxLocals = locals, ctxNamedLocals = namedLocals }
    body = [ LlvmBlock nm (fixEmpty (concatMap (lowerStmt ctx) ss))
           | (nm, ss) <- bodies ]
    -- A block with no statements would end without a terminator;
    -- GHC only produces these from 'CmmUnwind', so terminate with
    -- 'IUnreachable'.
    fixEmpty [] = [IUnreachable]
    fixEmpty is = is
    func = LlvmFunc
      { funName = defName
      , funLinkage = lowerLinkage (G.funcLinkage (psDecl shell))
      , funVisibility = VDefault
      , funCallConv = lowerCallConv (G.funcCc (psDecl shell))
      , funRetType = inferRet body
      , funParams = [ (lowerType t, map lowerParamAttr as)
                    | (t, as) <- G.decParams (psDecl shell) ]
      , funRetAttrs = []
      , funAttrs = map lowerFuncAttr llvmStdFunAttrs
      , funSection = psSection shell
      , funAlign = psAlign shell
      , funUnnamedAddr = UANone
      , funPrefixData = fmap (\(t, s) ->
          (lowerType t, lowerStatic garbage s)) (psPrefix shell)
      , funBody = Just body
      }
    alias = LlvmAlias
      { aliasName = psName shell
      , aliasLinkage = lowerLinkage (psLink shell)
      , aliasVisibility = VDefault
      -- GHC aliases always carry the pointed-to value type, which is
      -- @i8@ for both the @$def@ and the plain alias (see the
      -- @alias i8, bitcast ...@ form in GHC's own @.ll@ output).
      , aliasType = TyInt 8
      , aliasTarget = defName
      , aliasUnnamedAddr = UANone
      }
-- | Return type from the body: the first explicit return's type, else
-- @void@ (GHC STG procedures return via registers, hence @void@).
inferRet :: [LlvmBlock] -> LlvmType
inferRet blks = case [ t | b <- blks, IRet (Just (t, _)) <- blockInsts b ] of
  (t : _) -> t
  [] -> TyVoid

-- | The assigned variable of a statement, if it produces a value that
-- the writer will number as a result. Must mirror 'lowerStmt'.
-- 'Left' is a unique-based local, 'Right' a named (@*_Var@ spill
-- slot) local.
defOf :: G.LlvmStatement -> Maybe (Either Unique String)
defOf (G.Assignment (G.LMLocalVar u _) e)
  | producesValue e = Just (Left u)
defOf (G.Assignment (G.LMNLocalVar n _) e)
  | producesValue e = Just (Right (unpackFS n))
defOf (G.Expr e)
  | producesValue e = die "value-producing bare expression"
defOf _ = Nothing

-- | Whether an expression lowers to a result-producing instruction.
producesValue :: G.LlvmExpression -> Bool
producesValue e = case e of
  G.Call _ fptr _ _ -> not (isVoidCall fptr)
  G.MExpr _ e' -> producesValue e'
  G.Malloc _ _ -> die "malloc is not produced by GHC's CodeGen"
  G.Asm _ _ _ _ _ _ -> die "inline asm is not produced by GHC's CodeGen"
  G.CallM _ _ _ _ -> die "metadata calls are not produced by GHC's CodeGen"
  _ -> True

-- | The callee's function declaration. Mirrors GHC's @ppCall@: a
-- direct callee is a global carrying the declaration itself
-- (@LMGlobalVar _ (LMFunction d)@, globals are implicitly pointers),
-- while an indirect callee is a local pointer to one
-- (@LMLocalVar _ (LMPointer (LMFunction d))@).
calleeDecl :: G.LlvmVar -> G.LlvmFunctionDecl
calleeDecl fptr = case fptr of
  G.LMLocalVar _ (G.LMPointer (G.LMFunction d)) -> d
  G.LMGlobalVar _ (G.LMFunction d) _ _ _ _ -> d
  _ -> die "call with non LMFunction callee (global function or local function pointer required)"

-- | Whether the callee returns @void@.
isVoidCall :: G.LlvmVar -> Bool
isVoidCall fptr = G.decReturnType (calleeDecl fptr) == G.LMVoid

-- ---------------------------------------------------------------------------
-- * Statements and expressions
-- ---------------------------------------------------------------------------

-- | Lower one statement to zero or one instructions. Comments and
-- labels vanish; everything else maps one-to-one (mirrors 'defOf').
lowerStmt :: Ctx -> G.LlvmStatement -> [LlvmInst]
lowerStmt ctx s = case s of
  G.Assignment dst e -> [lowerExpr ctx dst e]
  G.Expr e -> [lowerExprVoid ctx e]
  G.Fence sst ord -> [IFence (lowerOrdering ord) (scopeOf sst)]
  G.Branch v -> [IBr (labelOf ctx v)]
  G.BranchIf c t f -> [ICondBr (resolveVal ctx c) (labelOf ctx t) (labelOf ctx f)]
  G.Comment _ -> []
  G.MkLabel _ -> []
  G.Store v p al _ -> [IStore (resolveVal ctx v) (resolveVal ctx p) al False]
  -- See Note [Float Case Dispatch] in 'MstgToLlvmBitcode': LLVM
  -- @switch@ accepts only integer scrutinees, and a single-instruction
  -- statement lowering cannot splice the multi-block @fcmp@ chain the
  -- MSTG lane emits. GHC's code generator never produces a float
  -- 'Switch', so one refuses loudly instead of emitting IR that
  -- @llvm-as@ rejects.
  G.Switch v def tabs
    | isFloatSwitchScrutinee (G.getVarType v) ->
        die "float switch needs fcmp dispatch (unsupported Cmm Switch)"
    | otherwise -> [ISwitch (lowerType (G.getVarType v))
      (resolveVal ctx v) (labelOf ctx def)
      [ (lowerSwitchVal tv, labelOf ctx tl) | (tv, tl) <- tabs ]]
  G.Return Nothing -> [IRet Nothing]
  G.Return (Just v) -> [IRet (Just (lowerType (G.getVarType v), resolveVal ctx v))]
  G.Unreachable -> [IUnreachable]
  G.Nop -> []

-- | Float-typed switch scrutinees have no valid 'ISwitch' lowering
-- (See Note [Float Case Dispatch] in 'MstgToLlvmBitcode'). The
-- match is total (no wildcard), so a future lane fails loudly at
-- compile time instead of silently emitting invalid IR.
isFloatSwitchScrutinee :: G.LlvmType -> Bool
isFloatSwitchScrutinee G.LMFloat = True
isFloatSwitchScrutinee G.LMDouble = True
isFloatSwitchScrutinee (G.LMInt _) = False
isFloatSwitchScrutinee G.LMFloat80 = False
isFloatSwitchScrutinee G.LMFloat128 = False
isFloatSwitchScrutinee (G.LMPointer _) = False
isFloatSwitchScrutinee (G.LMArray _ _) = False
isFloatSwitchScrutinee (G.LMVector _ _) = False
isFloatSwitchScrutinee G.LMLabel = False
isFloatSwitchScrutinee G.LMVoid = False
isFloatSwitchScrutinee (G.LMStruct _) = False
isFloatSwitchScrutinee (G.LMStructU _) = False
isFloatSwitchScrutinee (G.LMAlias _) = False
isFloatSwitchScrutinee G.LMMetadata = False
isFloatSwitchScrutinee (G.LMFunction _) = False

-- | Switch scrutinee arms are integer literals.
lowerSwitchVal :: G.LlvmVar -> LlvmConst
lowerSwitchVal (G.LMLitVar l) = case lowerLit False l of
  c@(ConstInt _ _) -> c
  _ -> die "non-integer switch arm"
lowerSwitchVal _ = die "non-literal switch arm"

scopeOf :: Bool -> SyncScope
scopeOf True = SyncSingleThread
scopeOf False = SyncSystem

-- | Lower a bare expression: must be a @void@ call (GHC never puts
-- value-producing expressions in statement position).
lowerExprVoid :: Ctx -> G.LlvmExpression -> LlvmInst
lowerExprVoid ctx e@(G.Call _ fptr _ _)
  | isVoidCall fptr = lowerCall ctx fptr e
  | otherwise = die "value-producing call in statement position"
lowerExprVoid _ e = case e of
  G.MExpr _ e' -> lowerExprVoidHelper e'
  _ -> die "value-producing bare expression"
  where
    lowerExprVoidHelper _ = die "value-producing bare expression"

-- | Lower an assigned expression to its instruction.
lowerExpr :: Ctx -> G.LlvmVar -> G.LlvmExpression -> LlvmInst
lowerExpr ctx dst e = case e of
  G.LlvmOp op l r -> IBinop (lowerMachOp op) []
    (lowerType (G.getVarType l)) (resolveVal ctx l) (resolveVal ctx r)
  G.Compare op l r -> case op of
    G.LM_CMP_Feq -> f FCmpOeq
    G.LM_CMP_Fne -> f FCmpUne
    G.LM_CMP_Fgt -> f FCmpOgt
    G.LM_CMP_Fge -> f FCmpOge
    G.LM_CMP_Flt -> f FCmpOlt
    G.LM_CMP_Fle -> f FCmpOle
    _ -> ICmp (lowerICmpOp op) (lowerType (G.getVarType l))
      (resolveVal ctx l) (resolveVal ctx r)
    where f p = FCmp p (lowerType (G.getVarType l))
                    (resolveVal ctx l) (resolveVal ctx r)
  G.Extract v i -> IExtractElement (resolveVal ctx v) (resolveVal ctx i)
  G.ExtractV v k -> IExtractValue (resolveVal ctx v) [k]
  G.Insert v x i -> IInsertElement (resolveVal ctx v)
    (resolveVal ctx x) (resolveVal ctx i)
#if __GLASGOW_HASKELL__ >= 910
  -- See Note [W214 GHC 9.8/9.14 Compat]: 9.8's 'LlvmExpression' has
  -- no shufflevector constructor (GHC only started generating it on
  -- the 9.10+ path), so this equation exists there only.
  G.Shuffle v1 v2 is -> IShuffleVector (resolveVal ctx v1)
    (resolveVal ctx v2)
    (ValConst (ConstVector [ ConstInt (TyInt 32) (fromIntegral i) | i <- is ]))
#endif
  G.Malloc _ _ -> die "malloc is not produced by GHC's CodeGen"
  G.Asm _ _ _ _ _ _ -> die "inline asm is not produced by GHC's CodeGen"
  G.CallM _ _ _ _ -> die "metadata calls are not produced by GHC's CodeGen"
  G.Alloca ty n
    | (fromIntegral n :: Integer) < 0 ->
        die ("negative alloca count: " ++ show n)
    | (fromIntegral n :: Integer) > maxAllocaCount ->
        die ("alloca count out of nursery bounds: " ++ show n)
    | otherwise -> IAlloca (lowerType ty)
        (ValConst (ConstInt (TyInt 32) (fromIntegral n))) Nothing
  G.Load v al -> ILoad (lowerType (G.getVarType dst))
    (resolveVal ctx v) al False
  G.ALoad ord sst v -> ILoadAtomic (lowerType (G.getVarType dst))
    (resolveVal ctx v) (atomicAlignOfVar dst) (lowerOrdering ord) (scopeOf sst)
  G.GetElemPtr inb base is -> IGetElementPtr inb srcty
    (resolveVal ctx base) (map (resolveVal ctx) is)
    where srcty = case G.getVarType base of
            G.LMPointer t -> lowerType t
            _ -> die "getelementptr through non-pointer"
  G.Cast op v to ->
    let cop = lowerCastOp op
        sty = lowerType (G.getVarType v)
        dty = lowerType to
    -- W284: fail closed on cast shapes the LLVM verifier rejects
    -- (wrong widening\/narrowing direction, float-kind mismatch,
    -- bitcast width mismatch); GHC's own CodeGen never emits them.
    in case requireCastShape cop sty dty of
         Left castErr -> die castErr
         Right () -> ICast cop (resolveVal ctx v) dty
  -- See Note [W277 Cmm Atomic Primops seq_cst]: the Cmm atomic
  -- lane is the Haskell primop lane, so both edges are seq_cst.
  G.AtomicRMW op addr val _ord -> IAtomicRMW (lowerRMWOp op)
    (resolveVal ctx addr) (resolveVal ctx val)
    AOSeqCst SyncSystem False (Just (atomicAlignOfVar val))
  G.CmpXChg addr old new _sOrd _fOrd -> ICmpXchg False
    (resolveVal ctx addr) (resolveVal ctx old) (resolveVal ctx new)
    AOSeqCst AOSeqCst SyncSystem (Just (atomicAlignOfVar new))
  call@(G.Call _ fptr _ _) -> lowerCall ctx fptr call
  G.Phi ty preds -> IPhi (lowerType ty)
    [ (resolveVal ctx v, labelOf ctx l) | (v, l) <- preds ]
  G.MExpr _ e' -> lowerExpr ctx dst e'

-- | Lower a call expression (callee supplies the function type and
-- calling convention, like 'ppCall').
lowerCall :: Ctx -> G.LlvmVar -> G.LlvmExpression -> LlvmInst
lowerCall ctx fptr (G.Call ty _ args attrs) =
  let d = calleeDecl fptr
  in ICall (tailOf ty)
    (lowerCallConv (G.funcCc d))
    (TyFun (lowerType (G.decReturnType d))
      [ lowerType t | (t, _) <- G.decParams d ]
      (G.decVarargs d == G.VarArgs))
    (resolveVal ctx fptr)
    (map (resolveVal ctx) args)
    (map lowerFuncAttr attrs)
lowerCall _ _ _ = die "lowerCall on non-call"

tailOf :: G.LlvmCallType -> TailKind
tailOf G.StdCall = TailNone
tailOf G.TailCall = TailCall

lowerMachOp :: G.LlvmMachOp -> Binop
lowerMachOp op = case op of
  G.LM_MO_Add -> BAdd
  G.LM_MO_Sub -> BSub
  G.LM_MO_Mul -> BMul
  G.LM_MO_UDiv -> BUDiv
  G.LM_MO_SDiv -> BSDiv
  G.LM_MO_URem -> BURem
  G.LM_MO_SRem -> BSRem
  G.LM_MO_FAdd -> BFAdd
  G.LM_MO_FSub -> BFSub
  G.LM_MO_FMul -> BFMul
  G.LM_MO_FDiv -> BFDiv
  G.LM_MO_FRem -> BFRem
  G.LM_MO_Shl -> BShl
  G.LM_MO_LShr -> BLShr
  G.LM_MO_AShr -> BAShr
  G.LM_MO_And -> BAnd
  G.LM_MO_Or -> BOr
  G.LM_MO_Xor -> BXor

lowerICmpOp :: G.LlvmCmpOp -> ICmpPred
lowerICmpOp op = case op of
  G.LM_CMP_Eq -> ICmpEq
  G.LM_CMP_Ne -> ICmpNe
  G.LM_CMP_Ugt -> ICmpUgt
  G.LM_CMP_Uge -> ICmpUge
  G.LM_CMP_Ult -> ICmpUlt
  G.LM_CMP_Ule -> ICmpUle
  G.LM_CMP_Sgt -> ICmpSgt
  G.LM_CMP_Sge -> ICmpSge
  G.LM_CMP_Slt -> ICmpSlt
  G.LM_CMP_Sle -> ICmpSle
  _ -> die "float comparison in integer-compare position"

-- | Fail closed on cast shapes @opt -passes=verify@ rejects (W284):
-- integer casts must narrow (@trunc@) or widen (@zext@\/@sext@)
-- strictly, float casts must pair the right kinds, pointer\/integer
-- casts must cross between pointer and integer kinds, and
-- @bitcast@ must preserve the scalar bit width (identity bitcasts
-- are legal LLVM and stay accepted here; the linter flags them as
-- spurious). Aggregate\/vector operands defer to the verifier.
requireCastShape :: CastOp -> LlvmType -> LlvmType -> Either String ()
requireCastShape op st dt
  | isAgg st || isAgg dt = Right ()
  | otherwise = case op of
      CTrunc -> intDir "trunc destination must be narrower integer" narrow
      CZExt -> intDir "zext destination must be wider integer" wide
      CSExt -> intDir "sext destination must be wider integer" wide
      CFPTrunc -> fpPair "fptrunc expects double source and float destination" TyDouble TyFloat
      CFPExt -> fpPair "fpext expects float source and double destination" TyFloat TyDouble
      CFPToUI -> fpToInt "fptoui expects float source and integer destination"
      CFPToSI -> fpToInt "fptosi expects float source and integer destination"
      CUIToFP -> intToFp "uitofp expects integer source and float destination"
      CSIToFP -> intToFp "sitofp expects integer source and float destination"
      CPtrToInt
        | isPtrT st && intW dt /= Nothing -> Right ()
        | otherwise -> Left "ptrtoint expects pointer source and integer destination"
      CIntToPtr
        | intW st /= Nothing && isPtrT dt -> Right ()
        | otherwise -> Left "inttoptr expects integer source and pointer destination"
      CBitCast
        | st == dt -> Right ()
        | isPtrT st && isPtrT dt -> Right ()
        | scalarW st /= Nothing && scalarW st == scalarW dt -> Right ()
        | otherwise -> Left "bitcast width mismatch between source and destination"
  where
    narrow w w2 = w2 < w && w2 >= 1
    wide w w2 = w2 > w
    intDir d ok = case (intW st, intW dt) of
      (Just w, Just w2) | ok w w2 -> Right ()
      _ -> Left d
    fpPair d sTy dTy
      | st == sTy && dt == dTy = Right ()
      | otherwise = Left d
    fpToInt d
      | (st == TyFloat || st == TyDouble) && intW dt /= Nothing = Right ()
      | otherwise = Left d
    intToFp d
      | intW st /= Nothing && (dt == TyFloat || dt == TyDouble) = Right ()
      | otherwise = Left d
    intW (TyInt w) = Just w
    intW _ = Nothing
    scalarW (TyInt w) = Just w
    scalarW TyFloat = Just 32
    scalarW TyDouble = Just 64
    scalarW _ = Nothing
    isPtrT TyPtr = True
    isPtrT (TyPtrAddr _) = True
    isPtrT _ = False
    isAgg (TyStruct _ _) = True
    isAgg (TyArray _ _) = True
    isAgg (TyVector _ _) = True
    isAgg _ = False

lowerCastOp :: G.LlvmCastOp -> CastOp
lowerCastOp op = case op of
  G.LM_Trunc -> CTrunc
  G.LM_Zext -> CZExt
  G.LM_Sext -> CSExt
  G.LM_Fptrunc -> CFPTrunc
  G.LM_Fpext -> CFPExt
  G.LM_Fptoui -> CFPToUI
  G.LM_Fptosi -> CFPToSI
  G.LM_Uitofp -> CUIToFP
  G.LM_Sitofp -> CSIToFP
  G.LM_Ptrtoint -> CPtrToInt
  G.LM_Inttoptr -> CIntToPtr
  G.LM_Bitcast -> CBitCast

lowerRMWOp :: G.LlvmAtomicOp -> RMWOp
lowerRMWOp op = case op of
  G.LAO_Xchg -> RMWXchg
  G.LAO_Add -> RMWAdd
  G.LAO_Sub -> RMWSub
  G.LAO_And -> RMWAnd
  G.LAO_Nand -> RMWNand
  G.LAO_Or -> RMWOr
  G.LAO_Xor -> RMWXor
  G.LAO_Max -> RMWMax
  G.LAO_Min -> RMWMin
  G.LAO_Umax -> RMWUMax
  G.LAO_Umin -> RMWUMin

-- | Unordered has no counterpart in the writer; promote to monotonic.
-- Strengthening an ordering is always conservative-correct.
lowerOrdering :: G.LlvmSyncOrdering -> AtomicOrdering
lowerOrdering o = case o of
  G.SyncUnord -> AOMonotonic
  G.SyncMonotonic -> AOMonotonic
  G.SyncAcquire -> AOAcquire
  G.SyncRelease -> AORelease
  G.SyncAcqRel -> AOAcqRel
  G.SyncSeqCst -> AOSeqCst

-- ---------------------------------------------------------------------------
-- * Values, literals and static constants
-- ---------------------------------------------------------------------------

-- | Resolve an operand variable to a positional value reference.
-- Label-typed locals never reach here (see 'labelOf').
resolveVal :: Ctx -> G.LlvmVar -> LlvmValue
resolveVal ctx v = case v of
  G.LMGlobalVar n _ _ _ _ _ -> ValGlobal (unpackFS n)
  G.LMLocalVar u _
    | G.getVarType v == G.LMLabel -> ctxDie ctx "label in value position"
    | otherwise -> case Map.lookup (ukey u) (ctxLocals ctx) of
        Just k -> ValTmp k
        Nothing -> ctxDie ctx "use of unbound local"
  G.LMNLocalVar n _ ->
    -- Assigned named locals (the @*_Var@ spill slots) shadow
    -- parameters; unassigned names are function parameters.
    case Map.lookup (unpackFS n) (ctxNamedLocals ctx) of
      Just k -> ValTmp k
      Nothing -> case Map.lookup (unpackFS n) (ctxArgs ctx) of
        Just k -> ValArg k
        Nothing -> ctxDie ctx ("use of unknown argument: " ++ unpackFS n)
  G.LMLitVar l ->
    -- Null-like literals (@undef@, @null@, ...) carry their type in
    -- GHC's representation but the writer pairs them with a site
    -- type; where the site has none, keep the explicit ascription.
    let c = lowerLit (ctxGarbage ctx) l
    in case isNullLike c of
         True -> ValConstTy (lowerType (G.getVarType v)) c
         False -> ValConst c

-- | Labels are 'LMLocalVar's of label type; resolve via the block map.
labelOf :: Ctx -> G.LlvmVar -> String
labelOf ctx (G.LMLocalVar u _) = case Map.lookup (ukey u) (ctxBlocks ctx) of
  Just b -> b
  Nothing -> die "branch to unknown block"
labelOf _ _ = die "branch to non-label variable"

-- | Whether a constant needs a site type (textual LLVM always
-- ascribes one: @i64 undef@, @ptr null@, ...).
isNullLike :: LlvmConst -> Bool
isNullLike c = case c of
  ConstNull -> True
  ConstUndef -> True
  ConstPoison -> True
  ConstZeroInit -> True
  _ -> False

-- | Lower a literal. Undef becomes the garbage bit pattern when the
-- module requests it (mirroring 'llvmCgFillUndefWithGarbage').
-- Fails closed exactly where 'lowerLitChecked' does.
lowerLit :: Bool -> G.LlvmLit -> LlvmConst
lowerLit garbage l = case lowerLitChecked garbage l of
  Right c -> c
  Left e -> die e

-- | Lower a literal, refusing narrowing float conversions that change
-- the IEEE-754 class (a finite 'Double' overflowing to 'Float'
-- infinity) instead of silently changing a finite literal into an
-- infinite one. NaN and infinities round-trip exactly and stay
-- accepted; in-range values round to nearest per IEEE-754 and stay
-- accepted (see Note [W194-08 Fail-Closed Cmm Boundaries]).
lowerLitChecked :: Bool -> G.LlvmLit -> Either String LlvmConst
lowerLitChecked garbage l = case l of
  G.LMIntLit i ty -> Right (ConstInt (lowerType ty) i)
  G.LMFloatLit d G.LMFloat ->
    let f = realToFrac d :: Float
    in if classChanged d f
         then Left ("float literal out of Float range: " ++ show d)
         else Right (ConstFloat f)
  G.LMFloatLit d G.LMDouble -> Right (ConstDouble d)
  G.LMFloatLit _ ty -> Left ("float literal of type " ++ ppTy ty)
  G.LMNullLit _ -> Right ConstNull
  G.LMVectorLit ls ->
    fmap ConstVector (mapM (lowerLitChecked garbage) ls)
  G.LMUndefLit ty
    | garbage -> Right (garbageConst ty)
    | otherwise -> Right ConstUndef
  where
    -- Only a finite-to-infinite change is refused: NaN and infinities
    -- are preserved exactly by 'realToFrac', and finite in-range
    -- values stay finite.
    classChanged :: Double -> Float -> Bool
    classChanged d f = not (isNaN d || isInfinite d) && isInfinite f

-- | The garbage bit pattern GHC uses for undef ('garbageLit').
garbageConst :: G.LlvmType -> LlvmConst
garbageConst ty = case ty of
  G.LMInt w -> ConstInt (TyInt w) ((0xbbbbbbbbbbbbbbb0 :: Integer) `mod` (2 ^ w))
  G.LMFloat -> ConstFloat 12345678.9
  G.LMDouble -> ConstDouble 12345678.9
  G.LMPointer _ -> ConstNull
  _ -> die "garbage for non-scalar type"

-- | Lower a static constant.
lowerStatic :: Bool -> G.LlvmStatic -> LlvmConst
lowerStatic garbage s = case s of
  G.LMComment _ -> die "stray comment static"
  G.LMStaticLit l -> lowerLit garbage l
  -- Uninitialized data prints as @undef@ in GHC's backend.
  G.LMUninitType _ -> ConstUndef
  G.LMStaticStr str ty ->
    -- One byte pass (Note [B3 single naming pass]): the packed bytes
    -- are the single source of truth; the word list for the
    -- non-cstring case is read back off them, so the two spellings
    -- cannot drift.
    let bs = BS.pack (map (fromIntegral . fromEnum) (unpackFS str))
        ws = map fromIntegral (BS.unpack bs) :: [Integer]
    in case lowerType ty of
      t@(TyArray n (TyInt 8))
        | fromIntegral (BS.length bs) + 1 == n -> ConstCString bs
        | otherwise -> ConstDataArray t (ws ++ [0])
      t -> ConstDataArray t (ws ++ [0])
  G.LMStaticArray ss _ -> ConstArray
    (map (lowerStatic garbage) (filterComments ss))
  G.LMStaticStruc ss _ -> ConstStruct
    (map (lowerStatic garbage) (filterComments ss))
  G.LMStaticStrucU ss _ -> ConstStruct
    (map (lowerStatic garbage) (filterComments ss))
  G.LMStaticPointer v -> case v of
    G.LMLitVar (G.LMNullLit _) -> ConstNull
    G.LMGlobalVar n _ _ _ _ _ -> ConstGlobalAddr (unpackFS n)
    _ -> die "static pointer to non-global"
  G.LMTrunc x ty -> case lowerStatic garbage x of
    -- Integer literals fold eagerly (canonical non-negative form).
    ConstInt _ i -> ConstInt (lowerType ty) (maskTo ty i)
    -- Relocatable expressions (e.g. @label1 - label2@ from
    -- @CmmLabelDiffOff@) stay symbolic: @trunc@ is a bitcode
    -- @CST_CODE_CE_CAST@ record.
    c -> ConstTrunc (lowerType ty) c
  G.LMBitc x ty -> ConstBitCast (lowerType ty) (lowerStatic garbage x)
  G.LMPtoI x ty -> ConstPtrToInt (lowerType ty) (lowerStatic garbage x)
  G.LMAdd x y -> ConstAdd (lowerStatic garbage x) (lowerStatic garbage y)
  G.LMSub x y -> ConstSub (lowerStatic garbage x) (lowerStatic garbage y)

-- | Mask an integer to the target width (non-negative canonical form;
-- the writer sign-rotates on emission). Absurd widths are refused
-- instead of feeding a @2 ^ w@ denominator that would exhaust memory
-- (see Note [W194-08 Fail-Closed Cmm Boundaries]).
maskTo :: G.LlvmType -> Integer -> Integer
maskTo ty i = case ty of
  G.LMInt w
    | w < 1 -> die ("truncate to non-positive width: " ++ show w)
    | w > maxLowerWidth -> die ("truncate to absurd width: " ++ show w)
    | otherwise -> i `mod` (2 ^ w)
  _ -> die "truncate to non-integer type"



