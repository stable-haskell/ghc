-- SPDX-License-Identifier: Apache-2.0
-- | @ClrTelemetryProfiler@: static CIL bytecode and dynamic
-- @CilSimOracle@ differential profiler for the 'ClrBenchCorpus' kernels.
--
-- For one kernel and one pass level (@-O0@ or 6-pass 'MstgOpt'), the
-- profiler runs the full lowering chain
--
-- @
-- MstgModule -> MstgOpt -> MstgToCilDll -> .dll bytes
-- @
--
-- and records:
--
-- * static PE32+\/CIL inspection of the emitted @.dll@: exact @.text@
--   CIL byte size (summed @mbiCodeSize@ over verified method bodies),
--   @tail.@ (@0xFE 0x14@) prefix count, @volatile.@ (@0xFE 0x13@)
--   prefix count (both via decoded 'DecodedInstr' names, which the
--   'PeCliVerifier' decoder names @"tail."@\/@"volatile."@), entry-point
--   @maxstack@, method counts, and @ValueTuple2@\/@ConTmcR2@
--   name occurrences in the DLL image (UTF-8 type-name hits: the
--   unboxed-pair carrier and the TMC destination-passing tail cell
--   emitted by the CIL lowerer);
-- * dynamic execution via 'CilSimOracle' ('evalMethod' on the resolved
--   entry method) checked against 'MstgEval' ('evalModuleCount', which
--   additionally reports thunk forces, a genuine dynamic count);
-- * 'MstgOpt' node differentials ('NodeCounts' over the optimized
--   modules: heap allocation sites, virtualized constructors, unboxed
--   returns, pure-recursive calls, TMC loops, charge accounting).
--
-- 'CilSimOracle' exposes no step\/allocation\/depth counters (its public
-- interface returns only the 'OracleValue'), so dynamic CIL counters are
-- represented by the two genuinely observable dynamic quantities --
-- 'MstgEval' thunk forces and 'CilSimOracle' value receipts -- alongside
-- exact static decoded-CIL sizes. Every report records
-- @"execution_mode": "cil-sim-oracle"@ ('INV-TEST-002'); the live
-- CoreCLR mode (@\"live-dotnet\"@) is selected only when a @dotnet@
-- runtime binary is supplied and probes runnable (see 'executionModeFor').
module ClrTelemetryProfiler
  ( PassLevel (..)
  , passLevelName
  , passLevelVariant
  , StaticMetrics (..)
  , bodyCensusB3
  , NodeCounts (..)
  , zeroNodes
  , addNodes
  , countNodes
  , heapAllocSites
  , KernelTelemetry (..)
  , optimizeKernel
  , compileKernel
  , staticMetrics
  , staticMetricsIn
  , countSub
  , countSubB10
  , countBothB10
  , evalKernelValue
  , resolveEntryMethod
  , resolveEntryMethodIn
  , resolveEntryB3
  , oracleKernelValue
  , oracleKernelValueIn
  , profileKernel
  , profileKernelOnce
  , executionModeFor
  , cilSimOracleMode
  , liveDotnetMode
  ) where

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Char (toLower)
import Data.List (isInfixOf)
import Data.Word (Word32)
import MstgAst
import MstgEval (EvalError (..), evalModuleCount)
import qualified MstgEval
import MstgLint (LintError (..))
import MstgOpt (defaultPipeline, defaultOptEnv, runMstgPipeline)
import MstgToCilDll (evalBridgeMethod, mstgToDll, verifyBridgeDllSummary)
import CilSimOracle (OracleValue (..))
import PeCliVerifier
  ( DllSummary (..)
  , DecodedInstr (..)
  , MethodBodyInfo (..)
  , listMethods
  )

-- ---------------------------------------------------------------------------
-- Pass levels and execution modes
-- ---------------------------------------------------------------------------

-- | Optimizer pass level under comparison.
data PassLevel = Opt0 | Opt6
  deriving (Eq, Show)

-- | Short pass-level name for reports.
passLevelName :: PassLevel -> String
passLevelName Opt0 = "0-pass (-O0)"
passLevelName Opt6 = "6-pass (MstgOpt)"

-- | Dashboard variant token.
passLevelVariant :: PassLevel -> String
passLevelVariant Opt0 = "opt0"
passLevelVariant Opt6 = "opt6"

-- | Provenance label for oracle-based (deterministic, simulated) runs.
cilSimOracleMode :: String
cilSimOracleMode = "cil-sim-oracle"

-- | Provenance label selected when a @dotnet@ runtime binary probes live.
liveDotnetMode :: String
liveDotnetMode = "live-dotnet"

-- | Execution mode for a run: 'liveDotnetMode' iff a @dotnet@ binary path
-- was supplied (the caller must have probed it runnable first),
-- otherwise 'cilSimOracleMode'.
executionModeFor :: Maybe FilePath -> String
executionModeFor Nothing = cilSimOracleMode
executionModeFor (Just _) = liveDotnetMode

-- ---------------------------------------------------------------------------
-- Static CIL metrics
-- ---------------------------------------------------------------------------

-- | Static inspection of one verified @.dll@.
data StaticMetrics = StaticMetrics
  { smCilBytes :: Int
  , smInstrs :: Int
  , smTail :: Int
  , smVolatile :: Int
  , smValuetupleHits :: Int
  , smTmcHits :: Int
  , smMethods :: Int
  , smMaxStack :: Int
  } deriving (Eq, Show)

-- | Count non-overlapping occurrences of a UTF-8 needle in DLL bytes.
-- (see Note [Tier10 B3 Single-Pass Telemetry]).
countSub :: ByteString -> ByteString -> Int
countSub = countSubB10

-- | Single-pass non-overlapping needle census: one left-to-right
-- walk with prefix tests, replacing the legacy @breakSubstring@
-- build that rescanned the image per split pair and retained the
-- before\/after slices
-- (see Note [Tier10 B3 Single-Pass Telemetry]).
countSubB10 :: ByteString -> ByteString -> Int
countSubB10 needle hay
  | BS.null needle = 0
  | otherwise = go hay 0
  where
    nlen :: Int
    nlen = BS.length needle
    go :: ByteString -> Int -> Int
    go rest acc
      | BS.null rest = acc
      | needle `BS.isPrefixOf` rest = go (BS.drop nlen rest) (acc + 1)
      | otherwise = go (BS.drop 1 rest) acc

-- | Fused dual-needle census: both telemetry needles counted in one
-- image walk instead of two full @countSub@ scans
-- (see Note [Tier10 B3 Single-Pass Telemetry]).
countBothB10 :: ByteString -> ByteString -> ByteString -> (Int, Int)
countBothB10 n1 n2 hay = go hay 0 0
  where
    l1 :: Int
    l1 = BS.length n1
    l2 :: Int
    l2 = BS.length n2
    go :: ByteString -> Int -> Int -> (Int, Int)
    go rest a b
      | BS.null rest = (a, b)
      | not (BS.null n1) && n1 `BS.isPrefixOf` rest =
          go (BS.drop l1 rest) (a + 1) b
      | not (BS.null n2) && n2 `BS.isPrefixOf` rest =
          go (BS.drop l2 rest) a (b + 1)
      | otherwise = go (BS.drop 1 rest) a b

-- | Static metrics for verified @.dll@ bytes. Thin wrapper over
-- 'staticMetricsIn' (See Note [B3 Single-Verify Telemetry]).
staticMetrics :: ByteString -> Either String StaticMetrics
staticMetrics dll = do
  summary <- verifyBridgeDllSummary dll
  Right (staticMetricsIn summary dll)

-- | Static metrics from an already-verified 'DllSummary' plus the raw
-- image bytes (for the UTF-8 type-name scans). Total: shares one
-- verification across the whole B3 profile.
staticMetricsIn :: DllSummary -> ByteString -> StaticMetrics
staticMetricsIn summary dll =
  StaticMetrics
    { smCilBytes = cilBytes
    , smInstrs = nInstrs
    , smTail = nTail
    , smVolatile = nVol
    , smValuetupleHits = fst needleHits
    , smTmcHits = snd needleHits
    , smMethods = length (listMethods summary)
    , smMaxStack = maxStack
    }
  where
    -- | Both UTF-8 type-name scans fused into one image walk.
    needleHits :: (Int, Int)
    needleHits = countBothB10 (mkAscii "ValueTuple2") (mkAscii "ConTmcR2") dll
    (cilBytes, nInstrs, nTail, nVol, maxStack) =
      bodyCensusB3 (dsMethodBodies summary)
    mkAscii = BS.pack . map (fromIntegral . fromEnum)

-- | Single-pass method-body census behind the exact legacy
-- @(sum, length, filter)@ tuple shape: one strict fold over bodies
-- with a fused inner instruction fold replaces the separate
-- @sum (map mbiCodeSize)@, @length@, and per-needle @length .
-- filter@ traversals, reporting @(cilBytes, instrs, tailCount,
-- volatileCount, maxStack)@ with @maxStack = 0@ on the empty body
-- list (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
bodyCensusB3 :: [MethodBodyInfo] -> (Int, Int, Int, Int, Int)
bodyCensusB3 bodies = (bytes, nin, ntail, nvol, if seen then mx else 0)
  where
    (bytes, nin, ntail, nvol, mx, seen) =
      foldBodies (0, 0, 0, 0, 0, False) bodies
    -- Total: explicit strict recursion over method bodies
    -- (no bare 'foldl'').
    foldBodies :: (Int, Int, Int, Int, Int, Bool) -> [MethodBodyInfo]
      -> (Int, Int, Int, Int, Int, Bool)
    foldBodies acc [] = acc
    foldBodies acc (body : rest) =
      let acc' = step acc body in acc' `seq` foldBodies acc' rest
    step :: (Int, Int, Int, Int, Int, Bool)
         -> MethodBodyInfo
         -> (Int, Int, Int, Int, Int, Bool)
    step (b, n, t, v, m, s) body =
      let (di, dt, dv) = instrCensus (mbiInstrs body)
          b' = b + mbiCodeSize body
          n' = n + di
          t' = t + dt
          v' = v + dv
          m' = mbiMaxStack body
          m'' = if s then max m m' else m'
      in b' `seq` n' `seq` t' `seq` v' `seq` m'' `seq` (b', n', t', v', m'', True)
    instrCensus :: [DecodedInstr] -> (Int, Int, Int)
    instrCensus = foldInstrs (0, 0, 0)
    -- Total: explicit strict recursion over decoded instructions
    -- (no bare 'foldl'').
    foldInstrs :: (Int, Int, Int) -> [DecodedInstr] -> (Int, Int, Int)
    foldInstrs acc [] = acc
    foldInstrs acc (i : rest) =
      let acc' = imstep acc i in acc' `seq` foldInstrs acc' rest
    imstep :: (Int, Int, Int) -> DecodedInstr -> (Int, Int, Int)
    imstep (n, t, v) i =
      let n' = n + 1
          t' = if diName i == "tail." then t + 1 else t
          v' = if diName i == "volatile." then v + 1 else v
      in n' `seq` t' `seq` v' `seq` (n', t', v')

-- ---------------------------------------------------------------------------
-- Optimizer node counts
-- ---------------------------------------------------------------------------

-- | Syntactic 'MstgOpt' node census over one module.
data NodeCounts = NodeCounts
  { ncCon :: Int
  , ncAllocCon :: Int
  , ncVirtualCon :: Int
  , ncUnboxedRet :: Int
  , ncPureRec :: Int
  , ncDirectCall :: Int
  , ncTmc :: Int
  , ncCharge :: Int
  , ncAllocSel :: Int
  } deriving (Eq, Show)

-- | Empty census.
zeroNodes :: NodeCounts
zeroNodes = NodeCounts 0 0 0 0 0 0 0 0 0

-- | Add two censuses.
addNodes :: NodeCounts -> NodeCounts -> NodeCounts
addNodes a b =
  NodeCounts
    { ncCon = ncCon a + ncCon b
    , ncAllocCon = ncAllocCon a + ncAllocCon b
    , ncVirtualCon = ncVirtualCon a + ncVirtualCon b
    , ncUnboxedRet = ncUnboxedRet a + ncUnboxedRet b
    , ncPureRec = ncPureRec a + ncPureRec b
    , ncDirectCall = ncDirectCall a + ncDirectCall b
    , ncTmc = ncTmc a + ncTmc b
    , ncCharge = ncCharge a + ncCharge b
    , ncAllocSel = ncAllocSel a + ncAllocSel b
    }

-- | Heap allocation sites: plain plus publication-tagged constructors.
heapAllocSites :: NodeCounts -> Int
heapAllocSites nc = ncCon nc + ncAllocCon nc

-- | Census over a whole module: strict left folds throughout, so
-- deeply-nested modules cannot pile up pending @addNodes@
-- applications (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
countNodes :: MstgModule -> NodeCounts
countNodes mm = foldCounts zeroNodes (map nodesItem (mstgItems mm))
  where
    -- Total: explicit strict recursion over census rows replacing the
    -- former 'Data.List.foldl'' sites (INV-QUAL-004).
    foldCounts :: NodeCounts -> [NodeCounts] -> NodeCounts
    foldCounts acc [] = acc
    foldCounts acc (n : rest) =
      let acc' = addNodes acc n in acc' `seq` foldCounts acc' rest
    nodesItem (MBindGroup _ binds) = foldCounts zeroNodes (map nodesBind binds)
    nodesItem (MStringItem _ _) = zeroNodes
    nodesBind (MstgBind _ rhs) = nodesRhs rhs
    nodesRhs (MClosure _ _ _ _ body _ _) = nodesExpr body
    nodesRhs (MThunk body) = nodesExpr body
    nodesRhs (MSingleEntry body) = nodesExpr body
    nodesRhs (MConRhs _ _ _ _) = zeroNodes {ncCon = 1}
    nodesRhs (MSelector _ _ _) = zeroNodes
    nodesExpr expr = case expr of
      MApp _ _ -> zeroNodes
      MVar _ -> zeroNodes
      MLit _ -> zeroNodes
      MCon _ _ -> zeroNodes {ncCon = 1}
      MOp _ _ _ _ -> zeroNodes
      MCase scrut _ _ alts ->
        foldCounts (nodesExpr scrut) [nodesExpr rhs | MstgAlt _ _ rhs <- alts]
      MLet _ binds body ->
        foldCounts (nodesExpr body) (map nodesBind binds)
      MLetNoEscape _ binds body ->
        foldCounts (nodesExpr body) (map nodesBind binds)
      MTick _ body -> nodesExpr body
      MDirectCall _ _ _ -> zeroNodes {ncDirectCall = 1}
      MPureRecCall _ _ _ _ -> zeroNodes {ncPureRec = 1}
      MUnboxedReturn _ _ -> zeroNodes {ncUnboxedRet = 1}
      MAllocCon _ _ _ -> zeroNodes {ncAllocCon = 1}
      MAllocSelector _ _ _ -> zeroNodes {ncAllocSel = 1}
      MSpeculativeEval _ fast fallback -> addNodes (nodesExpr fast) (nodesExpr fallback)
      MRegionVirtualCon _ _ -> zeroNodes {ncVirtualCon = 1}
      MTmcLoop _ _ nil _ _ _ -> addNodes (zeroNodes {ncTmc = 1}) (nodesExpr nil)
      MManagedSlice _ _ _ -> zeroNodes
      MSimdCountedLoop _ _ _ body -> nodesExpr body
      MMakeHaskellWeak _ _ _ -> zeroNodes
      MChargeBytes _ body -> addNodes (zeroNodes {ncCharge = 1}) (nodesExpr body)

-- ---------------------------------------------------------------------------
-- Compile / evaluate / execute one kernel at one pass level
-- ---------------------------------------------------------------------------

-- | Run the pass pipeline for a level under the @clr10@ profile with
-- lint boundaries. Any violation fails closed with the offending scope.
optimizeKernel :: MstgModule -> PassLevel -> Either String MstgModule
optimizeKernel mm level = case runMstgPipeline env passes mm of
  Left errs -> Left ("opt " ++ passLevelName level ++ " lint: " ++ unlines (map showLint (take 3 errs)))
  Right mm2 -> Right mm2
  where
    env = defaultOptEnv clr10Profile
    passes = case level of
      Opt0 -> []
      Opt6 -> defaultPipeline
    showLint err = "[" ++ lintScope err ++ "] " ++ lintMessage err

-- | Optimize then lower to verified PE32+\/CIL @.dll@ bytes.
compileKernel :: MstgModule -> PassLevel -> Either String (MstgModule, ByteString)
compileKernel mm level = do
  opt <- optimizeKernel mm level
  case mstgToDll opt of
    Left why -> Left ("dll " ++ passLevelName level ++ ": " ++ why)
    Right dll -> Right (opt, dll)

-- | Evaluate the entry to WHNF and report the thunk-force count.
evalKernelValue :: MstgModule -> MstgIdent -> Either String (Integer, Int)
evalKernelValue mm entry = case evalModuleCount mm entry [] of
  Left (EvalError why) -> Left ("MstgEval: " ++ why)
  Right (MstgEval.VInt n, forces) -> Right (n, forces)
  Right (val, _) -> Left ("MstgEval: entry did not return an integer: " ++ show val)

-- | Resolve the CIL entry method for a kernel: exact match first, then
-- the unique MethodDef whose name contains the entry base name
-- (case-insensitive). Fails closed on zero or ambiguous matches.
-- Thin wrapper over 'resolveEntryMethodIn' (See Note [B3 Single-Verify Telemetry]).
resolveEntryMethod :: ByteString -> String -> Either String String
resolveEntryMethod dll base = do
  summary <- verifyBridgeDllSummary dll
  resolveEntryMethodIn summary base

-- | Entry resolution from an already-verified 'DllSummary': byte- and
-- message-identical to 'resolveEntryMethod' without re-verifying.
resolveEntryMethodIn :: DllSummary -> String -> Either String String
resolveEntryMethodIn summary base =
  resolveEntryB3 (listMethods summary) base

-- | Single-pass entry resolution over a @(name, token)@ method list:
-- one 'foldr' pass with a single per-method lowering replaces the
-- legacy @filter@ plus two comprehension traversals (each of which
-- re-lowered every name), keeping exact-first priority and the
-- byte-identical missing\/ambiguous messages
-- (see Note [B3 CLR Runner Perf] in 'ClrLiveRunner').
resolveEntryB3 :: [(String, Word32)] -> String -> Either String String
resolveEntryB3 methods base = case exact of
  (n : _) -> Right n
  [] -> case cands of
    [] -> Left ("oracle: no method matching entry " ++ base ++ " in [" ++ unwords (map fst methods) ++ "]")
    [n] -> Right n
    ns -> Left ("oracle: ambiguous entry " ++ base ++ ": " ++ unwords ns)
  where
    lowerBase = map toLower base
    (exact, cands) = foldr step ([], []) methods
    step :: (String, Word32) -> ([String], [String]) -> ([String], [String])
    step (n, tok) (ex, ca)
      | (tok `div` 0x01000000) /= 0x06 = (ex, ca)
      | lowered == lowerBase = (n : ex, ca)
      | lowerBase `isInfixOf` lowered = (ex, n : ca)
      | otherwise = (ex, ca)
      where
        lowered = map toLower n

-- | Execute one kernel entry on the object-heap CIL oracle. Thin
-- wrapper over 'oracleKernelValueIn' (See Note [B3 Single-Verify Telemetry]).
oracleKernelValue :: ByteString -> String -> Either String Integer
oracleKernelValue dll base = do
  summary <- verifyBridgeDllSummary dll
  oracleKernelValueIn summary dll base

-- | Oracle execution from an already-verified 'DllSummary' plus the
-- raw image bytes (the interpreter re-verifies internally; that
-- verification is owned by 'CilSimOracle' and out of B3 scope).
-- Message-identical to 'oracleKernelValue'.
oracleKernelValueIn :: DllSummary -> ByteString -> String -> Either String Integer
oracleKernelValueIn summary dll base = do
  name <- resolveEntryMethodIn summary base
  case evalBridgeMethod dll name [] of
    Left why -> Left ("CilSimOracle " ++ base ++ " (" ++ name ++ "): " ++ why)
    Right (VInt n) -> Right n
    Right val -> Left ("CilSimOracle " ++ base ++ ": non-integer result: " ++ show val)

-- ---------------------------------------------------------------------------
-- Whole-kernel telemetry
-- ---------------------------------------------------------------------------

-- | Everything measured for one kernel at one pass level.
data KernelTelemetry = KernelTelemetry
  { ktLevel :: PassLevel
  , ktModule :: MstgModule
  , ktDll :: ByteString
  , ktEval :: (Integer, Int)
  , ktOracle :: Integer
  , ktStatic :: StaticMetrics
  , ktNodes :: NodeCounts
  } deriving (Eq, Show)

-- | Profile one entry module at one pass level: optimize, emit the
-- @.dll@, evaluate with 'MstgEval', execute with 'CilSimOracle', and
-- inspect the verified bytes. Any stage failing closes the whole
-- kernel with its reason.
profileKernel :: MstgModule -> MstgIdent -> PassLevel -> Either String KernelTelemetry
profileKernel mm entry level = do
  (opt, dll) <- compileKernel mm level
  (val, forces) <- evalKernelValue opt entry
  got <- oracleKernelValue dll (miName entry)
  static <- staticMetrics dll
  return
    KernelTelemetry
      { ktLevel = level
      , ktModule = opt
      , ktDll = dll
      , ktEval = (val, forces)
      , ktOracle = got
      , ktStatic = static
      , ktNodes = countNodes opt
      }

-- Note [B3 Single-Verify Telemetry]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'profileKernel' verifies the emitted @.dll@ once per stage that
-- needs it: 'resolveEntryMethod' and 'staticMetrics' each run
-- 'verifyBridgeDllSummary' over the full image. That is two
-- profiler-owned full parses per kernel per pass level (on top of the
-- verification inside 'mstgToDll' and the one inside 'evalMethod',
-- both owned elsewhere and out of B3 scope). The B3 path
-- ('profileKernelOnce') verifies once and threads the resulting
-- 'DllSummary' through 'resolveEntryMethodIn', 'oracleKernelValueIn',
-- and 'staticMetricsIn', fusing the two profiler-owned parses into
-- one. The original entry points stay as message-identical thin
-- wrappers, so every existing caller observes byte-identical results.

-- Note [Tier10 B3 Single-Pass Telemetry]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'countSubB10' and 'countBothB10' are the Tier-10 linearizations
-- of the profiler's image scans: a single left-to-right walk with
-- prefix tests replaces the @breakSubstring@ split-pair build, and
-- 'staticMetricsIn' fuses both UTF-8 type-name scans into one walk
-- instead of two full image passes. Both are benchmark-agnostic
-- (INV-QUAL-006): they count fixed carrier-name bytes and carry no
-- per-kernel paths. The legacy 'countSub' delegates, so every
-- existing caller observes byte-identical counts. The canonical
-- MSTG->CIL lowering path is untouched (INV-TEST-004).

-- | Profile one entry module at one pass level with a single shared
-- verification: value- and message-identical to 'profileKernel'
-- (See Note [B3 Single-Verify Telemetry]).
profileKernelOnce :: MstgModule -> MstgIdent -> PassLevel -> Either String KernelTelemetry
profileKernelOnce mm entry level = do
  (opt, dll) <- compileKernel mm level
  summary <- verifyBridgeDllSummary dll
  (val, forces) <- evalKernelValue opt entry
  got <- oracleKernelValueIn summary dll (miName entry)
  return
    KernelTelemetry
      { ktLevel = level
      , ktModule = opt
      , ktDll = dll
      , ktEval = (val, forces)
      , ktOracle = got
      , ktStatic = staticMetricsIn summary dll
      , ktNodes = countNodes opt
      }
