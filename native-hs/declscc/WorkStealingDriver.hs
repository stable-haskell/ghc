-- SPDX-License-Identifier: Apache-2.0
-- | Concurrent work-stealing @DeclSCC@ driver with 'H_sem' bridging.
--
-- 'compileUnit' runs the whole frontend pipeline for one dissolved
-- unit: resolve, Wave-1 header sealing, Wave-2 cut-point wave
-- scheduling across @N@ workers, Hindley-Milner checking, instance
-- coherence verification, and canonical 'H_sem' lowering.
--
-- Scheduling uses topological waves over the __cut-point__ graph, so a
-- caller of an explicitly-signed @f@ checks concurrently with @f@'s
-- right-hand side on an independent capability. Hashing uses the
-- __full__ graph's SCCs: cross-file mutual recursion becomes one
-- 'MutualRef' SCC regardless of file layout.
--
-- __@H_sem@ bridge:__ each checked value SCC is encoded canonically
-- (sorted members, De Bruijn locals, intra-SCC references as
-- @MutualRef@ slots, external references by occurrence name) and hashed
-- with 'MstgCasHasher.sha256' — the same OS-crypto SHA-256 primitive
-- behind Slice 1 — rendered through the Slice 4 'CoreSemCache.Hash256'
-- type. The encoding mirrors @CoreSemHasher@'s canonicalization
-- principles (alpha-invariant binders, @SelfEdge@-style positional
-- intra-SCC edges, @ExtSemRef@-style external references) at surface
-- level; post-desugar lowering into @CoreSemHasher.hashValueSccs@ in
-- @ghcd@ integration consumes the same SCC partition. No
-- hand-written cryptography anywhere: 'sha256' is Apple CommonCrypto
-- (@libSystem@) or OpenSSL (@-lcrypto@) via FFI.
module WorkStealingDriver
  ( UnitResult (..)
  , compileUnit
  , compileUnitWithBoot
  , canonicalSccHash
  , renderResError
  ) where

import Control.Concurrent
  ( forkIO
  , newEmptyMVar
  , putMVar
  , takeMVar
  )
import Control.Exception (SomeException, evaluate, try)
import Data.List (sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.ByteString.Char8 as BSC

import CoreSemCache (hash256FromBytes, hash256Hex)
import MstgCasHasher (sha256)

import SurfaceSyntax
import UnitSymbolResolver
import DeclSccGraph
import HindleyMilnerTc

-- | The compiled unit: content hashes, scheduling evidence, depths.
data UnitResult = UnitResult
  { urHashes :: Map QName String
    -- ^ Hex 'H_sem' per declaration (one hash per full-graph SCC).
  , urSccProj :: Map QName Int
    -- ^ Projection index of the declaration inside its SCC.
  , urWorkerOf :: Map QName Int
    -- ^ Which worker checked the declaration's cut-point SCC.
  , urWorkersUsed :: Int
    -- ^ Distinct workers that ran at least one task.
  , urTypeSccCount :: Int
  , urValueSccCount :: Int
  , urDepthFull :: Int
  , urDepthCut :: Int
  , urSchemes :: Map QName Scheme
  } deriving (Show)

renderResError :: ResError -> String
renderResError e = reMod e ++ ": " ++ reMsg e

-- | Compile one unit with @N@ workers (@N < 1@ means one worker).
compileUnit :: Int -> [Module] -> IO (Either [String] UnitResult)
compileUnit nWorkers mods = compileUnitWithBoot nWorkers mods []

-- | Compile one unit with legacy @.hs-boot@ assertions attached.
-- Every boot file is verified first; any mismatch refuses the unit
-- before any checking runs.
compileUnitWithBoot :: Int -> [Module] -> [(ModName, [BootDecl])]
                    -> IO (Either [String] UnitResult)
compileUnitWithBoot nWorkers mods boots = case resolveUnit mods of
  Left errs -> return (Left (map renderResError errs))
  Right ru -> case mapM (uncurry (verifyBoot ru)) boots of
    Left mismatches ->
      return (Left (map (\m -> bmMod m ++ ": " ++ bmMsg m) mismatches))
    Right _ -> runWaves (max 1 nWorkers) ru

runWaves :: Int -> ResolvedUnit -> IO (Either [String] UnitResult)
runWaves nWorkers ru = case typeSccGraph ru of
  Left e -> return (Left [e])
  Right typeGraph -> case buildTcEnv ru of
    Left e -> return (Left [show (tcDecl e) ++ ": " ++ tcMsg e])
    Right tcenv -> do
      let fullGraph = valueGraphFull ru
          cutGraph = valueGraphCut ru
          fullSccs = sccsOf fullGraph
          -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': one Tarjan
          -- pass per graph; the type count reuses this list instead of
          -- re-running 'sccsOf' over the same graph.
          typeSccs = sccsOf typeGraph
          levels = sccLayers cutGraph
      waveRes <- runLevels nWorkers ru tcenv Map.empty levels
      case waveRes of
        Left errs -> return (Left errs)
        Right (solved, workerOf) ->
          case checkInstanceMethods tcenv solved of
            Left e -> return (Left [show (tcDecl e) ++ ": " ++ tcMsg e])
            Right () ->
              let hashes = Map.fromList
                    [ (q, (canonicalSccHash ru scc, proj))
                    | scc <- fullSccs
                    , (proj, q) <- zip [0 :: Int ..] scc
                    ]
              in return (Right UnitResult
                { urHashes = Map.map fst hashes
                , urSccProj = Map.map snd hashes
                , urWorkerOf = workerOf
                -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph':
                -- sorted-set construction, never 'nub'.
                , urWorkersUsed = Set.size (Set.fromList (Map.elems workerOf))
                , urTypeSccCount = length typeSccs
                , urValueSccCount = length fullSccs
                , urDepthFull = condensationDepth fullGraph
                , urDepthCut = condensationDepth cutGraph
                , urSchemes = solved
                })

-- ------------------------------------------------------------ wave scheduling

mustLookup :: Map QName a -> QName -> a
mustLookup m q = case Map.lookup q m of
  Just x -> x
  Nothing -> error "WorkStealingDriver: internal invariant violated (dangling reference)"

-- | Run wave levels in order; the cut-SCCs inside one level check on
-- the shared worker pool. Returns the solved schemes and the per-
-- declaration worker assignment. Topological layering comes from
-- 'sccLayers' (Kahn's algorithm, no lazy knot).
runLevels :: Int -> ResolvedUnit -> TcEnv -> Map QName Scheme -> [[[QName]]]
          -> IO (Either [String] (Map QName Scheme, Map QName Int))
runLevels _ _ _ solved [] = return (Right (solved, Map.empty))
runLevels nWorkers ru tcenv solved (sccs : rest) = do
  results <- runParallel nWorkers tcenv solved
    [ [ (q, rvSig (mustLookup (ruValues ru) q), rvBody (mustLookup (ruValues ru) q))
      | q <- scc ]
    | scc <- sccs
    ]
  case [ show (tcDecl e) ++ ": " ++ tcMsg e | (Left e, _) <- results ] of
    [] -> do
      let newSolved = Map.unions [ m | (Right m, _) <- results ]
          newWorker = Map.fromList
            [ (q, wid) | (scc, (_, wid)) <- zip sccs results
                       , q <- scc ]
          solved' = Map.union newSolved solved
      later <- runLevels nWorkers ru tcenv solved' rest
      case later of
        Left errs -> return (Left errs)
        Right (finalSolved, laterWorker) ->
          return (Right (finalSolved, Map.union newWorker laterWorker))
    errs -> return (Left errs)

-- | Run pure checking tasks on a pool of @N@ workers. Tasks are
-- sharded round-robin across workers, so every worker in a
-- multi-task wave provably runs (a shared lazy queue would let the
-- first worker drain microsecond tasks before the others wake).
-- Every task records the index of the worker that ran it; results
-- return in task order, so scheduling is deterministic. A lane that
-- dies deposits a deterministic 'Left' ('workerDeath') into its own
-- slot, so collection never hangs on a dead lane.
runParallel :: Int -> TcEnv -> Map QName Scheme
            -> [[(QName, Maybe Ty, RExpr)]]
            -> IO [(Either TcError (Map QName Scheme), Int)]
runParallel nWorkers tcenv solved tasks
  | null tasks = return []
  | otherwise = do
      slots <- mapM (const newEmptyMVar) tasks
      let n = min nWorkers (length tasks)
          -- See Note [B3 DeclSCC Perf] in 'DeclSccGraph': canonical
          -- task positions are held in one 'Map' (O(log N) lookup),
          -- not re-walked with 'drop' per task per worker lane, and
          -- lane shares come from one range partition, not one full
          -- scan per lane.
          taskMap = Map.fromList (zip [0 :: Int ..] tasks)
          slotMap = Map.fromList (zip [0 :: Int ..] slots)
          assignMap = Map.fromListWith (++)
            [(i `mod` n, [i]) | i <- [0 :: Int .. length tasks - 1]]
          shares = [ reverse (Map.findWithDefault [] wid assignMap)
                   | wid <- [0 :: Int .. n - 1] ]
      mapM_ (\(wid, is) -> forkIO (worker taskMap slotMap wid is))
        (zip [0 :: Int ..] shares)
      mapM takeMVar slots
  where
    taskAt m i = Map.findWithDefault [] i m
    slotAt m i = case Map.lookup i m of
      Just s -> s
      Nothing -> error "runParallel: slot index out of range"
    -- A lane that dies (an asynchronous kill, or a synchronous fault
    -- escaping pure checking) deposits a deterministic 'Left' into
    -- its own slot instead of leaving the driver hung in 'takeMVar'
    -- forever: every slot is filled exactly once, by exactly its own
    -- lane, so collection order stays deterministic and lane death is
    -- fail-closed, never a silent hang.
    worker taskMap slotMap wid = mapM_ $ \i ->
      deposit (slotAt slotMap i) (taskAt taskMap i)
      where
        deposit slot task = do
          outcome <- try (evaluate (tcValueScc tcenv task solved))
          case outcome of
            Left ex -> putMVar slot (Left (workerDeath wid ex), wid)
            Right val -> putMVar slot (val, wid)

-- | Deterministic failure marker for a dead worker lane: names the
-- lane and the escaped exception, so a kill can never surface as a
-- hang or an anonymous crash.
workerDeath :: Int -> SomeException -> TcError
workerDeath wid ex =
  TcError ("*worker*", "lane-" ++ show wid)
    ("work-stealing lane failed: " ++ show ex)

-- ------------------------------------------------------------ canonical H_sem

-- | Canonical 64-hex-digit 'H_sem' for one full-graph value SCC.
--
-- The encoding is file-independent by construction:
--
-- * members sort by occurrence name (then by full name as a
--   deterministic tie-break for the pathological shared-occurrence
--   case), never by module or file;
-- * intra-SCC references encode positionally (@M0..Mk-1@, the
--   @MutualRef@ analogue);
-- * external references encode by occurrence name when it is
--   unit-unique, else qualified (the @ExtSemRef@ analogue);
-- * local binders encode as De Bruijn indices (alpha-invariant).
--
-- Two layouts of the same declarations — split across cyclic files
-- versus merged into one file — therefore hash byte-identically, as
-- long as occurrence names are unit-unique (the suite proves this for
-- @evenN@\/@oddN@).
canonicalSccHash :: ResolvedUnit -> [QName] -> String
canonicalSccHash ru scc =
  let ordered = sort (map (\q -> (snd q, show q, q)) scc)
      slots = Map.fromList
        [ (q, i) | (i, (_, _, q)) <- zip [0 :: Int ..] ordered ]
      counts = Map.fromListWith (+)
        [ (snd q, 1 :: Int) | q <- Map.keys (ruValues ru) ]
      extName q =
        let o = snd q
        in if Map.findWithDefault 0 o counts == 1 then o else show q
      bodies = [ encMember (extName, slots) q | (_, _, q) <- ordered ]
      bytes = BSC.pack ("scc" ++ show (length ordered) ++ concat bodies)
  in case hash256FromBytes (sha256 bytes) of
    Left e -> error ("WorkStealingDriver: hash failure: " ++ e)
    Right h -> hash256Hex h
  where
    encMember (extName, slots) q =
      let rv = mustLookup (ruValues ru) q
      in "{def " ++ snd q ++ " : " ++ maybe "_" ppSigTy (rvSig rv)
        ++ " = " ++ encExpr (extName, slots) [] (rvBody rv) ++ "}"
    ppSigTy t = case t of
      TVar v -> v
      TCon c -> snd (splitQualLocal c)
      TApp a b -> ppSigTy a ++ " " ++ ppSigAtom b
      TFun a b -> ppSigAtom a ++ " -> " ++ ppSigTy b
      TList a -> "[" ++ ppSigTy a ++ "]"
      TForall vs b -> "forall " ++ unwords vs ++ ". " ++ ppSigTy b
    ppSigAtom x@(TFun _ _) = "(" ++ ppSigTy x ++ ")"
    ppSigAtom x@(TForall _ _) = "(" ++ ppSigTy x ++ ")"
    ppSigAtom x = ppSigTy x
    encExpr ctx@(extName, slots) bound e = case e of
      RVar tq -> case Map.lookup tq slots of
        Just i -> "M" ++ show i
        Nothing -> "X" ++ extName tq
      RLocal n -> case lookupDeBruijn bound n of
        Just i -> "L" ++ show i
        Nothing -> "U" ++ n
      RCon c -> "C" ++ c
      RLit l -> case l of
        LInt n -> "I" ++ show n
        LBool b -> "B" ++ show b
        LChar c -> "H" ++ show (fromEnum c)
        LString s -> "S" ++ show (length s) ++ ":" ++ s
      RApp f a -> "A(" ++ encExpr ctx bound f ++ "," ++ encExpr ctx bound a ++ ")"
      RInfix o x y ->
        "O" ++ o ++ "(" ++ encExpr ctx bound x ++ "," ++ encExpr ctx bound y ++ ")"
      -- 'bound' is innermost-first: De Bruijn index is the position.
      RLam vs b -> "F" ++ show (length vs)
        ++ encExpr ctx (reverse vs ++ bound) b
      RLet bs b ->
        let bound' = reverse (map fst bs) ++ bound
        in "T(" ++ concatMap (\(_, x) -> encExpr ctx bound' x ++ ";") bs
        ++ encExpr ctx bound' b ++ ")"
      RCase s alts -> "K(" ++ encExpr ctx bound s
        ++ concatMap (encAlt ctx bound) alts ++ ")"
      RIf c t f -> "Q(" ++ encExpr ctx bound c ++ ","
        ++ encExpr ctx bound t ++ "," ++ encExpr ctx bound f ++ ")"
      RSplice tq -> "P(" ++ extName tq ++ ")"
    encAlt ctx bound (p, b) =
      let (bound', ps) = encPat bound p
      in "[" ++ ps ++ ">" ++ encExpr ctx bound' b ++ "]"
    encPat bound p = case p of
      RPVar v -> (v : bound, "V")
      RPWild -> (bound, "_")
      RPLit n -> (bound, "I" ++ show n)
      RPBool b -> (bound, "B" ++ show b)
      RPAs v inner ->
        let (bound', s) = encPat (v : bound) inner
        in (bound', "A" ++ s)
      RPCon c ps ->
        let (bound', ss) = encPats bound ps
        in (bound', "C" ++ c ++ "(" ++ concat ss ++ ")")
    encPats bound [] = (bound, [])
    encPats bound (p : ps) =
      let (bound1, s) = encPat bound p
          (bound2, ss) = encPats bound1 ps
      in (bound2, s : ss)
    lookupDeBruijn :: [Name] -> Name -> Maybe Int
    lookupDeBruijn bound n = go (0 :: Int) bound
      where
        go _ [] = Nothing
        go i (x : xs)
          | x == n = Just i
          | otherwise = go (i + 1) xs
