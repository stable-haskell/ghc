-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | The six normative @ghcd --mcp@ tools (PRD §5.1–§5.5) plus
-- @ghcd.commit_overlay@.
--
-- Workspace file format (one declaration = two text lines):
--
-- > sig f :: Int -> Int
-- > def f x = (+ x 1)
--
-- @sig@ lines carry the interface signature, @def@ lines the parameters
-- and an s-expression body ('GhcdMcpCore.parseExpr'). A @module M@ line
-- selects the module scope for 'SymId's (default @Main@).
module GhcdMcpTools
  ( RunProps (..)
  , defaultRunProps
  , parseWorkspaceFile
  , declParamsOf
  , DeclVerdict (..)
  , speculateTool
  , DeclSlice (..)
  , collectHoles
  , getDeclSlice
  , renderSlice
  , HoleInfo (..)
  , inspectHoles
  , FillResult (..)
  , fillHole
  , PerfFacts (..)
  , auditPerfFacts
  , EquivResult (..)
  , checkEquiv
  , toolNames
  ) where

import Control.Concurrent.MVar (MVar)
import Data.List (nub, sort, isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GhcdMcpCore
import GhcdMcpEpoch
import GhcdMcpJson
import GhcdMcpTypes

-- | Budget / approval flags for a speculative run.
data RunProps = RunProps
  { rpAllowForeign :: !Bool
  , rpBudget :: !Int
  } deriving (Eq, Show)

defaultRunProps :: RunProps
defaultRunProps = RunProps False 1000

-- | Impurity gate for a run: fail-closed by default; pre-approved
-- @run_props@ relax only 'CatForeignImport', never IO/network/iserv.
gateFor :: RunProps -> String -> Int -> Either GateRejection ()
gateFor props
  | rpAllowForeign props = \text baseLine ->
      case checkEditPure text baseLine of
        Left rej | rejCategory rej == CatForeignImport -> Right ()
        other -> other
  | otherwise = checkEditPure

-- ---------------------------------------------------------------------------
-- Workspace file parsing
-- ---------------------------------------------------------------------------

-- | Parse a workspace file into fresh 'DeclRecord's, computing @H_sig@
-- per decl and transitive @H_sem@ over the overlaid full map.
parseWorkspaceFile :: WorkspaceFile -> Map SymId DeclRecord -> [(SymId, DeclRecord)]
parseWorkspaceFile wf fullMap =
  let modName = findModule (wfLines wf)
      raws = collect (zip [1 ..] (wfLines wf))
      nameSet = [n | (_, n, _, _, _, _) <- raws]
      allNames = nameSet ++ [declName d | d <- Map.elems fullMap]
      sems = fingerprintDecls
        [(n, canonSig sigT, canonExpr bodyE, filter (`elem` allNames) (freeFunRefs bodyE))
        | (_, n, sigT, _, bodyE, _) <- raws]
        (Map.fromList [(declName d, declHSem d) | d <- Map.elems fullMap])
  in [ (sym, DeclRecord
          { declSym = sym
          , declName = n
          , declSig = canonSig sigT
          , declBody = canonExpr bodyE
          , declFile = wfPath wf
          , declSpan = Span (wfPath wf) sigLn 1 defLn (length defText + 1)
          , declHSig = hsigOf (canonSig sigT) (opsUsed bodyE)
          , declHSem = Map.findWithDefault 0 n sems
          })
     | (sigLn, n, sigT, defLn, bodyE, defText) <- raws
     , let sym = symIdOf "main" modName n NsValue
     ]
  where
    findModule ls = case [w | l <- ls, "module " `isPrefixOf` l, let w = words l] of
      ((_ : m : _) : _) -> m
      _ -> "Main"
    collect :: [(Int, String)] -> [(Int, String, Type, Int, Expr, String)]
    collect [] = []
    collect ((ln, l) : rest) = case words l of
      ("sig" : name : "::" : sigWords) ->
        let sig = parseSig (unwords sigWords)
        in case rest of
          ((ln2, l2) : rest2) -> case words l2 of
            ("def" : name2 : rest3) | name2 == name ->
              let bodyStr = snd (splitDef rest3)
              in case parseExpr bodyStr of
                Right e -> (ln, name, sig, ln2, e, l2) : collect rest2
                Left _ -> (ln, name, sig, ln2, Hole Nothing, l2) : collect rest2
            _ -> collect rest
          [] -> collect rest
      _ -> collect rest
    splitDef toks = case break (== "=") toks of
      (params, "=" : bodyToks) -> (params, unwords bodyToks)
      (params, _) -> (params, "")
    opsUsed e = nub [op | op <- map fst fixityTable, containsOp op (canonExpr e)]
    containsOp needle hay = any (isPrefixOf needle) (tailsOf hay)
    tailsOf [] = [[]]
    tailsOf s@(_ : rest) = s : tailsOf rest

-- | Real parameter names of a declaration, read back from its @def@ line
-- in the epoch's file layer (never derived from types).
declParamsOf :: WorkspaceEpoch -> DeclRecord -> [String]
declParamsOf ep d = case Map.lookup (declFile d) (epFiles ep) of
  Nothing -> []
  Just wf -> case drop (spanStartLine (declSpan d)) (wfLines wf) of
    (defLine : _) -> case words defLine of
      ("def" : name : rest) | name == declName d -> takeWhile (/= "=") rest
      _ -> []
    [] -> []

-- | Top-level type environment of an epoch.
topEnvOf :: WorkspaceEpoch -> Map String Type
topEnvOf ep = Map.fromList [(declName d, parseSig (declSig d)) | d <- Map.elems (epDecls ep)]

-- | Evaluator bodies with real parameter lists.
bodiesOf :: WorkspaceEpoch -> Map String ([String], Expr)
bodiesOf ep = Map.fromList
  [(declName d, (declParamsOf ep d, bodyOf d)) | d <- Map.elems (epDecls ep)]
  where
    bodyOf d = either (const (Hole Nothing)) id (parseExpr (declBody d))

-- ---------------------------------------------------------------------------
-- speculate_patch
-- ---------------------------------------------------------------------------

-- | Per-decl verdict of a speculative patch.
data DeclVerdict
  = VerdictSigEqual !SymId
  | VerdictSigChanged !SymId
  | VerdictNewErrors !SymId ![String]
  | VerdictNewDecl !SymId
  deriving (Eq, Show)

-- | Branch @base@ with @edits@, re-checking the damaged cone only.
-- Returns the child epoch plus per-decl verdicts.
speculateTool
  :: MVar EpochStore -> EpochId -> [TextEdit] -> RunProps
  -> IO (Either SpeculateError (EpochId, [DeclVerdict]))
speculateTool mv base edits props = do
  mparent <- lookupEpoch mv base
  case mparent of
    Nothing -> pure (Left (UnknownBaseEpoch base))
    Just parent -> do
      r <- speculatePatch mv base edits (gateFor props)
        (\wf m -> parseWorkspaceFile wf m)
      case r of
        Left err -> pure (Left err)
        Right eid -> do
          mep <- lookupEpoch mv eid
          case mep of
            Nothing -> pure (Left (UnknownBaseEpoch eid))
            Just ep -> pure (Right (eid, verdicts parent ep))
  where
    verdicts parent ep =
      let oldM = epDecls parent
          newM = epDecls ep
          allSyms = nub (Map.keys oldM ++ Map.keys newM)
      in [classify s (Map.lookup s oldM) newM | s <- allSyms]
    classify s Nothing _ = VerdictNewDecl s
    classify s (Just o) newM = case Map.lookup s newM of
      Nothing -> VerdictNewErrors s ["declaration deleted by patch"]
      Just n
        | declHSig o /= declHSig n -> VerdictSigChanged s
        | declHSem o /= declHSem n -> VerdictSigEqual s
        | otherwise -> VerdictSigEqual s

-- ---------------------------------------------------------------------------
-- get_decl_slice
-- ---------------------------------------------------------------------------

-- | Minimal self-contained context for one 'SymId'.
data DeclSlice = DeclSlice
  { sliceSym :: !SymId
  , sliceName :: !String
  , sliceSig :: !String
  , sliceBody :: !String
  , sliceTyCons :: ![String]
  , sliceFixities :: ![(String, String)]
  , sliceCallers :: ![String]
  , sliceCallees :: ![String]
  , sliceFootprint :: ![String]
  } deriving (Eq, Show)

getDeclSlice :: MVar EpochStore -> EpochId -> SymId -> Int -> IO (Maybe DeclSlice)
getDeclSlice mv eid sym depth = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure Nothing
    Just ep -> case Map.lookup sym (epDecls ep) of
      Nothing -> pure Nothing
      Just d -> do
        let allDecls = Map.elems (epDecls ep)
            bodyE = either (const (Hole Nothing)) id (parseExpr (declBody d))
            callees0 = nub (freeFunRefs bodyE)
            callers0 = [declName c | c <- allDecls, declName d `elem` freeFunRefsE c]
            n = max 0 depth
            (callees, callers) = (take n callees0, take n callers0)
            sigT = parseSig (declSig d)
            tycons = nub (tyConsOf sigT)
            fixs = [(op, fx) | (op, fx) <- fixityTable, opUsed op bodyE]
            footprint = ["Eq-Int" | opUsed "==" bodyE]
        pure (Just (DeclSlice sym (declName d) (declSig d) (declBody d)
          tycons fixs callers callees footprint))
  where
    freeFunRefsE c = either (const []) freeFunRefs (parseExpr (declBody c))
    opUsed op e = case e of
      Add a b -> (op == "+") || opUsed op a || opUsed op b
      Sub a b -> (op == "-") || opUsed op a || opUsed op b
      Mul a b -> (op == "*") || opUsed op a || opUsed op b
      EqE a b -> (op == "==") || opUsed op a || opUsed op b
      Neg a -> opUsed op a
      If0 c t f -> opUsed op c || opUsed op t || opUsed op f
      Lam _ b -> opUsed op b
      App _ as -> any (opUsed op) as
      _ -> False
    tyConsOf TInt = ["Int"]
    tyConsOf (TVar v) = [v]
    tyConsOf (TFun a b) = tyConsOf a ++ tyConsOf b

renderSlice :: DeclSlice -> JVal
renderSlice s = jObj
  [ ("symbol", jStr (symIdToString (sliceSym s)))
  , ("name", jStr (sliceName s))
  , ("signature", jStr (sliceSig s))
  , ("body", jStr (sliceBody s))
  , ("tycons", jArr (map jStr (sliceTyCons s)))
  , ("fixities", jArr [jObj [("op", jStr op), ("fixity", jStr fx)] | (op, fx) <- sliceFixities s])
  , ("callers", jArr (map jStr (sliceCallers s)))
  , ("callees", jArr (map jStr (sliceCallees s)))
  , ("coherence_footprint", jArr (map jStr (sliceFootprint s)))
  , ("extensions", jArr [jStr "GHC2021"])
  ]

-- ---------------------------------------------------------------------------
-- inspect_holes / fill_hole
-- ---------------------------------------------------------------------------

-- | One typed hole with context for synthesis.
data HoleInfo = HoleInfo
  { holeId :: !String
  , holeExpected :: !String
  , holeSkolems :: ![(String, Span)]
  , holeLocals :: ![(String, String)]
  , holeWanted :: ![String]
  , holeCandidates :: ![String]
  } deriving (Eq, Show)

inspectHoles :: MVar EpochStore -> EpochId -> Maybe String -> IO (Either String [HoleInfo])
inspectHoles mv eid mfile = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure (Left "unknown epoch")
    Just ep -> do
      let decls = [d | d <- Map.elems (epDecls ep), maybe True (== declFile d) mfile]
          tenv = topEnvOf ep
          allDecls = Map.elems (epDecls ep)
      pure (Right (concatMap (holesOf ep tenv allDecls) decls))
  where
    holesOf ep tenv allDecls d =
      case parseExpr (declBody d) of
        Left _ -> []
        Right body ->
          let sig = parseSig (declSig d)
              (argTs, resT) = splitTop sig
              params = declParamsOf ep d
              env = Map.union (Map.fromList (zip params argTs)) tenv
              sks = [(v, sigVarSpan (declSig d) (declSpan d) v) | v <- sigTypeVars sig]
              exports = sort [declName c | c <- allDecls, declName c /= declName d]
              found = collectHoles env body resT
          in [ HoleInfo ("h" ++ show i) (canonSig want)
                 sks
                 scopeAt
                 ["HasType ?" ++ show i ++ " " ++ canonSig want]
                 ([n | (n, _) <- scopeAt] ++ ["0", "1"] ++ exports)
             | (i, want, scopeAt) <- found
             ]
    splitTop (TFun a r) = let (as, res) = splitTop r in (a : as, res)
    splitTop t = ([], t)

-- | Holes with expected types and in-scope locals, by traversal index.
collectHoles :: Map String Type -> Expr -> Type -> [(Int, Type, [(String, String)])]
collectHoles env e want = snd (go 0 env e want)
  where
    scopeOf g = [(n, canonSig t) | (n, t) <- Map.toList g]
    go n g x w = case x of
      Hole _ -> (n + 1, [(n, w, scopeOf g)])
      Lit _ -> (n, [])
      Var _ -> (n, [])
      Add a b -> seqSame n g a b w TInt
      Sub a b -> seqSame n g a b w TInt
      Mul a b -> seqSame n g a b w TInt
      Neg a -> go n g a TInt
      EqE a b -> seqSame n g a b TInt TInt
      If0 c t f ->
        let (n1, h1) = go n g c TInt
            (n2, h2) = go n1 g t w
            (n3, h3) = go n2 g f w
        in (n3, h1 ++ h2 ++ h3)
      Lam v b -> case w of
        TFun dom rng -> go n (Map.insert v dom g) b rng
        _ -> go n (Map.insert v (TVar "?") g) b w
      App f as -> case Map.lookup f g of
        Just ft -> goApp n g f as ft w
        Nothing -> foldArgs n g as
    seqSame n g a b _w _inner =
      let (n1, h1) = go n g a TInt
          (n2, h2) = go n1 g b TInt
      in (n2, h1 ++ h2)
    foldArgs n g as = foldl (\(m, hs) a -> let (m2, h2) = go m g a (TVar "?") in (m2, hs ++ h2)) (n, []) as
    goApp n g _ as ft w =
      let wantArgs = take (length as) (argTypes ft)
          (n1, hs) = foldl (\(m, acc) (a, t) -> let (m2, h2) = go m g a t in (m2, acc ++ h2))
            (n, []) (zip as (wantArgs ++ repeat (TVar "?")))
          _ = w
      in (n1, hs)
    argTypes (TFun a r) = a : argTypes r
    argTypes _ = []

-- | Origin span of a rigid type variable: where it was introduced in the
-- signature text (mirrors @inspect_holes@ skolem provenance).
sigVarSpan :: String -> Span -> String -> Span
sigVarSpan sigText sp var =
  case findIdx sigText of
    Just c -> sp { spanStartCol = c, spanEndCol = c + length var
                 , spanStartLine = spanStartLine sp, spanEndLine = spanStartLine sp }
    Nothing -> sp
  where
    findIdx = go 1
    go _ [] = Nothing
    go c s@(x : rest)
      | var `isPrefixOf` s && boundary (drop (length var) s) = Just c
      | otherwise = go (c + 1) rest
      where
        _ = x
        boundary [] = True
        boundary (y : _) = y `elem` " ->(),"

-- | Result of a candidate fill.
data FillResult
  = FillAccepted !Word64 !Word64
  | FillRejected !String !String ![Span]
  deriving (Eq, Show)

fillHole :: MVar EpochStore -> EpochId -> String -> String -> String -> IO (Either String FillResult)
fillHole mv eid name hid candidate = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure (Left "unknown epoch")
    Just ep -> do
      let allDecls = Map.elems (epDecls ep)
      case filter ((== name) . declName) allDecls of
        [] -> pure (Left "unknown declaration")
        (d : _) -> case parseExpr (declBody d) of
          Left e -> pure (Left e)
          Right body -> case parseExpr candidate of
            Left e -> pure (Left ("bad candidate: " ++ e))
            Right candE -> do
              let sig = parseSig (declSig d)
                  tenv = topEnvOf ep
                  params = declParamsOf ep d
                  (argTs, _) = splitTop2 sig
              case checkDecl tenv (take (length argTs) (params ++ repeat "_")) (substHole body (holeIndex hid) candE) sig of
                Left te -> pure (Right (FillRejected (teExpected te) (teActual te) [declSpan d | _ <- sigTypeVars sig]))
                Right () -> do
                  let defLn = spanStartLine (declSpan d) + 1
                      newDef = "def " ++ name ++ concatMap (" " ++) params
                        ++ " = " ++ canonExpr (substHole body (holeIndex hid) candE)
                  r <- speculatePatch mv eid
                    [TextEdit (declFile d) defLn defLn [newDef]]
                    checkEditPure
                    (\wf m -> parseWorkspaceFile wf m)
                  case r of
                    Left err -> pure (Left (show err))
                    Right eid2 -> do
                      mep2 <- lookupEpoch mv eid2
                      case mep2 >>= Map.lookup (declSym d) . epDecls of
                        Nothing -> pure (Left "declaration lost after fill")
                        Just d2 -> pure (Right (FillAccepted (declHSig d2) (declHSem d2)))
  where
    holeIndex h = case drop 1 h of
      ds | not (null ds) && all (`elem` "0123456789") ds -> case reads ds of
        ([(n, "")]) -> n
        _ -> 0
      _ -> 0
    splitTop2 (TFun a r) = let (as, res) = splitTop2 r in (a : as, res)
    splitTop2 t = ([], t)

-- ---------------------------------------------------------------------------
-- audit_perf_facts
-- ---------------------------------------------------------------------------

-- | Stage-B lowered performance facts for one 'SymId'.
data PerfFacts = PerfFacts
  { pfDemand :: ![String]
  , pfCpr :: !String
  , pfTag :: !String
  , pfTier :: !String
  , pfRefusals :: ![(String, Int)]
  , pfAllocBytes :: !Integer
  , pfLeak :: !(Maybe (Span, Span))
  } deriving (Eq, Show)

auditPerfFacts :: MVar EpochStore -> EpochId -> SymId -> IO (Maybe PerfFacts)
auditPerfFacts mv eid sym = do
  mep <- lookupEpoch mv eid
  case mep of
    Nothing -> pure Nothing
    Just ep -> case Map.lookup sym (epDecls ep) of
      Nothing -> pure Nothing
      Just d -> case parseExpr (declBody d) of
        Left _ -> pure Nothing
        Right body -> do
          let sig = parseSig (declSig d)
              (argTs, resT) = splitTop3 sig
              bodies = bodiesOf ep
              params = declParamsOf ep d
              stricts = [p `elem` strictVars body | p <- params]
              demands = [if s then "Strict" else "Lazy" | s <- stricts]
              cpr = if resT == TInt then "CPR-Int" else "Top"
              tag = "TagSig: " ++ if resT == TInt then "Int" else canonSig resT
              size = exprSize body
              isRec = declName d `elem` freeFunRefs body
              higherOrder = any isFun argTs
              (tier, refusals) = pickTier stricts isRec higherOrder size
              alloc = meanAlloc bodies (declName d) (length argTs)
              leak = case (filter (not . (strictVars body `contains`)) params, resT) of
                ([], _) -> Nothing
                (_, TInt) -> Just (declSpan d, declSpan d)
                _ -> Nothing
          pure (Just (PerfFacts demands cpr tag tier refusals alloc leak))
  where
    contains vs p = p `elem` vs
    splitTop3 (TFun a r) = let (as, res) = splitTop3 r in (a : as, res)
    splitTop3 t = ([], t)
    isFun (TFun _ _) = True
    isFun _ = False
    strictVars e = case e of
      Var x -> [x]
      Add a b -> strictVars a ++ strictVars b
      Sub a b -> strictVars a ++ strictVars b
      Mul a b -> strictVars a ++ strictVars b
      Neg a -> strictVars a
      EqE a b -> strictVars a ++ strictVars b
      If0 c t f -> strictVars c ++ strictVars t ++ strictVars f
      Lam x b -> filter (/= x) (strictVars b)
      App _ as -> concatMap strictVars as
      _ -> []
    pickTier stricts isRec higherOrder size
      | higherOrder = ("boxed", [("REF-HIGHER-ORDER", 1)])
      | isRec = ("$pureRec", [("REF-RECURSIVE", 1)])
      | not (null stricts) && and stricts && size < 20 = ("$unboxed", [])
      | not (null stricts) && and stricts = ("$jvmDirect", [])
      | any not stricts = ("boxed", [("REF-LAZY-ARG", length (filter not stricts))])
      | size >= 20 = ("boxed", [("REF-BIG-BODY", size)])
      | otherwise = ("boxed", [("REF-NO-ARGS", 1)])
    meanAlloc bodies name arity =
      let samples = take 8 (genInputs 0x9E3779B9 arity arity)
          steps = [evalSteps bodies name row | row <- samples]
      in if null steps then 0 else (sum (map toInteger steps) * 8) `div` toInteger (length steps)

-- ---------------------------------------------------------------------------
-- check_equiv
-- ---------------------------------------------------------------------------

-- | Equivalence verdict: observational equivalence + allocation delta,
-- or a minimal shrunk counterexample.
data EquivResult
  = EquivEquivalent !Integer
  | EquivDiverged ![Int] !Int !Int !Span
  deriving (Eq, Show)

checkEquiv :: MVar EpochStore -> EpochId -> EpochId -> String -> Int -> Word64 -> IO (Either String EquivResult)
checkEquiv mv oldE newE name numTests seed = do
  mepOld <- lookupEpoch mv oldE
  mepNew <- lookupEpoch mv newE
  case (mepOld, mepNew) of
    (Just epo, Just epn) ->
      case (findDecl epo, findDecl epn) of
        (Just do_, Just dn) ->
          if declHSem do_ == declHSem dn
          then pure (Right (EquivEquivalent 0))
          else pure (Right (runPair epo epn dn))
        _ -> pure (Left "unknown declaration")
    _ -> pure (Left "unknown epoch")
  where
    findDecl ep = case filter ((== name) . declName) (Map.elems (epDecls ep)) of
      (d : _) -> Just d
      [] -> Nothing
    runPair epo epn dn =
      let bodiesOld = bodiesOf epo
          bodiesNew = bodiesOf epn
          arity = length (fst (splitTop4 (parseSig (declSig dn))))
          inputs = genInputs seed arity (max 1 numTests)
          evalOn bodies row = evalDecl bodies name row
          diverges row = case (evalOn bodiesOld row, evalOn bodiesNew row) of
            (Right (x, _), Right (y, _)) -> x /= y
            (Left _, Left _) -> False
            _ -> True
      in case filter diverges inputs of
        [] ->
          let sOld = sum [evalSteps bodiesOld name r | r <- inputs]
              sNew = sum [evalSteps bodiesNew name r | r <- inputs]
              n = toInteger (length inputs)
              delta = if n == 0 then 0 else ((toInteger sNew - toInteger sOld) * 8) `div` n
          in EquivEquivalent delta
        (bad : _) ->
          let shrunk = shrinkInput diverges bad
              outOld = either (const 0) fst (evalOn bodiesOld shrunk)
              outNew = either (const 0) fst (evalOn bodiesNew shrunk)
          in EquivDiverged shrunk outOld outNew (declSpan dn)
    splitTop4 (TFun a r) = let (as, res) = splitTop4 r in (a : as, res)
    splitTop4 t = ([], t)

-- | The six normative MCP method names.
toolNames :: [String]
toolNames =
  [ "ghcd.speculate_patch"
  , "ghcd.get_decl_slice"
  , "ghcd.inspect_holes"
  , "ghcd.fill_hole"
  , "ghcd.audit_perf_facts"
  , "ghcd.check_equiv"
  ]
