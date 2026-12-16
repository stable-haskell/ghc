-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Fail-closed compile-time impurity gate for 'PureTH' splice cones.
--
-- The gate inspects splice payloads /statically/ (AST walk over 'Exp',
-- 'Dec', 'Pat', 'Type', and quoted bodies) and /dynamically/ (primop and
-- service names observed on the 'BCOv2' evaluation path). Any use of
-- 'IO', files, directories, clocks, network, processes, 'Foreign'
-- pointers, 'Storable' operations, host word-size or endianness probes,
-- @System.Info@ probes, @foreign import@ declarations, or @iserv@
-- RPC calls fails closed with a structured diagnostic carrying
-- @(line, col, category, symbol, remediation)@.
--
-- The gate is total and pure: it never performs the effects it forbids.
module PureThImpurityGate
  ( ImpurityCategory (..)
  , ImpurityDiagnosis (..)
  , GateResult (..)
  , checkExp
  , checkDec
  , checkDecs
  , checkType
  , checkPat
  , checkSpliceUnit
  , checkQuoterName
  , checkEvalTrace
  , gatePassed
  , renderDiagnosis
  , isSandboxedDepPath
  , stripSandboxedDeps
  , purePrimops
  , pureServices
  ) where

import qualified Data.Set as S
import PureThAst
import PureThParser (SpliceUnit (..))

-- | Impurity categories. Every fail-closed refusal names one of these.
data ImpurityCategory
  = CatRunIO
  | CatFileIO
  | CatDirIO
  | CatEnvIO
  | CatClockIO
  | CatNetworkIO
  | CatProcessIO
  | CatForeignPtr
  | CatStorable
  | CatWordSizeProbe
  | CatEndiannessProbe
  | CatSystemInfo
  | CatForeignImport
  | CatIservRpc
  | CatUnsafePerform
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A structured compile-time refusal.
data ImpurityDiagnosis = ImpurityDiagnosis
  { diagLine :: Int
  , diagCol :: Int
  , diagCategory :: ImpurityCategory
  , diagSymbol :: String
  , diagRemediation :: String
  } deriving (Eq, Show)

-- | Gate outcome: either clean or a non-empty refusal list.
data GateResult
  = GateClean
  | GateRefused [ImpurityDiagnosis]
  deriving (Eq, Show)

-- | Whether the gate passed.
gatePassed :: GateResult -> Bool
gatePassed GateClean = True
gatePassed _ = False

-- | Render a diagnostic in @(line, col, category, symbol, remediation)@ form.
renderDiagnosis :: ImpurityDiagnosis -> String
renderDiagnosis d =
  show (diagLine d) ++ ":" ++ show (diagCol d)
    ++ " [" ++ show (diagCategory d) ++ "] "
    ++ diagSymbol d ++ " -- " ++ diagRemediation d

-- | Associate a source position with a scan. Positions come from the
-- splice occurrence site; the AST itself is position-free by design so
-- that hashing ('PureThCasCache') stays platform independent.
type Ctx = (Int, Int)

-- | Refuse with the occurrence-site position.
refuse :: Ctx -> ImpurityCategory -> String -> String -> ImpurityDiagnosis
refuse (l, c) cat sym remedy = ImpurityDiagnosis l c cat sym remedy

-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes this module to O(N log N) with single-pass
-- traversals:
--
-- * Every @scan*@ traversal threads a diagnostic accumulator
--   (@Ctx -> X -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]@, a
--   difference list over diagnostics): O(1) cons per refusal, no
--   intermediate lists, no nested @(++)@ re-copying. The collected
--   diagnostics (values and order) are unchanged: @scanX ctx x []@
--   equals the old @scanX ctx x@ element for element.
-- * 'scanRaw' folds over the banned-substring table once
--   ('scanSubstringD') instead of @concatMap@-ing per-substring
--   hits with @(++)@; 'scanBannedSymbol' likewise folds once over
--   the banned-name table.
-- * Membership probes against the pure-service tables use
--   precomputed 'Set's ('purePrimopSet', 'pureServiceSet',
--   'blessedQuasiSet': one CAF build, O(log N) probes) instead of
--   linear 'elem' scans. The exported 'purePrimops'\/'pureServices'
--   lists are untouched (byte-identical contents and order).
--
-- No new flags, no benchmark-specific behavior: gate verdicts and
-- diagnostics are byte-identical to the pre-B3 implementation.

-- | Check one splice expression (static scan).
checkExp :: (Int, Int) -> Exp -> GateResult
checkExp ctx e = collect (scanExp ctx e [])

-- | Check one declaration (static scan).
checkDec :: (Int, Int) -> Dec -> GateResult
checkDec ctx d = collect (scanDec ctx d [])

-- | Check a declaration group (static scan).
checkDecs :: (Int, Int) -> [Dec] -> GateResult
checkDecs ctx ds = collect (foldr (scanDec ctx) [] ds)

-- | Check one type (static scan).
checkType :: (Int, Int) -> Type -> GateResult
checkType ctx t = collect (scanType ctx t [])

-- | Check one pattern (static scan).
checkPat :: (Int, Int) -> Pat -> GateResult
checkPat ctx p = collect (scanPat ctx p [])

-- | Check a whole parsed splice unit, including raw quote bodies.
checkSpliceUnit :: (Int, Int) -> SpliceUnit -> GateResult
checkSpliceUnit ctx u = collect (scanUnit ctx u [])

-- | Check a quasiquoter name in isolation against the banned-name
-- table: a quoter called @runIO@ or @unsafePerformIO@ is not a
-- blessed pure quoter, and deferring its (clean) body to the
-- frontend must not launder the banned name past the gate.
checkQuoterName :: (Int, Int) -> String -> GateResult
checkQuoterName ctx q = collect (scanBannedSymbol ctx q [])

-- | Check a dynamic evaluation trace: primop, import, and service names
-- observed while lowering or interpreting a splice. Any banned service
-- fails closed even if the static AST scan could not see it.
checkEvalTrace :: (Int, Int) -> [String] -> GateResult
checkEvalTrace ctx names = collect (foldr (scanServiceNameD ctx) [] names)

-- | Combine diagnostics.
collect :: [ImpurityDiagnosis] -> GateResult
collect [] = GateClean
collect ds = GateRefused ds

-- ---------------------------------------------------------------------------
-- Static AST scan
-- ---------------------------------------------------------------------------

-- | Whether a @qAddDependentFile@ path stays inside the hermetic
-- sandbox: a non-empty relative path with no parent-directory
-- segments and no NUL bytes. Absolute paths, drive-qualified paths,
-- @..@ escapes, and the empty path fail closed: dependency
-- registration never reads, but an out-of-sandbox witness would let
-- a splice smuggle host layout into the build graph.
isSandboxedDepPath :: String -> Bool
isSandboxedDepPath p =
  not (null p) && not (any (== '\NUL') p)
    && not (isAbsoluteDep p) && not (any (== "..") (splitDepPath p))
  where
    isAbsoluteDep s = case s of
      ('/' : _) -> True
      ('\\' : _) -> True
      (c : ':' : _) -> isDriveLetter c
      _other -> False
    isDriveLetter c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    splitDepPath [] = [""]
    splitDepPath s = case break (`elem` ("/\\" :: String)) s of
      (seg, []) -> [seg]
      (seg, _ : rest) -> seg : splitDepPath rest

-- | Whether a rendered name denotes @qAddDependentFile@, bare or
-- module-qualified (the same suffix rule 'scanBannedSymbol' refuses
-- by, so allowing and refusing agree on which occurrences count).
isDepFileName :: String -> Bool
isDepFileName s =
  s == "qAddDependentFile" || ".qAddDependentFile" `isSuffixOfDep` s
  where
    isSuffixOfDep suf str = reverse suf `isPrefixOfDep` reverse str
    isPrefixOfDep [] _ = True
    isPrefixOfDep _ [] = False
    isPrefixOfDep (a : as) (b : bs) = a == b && isPrefixOfDep as bs

-- | Blank sandboxed @qAddDependentFile "path"@ occurrences (with
-- spaces, preserving length and positions): dependency registration
-- on an in-sandbox relative path is hermetic metadata, so the banned
-- table must not see it. Anything else -- a non-literal argument, an
-- out-of-sandbox path, or a bare occurrence -- stays visible and
-- fails closed through the normal scan.
stripSandboxedDeps :: String -> String
stripSandboxedDeps = go Nothing
  where
    sym = "qAddDependentFile"
    go _ [] = []
    go prev rest@(c : after)
      | sym `isPrefixAt` rest
      , boundary prev
      , boundary (endChar rest) =
          case stripDepArg (drop (length sym) rest) of
            Just (spaces, tailAfter) -> spaces ++ go (Just ' ') tailAfter
            Nothing -> c : go (Just c) after
      | otherwise = c : go (Just c) after
    isPrefixAt [] _ = True
    isPrefixAt _ [] = False
    isPrefixAt (a : as) (b : bs) = a == b && isPrefixAt as bs
    boundary Nothing = True
    boundary (Just d) = not (isDepTokenChar d)
    endChar rest = case drop (length sym) rest of
      (d : _) -> Just d
      [] -> Nothing
    isDepTokenChar d =
      (d >= 'a' && d <= 'z')
        || (d >= 'A' && d <= 'Z')
        || (d >= '0' && d <= '9')
        || d == '_'
        || d == '\''
        || d == '#'
    -- A sandboxed literal argument yields blanking of the same total
    -- length (the symbol plus blanks plus the literal); anything else
    -- yields 'Nothing' and the occurrence stays visible.
    stripDepArg tailAfter = case dropWhile isDepBlank tailAfter of
      ('"' : lit) -> case takeDepLit lit of
        Just (body, afterLit)
          | isSandboxedDepPath body ->
              let n = length sym
                    + (length tailAfter - length (dropWhile isDepBlank tailAfter))
                    + 1 + length body + 1
              in Just (replicate n ' ', afterLit)
        _other -> Nothing
      _other -> Nothing
    takeDepLit = lexDepLit []
    lexDepLit acc s = case s of
      [] -> Nothing
      ('\\' : d : ds) -> lexDepLit (d : '\\' : acc) ds
      ('\\' : []) -> Nothing
      ('"' : ds) -> Just (reverse acc, ds)
      (d : ds) -> lexDepLit (d : acc) ds
    isDepBlank d = d == ' ' || d == '\t' || d == '\n' || d == '\r'

-- | The string literal of a dependency-registration argument,
-- looking through parentheses: @qAddDependentFile ("a.txt")@ is the
-- same registration as @qAddDependentFile "a.txt"@.
depLitString :: Exp -> Maybe String
depLitString e = case e of
  LitE (StringL p) -> Just p
  LitE _ -> Nothing
  ParensE x -> depLitString x
  -- Total 'Exp' enumeration: every non-literal argument form is not
  -- a string literal (the occurrence stays visible to the scan).
  AppE _ _ -> Nothing
  VarE _ -> Nothing
  ConE _ -> Nothing
  AppTypeE _ _ -> Nothing
  InfixE _ _ _ -> Nothing
  UInfixE _ _ _ -> Nothing
  LamE _ _ -> Nothing
  LamCaseE _ -> Nothing
  TupE _ -> Nothing
  UnboxedTupE _ -> Nothing
  UnboxedSumE _ _ _ -> Nothing
  ListE _ -> Nothing
  SigE _ _ -> Nothing
  LetE _ _ -> Nothing
  CaseE _ _ -> Nothing
  CondE _ _ _ -> Nothing
  MultiIfE _ -> Nothing
  DoE _ -> Nothing
  CompE _ -> Nothing
  ArithSeqE _ -> Nothing
  TExpE _ -> Nothing
  SpliceE _ _ _ -> Nothing
  QuoteE _ _ -> Nothing
  QuasiE _ _ -> Nothing

-- | Fold an optional subtree into the diagnostic accumulator.
maybeScan :: (Ctx -> a -> [ImpurityDiagnosis] -> [ImpurityDiagnosis])
          -> Ctx -> Maybe a -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
maybeScan _ _ Nothing acc = acc
maybeScan f ctx (Just x) acc = f ctx x acc

-- | Scan an expression: a single pass threading the diagnostic
-- accumulator (O(1) cons per refusal; order unchanged).
scanExp :: Ctx -> Exp -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanExp ctx e acc = case e of
  AppE (VarE n) arg
    | isDepFileName (renderName n)
    , Just p <- depLitString arg ->
        if isSandboxedDepPath p
          then acc
          else refuse ctx CatFileIO "qAddDependentFile" "out-of-sandbox dependency paths escape the hermetic build graph; depend only on in-project relative paths" : acc
  VarE n -> scanName ctx n acc
  ConE n -> scanName ctx n acc
  LitE _ -> acc
  AppE f x -> scanExp ctx f (scanExp ctx x acc)
  AppTypeE f t -> scanExp ctx f (scanType ctx t acc)
  InfixE ml o mr ->
    maybeScan scanExp ctx ml (scanExp ctx o (maybeScan scanExp ctx mr acc))
  UInfixE a o b -> scanExp ctx a (scanExp ctx o (scanExp ctx b acc))
  ParensE x -> scanExp ctx x acc
  LamE ps b -> foldr (scanPat ctx) (scanExp ctx b acc) ps
  LamCaseE cs -> foldr (scanClause ctx) acc cs
  TupE xs -> foldr (maybeScan scanExp ctx) acc xs
  UnboxedTupE xs -> foldr (maybeScan scanExp ctx) acc xs
  UnboxedSumE x _ _ -> scanExp ctx x acc
  ListE xs -> foldr (scanExp ctx) acc xs
  SigE x t -> scanExp ctx x (scanType ctx t acc)
  LetE ds b -> foldr (scanDec ctx) (scanExp ctx b acc) ds
  CaseE s ms -> scanExp ctx s (foldr (scanMatch ctx) acc ms)
  CondE c t f -> scanExp ctx c (scanExp ctx t (scanExp ctx f acc))
  MultiIfE gs -> foldr (\(g, x) rest -> scanGuard ctx g (scanExp ctx x rest)) acc gs
  DoE ss -> foldr (scanStmt ctx) acc ss
  CompE ss -> foldr (scanStmt ctx) acc ss
  ArithSeqE r -> scanRange ctx r acc
  TExpE x -> scanExp ctx x acc
  SpliceE _ _ x -> scanExp ctx x acc
  QuoteE _ raw -> scanRaw ctx raw acc
  QuasiE q raw -> scanQuasi ctx q (scanRaw ctx raw acc)

-- | Scan a statement.
scanStmt :: Ctx -> Stmt -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanStmt ctx s acc = case s of
  BindS p x -> scanPat ctx p (scanExp ctx x acc)
  LetS ds -> foldr (scanDec ctx) acc ds
  NoBindS x -> scanExp ctx x acc
  ParS xss -> foldr (\ss rest -> foldr (scanStmt ctx) rest ss) acc xss

-- | Scan an arithmetic sequence.
scanRange :: Ctx -> Range -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanRange ctx r acc = case r of
  FromR x -> scanExp ctx x acc
  FromThenR x y -> scanExp ctx x (scanExp ctx y acc)
  FromToR x y -> scanExp ctx x (scanExp ctx y acc)
  FromThenToR x y z -> scanExp ctx x (scanExp ctx y (scanExp ctx z acc))

-- | Scan a pattern.
scanPat :: Ctx -> Pat -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanPat ctx p acc = case p of
  LitP _ -> acc
  VarP n -> scanName ctx n acc
  WildP -> acc
  TupP ps -> foldr (scanPat ctx) acc ps
  UnboxedTupP ps -> foldr (scanPat ctx) acc ps
  UnboxedSumP x _ _ -> scanPat ctx x acc
  ConP n ps -> scanName ctx n (foldr (scanPat ctx) acc ps)
  InfixP a n b -> scanPat ctx a (scanName ctx n (scanPat ctx b acc))
  UInfixP a n b -> scanPat ctx a (scanName ctx n (scanPat ctx b acc))
  ParensP x -> scanPat ctx x acc
  TildeP x -> scanPat ctx x acc
  BangP x -> scanPat ctx x acc
  AsP n x -> scanName ctx n (scanPat ctx x acc)
  RecP n fs -> scanName ctx n (foldr (\(FieldPat _ q) rest -> scanPat ctx q rest) acc fs)
  ListP ps -> foldr (scanPat ctx) acc ps
  SigP x t -> scanPat ctx x (scanType ctx t acc)
  ViewP x q -> scanExp ctx x (scanPat ctx q acc)
  TypeP t -> scanType ctx t acc

-- | Scan a type.
scanType :: Ctx -> Type -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanType ctx t acc = case t of
  ForallT _ cx x -> foldr (scanType ctx) (scanType ctx x acc) cx
  AppT f x -> scanType ctx f (scanType ctx x acc)
  SigT x k -> scanType ctx x (scanType ctx k acc)
  VarT n -> scanName ctx n acc
  ConT n -> scanName ctx n acc
  PromotedT n -> scanName ctx n acc
  TupleT _ -> acc
  UnboxedTupleT _ -> acc
  UnboxedSumT _ -> acc
  ArrowT -> acc
  EqualityT -> acc
  ListT -> acc
  PromotedTupleT _ -> acc
  PromotedNilT -> acc
  PromotedConsT -> acc
  StarT -> acc
  ConstraintT -> acc
  LitT _ -> acc
  WildCardT -> acc
  InfixT a n b -> scanType ctx a (scanName ctx n (scanType ctx b acc))
  UInfixT a n b -> scanType ctx a (scanName ctx n (scanType ctx b acc))
  ParensT x -> scanType ctx x acc
  AppKindT x k -> scanType ctx x (scanType ctx k acc)
  ImplicitParamT _ x -> scanType ctx x acc

-- | Scan a declaration.
scanDec :: Ctx -> Dec -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanDec ctx d acc = case d of
  FunD n cs -> scanName ctx n (foldr (scanClause ctx) acc cs)
  ValD p b ds ->
    scanPat ctx p (scanBody ctx b (foldr (scanDec ctx) acc ds))
  DataD cx n _ _ cons ders ->
    foldr (scanType ctx) (scanName ctx n
      (foldr (scanCon ctx) (foldr (scanDeriv ctx) acc ders) cons)) cx
  NewtypeD cx n _ _ c ders ->
    foldr (scanType ctx) (scanName ctx n
      (scanCon ctx c (foldr (scanDeriv ctx) acc ders))) cx
  TySynD n _ t -> scanName ctx n (scanType ctx t acc)
  ClassD cx n _ _ ds ->
    foldr (scanType ctx) (scanName ctx n (foldr (scanDec ctx) acc ds)) cx
  InstanceD _ cx t ds ->
    foldr (scanType ctx) (scanType ctx t (foldr (scanDec ctx) acc ds)) cx
  SigD n t -> scanName ctx n (scanType ctx t acc)
  KiSigD n t -> scanName ctx n (scanType ctx t acc)
  ForeignD f -> scanForeign ctx f acc
  InfixD _ _ n -> scanName ctx n acc
  DefaultD ts -> foldr (scanType ctx) acc ts
  PragmaD s -> scanRaw ctx s acc
  DataFamilyD n _ mk ->
    scanName ctx n (maybeScan scanType ctx mk acc)
  OpenTypeFamilyD t -> scanType ctx t acc
  ClosedTypeFamilyD t eqs -> scanType ctx t (foldr (scanType ctx) acc eqs)
  PatSynD n p q -> scanName ctx n (scanPat ctx p (scanPat ctx q acc))
  PatSynSigD n t -> scanName ctx n (scanType ctx t acc)
  RoleAnnotD n _ -> scanName ctx n acc
  StandaloneDerivD _ cx t -> foldr (scanType ctx) (scanType ctx t acc) cx
  DefaultSigD n t -> scanName ctx n (scanType ctx t acc)
  TySynEqn _ l r -> scanType ctx l (scanType ctx r acc)

-- | Scan a clause.
scanClause :: Ctx -> Clause -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanClause ctx (Clause ps b ds) acc =
  foldr (scanPat ctx) (scanBody ctx b (foldr (scanDec ctx) acc ds)) ps

-- | Scan a case match.
scanMatch :: Ctx -> Match -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanMatch ctx (Match p b ds) acc =
  scanPat ctx p (scanBody ctx b (foldr (scanDec ctx) acc ds))

-- | Scan a body.
scanBody :: Ctx -> Body -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanBody ctx b acc = case b of
  NormalB x -> scanExp ctx x acc
  GuardedB gs -> foldr (\(g, x) rest -> scanGuard ctx g (scanExp ctx x rest)) acc gs

-- | Scan a guard.
scanGuard :: Ctx -> Guard -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanGuard ctx g acc = case g of
  NormalG x -> scanExp ctx x acc
  PatG s -> scanStmt ctx s acc

-- | Scan a constructor.
scanCon :: Ctx -> Con -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanCon ctx c acc = case c of
  NormalC n fs -> scanName ctx n (foldr (scanType ctx . snd) acc fs)
  RecC n fs -> scanName ctx n (foldr (\(_, _, t) rest -> scanType ctx t rest) acc fs)
  InfixC a n b ->
    scanType ctx (snd a) (scanName ctx n (scanType ctx (snd b) acc))
  ForallC _ cx k -> foldr (scanType ctx) (scanCon ctx k acc) cx
  GadtC ns fs t ->
    foldr (scanName ctx) (foldr (scanType ctx . snd) (scanType ctx t acc) fs) ns
  RecGadtC ns fs t ->
    foldr (scanName ctx) (foldr (\(_, _, u) rest -> scanType ctx u rest) (scanType ctx t acc) fs) ns

-- | Scan a deriving clause.
scanDeriv :: Ctx -> DerivClause -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanDeriv ctx (DerivClause _ cx) acc = foldr (scanType ctx) acc cx

-- | Scan a foreign declaration: always fail closed.
scanForeign :: Ctx -> Foreign -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanForeign ctx f acc = case f of
  ImportF _ _ _ n _ ->
    refuse ctx CatForeignImport ("foreign import " ++ renderName n)
        "PureTH splices cannot import foreign code; express the computation in pure Haskell"
      : acc
  ExportF _ _ n _ ->
    refuse ctx CatForeignImport ("foreign export " ++ renderName n)
        "PureTH splices cannot export foreign entry points; express the computation in pure Haskell"
      : acc

-- | Scan a splice unit, including raw quote bodies.
scanUnit :: Ctx -> SpliceUnit -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanUnit ctx u acc = case u of
  UnitQuoteExp e -> scanExp ctx e acc
  UnitQuoteDec ds -> foldr (scanDec ctx) acc ds
  UnitQuoteType t -> scanType ctx t acc
  UnitQuotePat p -> scanPat ctx p acc
  UnitQuoteTyped e -> scanExp ctx e acc
  UnitSplice _ e -> scanExp ctx e acc
  UnitVarQuote n -> scanName ctx n acc
  UnitTypeQuote n -> scanName ctx n acc
  UnitQuasi q raw -> scanQuasi ctx q (scanRaw ctx raw acc)

-- | Scan a quasi-quoter name: only the blessed pure set is allowed.
scanQuasi :: Ctx -> String -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanQuasi ctx q acc
  | S.member q blessedQuasiSet = acc
  | otherwise =
      refuse ctx CatRunIO ("quasiquoter " ++ q)
          "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt"
        : acc

-- | Blessed quasi-quoters as a precomputed 'Set': one CAF build,
-- O(log N) probes instead of a linear 'elem' scan per quote.
blessedQuasiSet :: S.Set String
blessedQuasiSet = S.fromList ["sql", "regex", "uri", "fmt"]

-- ---------------------------------------------------------------------------
-- Name and raw-text classification
-- ---------------------------------------------------------------------------

-- | Classify one name occurrence.
scanName :: Ctx -> Name -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanName ctx n acc = scanBannedSymbol ctx (renderName n) acc

-- | Raw text scan (quote bodies, pragmas): substring match over the
-- exact author-written source, with sandboxed dependency
-- registrations blanked first ('stripSandboxedDeps'), plus a
-- whitespace-normalised pass so @foreign import@ split across blanks
-- or lines still fails closed ('scanForeignSpelling'). One fold over
-- the banned-substring table (no per-hit intermediate lists).
scanRaw :: Ctx -> String -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanRaw ctx raw acc =
  let clean = stripSandboxedDeps raw
  in foldr (scanSubstringD ctx clean) (scanForeignSpellingD ctx clean acc) bannedSubstrings

-- | Refuse @foreign import@/@foreign export@ under any blank
-- separation inside raw text: the normalised single-blank spelling is
-- matched, so multi-blank and cross-line spellings fail closed exactly
-- like the single-blank form the structured 'ForeignD' scan catches.
-- This owns the two @foreign@ spellings (they are deliberately absent
-- from 'bannedSubstrings' so one occurrence yields one diagnostic).
scanForeignSpellingD :: Ctx -> String -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanForeignSpellingD ctx clean acc =
  foldr (\(cat, sym, remedy) rest ->
    if sym `isInfixOf` normalized || compact sym `isInfixOf` compacted
      then refuse ctx cat sym remedy : rest
      else rest) acc foreignSpellings
  where
    -- Block comments are stripped first, so @foreign /*c*/ import@
    -- fails closed exactly like the blank-separated spelling.
    source = stripBlockComments clean
    normalized = normalizeBlanks source
    compacted = filter (not . isBlankChar) source
    compact = filter (not . isBlankChar)
    isBlankChar c = c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'
    stripBlockComments [] = []
    stripBlockComments ('/' : '*' : rest) = stripBlockComments (dropBlockComment rest)
    stripBlockComments (c : rest) = c : stripBlockComments rest
    dropBlockComment [] = []
    dropBlockComment ('*' : '/' : rest) = rest
    dropBlockComment (_ : rest) = dropBlockComment rest
    foreignSpellings =
      [ (CatForeignImport, "foreign import", "foreign imports are host effects; express the computation in pure Haskell")
      , (CatForeignImport, "foreign export", "foreign exports are host effects; express the computation in pure Haskell")
      ]
    normalizeBlanks = unwords . words

-- | Scan one raw substring hit.
scanSubstringD :: Ctx -> String -> (ImpurityCategory, String, String) -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanSubstringD ctx raw (cat, sym, remedy) acc
  | sym `isInfixOf` raw = refuse ctx cat sym remedy : acc
  | otherwise = acc

-- | Pure substring test (no @Data.List@ dependency).
isInfixOf :: String -> String -> Bool
isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- | Classify a fully rendered name against every banned symbol:
-- one fold over the banned-name table (no per-hit lists). When the
-- rendered name as-is matches nothing, one more fold runs on the
-- name stripped of trailing primop (@#@) and prime (@'@) suffixes:
-- @unsafePerformIO#@ and @Prelude.readFile#@ are the same banned
-- symbols with a primop spelling, and must not evade the gate by
-- suffix alone. The as-is pass runs first so symbols whose table
-- spelling itself ends in @#@ or @'@ (e.g. @Addr#@,
-- @modifyIORef'@) keep exactly their previous single diagnostic.
scanBannedSymbol :: Ctx -> String -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanBannedSymbol ctx s acc
  | any (matches s) bannedNames = foldr (matchOn s) acc bannedNames
  | core /= s = foldr (matchOn core) acc bannedNames
  | otherwise = acc
  where
    core = stripPrimSuffix s
    matches cand (_, sym, _) =
      cand == sym || (sym ++ ".") `isPrefixOf` cand
        || ("." ++ sym) `isSuffixOf` cand
        || ("." ++ sym ++ ".") `isInfixOf` cand
    matchOn cand (cat, sym, remedy) rest
      | matches cand (cat, sym, remedy) = refuse ctx cat s remedy : rest
      | otherwise = rest
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    isSuffixOf suf str = reverse suf `isPrefixOf` reverse str

-- | Drop trailing primop (@#@) and prime (@'@) suffixes, repeatedly
-- (e.g. @f##@ and @f'@ both reduce to @f@). Total on every string.
stripPrimSuffix :: String -> String
stripPrimSuffix s = case reverse s of
  ('#' : rest) -> stripPrimSuffix (reverse rest)
  ('\'' : rest) -> stripPrimSuffix (reverse rest)
  _other -> s

-- | Banned name table: @(category, symbol, remediation)@.
bannedNames :: [(ImpurityCategory, String, String)]
bannedNames =
  [ (CatRunIO, "runIO", "runIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , (CatRunIO, "qRunIO", "qRunIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , (CatRunIO, "runQ", "runQ escapes the quotation context; keep splices inside a single quotation")
  , (CatRunIO, "qAddModFinalizer", "module finalizers schedule arbitrary Q after typechecking; inline the declarations instead")
  , (CatFileIO, "qAddDependentFile", "file dependencies require filesystem access; inline the content instead")
  , (CatFileIO, "qAddTempFile", "temporary files require filesystem access; compute the content purely")
  , (CatFileIO, "qAddForeignFilePath", "foreign file paths require filesystem access; link the object outside the splice")
  , (CatFileIO, "qAddCorePlugin", "compiler plugins are host toolchain effects; disable plugin loading in splices")
  , (CatFileIO, "readFile", "file reads are IO; inline the content instead")
  , (CatFileIO, "writeFile", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "appendFile", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "withFile", "file handles are IO; inline the content instead")
  , (CatFileIO, "openFile", "file handles are IO; inline the content instead")
  , (CatFileIO, "hGetContents", "file reads are IO; inline the content instead")
  , (CatFileIO, "hPutStr", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "doesFileExist", "filesystem probes are IO; fix the answer at the splice site")
  , (CatFileIO, "getFileSize", "filesystem probes are IO; fix the answer at the splice site")
  , (CatDirIO, "getDirectoryContents", "directory reads are IO; enumerate inputs outside the splice")
  , (CatDirIO, "createDirectory", "directory writes are IO; create outputs outside the splice")
  , (CatDirIO, "doesDirectoryExist", "filesystem probes are IO; fix the answer at the splice site")
  , (CatDirIO, "listDirectory", "directory reads are IO; enumerate inputs outside the splice")
  , (CatDirIO, "getCurrentDirectory", "working-directory probes are IO; pass paths in explicitly")
  , (CatDirIO, "setCurrentDirectory", "working-directory effects are IO; pass paths in explicitly")
  , (CatEnvIO, "getEnv", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "lookupEnv", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "getEnvironment", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "setEnv", "environment effects are IO; configure the build outside the splice")
  , (CatClockIO, "getCurrentTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatClockIO, "getPOSIXTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatClockIO, "getCPUTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatNetworkIO, "socket", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "connect", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "getAddrInfo", "DNS lookups are IO; resolve hosts outside the splice")
  , (CatNetworkIO, "simpleHttp", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatProcessIO, "readProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "callProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "readCreateProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "createProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "getProcessID", "process probes are IO; fix the answer at the splice site")
  , (CatForeignPtr, "Foreign.Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "Foreign.ForeignPtr", "finalizers run IO; use pure values")
  , (CatForeignPtr, "Foreign.StablePtr", "stable pointers pin host objects; use pure values")
  , (CatForeignPtr, "StaticPtr", "static pointers need linker-backed code addresses; use pure values")
  , (CatForeignPtr, "Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "FunPtr", "function pointers are native code addresses; use pure values")
  , (CatForeignPtr, "Addr#", "raw addresses are target-specific; use pure values")
  , (CatStorable, "Storable", "Storable describes host memory layout; use platform-independent encodings")
  , (CatStorable, "sizeOf", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , (CatStorable, "alignment", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , (CatStorable, "peek", "memory reads are IO and layout-dependent; use pure values")
  , (CatStorable, "poke", "memory writes are IO and layout-dependent; use pure values")
  , (CatStorable, "peekByteOff", "memory reads are IO and layout-dependent; use pure values")
  , (CatStorable, "pokeByteOff", "memory writes are IO and layout-dependent; use pure values")
  , (CatWordSizeProbe, "bitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "bitSizeMaybe", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "finiteBitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "wordSizeAsInt", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "intSizeInBits", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatEndiannessProbe, "getSystemEndianness", "endianness probes are target-specific; PureTH uses fixed little-endian abstract semantics")
  , (CatEndiannessProbe, "targetByteOrder", "endianness probes are target-specific; PureTH uses fixed little-endian abstract semantics")
  , (CatSystemInfo, "System.Info.os", "host OS probes are target-specific; write platform-independent splices")
  , (CatRunIO, "realWorld#", "unboxed state tokens thread effects; express the splice as a pure expression")
  , (CatSystemInfo, "System.Info.arch", "host arch probes are target-specific; write platform-independent splices")
  , (CatSystemInfo, "System.Info.compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatSystemInfo, "compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatIservRpc, "iserv", "external interpreter round-trips are forbidden; evaluation stays inside BCOv2")
  , (CatIservRpc, "dlopen", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatIservRpc, "dlsym", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatUnsafePerform, "unsafePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupablePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeInterleaveIO", "lazy IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupableInterleaveIO", "lazy dup IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "noDuplicate", "evaluation-order forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "noDuplicate#", "evaluation-order forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeCoerce", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeCoerce#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatRunIO, "IO", "the IO type escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "GHC.IO", "the IO implementation escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "System.IO", "the IO implementation escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "RealWorld", "unboxed state tokens thread effects; express the splice as a pure expression")
  , (CatForeignImport, "ccall", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatForeignImport, "stdcall", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatRunIO, "performGC", "explicit collection is a host effect; express the splice as a pure expression")
  , (CatForeignPtr, "mkWeak", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "mkWeak#", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "StablePtr", "stable pointers pin host objects; use pure values")
  , (CatRunIO, "MutVar#", "mutable references are host effects; use pure values")
  , (CatRunIO, "MVar#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "TVar#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "fork#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "throw#", "exceptions are host effects; use total pure code")
  , (CatRunIO, "catch#", "exceptions are host effects; use total pure code")
  , (CatRunIO, "evaluate", "forcing IO values is a host effect; use pure values")
  , (CatUnsafePerform, "unsafeFixIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeEquality#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "reallyUnsafePtrEquality#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatRunIO, "throwIO", "exceptions are host effects; use total pure code")
  , (CatRunIO, "forkIO", "threads are host effects; express the splice as a pure expression")
  , (CatRunIO, "threadDelay", "timing hosts are nondeterministic; express the splice as a pure expression")
  , (CatRunIO, "exitWith", "process exit is a host effect; return the splice value instead")
  , (CatRunIO, "newIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "readIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "writeIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "modifyIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "modifyIORef'", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicModifyIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicModifyIORef'", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicWriteIORef", "mutable references are host effects; use pure values")
  , (CatFileIO, "removeFile", "file deletes are IO; compute the output set outside the splice")
  , (CatFileIO, "renameFile", "file moves are IO; compute the output set outside the splice")
  , (CatFileIO, "copyFile", "file copies are IO; inline the content instead")
  , (CatFileIO, "removePathForcibly", "file deletes are IO; compute the output set outside the splice")
  , (CatDirIO, "removeDirectory", "directory writes are IO; create outputs outside the splice")
  , (CatDirIO, "getTemporaryDirectory", "host layout probes are IO; pass paths in explicitly")
  , (CatDirIO, "canonicalizePath", "host layout probes are IO; pass paths in explicitly")
  , (CatDirIO, "makeAbsolute", "host layout probes are IO; pass paths in explicitly")
  , (CatEnvIO, "getArgs", "argument probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "getProgName", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "unsetEnv", "environment effects are IO; configure the build outside the splice")
  , (CatEnvIO, "findExecutable", "PATH probes are IO; pass paths in explicitly")
  , (CatNetworkIO, "getHostName", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatProcessIO, "rawSystem", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "spawnProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatForeignPtr, "touch#", "weak-pointer lifetimes are host effects; use pure values")
  , (CatForeignPtr, "deRefWeak#", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "finalizeWeak#", "finalizers run IO; use pure values")
  , (CatFileIO, "putStrLn", "console output is IO; return the content as a quotation")
  , (CatFileIO, "hPutStrLn", "handle writes are IO; return the content as a quotation")
  , (CatFileIO, "getLine", "stdin reads are IO; pass input in explicitly")
  , (CatFileIO, "openBinaryFile", "binary file reads are IO; inline the content instead")
  , (CatFileIO, "withBinaryFile", "binary file handles are IO; inline the content instead")
  , (CatFileIO, "createTempFile", "temporary files require filesystem access; compute the content purely")
  , (CatDirIO, "createTempDirectory", "temporary directories require filesystem access; create outputs outside the splice")
  , (CatProcessIO, "system", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "callCommand", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "spawnCommand", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "readCreateProcessWithExitCode", "subprocesses are forbidden in splices; compute the value purely")
  , (CatRunIO, "exitFailure", "process exit is a host effect; return the splice value instead")
  , (CatRunIO, "exitSuccess", "process exit is a host effect; return the splice value instead")
  , (CatForeignPtr, "withForeignPtr", "foreign-pointer actions are host effects; use pure values")
  , (CatForeignPtr, "newForeignPtr", "foreign-pointer allocation is a host effect; use pure values")
  , (CatForeignPtr, "mallocForeignPtr", "foreign-pointer allocation is a host effect; use pure values")
  , (CatForeignPtr, "addForeignPtrFinalizer", "finalizers run IO; use pure values")
  , (CatForeignPtr, "castPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "nullPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "plusPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "mallocBytes", "host allocation is an effect; use pure values")
  , (CatForeignPtr, "allocaBytes", "host stack allocation is an effect; use pure values")
  , (CatForeignPtr, "peekArray", "memory reads are IO and layout-dependent; use pure values")
  , (CatForeignPtr, "pokeArray", "memory writes are IO and layout-dependent; use pure values")
  , (CatForeignPtr, "CString", "raw C strings are host memory; use pure Haskell strings")
  , (CatForeignImport, "capi", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatForeignImport, "javascript", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatNetworkIO, "bind", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "listen", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "accept", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "send", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "sendTo", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "recv", "network reads are IO; fetch inputs before expansion")
  , (CatNetworkIO, "recvFrom", "network reads are IO; fetch inputs before expansion")
  , (CatNetworkIO, "getNameInfo", "DNS lookups are IO; resolve hosts outside the splice")
  , (CatNetworkIO, "getPeerName", "network probes are IO; fetch inputs before expansion")
  , (CatNetworkIO, "inet_addr", "network address conversion is host-specific IO; fetch inputs before expansion")
  , (CatNetworkIO, "runTCPServer", "network servers are forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "runTCPClient", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "httpLBS", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "connectTo", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "Network.Socket", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "setSocketOption", "network configuration is IO; fetch inputs before expansion")
  , (CatEnvIO, "getExecutablePath", "host layout probes are IO; pass paths in explicitly")
  , (CatEnvIO, "System.Posix.Env", "environment probes are IO; pass configuration in explicitly")
  , (CatFileIO, "getModificationTime", "filesystem probes are IO; fix the answer at the splice site")
  , (CatFileIO, "getAccessTime", "filesystem probes are IO; fix the answer at the splice site")
  , (CatClockIO, "getMonotonicTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatSystemInfo, "os", "host OS probes are target-specific; write platform-independent splices")
  , (CatSystemInfo, "arch", "host arch probes are target-specific; write platform-independent splices")
  , (CatSystemInfo, "compilerName", "toolchain probes are target-specific; pin versions outside the splice")
  ]

-- | Banned raw-text substrings: @(category, substring, remediation)@.
-- These catch what name resolution cannot: string-embedded primop
-- invocations, @iserv@ RPC markers, and impure operation spellings in
-- raw quote bodies and pragmas. The table mirrors 'bannedNames' so
-- every statically refused symbol is also refused inside quotes; the
-- two @foreign@ spellings live in 'scanForeignSpelling' instead, which
-- additionally matches them across arbitrary blank separation.
bannedSubstrings :: [(ImpurityCategory, String, String)]
bannedSubstrings =
  [ (CatRunIO, "runIO", "runIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , (CatRunIO, "qRunIO", "qRunIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , (CatRunIO, "runQ", "runQ escapes the quotation context; keep splices inside a single quotation")
  , (CatRunIO, "qAddModFinalizer", "module finalizers schedule arbitrary Q after typechecking; inline the declarations instead")
  , (CatFileIO, "qAddDependentFile", "file dependencies require filesystem access; inline the content instead")
  , (CatFileIO, "qAddTempFile", "temporary files require filesystem access; compute the content purely")
  , (CatFileIO, "qAddForeignFilePath", "foreign file paths require filesystem access; link the object outside the splice")
  , (CatFileIO, "qAddCorePlugin", "compiler plugins are host toolchain effects; disable plugin loading in splices")
  , (CatFileIO, "readFile", "file reads are IO; inline the content instead")
  , (CatFileIO, "writeFile", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "appendFile", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "withFile", "file handles are IO; inline the content instead")
  , (CatFileIO, "openFile", "file handles are IO; inline the content instead")
  , (CatFileIO, "hGetContents", "file reads are IO; inline the content instead")
  , (CatFileIO, "hPutStr", "file writes are IO; return the content as a quotation")
  , (CatFileIO, "doesFileExist", "filesystem probes are IO; fix the answer at the splice site")
  , (CatFileIO, "getFileSize", "filesystem probes are IO; fix the answer at the splice site")
  , (CatFileIO, "getDirectoryContents", "directory reads are IO; enumerate inputs outside the splice")
  , (CatDirIO, "createDirectory", "directory writes are IO; create outputs outside the splice")
  , (CatDirIO, "doesDirectoryExist", "filesystem probes are IO; fix the answer at the splice site")
  , (CatDirIO, "listDirectory", "directory reads are IO; enumerate inputs outside the splice")
  , (CatDirIO, "getCurrentDirectory", "working-directory probes are IO; pass paths in explicitly")
  , (CatDirIO, "setCurrentDirectory", "working-directory effects are IO; pass paths in explicitly")
  , (CatEnvIO, "getEnv", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "lookupEnv", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "getEnvironment", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "setEnv", "environment effects are IO; configure the build outside the splice")
  , (CatClockIO, "getCurrentTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatClockIO, "getPOSIXTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatClockIO, "getCPUTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatNetworkIO, "socket", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "connect", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "getAddrInfo", "DNS lookups are IO; resolve hosts outside the splice")
  , (CatNetworkIO, "simpleHttp", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatProcessIO, "readProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "callProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "readCreateProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "createProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "getProcessID", "process probes are IO; fix the answer at the splice site")
  , (CatForeignPtr, "Foreign.Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "Foreign.ForeignPtr", "finalizers run IO; use pure values")
  , (CatForeignPtr, "Foreign.StablePtr", "stable pointers pin host objects; use pure values")
  , (CatForeignPtr, "StaticPtr", "static pointers need linker-backed code addresses; use pure values")
  , (CatForeignPtr, "Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "FunPtr", "function pointers are native code addresses; use pure values")
  , (CatForeignPtr, "Addr#", "raw addresses are target-specific; use pure values")
  , (CatStorable, "Storable", "Storable describes host memory layout; use platform-independent encodings")
  , (CatStorable, "sizeOf", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , (CatStorable, "alignment", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , (CatStorable, "peek", "memory reads are IO and layout-dependent; use pure values")
  , (CatStorable, "poke", "memory writes are IO and layout-dependent; use pure values")
  , (CatStorable, "peekByteOff", "memory reads are IO and layout-dependent; use pure values")
  , (CatStorable, "pokeByteOff", "memory writes are IO and layout-dependent; use pure values")
  , (CatWordSizeProbe, "bitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "bitSizeMaybe", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "finiteBitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "wordSizeAsInt", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatWordSizeProbe, "intSizeInBits", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , (CatEndiannessProbe, "getSystemEndianness", "endianness probes are target-specific; PureTH uses fixed little-endian abstract semantics")
  , (CatEndiannessProbe, "targetByteOrder", "endianness probes are target-specific; PureTH uses fixed little-endian abstract semantics")
  , (CatSystemInfo, "System.Info", "host toolchain probes are target-specific; write platform-independent splices")
  , (CatRunIO, "realWorld#", "unboxed state tokens thread effects; express the splice as a pure expression")
  , (CatSystemInfo, "compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatIservRpc, "iserv", "external interpreter round-trips are forbidden; evaluation stays inside BCOv2")
  , (CatIservRpc, "dlopen", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatIservRpc, "dlsym", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatUnsafePerform, "unsafePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupablePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeInterleaveIO", "lazy IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupableInterleaveIO", "lazy dup IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "noDuplicate", "evaluation-order forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "noDuplicate#", "evaluation-order forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeCoerce", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeCoerce#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatRunIO, "IO", "the IO type escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "GHC.IO", "the IO implementation escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "System.IO", "the IO implementation escapes the hermetic boundary; express the splice as a pure expression")
  , (CatRunIO, "RealWorld", "unboxed state tokens thread effects; express the splice as a pure expression")
  , (CatForeignImport, "ccall", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatForeignImport, "stdcall", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatRunIO, "performGC", "explicit collection is a host effect; express the splice as a pure expression")
  , (CatForeignPtr, "mkWeak", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "mkWeak#", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "StablePtr", "stable pointers pin host objects; use pure values")
  , (CatRunIO, "MutVar#", "mutable references are host effects; use pure values")
  , (CatRunIO, "MVar#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "TVar#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "fork#", "concurrency primitives are host effects; use pure values")
  , (CatRunIO, "throw#", "exceptions are host effects; use total pure code")
  , (CatRunIO, "catch#", "exceptions are host effects; use total pure code")
  , (CatRunIO, "evaluate", "forcing IO values is a host effect; use pure values")
  , (CatUnsafePerform, "unsafeFixIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeEquality#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "reallyUnsafePtrEquality#", "representation forgery escapes the hermetic boundary; express the splice purely")
  , (CatRunIO, "throwIO", "exceptions are host effects; use total pure code")
  , (CatRunIO, "forkIO", "threads are host effects; express the splice as a pure expression")
  , (CatRunIO, "threadDelay", "timing hosts are nondeterministic; express the splice as a pure expression")
  , (CatRunIO, "exitWith", "process exit is a host effect; return the splice value instead")
  , (CatRunIO, "newIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "readIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "writeIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "modifyIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "modifyIORef'", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicModifyIORef", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicModifyIORef'", "mutable references are host effects; use pure values")
  , (CatRunIO, "atomicWriteIORef", "mutable references are host effects; use pure values")
  , (CatFileIO, "removeFile", "file deletes are IO; compute the output set outside the splice")
  , (CatFileIO, "renameFile", "file moves are IO; compute the output set outside the splice")
  , (CatFileIO, "copyFile", "file copies are IO; inline the content instead")
  , (CatFileIO, "removePathForcibly", "file deletes are IO; compute the output set outside the splice")
  , (CatDirIO, "removeDirectory", "directory writes are IO; create outputs outside the splice")
  , (CatDirIO, "getTemporaryDirectory", "host layout probes are IO; pass paths in explicitly")
  , (CatDirIO, "canonicalizePath", "host layout probes are IO; pass paths in explicitly")
  , (CatDirIO, "makeAbsolute", "host layout probes are IO; pass paths in explicitly")
  , (CatEnvIO, "getArgs", "argument probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "getProgName", "environment probes are IO; pass configuration in explicitly")
  , (CatEnvIO, "unsetEnv", "environment effects are IO; configure the build outside the splice")
  , (CatEnvIO, "findExecutable", "PATH probes are IO; pass paths in explicitly")
  , (CatNetworkIO, "getHostName", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatProcessIO, "rawSystem", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "spawnProcess", "subprocesses are forbidden in splices; compute the value purely")
  , (CatForeignPtr, "touch#", "weak-pointer lifetimes are host effects; use pure values")
  , (CatForeignPtr, "deRefWeak#", "weak pointers pin host objects; use pure values")
  , (CatForeignPtr, "finalizeWeak#", "finalizers run IO; use pure values")
  , (CatFileIO, "putStrLn", "console output is IO; return the content as a quotation")
  , (CatFileIO, "hPutStrLn", "handle writes are IO; return the content as a quotation")
  , (CatFileIO, "getLine", "stdin reads are IO; pass input in explicitly")
  , (CatFileIO, "openBinaryFile", "binary file reads are IO; inline the content instead")
  , (CatFileIO, "withBinaryFile", "binary file handles are IO; inline the content instead")
  , (CatFileIO, "createTempFile", "temporary files require filesystem access; compute the content purely")
  , (CatDirIO, "createTempDirectory", "temporary directories require filesystem access; create outputs outside the splice")
  , (CatProcessIO, "system", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "callCommand", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "spawnCommand", "subprocesses are forbidden in splices; compute the value purely")
  , (CatProcessIO, "readCreateProcessWithExitCode", "subprocesses are forbidden in splices; compute the value purely")
  , (CatRunIO, "exitFailure", "process exit is a host effect; return the splice value instead")
  , (CatRunIO, "exitSuccess", "process exit is a host effect; return the splice value instead")
  , (CatForeignPtr, "withForeignPtr", "foreign-pointer actions are host effects; use pure values")
  , (CatForeignPtr, "newForeignPtr", "foreign-pointer allocation is a host effect; use pure values")
  , (CatForeignPtr, "mallocForeignPtr", "foreign-pointer allocation is a host effect; use pure values")
  , (CatForeignPtr, "addForeignPtrFinalizer", "finalizers run IO; use pure values")
  , (CatForeignPtr, "castPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "nullPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "plusPtr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , (CatForeignPtr, "mallocBytes", "host allocation is an effect; use pure values")
  , (CatForeignPtr, "allocaBytes", "host stack allocation is an effect; use pure values")
  , (CatForeignPtr, "peekArray", "memory reads are IO and layout-dependent; use pure values")
  , (CatForeignPtr, "pokeArray", "memory writes are IO and layout-dependent; use pure values")
  , (CatForeignPtr, "CString", "raw C strings are host memory; use pure Haskell strings")
  , (CatForeignImport, "capi", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatForeignImport, "javascript", "foreign calling conventions are host effects; express the computation in pure Haskell")
  , (CatNetworkIO, "bind", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "listen", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "accept", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "send", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "sendTo", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "recv", "network reads are IO; fetch inputs before expansion")
  , (CatNetworkIO, "recvFrom", "network reads are IO; fetch inputs before expansion")
  , (CatNetworkIO, "getNameInfo", "DNS lookups are IO; resolve hosts outside the splice")
  , (CatNetworkIO, "getPeerName", "network probes are IO; fetch inputs before expansion")
  , (CatNetworkIO, "inet_addr", "network address conversion is host-specific IO; fetch inputs before expansion")
  , (CatNetworkIO, "runTCPServer", "network servers are forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "runTCPClient", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "httpLBS", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "connectTo", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "Network.Socket", "network access is forbidden in splices; fetch inputs before expansion")
  , (CatNetworkIO, "setSocketOption", "network configuration is IO; fetch inputs before expansion")
  , (CatEnvIO, "getExecutablePath", "host layout probes are IO; pass paths in explicitly")
  , (CatEnvIO, "System.Posix.Env", "environment probes are IO; pass configuration in explicitly")
  , (CatFileIO, "getModificationTime", "filesystem probes are IO; fix the answer at the splice site")
  , (CatFileIO, "getAccessTime", "filesystem probes are IO; fix the answer at the splice site")
  , (CatClockIO, "getMonotonicTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , (CatSystemInfo, "compilerName", "toolchain probes are target-specific; pin versions outside the splice")
  ]

-- | Scan one dynamic service name (primop, import, or foreign service)
-- observed on the evaluation path. Membership probes use precomputed
-- 'Set's (O(log N)) instead of linear 'elem' scans.
scanServiceNameD :: Ctx -> String -> [ImpurityDiagnosis] -> [ImpurityDiagnosis]
scanServiceNameD ctx svc acc
  | S.member svc purePrimopSet = acc
  | S.member svc pureServiceSet = acc
  | S.member (baseService svc) purePrimopSet = acc
  | S.member (baseService svc) pureServiceSet = acc
  | otherwise = refuse ctx (classifyService svc) svc (remedyFor svc) : acc

-- | Final dot-segment of a (possibly module-qualified) trace name:
-- @GHC.Prim.plusInt64#@ denotes the same pure primop as
-- @plusInt64@ with its @#@ spelling, so qualification alone must
-- not turn a pure service into a refusal.
baseService :: String -> String
baseService s = reverse (takeWhile (/= '.') (reverse s))

-- | Pure primops as a precomputed 'Set': one CAF build, O(log N)
-- probes. The exported 'purePrimops' list keeps byte-identical
-- contents and order.
purePrimopSet :: S.Set String
purePrimopSet = S.fromList purePrimops

-- | Pure services as a precomputed 'Set' (same contract as
-- 'purePrimopSet' for the exported 'pureServices' list).
pureServiceSet :: S.Set String
pureServiceSet = S.fromList pureServices

-- | Classify a refused dynamic service name into its gate category.
classifyService :: String -> ImpurityCategory
classifyService s
  | "iserv" `isInfixOf` s = CatIservRpc
  | "dlopen" `isInfixOf` s || "dlsym" `isInfixOf` s = CatIservRpc
  | "qAddForeignFilePath" `isInfixOf` s = CatFileIO
  | "foreign" `isInfixOf` s || "Foreign" `isInfixOf` s = CatForeignImport
  | "Storable" `isInfixOf` s || "sizeOf" `isInfixOf` s || "alignment" `isInfixOf` s
    || "peek" `isInfixOf` s || "poke" `isInfixOf` s = CatStorable
  | "ccall" `isInfixOf` s || "stdcall" `isInfixOf` s = CatForeignImport
  | "mkWeak" `isInfixOf` s || "StablePtr" `isInfixOf` s = CatForeignPtr
  | "getHostName" `isInfixOf` s || "getAddrInfo" `isInfixOf` s
    || "socket" `isInfixOf` s || "Socket" `isInfixOf` s || "connect" `isInfixOf` s
    || "TCP" `isInfixOf` s || "getNameInfo" `isInfixOf` s || "inet_addr" `isInfixOf` s
    || "httpLBS" `isInfixOf` s = CatNetworkIO
  | "Ptr" `isInfixOf` s || "Addr" `isInfixOf` s = CatForeignPtr
  | "bitSize" `isInfixOf` s || "wordSize" `isInfixOf` s = CatWordSizeProbe
  | "Endian" `isInfixOf` s || "ByteOrder" `isInfixOf` s = CatEndiannessProbe
  | "System.Info" `isInfixOf` s = CatSystemInfo
  | "MutVar" `isInfixOf` s || "ByteArray" `isInfixOf` s || "IORef" `isInfixOf` s
    || "MVar" `isInfixOf` s || "TVar" `isInfixOf` s
    || "STM" `isInfixOf` s || "fork" `isInfixOf` s
    || "catch" `isInfixOf` s || "mask" `isInfixOf` s
    || "throw" `isInfixOf` s = CatRunIO
  | "unsafePerformIO" `isInfixOf` s || "unsafeDupablePerformIO" `isInfixOf` s
    || "unsafeInterleaveIO" `isInfixOf` s || "unsafeFixIO" `isInfixOf` s
    || "unsafeDupableInterleaveIO" `isInfixOf` s
    || "noDuplicate" `isInfixOf` s || "unsafeCoerce" `isInfixOf` s
    || "unsafeEquality" `isInfixOf` s =
      CatUnsafePerform
  | otherwise = CatRunIO

-- | Remediation for a refused dynamic service name.
remedyFor :: String -> String
remedyFor s = "service `" ++ s ++ "` is not in the pure reference profile; express the splice with pure integer arithmetic"

-- | Primops in the pure reference profile (fixed 64-bit semantics).
purePrimops :: [String]
purePrimops =
  [ "+#", "-#", "*#", "quotInt#", "remInt#", "and#", "or#", "xor#"
  , "uncheckedShiftL#", "uncheckedShiftRL#", "uncheckedShiftRA#"
  , "negateInt#", "not#", "==#", "/=#", "<#", "<=#", ">#", ">=#"
  , "plusWord#", "subWord#", "mulWord#", "quotWord#", "remWord#"
  , "plusInt64#", "subInt64#", "mulInt64#", "quotInt64#", "remInt64#"
  , "plusWord64#", "subWord64#", "mulWord64#", "quotWord64#", "remWord64#"
  , "and64#", "or64#", "xor64#", "narrow8Word#", "narrow16Word#"
  , "narrow32Word#", "eqWord#", "neWord#", "ltWord#", "leWord#"
  , "gtWord#", "geWord#", "eqInt64#", "neInt64#", "ltInt64#", "leInt64#"
  , "gtInt64#", "geInt64#", "eqWord64#", "neWord64#", "ltWord64#"
  , "leWord64#", "gtWord64#", "geWord64#", "quotRemInt#", "quotRemWord#"
  , "popCnt#", "clz#", "clzWord#", "ctz#", "ctzWord#", "ord#", "chr#"
  , "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#"
  ]

-- | Named services in the pure reference profile.
pureServices :: [String]
pureServices = ["maskInt"]
