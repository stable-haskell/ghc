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
  , checkEvalTrace
  , gatePassed
  , renderDiagnosis
  , isSandboxedDepPath
  , stripSandboxedDeps
  , purePrimops
  , pureServices
  ) where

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

-- | Check one splice expression (static scan).
checkExp :: (Int, Int) -> Exp -> GateResult
checkExp ctx e = collect (scanExp ctx e)

-- | Check one declaration (static scan).
checkDec :: (Int, Int) -> Dec -> GateResult
checkDec ctx d = collect (scanDec ctx d)

-- | Check a declaration group (static scan).
checkDecs :: (Int, Int) -> [Dec] -> GateResult
checkDecs ctx ds = collect (concatMap (scanDec ctx) ds)

-- | Check one type (static scan).
checkType :: (Int, Int) -> Type -> GateResult
checkType ctx t = collect (scanType ctx t)

-- | Check one pattern (static scan).
checkPat :: (Int, Int) -> Pat -> GateResult
checkPat ctx p = collect (scanPat ctx p)

-- | Check a whole parsed splice unit, including raw quote bodies.
checkSpliceUnit :: (Int, Int) -> SpliceUnit -> GateResult
checkSpliceUnit ctx u = collect (scanUnit ctx u)

-- | Check a dynamic evaluation trace: primop, import, and service names
-- observed while lowering or interpreting a splice. Any banned service
-- fails closed even if the static AST scan could not see it.
checkEvalTrace :: (Int, Int) -> [String] -> GateResult
checkEvalTrace ctx names = collect (concatMap (scanServiceName ctx) names)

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

-- | Scan an expression.
scanExp :: Ctx -> Exp -> [ImpurityDiagnosis]
scanExp ctx e = case e of
  AppE (VarE n) (LitE (StringL p))
    | isDepFileName (renderName n) ->
        if isSandboxedDepPath p
          then []
          else [refuse ctx CatFileIO "qAddDependentFile" "out-of-sandbox dependency paths escape the hermetic build graph; depend only on in-project relative paths"]
  VarE n -> scanName ctx n
  ConE n -> scanName ctx n
  LitE _ -> []
  AppE f x -> scanExp ctx f ++ scanExp ctx x
  AppTypeE f t -> scanExp ctx f ++ scanType ctx t
  InfixE ml o mr ->
    maybe [] (scanExp ctx) ml ++ scanExp ctx o ++ maybe [] (scanExp ctx) mr
  UInfixE a o b -> scanExp ctx a ++ scanExp ctx o ++ scanExp ctx b
  ParensE x -> scanExp ctx x
  LamE ps b -> concatMap (scanPat ctx) ps ++ scanExp ctx b
  LamCaseE cs -> concatMap (scanClause ctx) cs
  TupE xs -> concatMap (maybe [] (scanExp ctx)) xs
  UnboxedTupE xs -> concatMap (maybe [] (scanExp ctx)) xs
  UnboxedSumE x _ _ -> scanExp ctx x
  ListE xs -> concatMap (scanExp ctx) xs
  SigE x t -> scanExp ctx x ++ scanType ctx t
  LetE ds b -> concatMap (scanDec ctx) ds ++ scanExp ctx b
  CaseE s ms -> scanExp ctx s ++ concatMap (scanMatch ctx) ms
  CondE c t f -> scanExp ctx c ++ scanExp ctx t ++ scanExp ctx f
  MultiIfE gs -> concatMap (\(g, x) -> scanGuard ctx g ++ scanExp ctx x) gs
  DoE ss -> concatMap (scanStmt ctx) ss
  CompE ss -> concatMap (scanStmt ctx) ss
  ArithSeqE r -> scanRange ctx r
  TExpE x -> scanExp ctx x
  SpliceE _ _ x -> scanExp ctx x
  QuoteE _ raw -> scanRaw ctx raw
  QuasiE q raw -> scanQuasi ctx q ++ scanRaw ctx raw

-- | Scan a statement.
scanStmt :: Ctx -> Stmt -> [ImpurityDiagnosis]
scanStmt ctx s = case s of
  BindS p x -> scanPat ctx p ++ scanExp ctx x
  LetS ds -> concatMap (scanDec ctx) ds
  NoBindS x -> scanExp ctx x
  ParS xss -> concatMap (concatMap (scanStmt ctx)) xss

-- | Scan an arithmetic sequence.
scanRange :: Ctx -> Range -> [ImpurityDiagnosis]
scanRange ctx r = case r of
  FromR x -> scanExp ctx x
  FromThenR x y -> scanExp ctx x ++ scanExp ctx y
  FromToR x y -> scanExp ctx x ++ scanExp ctx y
  FromThenToR x y z -> scanExp ctx x ++ scanExp ctx y ++ scanExp ctx z

-- | Scan a pattern.
scanPat :: Ctx -> Pat -> [ImpurityDiagnosis]
scanPat ctx p = case p of
  LitP _ -> []
  VarP n -> scanName ctx n
  WildP -> []
  TupP ps -> concatMap (scanPat ctx) ps
  UnboxedTupP ps -> concatMap (scanPat ctx) ps
  UnboxedSumP x _ _ -> scanPat ctx x
  ConP n ps -> scanName ctx n ++ concatMap (scanPat ctx) ps
  InfixP a n b -> scanPat ctx a ++ scanName ctx n ++ scanPat ctx b
  UInfixP a n b -> scanPat ctx a ++ scanName ctx n ++ scanPat ctx b
  ParensP x -> scanPat ctx x
  TildeP x -> scanPat ctx x
  BangP x -> scanPat ctx x
  AsP n x -> scanName ctx n ++ scanPat ctx x
  RecP n fs -> scanName ctx n ++ concatMap (\(FieldPat _ q) -> scanPat ctx q) fs
  ListP ps -> concatMap (scanPat ctx) ps
  SigP x t -> scanPat ctx x ++ scanType ctx t
  ViewP x q -> scanExp ctx x ++ scanPat ctx q
  TypeP t -> scanType ctx t

-- | Scan a type.
scanType :: Ctx -> Type -> [ImpurityDiagnosis]
scanType ctx t = case t of
  ForallT _ cx x -> concatMap (scanType ctx) cx ++ scanType ctx x
  AppT f x -> scanType ctx f ++ scanType ctx x
  SigT x k -> scanType ctx x ++ scanType ctx k
  VarT n -> scanName ctx n
  ConT n -> scanName ctx n
  PromotedT n -> scanName ctx n
  TupleT _ -> []
  UnboxedTupleT _ -> []
  UnboxedSumT _ -> []
  ArrowT -> []
  EqualityT -> []
  ListT -> []
  PromotedTupleT _ -> []
  PromotedNilT -> []
  PromotedConsT -> []
  StarT -> []
  ConstraintT -> []
  LitT _ -> []
  WildCardT -> []
  InfixT a n b -> scanType ctx a ++ scanName ctx n ++ scanType ctx b
  UInfixT a n b -> scanType ctx a ++ scanName ctx n ++ scanType ctx b
  ParensT x -> scanType ctx x
  AppKindT x k -> scanType ctx x ++ scanType ctx k
  ImplicitParamT _ x -> scanType ctx x

-- | Scan a declaration.
scanDec :: Ctx -> Dec -> [ImpurityDiagnosis]
scanDec ctx d = case d of
  FunD n cs -> scanName ctx n ++ concatMap (scanClause ctx) cs
  ValD p b ds ->
    scanPat ctx p ++ scanBody ctx b ++ concatMap (scanDec ctx) ds
  DataD cx n _ _ cons ders ->
    concatMap (scanType ctx) cx ++ scanName ctx n
      ++ concatMap (scanCon ctx) cons ++ concatMap (scanDeriv ctx) ders
  NewtypeD cx n _ _ c ders ->
    concatMap (scanType ctx) cx ++ scanName ctx n
      ++ scanCon ctx c ++ concatMap (scanDeriv ctx) ders
  TySynD n _ t -> scanName ctx n ++ scanType ctx t
  ClassD cx n _ _ ds ->
    concatMap (scanType ctx) cx ++ scanName ctx n ++ concatMap (scanDec ctx) ds
  InstanceD _ cx t ds ->
    concatMap (scanType ctx) cx ++ scanType ctx t ++ concatMap (scanDec ctx) ds
  SigD n t -> scanName ctx n ++ scanType ctx t
  KiSigD n t -> scanName ctx n ++ scanType ctx t
  ForeignD f -> scanForeign ctx f
  InfixD _ _ n -> scanName ctx n
  DefaultD ts -> concatMap (scanType ctx) ts
  PragmaD s -> scanRaw ctx s
  DataFamilyD n _ mk ->
    scanName ctx n ++ maybe [] (scanType ctx) mk
  OpenTypeFamilyD t -> scanType ctx t
  ClosedTypeFamilyD t eqs -> scanType ctx t ++ concatMap (scanType ctx) eqs
  PatSynD n p q -> scanName ctx n ++ scanPat ctx p ++ scanPat ctx q
  PatSynSigD n t -> scanName ctx n ++ scanType ctx t
  RoleAnnotD n _ -> scanName ctx n
  StandaloneDerivD _ cx t -> concatMap (scanType ctx) cx ++ scanType ctx t
  DefaultSigD n t -> scanName ctx n ++ scanType ctx t
  TySynEqn _ l r -> scanType ctx l ++ scanType ctx r

-- | Scan a clause.
scanClause :: Ctx -> Clause -> [ImpurityDiagnosis]
scanClause ctx (Clause ps b ds) =
  concatMap (scanPat ctx) ps ++ scanBody ctx b ++ concatMap (scanDec ctx) ds

-- | Scan a case match.
scanMatch :: Ctx -> Match -> [ImpurityDiagnosis]
scanMatch ctx (Match p b ds) =
  scanPat ctx p ++ scanBody ctx b ++ concatMap (scanDec ctx) ds

-- | Scan a body.
scanBody :: Ctx -> Body -> [ImpurityDiagnosis]
scanBody ctx b = case b of
  NormalB x -> scanExp ctx x
  GuardedB gs -> concatMap (\(g, x) -> scanGuard ctx g ++ scanExp ctx x) gs

-- | Scan a guard.
scanGuard :: Ctx -> Guard -> [ImpurityDiagnosis]
scanGuard ctx g = case g of
  NormalG x -> scanExp ctx x
  PatG s -> scanStmt ctx s

-- | Scan a constructor.
scanCon :: Ctx -> Con -> [ImpurityDiagnosis]
scanCon ctx c = case c of
  NormalC n fs -> scanName ctx n ++ concatMap (scanType ctx . snd) fs
  RecC n fs -> scanName ctx n ++ concatMap (\(_, _, t) -> scanType ctx t) fs
  InfixC a n b ->
    scanType ctx (snd a) ++ scanName ctx n ++ scanType ctx (snd b)
  ForallC _ cx k -> concatMap (scanType ctx) cx ++ scanCon ctx k
  GadtC ns fs t ->
    concatMap (scanName ctx) ns
      ++ concatMap (scanType ctx . snd) fs
      ++ scanType ctx t
  RecGadtC ns fs t ->
    concatMap (scanName ctx) ns
      ++ concatMap (\(_, _, u) -> scanType ctx u) fs
      ++ scanType ctx t

-- | Scan a deriving clause.
scanDeriv :: Ctx -> DerivClause -> [ImpurityDiagnosis]
scanDeriv ctx (DerivClause _ cx) = concatMap (scanType ctx) cx

-- | Scan a foreign declaration: always fail closed.
scanForeign :: Ctx -> Foreign -> [ImpurityDiagnosis]
scanForeign ctx f = case f of
  ImportF _ _ _ n _ ->
    [ refuse ctx CatForeignImport ("foreign import " ++ renderName n)
        "PureTH splices cannot import foreign code; express the computation in pure Haskell"
    ]
  ExportF _ _ n _ ->
    [ refuse ctx CatForeignImport ("foreign export " ++ renderName n)
        "PureTH splices cannot export foreign entry points; express the computation in pure Haskell"
    ]

-- | Scan a splice unit, including raw quote bodies.
scanUnit :: Ctx -> SpliceUnit -> [ImpurityDiagnosis]
scanUnit ctx u = case u of
  UnitQuoteExp e -> scanExp ctx e
  UnitQuoteDec ds -> concatMap (scanDec ctx) ds
  UnitQuoteType t -> scanType ctx t
  UnitQuotePat p -> scanPat ctx p
  UnitQuoteTyped e -> scanExp ctx e
  UnitSplice _ e -> scanExp ctx e
  UnitVarQuote n -> scanName ctx n
  UnitTypeQuote n -> scanName ctx n
  UnitQuasi q raw -> scanQuasi ctx q ++ scanRaw ctx raw

-- | Scan a quasi-quoter name: only the blessed pure set is allowed.
scanQuasi :: Ctx -> String -> [ImpurityDiagnosis]
scanQuasi ctx q
  | q `elem` ["sql", "regex", "uri", "fmt"] = []
  | otherwise =
      [ refuse ctx CatRunIO ("quasiquoter " ++ q)
          "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt"
      ]

-- ---------------------------------------------------------------------------
-- Name and raw-text classification
-- ---------------------------------------------------------------------------

-- | Classify one name occurrence.
scanName :: Ctx -> Name -> [ImpurityDiagnosis]
scanName ctx n =
  let s = renderName n
  in scanBannedSymbol ctx s

-- | Raw text scan (quote bodies, pragmas): substring match over the
-- exact author-written source, with sandboxed dependency
-- registrations blanked first ('stripSandboxedDeps'), plus a
-- whitespace-normalised pass so @foreign import@ split across blanks
-- or lines still fails closed ('scanForeignSpelling').
scanRaw :: Ctx -> String -> [ImpurityDiagnosis]
scanRaw ctx raw =
  let clean = stripSandboxedDeps raw
  in concatMap (scanSubstring ctx clean) bannedSubstrings
       ++ scanForeignSpelling ctx clean

-- | Refuse @foreign import@/@foreign export@ under any blank
-- separation inside raw text: the normalised single-blank spelling is
-- matched, so multi-blank and cross-line spellings fail closed exactly
-- like the single-blank form the structured 'ForeignD' scan catches.
-- This owns the two @foreign@ spellings (they are deliberately absent
-- from 'bannedSubstrings' so one occurrence yields one diagnostic).
scanForeignSpelling :: Ctx -> String -> [ImpurityDiagnosis]
scanForeignSpelling ctx clean =
  [ refuse ctx cat sym remedy
  | (cat, sym, remedy) <- foreignSpellings
  , sym `isInfixOf` normalizeBlanks clean
  ]
  where
    foreignSpellings =
      [ (CatForeignImport, "foreign import", "foreign imports are host effects; express the computation in pure Haskell")
      , (CatForeignImport, "foreign export", "foreign exports are host effects; express the computation in pure Haskell")
      ]
    normalizeBlanks = unwords . words

-- | Scan one raw substring hit.
scanSubstring :: Ctx -> String -> (ImpurityCategory, String, String) -> [ImpurityDiagnosis]
scanSubstring ctx raw (cat, sym, remedy)
  | sym `isInfixOf` raw = [refuse ctx cat sym remedy]
  | otherwise = []

-- | Pure substring test (no @Data.List@ dependency).
isInfixOf :: String -> String -> Bool
isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- | Classify a fully rendered name against every banned symbol.
scanBannedSymbol :: Ctx -> String -> [ImpurityDiagnosis]
scanBannedSymbol ctx s = concatMap match bannedNames
  where
    match (cat, sym, remedy)
      | s == sym || (sym ++ ".") `isPrefixOf` s || ("." ++ sym) `isSuffixOf` s = [refuse ctx cat s remedy]
      | otherwise = []
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs
    isSuffixOf suf str = reverse suf `isPrefixOf` reverse str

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
  , (CatSystemInfo, "System.Info.arch", "host arch probes are target-specific; write platform-independent splices")
  , (CatSystemInfo, "System.Info.compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatSystemInfo, "compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatIservRpc, "iserv", "external interpreter round-trips are forbidden; evaluation stays inside BCOv2")
  , (CatIservRpc, "dlopen", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatIservRpc, "dlsym", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatUnsafePerform, "unsafePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupablePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeInterleaveIO", "lazy IO escapes the hermetic boundary; express the splice purely")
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
  , (CatSystemInfo, "compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , (CatIservRpc, "iserv", "external interpreter round-trips are forbidden; evaluation stays inside BCOv2")
  , (CatIservRpc, "dlopen", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatIservRpc, "dlsym", "dynamic loading is a host effect; link libraries outside the splice")
  , (CatUnsafePerform, "unsafePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeDupablePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , (CatUnsafePerform, "unsafeInterleaveIO", "lazy IO escapes the hermetic boundary; express the splice purely")
  ]

-- | Scan one dynamic service name (primop, import, or foreign service)
-- observed on the evaluation path.
scanServiceName :: Ctx -> String -> [ImpurityDiagnosis]
scanServiceName ctx svc
  | svc `elem` purePrimops = []
  | svc `elem` pureServices = []
  | otherwise = [refuse ctx (classifyService svc) svc (remedyFor svc)]
  where
    classifyService s
      | "iserv" `isInfixOf` s = CatIservRpc
      | "dlopen" `isInfixOf` s || "dlsym" `isInfixOf` s = CatIservRpc
      | "qAddForeignFilePath" `isInfixOf` s = CatFileIO
      | "foreign" `isInfixOf` s || "Foreign" `isInfixOf` s = CatForeignImport
      | "Storable" `isInfixOf` s || "sizeOf" `isInfixOf` s || "alignment" `isInfixOf` s
        || "peek" `isInfixOf` s || "poke" `isInfixOf` s = CatStorable
      | "Ptr" `isInfixOf` s || "Addr" `isInfixOf` s = CatForeignPtr
      | "bitSize" `isInfixOf` s || "wordSize" `isInfixOf` s = CatWordSizeProbe
      | "Endian" `isInfixOf` s || "ByteOrder" `isInfixOf` s = CatEndiannessProbe
      | "System.Info" `isInfixOf` s = CatSystemInfo
      | "MutVar" `isInfixOf` s || "ByteArray" `isInfixOf` s
        || "MVar" `isInfixOf` s || "TVar" `isInfixOf` s
        || "STM" `isInfixOf` s || "fork" `isInfixOf` s
        || "catch" `isInfixOf` s || "mask" `isInfixOf` s
        || "throw" `isInfixOf` s = CatRunIO
      | otherwise = CatRunIO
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
