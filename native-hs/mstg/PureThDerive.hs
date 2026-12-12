-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Real-world macro libraries expressed in 'PureTH'.
--
-- All four libraries are pure functions from a 'ReifyEnv' (plus a
-- deterministic splice seed) to Template Haskell AST; they perform no
-- 'IO' and consult no global state:
--
-- * 'makeLenses': record field lenses @(view, set, over)@ triples.
-- * 'deriveJSON': @toJSON@\/@parseJSON@ declarations for simple
--   product and sum types.
-- * 'expandLookupTable': compile-time lookup table expansion.
-- * 'stagedPower' \/ 'stagedPoly': typed @$$(...)@ staged
--   specialization producing multiplication chains.
module PureThDerive
  ( makeLenses
  , deriveJSON
  , deriveJSONWith
  , makePrisms
  , makeClassy
  , FieldModifier (..)
  , SumEncoding (..)
  , JsonOptions (..)
  , defaultJsonOptions
  , applyFieldModifier
  , fieldLabelFor
  , conTagFor
  , sumEncodingKey
  , prismNameFor
  , classyNameFor
  , expandLookupTable
  , stagedPower
  , stagedPoly
  , stringPrimLChecked
  , stringPrimLExp
  , litE
  , tupleSectionExp
  , unboxedTupleExp
  , typedQuoteExp
  , tupleTypeName
  , tupleDataName
  , unboxedTupleTypeName
  , unboxedTupleDataName
  , unboxedSumTypeName
  , gadtDataD
  , doExp
  , returnExp
  , blessedQuasiQuoters
  , expandQuasiQuoter
  , expandQuasiPat
  , DeriveError (..)
  , SpliceLoc (..)
  , defaultSpliceLoc
  , renderSpliceLoc
  , lensTripleFor
  , jsonTagFor
  , expandNestedQuasiLoc
  , expandNestedQuasiPatLoc
  , nestedSeed
  , boundUniques
  , bindersDisjoint
  ) where

import qualified Data.Set as S
import PureThAst
import PureThReify

-- | Macro failures (closed, deterministic).
data DeriveError
  = NotARecord Name
  | NoFields Name
  | NotDerivable Name String
  | EmptyTable
  | NegativePower Int
  | DuplicateLookupKey Integer
  | BlankLookupName
  | DuplicateField Name
  | DuplicateJsonKey String
  deriving (Eq, Show)

-- | First element occurring twice in a list, scanning left to
-- right (the second occurrence is the reported one).
firstDup :: Eq a => [a] -> Maybe a
firstDup = go []
  where
    go _ [] = Nothing
    go seen (x : rest)
      | x `elem` seen = Just x
      | otherwise = go (x : seen) rest

-- | Generate @(viewF, setF, overF)@ triples for every field of a
-- single-constructor record type. @set@ rebuilds the record through
-- its constructor, replacing exactly the target field; @over@ applies
-- a function through @view@ and @set@. Each combinator is a top-level
-- 'FunD' with a matching 'SigD', so the result splices back as
-- ordinary declarations.
makeLenses :: ReifyEnv -> Integer -> Name -> Either DeriveError [Dec]
makeLenses env seed tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotARecord tyName)
  Just e -> case recordCon (tyConDec e) of
    Nothing -> Left (NotARecord tyName)
    Just (_con, []) -> Left (NoFields tyName)
    Just (con, fs) -> case dupFieldOf fs of
      Just bad -> Left (DuplicateField bad)
      Nothing -> Right (concatMap (mkLens con fs) (zip [(0 :: Int) ..] fs))
  where
    mkLens con fs (i, (fieldName, fieldType)) =
      let base = nameBase fieldName
          tag = base ++ show i
          viewN = mkNameQ Nothing ("view" ++ capitalize base)
          setN = mkNameQ Nothing ("set" ++ capitalize base)
          overN = mkNameQ Nothing ("over" ++ capitalize base)
          r = newName seed ("r" ++ tag) 1
          f = newName seed ("f" ++ tag) 2
          x = newName seed ("x" ++ tag) 3
          overE = LamE [VarP f, VarP r]
            (AppE (AppE (VarE setN) (AppE (VarE f) (AppE (VarE viewN) (VarE r)))) (VarE r))
          rebuild xv rv =
            [ if j == i then VarE xv else AppE (VarE fn) (VarE rv)
            | (j, (fn, _)) <- zip [0 ..] fs
            ]
          -- Total strict tail recursion over the rebuild spine (was
          -- a lazy left fold): the application accumulator is forced
          -- at every step, byte-identical output.
          goApp acc [] = acc
          goApp acc (e : rest) =
            let acc' = AppE acc e in acc' `seq` goApp acc' rest
          -- The record type applied to its declared parameters, so
          -- polymorphic records keep their kinds: @Box a@, not @Box@.
          recT = appliedTyCon env tyName
      in [ SigD viewN (arrowT recT fieldType)
         , FunD viewN [Clause [VarP r] (NormalB (AppE (VarE fieldName) (VarE r))) []]
         , SigD setN (arrowT fieldType (arrowT recT recT))
         , FunD setN [Clause [VarP x, VarP r] (NormalB (goApp (ConE con) (rebuild x r))) []]
         , SigD overN (arrowT (arrowT fieldType fieldType) (arrowT recT recT))
         , FunD overN [Clause [VarP f, VarP r] (NormalB overE) []]
         ]


-- | Refuse blank fields and fields whose derived lens names collide
-- (duplicate bases, or bases differing only in first-letter case,
-- e.g. @foo@\/@Foo@ both deriving @viewFoo@), in declaration order.
-- Shared by 'makeLenses' and 'makeClassy' so both derivations refuse
-- exactly the same field sets.
dupFieldOf :: [(Name, Type)] -> Maybe Name
dupFieldOf = goFields [] []
  where
    goFields _ _ [] = Nothing
    goFields seenBases seenDerived ((fname, _) : rest)
      | base == "" || base `elem` seenBases || derived `elem` seenDerived = Just fname
      | otherwise = goFields (base : seenBases) (derived : seenDerived) rest
      where
        base = nameBase fname
        derived = capitalize base

-- | Whether a rendered base is empty or whitespace-only: such a
-- base denotes no source-level identifier, so any derivation that
-- would embed it as a JSON key, lookup function name, or lens
-- fragment refuses fail-closed.
isBlankBaseStr :: String -> Bool
isBlankBaseStr s = all isBlankChar s
  where
    isBlankChar c =
      c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'

-- | The plain (unmodified) JSON tag of one constructor: its base
-- name, or the explicit @unknown@ tag for exotic constructors.
-- Total 'Con' enumeration, mirroring the @toJSON@ encoding in
-- 'deriveJSON' exactly.
plainConTag :: Con -> String
plainConTag c = case c of
  NormalC cn _ -> nameBase cn
  RecC cn _ -> nameBase cn
  InfixC _ _ _ -> "unknown"
  ForallC _ _ _ -> "unknown"
  GadtC _ _ _ -> "unknown"
  RecGadtC _ _ _ -> "unknown"

-- | First refusal for a constructor-tag assignment: a blank tag
-- (a constructor whose base is empty or whitespace-only) emits an
-- empty JSON key, and a repeated tag makes @parseJSON@ ambiguous.
-- Returns the refusal so 'deriveJSON' and 'deriveJSONWith' share
-- one fail-closed rule under their respective tag functions.
jsonTagProblem :: Name -> (Con -> String) -> [Con] -> Maybe DeriveError
jsonTagProblem tyName tagOf cons = case firstBlankTag cons of
  Just _tag -> Just (NotDerivable tyName "blank constructor name")
  Nothing -> case firstDup (map tagOf cons) of
    Just tag -> Just (DuplicateJsonKey tag)
    Nothing -> Nothing
  where
    firstBlankTag [] = Nothing
    firstBlankTag (c : rest)
      | isBlankBaseStr (tagOf c) = Just (tagOf c)
      | otherwise = firstBlankTag rest

-- | Single record constructor of a declaration, if it declares
-- exactly one record constructor: the constructor plus its fields.
recordCon :: Dec -> Maybe (Name, [(Name, Type)])
recordCon d = case d of
  DataD _ _ _ _ [RecC con fs] _ -> Just (con, [(n, t) | (n, _, t) <- fs])
  NewtypeD _ _ _ _ (RecC con fs) _ -> Just (con, [(n, t) | (n, _, t) <- fs])
  -- Total 'Dec' enumeration: every non-single-record shape is not a
  -- record (was a silent catch-all, now compiler-checked against
  -- future 'Dec' extensions).
  DataD _ _ _ _ _ _ -> Nothing
  NewtypeD _ _ _ _ _ _ -> Nothing
  FunD _ _ -> Nothing
  ValD _ _ _ -> Nothing
  TySynD _ _ _ -> Nothing
  ClassD _ _ _ _ _ -> Nothing
  InstanceD _ _ _ _ -> Nothing
  SigD _ _ -> Nothing
  KiSigD _ _ -> Nothing
  ForeignD _ -> Nothing
  InfixD _ _ _ -> Nothing
  DefaultD _ -> Nothing
  PragmaD _ -> Nothing
  DataFamilyD _ _ _ -> Nothing
  OpenTypeFamilyD _ -> Nothing
  ClosedTypeFamilyD _ _ -> Nothing
  PatSynD _ _ _ -> Nothing
  PatSynSigD _ _ -> Nothing
  RoleAnnotD _ _ -> Nothing
  StandaloneDerivD _ _ _ -> Nothing
  DefaultSigD _ _ -> Nothing
  TySynEqn _ _ _ -> Nothing

-- | The type constructor applied to its declared parameters
-- (@Box a@ for @data Box a = ...@, @Payment@ for a monomorphic
-- type, @ConT@ alone for unknown names). Monomorphic types render
-- byte-identically to the old bare 'ConT' form.
appliedTyCon :: ReifyEnv -> Name -> Type
appliedTyCon env tyName = case lookupTyCon env tyName of
  Just e -> goApp (ConT tyName) (map VarT (tyConParams (tyConDec e)))
  Nothing -> ConT tyName
  where
    -- Total strict tail recursion over the parameter spine (was a
    -- lazy left fold): the accumulator is forced at every step,
    -- byte-identical output.
    goApp acc [] = acc
    goApp acc (t : rest) =
      let acc' = AppT acc t in acc' `seq` goApp acc' rest

-- | Declared type parameters of a data or newtype declaration:
-- one traversal collecting plain and kinded binders into two
-- accumulators with a single final splice (the old version filtered
-- the binder list twice). Order is unchanged (plains before kindeds).
tyConParams :: Dec -> [Name]
tyConParams d = case d of
  DataD _ _ bs _ _ _ -> splitBinders bs
  NewtypeD _ _ bs _ _ _ -> splitBinders bs
  -- Total 'Dec' enumeration: every non-data declaration declares no
  -- parameters (was a silent catch-all, now compiler-checked against
  -- future 'Dec' extensions).
  FunD _ _ -> []
  ValD _ _ _ -> []
  TySynD _ _ _ -> []
  ClassD _ _ _ _ _ -> []
  InstanceD _ _ _ _ -> []
  SigD _ _ -> []
  KiSigD _ _ -> []
  ForeignD _ -> []
  InfixD _ _ _ -> []
  DefaultD _ -> []
  PragmaD _ -> []
  DataFamilyD _ _ _ -> []
  OpenTypeFamilyD _ -> []
  ClosedTypeFamilyD _ _ -> []
  PatSynD _ _ _ -> []
  PatSynSigD _ _ -> []
  RoleAnnotD _ _ -> []
  StandaloneDerivD _ _ _ -> []
  DefaultSigD _ _ -> []
  TySynEqn _ _ _ -> []
  where
    splitBinders bs = let (ps, ks) = foldr split ([], []) bs in ps ++ ks
    split (PlainTV n) (ps, ks) = (n : ps, ks)
    split (KindedTV n _) (ps, ks) = (ps, n : ks)

-- | Capitalize a field base name for lens combinator names.
capitalize :: String -> String
capitalize [] = []
capitalize (c : cs) = upperChar c : cs

-- | Uppercase one ASCII letter; anything else passes through.
upperChar :: Char -> Char
upperChar x
  | x >= 'a' && x <= 'z' = toEnum (fromEnum x - 32)
  | otherwise = x

-- | Lowercase one ASCII letter; anything else passes through.
lowerChar :: Char -> Char
lowerChar x
  | x >= 'A' && x <= 'Z' = toEnum (fromEnum x + 32)
  | otherwise = x

-- | Function arrow.
arrowT :: Type -> Type -> Type
arrowT a b = AppT (AppT ArrowT a) b

-- | Derive @toJSON@ and @parseJSON@ declarations for a simple data or
-- newtype declaration. Products become object encodings over the field
-- names; sums become tagged encodings over constructor names.
deriveJSON :: ReifyEnv -> Name -> Either DeriveError [Dec]
deriveJSON env tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotDerivable tyName "unknown type")
  Just e -> case tyConDec e of
    DataD _ _ _ _ cons _ -> deriveFor cons
    NewtypeD _ _ _ _ c _ -> deriveFor [c]
    -- Total 'Dec' enumeration: every non-data declaration is not
    -- derivable (was a silent catch-all, now compiler-checked
    -- against future 'Dec' extensions).
    FunD _ _ -> notData
    ValD _ _ _ -> notData
    TySynD _ _ _ -> notData
    ClassD _ _ _ _ _ -> notData
    InstanceD _ _ _ _ -> notData
    SigD _ _ -> notData
    KiSigD _ _ -> notData
    ForeignD _ -> notData
    InfixD _ _ _ -> notData
    DefaultD _ -> notData
    PragmaD _ -> notData
    DataFamilyD _ _ _ -> notData
    OpenTypeFamilyD _ -> notData
    ClosedTypeFamilyD _ _ -> notData
    PatSynD _ _ _ -> notData
    PatSynSigD _ _ -> notData
    RoleAnnotD _ _ -> notData
    StandaloneDerivD _ _ _ -> notData
    DefaultSigD _ _ -> notData
    TySynEqn _ _ _ -> notData
  where
    notData = Left (NotDerivable tyName "only data and newtype declarations are supported")
    -- Parity with 'deriveJSONWith': blank or repeated plain tags
    -- refuse fail-closed here too, so the default-options derivation
    -- and the plain derivation accept exactly the same types.
    deriveFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = case jsonTagProblem tyName plainConTag cons of
          Just err -> Left err
          Nothing -> Right [toJSONDec cons, parseJSONDec cons]
    toJSONDec cons =
      let n = mkNameQ Nothing "toJSON"
          x = newName 7 "x" 1
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map toJSONMatch cons))) []]
    toJSONMatch c = case c of
      NormalC cn _ -> Match (ConP cn []) (NormalB (LitE (StringL (nameBase cn)))) []
      RecC cn fs -> Match (ConP cn (map (VarP . (\(a, _, _) -> a)) fs)) (NormalB (LitE (StringL (nameBase cn)))) []
      -- Total 'Con' enumeration: exotic constructors encode to the
      -- explicit unknown tag (was a silent catch-all, now
      -- compiler-checked against future 'Con' extensions).
      InfixC _ _ _ -> unknownMatch
      ForallC _ _ _ -> unknownMatch
      GadtC _ _ _ -> unknownMatch
      RecGadtC _ _ _ -> unknownMatch
      where
        unknownMatch = Match WildP (NormalB (LitE (StringL "unknown"))) []
    parseJSONDec cons =
      let n = mkNameQ Nothing "parseJSON"
          x = newName 7 "y" 2
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map parseJSONMatch cons))) []]
    parseJSONMatch c = case c of
      NormalC cn _ -> Match (LitP (StringL (nameBase cn))) (NormalB (ConE cn)) []
      RecC cn _ -> Match (LitP (StringL (nameBase cn))) (NormalB (ConE cn)) []
      -- Total 'Con' enumeration: exotic constructors decode to the
      -- explicit unknown tag (was a silent catch-all, now
      -- compiler-checked against future 'Con' extensions).
      InfixC _ _ _ -> unknownMatch
      ForallC _ _ _ -> unknownMatch
      GadtC _ _ _ -> unknownMatch
      RecGadtC _ _ _ -> unknownMatch
      where
        unknownMatch = Match WildP (NormalB (LitE (StringL "unknown"))) []

-- | Compile-time lookup table expansion: @(key, value)@ pairs become a
-- case function @lookupK k = ...@ over integer keys with a default.
-- An empty function name, a name containing a blank anywhere, or
-- a repeated key refuses fail-closed: a repeated key would make
-- the result depend on match order, and a blank-bearing name
-- denotes no identifier.
expandLookupTable :: Integer -> String -> [(Integer, Integer)] -> Either DeriveError [Dec]
expandLookupTable _ _ [] = Left EmptyTable
expandLookupTable _ funName _
  | null funName || any isBlankChar funName = Left BlankLookupName
  where
    isBlankChar c =
      c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'
expandLookupTable seed funName pairs = case firstDup (map fst pairs) of
  Just key -> Left (DuplicateLookupKey key)
  Nothing -> goExpand seed funName pairs
  where
    goExpand seed' funName' pairs' =
      let n = mkNameQ Nothing funName'
          k = newName seed' "k" 1
          matches = [Match (LitP (IntegerL key)) (NormalB (LitE (IntegerL val))) [] | (key, val) <- pairs']
            ++ [Match WildP (NormalB (LitE (IntegerL 0))) []]
      in Right [FunD n [Clause [VarP k] (NormalB (CaseE (VarE k) matches)) []]]

-- | Blessed pure quasi-quoters: @sql@, @regex@, @uri@, @fmt@.
-- Every other quoter name fails closed in the impurity gate.
blessedQuasiQuoters :: [String]
blessedQuasiQuoters = ["sql", "regex", "uri", "fmt"]

-- | Expand a blessed quasi-quoter body to a pure expression. The
-- expansion only embeds the body as a string literal argument to a
-- named combinator; no IO runs and no external tool is invoked.
expandQuasiQuoter :: String -> String -> Either String Exp
expandQuasiQuoter q raw = case q of
  "sql" -> Right (AppE (VarE (mkNameQ (Just "Database") "query")) (LitE (StringL raw)))
  "regex" -> Right (AppE (VarE (mkNameQ (Just "Text.Regex") "compile")) (LitE (StringL raw)))
  "uri" -> Right (AppE (VarE (mkNameQ (Just "Network.URI") "parseURI")) (LitE (StringL raw)))
  "fmt" -> Right (AppE (VarE (mkNameQ (Just "Text.Fmt") "format")) (LitE (StringL raw)))
  -- Named fallthrough: the quoter-name domain is the unbounded
  -- 'String' space, so no finite enumeration exists; the value is
  -- forwarded to the fail-closed refusal unchanged.
  other -> Left ("unknown quasi-quoter: " ++ other ++ " (use one of sql, regex, uri, fmt)")

-- | Expand a blessed quasi-quoter body in pattern position (the
-- @quotePat@ direction of 'QuasiQuoter'): the pattern matches the
-- literal body text. Like the expression direction this embeds only
-- the author-written body as a string literal, so the expansion is
-- pure, deterministic, and gate-clean; unknown quoters fail closed
-- with the same remediation as 'expandQuasiQuoter'.
expandQuasiPat :: String -> String -> Either String Pat
expandQuasiPat q raw
  | q `elem` blessedQuasiQuoters = Right (LitP (StringL raw))
  | otherwise = Left ("unknown quasi-quoter: " ++ q ++ " (use one of sql, regex, uri, fmt)")

-- | Staged integer power: @stagedPower x n@ unfolds to the typed
-- multiplication chain @x * (x * (... * 1))@ with @n@ factors,
-- wrapped as a typed quotation ready for @$$(...)@ splicing.
stagedPower :: Exp -> Int -> Either DeriveError (Code q Integer)
stagedPower _ n | n < 0 = Left (NegativePower n)
stagedPower x n = Right (Code (TExpE (go n)))
  where
    go 0 = LitE (IntegerL 1)
    go k = InfixE (Just x) (VarE (mkNameQ Nothing "*")) (Just (go (k - 1)))

-- | Staged polynomial specialization: @stagedPoly x coeffs@ unfolds to
-- Horner form @c0 + x * (c1 + x * (...))@ as a typed quotation ready
-- for @$$(...)@ splicing.
stagedPoly :: Exp -> [Integer] -> Either DeriveError (Code q Integer)
stagedPoly _ [] = Left (NotDerivable (mkNameQ Nothing "poly") "empty coefficient list")
stagedPoly x coeffs = Right (Code (TExpE (foldr horner (LitE (IntegerL 0)) coeffs)))
  where
    horner c acc = InfixE (Just (LitE (IntegerL c))) (VarE (mkNameQ Nothing "+")) (Just (InfixE (Just x) (VarE (mkNameQ Nothing "*")) (Just acc)))

-- | Checked 'StringPrimL' construction (the TH_StringPrimL shape):
-- bytes must lie in @[0,255]@, the @Word8@ range. The result is a
-- frozen byte literal (an immutable @Addr\#@ payload in the target
-- program), not a hardware pointer escape, so no 'Addr#' name is
-- ever constructed here. Out-of-range bytes fail closed.
stringPrimLChecked :: [Integer] -> Either DeriveError Lit
stringPrimLChecked bs = case firstBad bs of
  Just b -> Left (NotDerivable (mkNameQ Nothing "stringPrimL")
    ("byte out of range: " ++ show b))
  Nothing -> Right (StringPrimL [toEnum (fromInteger b) | b <- bs])
  where
    firstBad [] = Nothing
    firstBad (b : rest)
      | b < 0 || b > 255 = Just b
      | otherwise = firstBad rest

-- | 'stringPrimLChecked' lifted to an expression.
stringPrimLExp :: [Integer] -> Either DeriveError Exp
stringPrimLExp bs = fmap LitE (stringPrimLChecked bs)

-- | The pure @litE@/@lift@ of a literal: a splice-time literal
-- becomes the literal expression itself, with no evaluation.
litE :: Lit -> Exp
litE = LitE

-- | Tuple-section / unboxed-tuple / typed-quote constructors
-- (the T15843 shapes): holes stay 'Nothing', payloads are data.
tupleSectionExp :: [Maybe Exp] -> Exp
tupleSectionExp = TupE

unboxedTupleExp :: [Maybe Exp] -> Exp
unboxedTupleExp = UnboxedTupE

typedQuoteExp :: Exp -> Exp
typedQuoteExp = TExpE

-- | Tuple / unboxed-tuple / unboxed-sum names (the T24750 shapes):
-- @tupleTypeName 2 = ''(,)@, @unboxedSumTypeName 2 = ''Sum2#@.
-- Arity below 2 denotes no tuple and fails closed.
tupleTypeName :: Int -> Either DeriveError Name
tupleTypeName n = tupleName "(,)" n

tupleDataName :: Int -> Either DeriveError Name
tupleDataName n = tupleName "(,)" n

unboxedTupleTypeName :: Int -> Either DeriveError Name
unboxedTupleTypeName n = unboxedTupleName n

unboxedTupleDataName :: Int -> Either DeriveError Name
unboxedTupleDataName n = unboxedTupleName n

unboxedSumTypeName :: Int -> Either DeriveError Name
unboxedSumTypeName n
  | n < 1 = Left (NotDerivable (mkNameQ Nothing "unboxedSumTypeName")
      ("unboxed sum arity must be positive: " ++ show n))
  | otherwise = Right (mkNameQ Nothing ("Sum" ++ show n ++ "#"))

tupleName :: String -> Int -> Either DeriveError Name
tupleName _ n
  | n < 2 = Left (NotDerivable (mkNameQ Nothing "tupleTypeName")
      ("tuple arity must be at least 2: " ++ show n))
  | otherwise = Right (mkNameQ Nothing ("(" ++ replicate (n - 1) ',' ++ ")"))

unboxedTupleName :: Int -> Either DeriveError Name
unboxedTupleName n
  | n < 2 = Left (NotDerivable (mkNameQ Nothing "unboxedTupleTypeName")
      ("unboxed tuple arity must be at least 2: " ++ show n))
  | otherwise = Right (mkNameQ Nothing
      ("(#" ++ intercalate "," (replicate n "") ++ "#)"))

-- | A GADT declaration in where-syntax form (the T20842 shape):
-- each constructor is @Con :: args -> Ty@.
gadtDataD :: Name -> [(Name, [Type])] -> Dec
gadtDataD ty cons = DataD [] ty [] Nothing
  [ GadtC [cn] [(Bang NoSourceUnpackedness NoSourceStrictness, t) | t <- ts] (ConT ty)
  | (cn, ts) <- cons ] []

-- | @do@ block and @return@ application constructors (the T9022
-- shape): plain expression data, no splice executes here.
doExp :: [Stmt] -> Exp
doExp = DoE

returnExp :: Exp -> Exp
returnExp x = AppE (VarE (mkNameQ Nothing "return")) x

-- ---------------------------------------------------------------------------
-- Slice 6 burndown: source-location preservation and nested hygiene
-- ---------------------------------------------------------------------------
--
-- The burndown universe covers @makeLenses@-style accessor generation,
-- @deriveJSON@-style constructor tags, typed splices, and nested
-- quasiquoters. The helpers below name those shapes exactly (lens
-- triples, constructor tags) and thread the occurrence source span
-- through nested expansion so a span recorded before expansion still
-- identifies the splice after expansion. Hygiene is seed separation:
-- 'nestedSeed' derives a disjoint per-depth seed, and 'bindersDisjoint'
-- witnesses that two expansions never share a 'NameU' unique.

-- | Source span of one splice occurrence, threaded through nested
-- expansion unchanged (the AST itself is position-free by design so
-- that hashing stays platform independent).
data SpliceLoc = SpliceLoc
  { locLine :: Int
  , locCol :: Int
  } deriving (Eq, Ord, Show)

-- | Default occurrence span: the driver reports @(1, 1)@ occurrence sites.
defaultSpliceLoc :: SpliceLoc
defaultSpliceLoc = SpliceLoc 1 1

-- | Render a span as @line:col@ (the impurity-gate diagnostic prefix form).
renderSpliceLoc :: SpliceLoc -> String
renderSpliceLoc (SpliceLoc l c) = show l ++ ":" ++ show c

-- | The @(view, set, over)@ combinator names 'makeLenses' derives for one
-- record field: @view@\/@set@\/@over@ plus the capitalized field base.
-- This is the exact rule the triad pins: the generated 'SigD'\/'FunD'
-- names equal this triple.
lensTripleFor :: Name -> (Name, Name, Name)
lensTripleFor f =
  let base = capitalize (nameBase f)
  in ( mkNameQ Nothing ("view" ++ base)
     , mkNameQ Nothing ("set" ++ base)
     , mkNameQ Nothing ("over" ++ base)
     )

-- | The constructor tag 'deriveJSON' encodes for one constructor: the
-- constructor's base name, used as the @toJSON@ string literal and the
-- @parseJSON@ match key for both product ('RecC') and sum ('NormalC')
-- constructors.
jsonTagFor :: Name -> String
jsonTagFor = nameBase

-- | Expand a blessed quasi-quoter body while preserving the occurrence
-- span: on success the input 'SpliceLoc' is returned unchanged, so a
-- span recorded before nested expansion still identifies the splice
-- after expansion. Unknown quoters fail closed exactly like
-- 'expandQuasiQuoter'.
expandNestedQuasiLoc :: SpliceLoc -> String -> String -> Either String (Exp, SpliceLoc)
expandNestedQuasiLoc loc q raw = case expandQuasiQuoter q raw of
  Right e -> Right (e, loc)
  Left err -> Left err

-- | Pattern-direction twin of 'expandNestedQuasiLoc': the blessed
-- @quotePat@ expansion with the occurrence span threaded through.
expandNestedQuasiPatLoc :: SpliceLoc -> String -> String -> Either String (Pat, SpliceLoc)
expandNestedQuasiPatLoc loc q raw = case expandQuasiPat q raw of
  Right p -> Right (p, loc)
  Left err -> Left err

-- | Derive the seed for one nesting depth from the occurrence seed.
-- Distinct depths never collide with each other or with the outer
-- seed's 'newName' stream for distinct counters, so nested expansion
-- preserves 'newName' hygiene.
nestedSeed :: Integer -> Int -> Integer
nestedSeed seed depth =
  seed * 6364136223846793005 + fromIntegral depth * 1442695040888963407 + 1

-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes unique collection to single-pass traversals:
--
-- * The @*Uniques@ family threads an accumulator
--   ('boundUniquesD', 'decUniquesD', 'patUniquesD'): O(1) cons per
--   unique, no intermediate lists, no nested @(++)@ re-copying. The
--   collected /set/ of uniques is unchanged.
-- * 'bindersDisjoint' probes a precomputed 'Set' of the second
--   group's uniques (O(log N) per probe with early exit) instead of
--   a linear 'elem' scan per unique of the first group (O(A*B)).
-- * Field-label joining reuses 'PureThAst.intercalate' (single
--   'ShowS' pass) instead of a local quadratic 'joinWith'.
--
-- No new flags, no benchmark-specific behavior: derived
-- declarations and hygiene verdicts are byte-identical to the
-- pre-B3 implementation.

-- | Every 'NameU' unique bound anywhere in a declaration group: a
-- single pass with O(1) cons per unique.
boundUniques :: [Dec] -> [Integer]
boundUniques ds = boundUniquesD ds []

-- | Accumulator worker for 'boundUniques'.
boundUniquesD :: [Dec] -> [Integer] -> [Integer]
boundUniquesD ds acc = foldr decUniquesD acc ds

-- | Whether two declaration groups bind disjoint uniques: the hygiene
-- witness for two expansions at different occurrence seeds. One
-- 'Set' build over the second group, one membership probe per
-- unique of the first group with early exit.
bindersDisjoint :: [Dec] -> [Dec] -> Bool
bindersDisjoint a b =
  let want = S.fromList (boundUniques b)
  in all (`S.notMember` want) (boundUniques a)

-- | Uniques bound by one declaration: collected into the
-- accumulator in a single pass.
decUniquesD :: Dec -> [Integer] -> [Integer]
decUniquesD d acc = case d of
  FunD n _ -> nameUniqueD n acc
  SigD n _ -> nameUniqueD n acc
  KiSigD n _ -> nameUniqueD n acc
  ValD p _ ds -> patUniquesD p (boundUniquesD ds acc)
  DataD _ _ _ _ _ _ -> acc
  NewtypeD _ _ _ _ _ _ -> acc
  TySynD _ _ _ -> acc
  ClassD _ _ _ _ ds -> boundUniquesD ds acc
  InstanceD _ _ _ ds -> boundUniquesD ds acc
  ForeignD _ -> acc
  InfixD _ _ _ -> acc
  DefaultD _ -> acc
  PragmaD _ -> acc
  DataFamilyD _ _ _ -> acc
  OpenTypeFamilyD _ -> acc
  ClosedTypeFamilyD _ _ -> acc
  PatSynD n p q -> nameUniqueD n (patUniquesD p (patUniquesD q acc))
  PatSynSigD n _ -> nameUniqueD n acc
  RoleAnnotD _ _ -> acc
  StandaloneDerivD _ _ _ -> acc
  DefaultSigD n _ -> nameUniqueD n acc
  TySynEqn _ _ _ -> acc

-- | Uniques bound by one pattern: collected into the accumulator in
-- a single pass.
patUniquesD :: Pat -> [Integer] -> [Integer]
patUniquesD p acc = case p of
  LitP _ -> acc
  VarP n -> nameUniqueD n acc
  WildP -> acc
  TupP ps -> foldr patUniquesD acc ps
  UnboxedTupP ps -> foldr patUniquesD acc ps
  UnboxedSumP q _ _ -> patUniquesD q acc
  ConP n ps -> nameUniqueD n (foldr patUniquesD acc ps)
  InfixP a _ b -> patUniquesD a (patUniquesD b acc)
  UInfixP a _ b -> patUniquesD a (patUniquesD b acc)
  ParensP q -> patUniquesD q acc
  TildeP q -> patUniquesD q acc
  BangP q -> patUniquesD q acc
  AsP n q -> nameUniqueD n (patUniquesD q acc)
  RecP n fs -> nameUniqueD n (foldr (\(FieldPat _ q) rest -> patUniquesD q rest) acc fs)
  ListP ps -> foldr patUniquesD acc ps
  SigP q _ -> patUniquesD q acc
  ViewP _ q -> patUniquesD q acc
  TypeP _ -> acc

-- | The unique of one freshened 'NameU' binder, O(1) cons into
-- the accumulator (unfreshened names contribute nothing).
nameUniqueD :: Name -> [Integer] -> [Integer]
nameUniqueD (Name NameQ _ _) acc = acc
nameUniqueD (Name (NameU u) _ _) acc = u : acc
nameUniqueD (Name NameS _ _) acc = acc

-- ---------------------------------------------------------------------------
-- Slice 7: real-corpus aeson/lens qualification
-- ---------------------------------------------------------------------------
--
-- Note [Slice 7 corpus modifiers, encodings, and prisms]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The corpus qualification covers the highest-frequency upstream
-- @aeson@\/@lens@ derivation shapes without vendoring those libraries
-- and without leaving the hermetic fragment: every function below is a
-- pure function of an explicit 'ReifyEnv' (plus a deterministic splice
-- seed), performs no 'IO', and consults no global state.
--
-- * 'deriveJSONWith': @aeson@-style derivation under caller options:
--   field-label and constructor-tag modifiers ('FieldModifier'),
--   tagged\/untagged sum encodings ('SumEncoding'), and the
--   @omitNothingFields@ flag. The encoding choice and the flag are
--   reified into a generated @jsonEncoding<T>@ declaration so the
--   qualification report observes them; record arms spell the modified
--   field labels so a modifier collision is visible in the output.
-- * 'makePrisms': @lens@-style prism generation, one @_Con@ review
--   prism per constructor ('prismNameFor').
-- * 'makeClassy': @lens@-style classy generation, one @Has<T>@ class
--   plus its instance ('classyNameFor').
-- * Polymorphic records: 'makeLenses' types its combinators over the
--   applied type constructor ('appliedTyCon'), so @Box a@ lenses mention
--   @Box a@, not the bare @Box@. Monomorphic records render
--   byte-identically to Slice 6.

-- | Field-label and constructor-tag modifiers: the pure core of
-- @aeson@'s @fieldLabelModifier@\/@constructorTagModifier@ options.
data FieldModifier
  = IdModifier
  | DropPrefix String
  | LowerFirst
  deriving (Eq, Ord, Show)

-- | Sum encodings: the pure core of @aeson@'s 'SumEncoding'.
data SumEncoding
  = TaggedObject
  | UntaggedValue
  | ObjectWithSingleField
  deriving (Eq, Ord, Show)

-- | Caller options for 'deriveJSONWith', mirroring the @aeson@ 'Options'
-- fields the corpus exercises. All fields are plain data, so options
-- compare, render, and hash deterministically.
data JsonOptions = JsonOptions
  { optFieldModifier :: FieldModifier
  , optConModifier :: FieldModifier
  , optSumEncoding :: SumEncoding
  , optOmitNothingFields :: Bool
  } deriving (Eq, Ord, Show)

-- | The default options: identity modifiers, tagged-object encoding,
-- no field omission. On nullary sums the @toJSON@\/@parseJSON@ pair of
-- 'deriveJSONWith' 'defaultJsonOptions' renders identically to
-- 'deriveJSON' (pinned in Slice 7); record arms additionally spell the
-- field labels, and a @jsonEncoding<T>@ witness is always appended.
defaultJsonOptions :: JsonOptions
defaultJsonOptions = JsonOptions IdModifier IdModifier TaggedObject False

-- | Apply a modifier to one raw label. 'DropPrefix' strips the prefix
-- and lowercases the remainder; a missing prefix or an empty remainder
-- leaves the label unchanged so derivation never emits empty keys.
applyFieldModifier :: FieldModifier -> String -> String
applyFieldModifier IdModifier s = s
applyFieldModifier LowerFirst s = lowerFirst s
applyFieldModifier (DropPrefix p) s = case stripPrefix p s of
  Just (c : rest) -> lowerChar c : rest
  -- Total 'Maybe [Char]' enumeration: a missing prefix or an empty
  -- remainder leaves the label unchanged (was a silent catch-all).
  Just [] -> s
  Nothing -> s

-- | The JSON key for one record field under a modifier.
fieldLabelFor :: FieldModifier -> Name -> String
fieldLabelFor m = applyFieldModifier m . nameBase

-- | The JSON tag for one constructor under a modifier.
conTagFor :: FieldModifier -> Name -> String
conTagFor m = applyFieldModifier m . nameBase

-- | The observable encoding key for one 'SumEncoding', with the
-- @omitNothingFields@ flag folded in so the qualification report and
-- the generated @jsonEncoding<T>@ declaration witness both choices.
sumEncodingKey :: SumEncoding -> Bool -> String
sumEncodingKey enc omit = tag enc ++ if omit then "+omitNothingFields" else ""
  where
    tag TaggedObject = "taggedObject"
    tag UntaggedValue = "untaggedValue"
    tag ObjectWithSingleField = "objectWithSingleField"

-- | Derive @toJSON@, @parseJSON@, and a @jsonEncoding<T>@ witness
-- declaration for a simple data or newtype declaration under caller
-- options. Record arms spell the modified field labels; sum arms use
-- the modified constructor tags. Unknown types and empty constructor
-- lists fail closed exactly like 'deriveJSON'.
deriveJSONWith :: JsonOptions -> ReifyEnv -> Name -> Either DeriveError [Dec]
deriveJSONWith opts env tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotDerivable tyName "unknown type")
  Just e -> case tyConDec e of
    DataD _ _ _ _ cons _ -> deriveFor cons
    NewtypeD _ _ _ _ c _ -> deriveFor [c]
    -- Total 'Dec' enumeration: every non-data declaration is not
    -- derivable (was a silent catch-all, now compiler-checked
    -- against future 'Dec' extensions).
    FunD _ _ -> notData
    ValD _ _ _ -> notData
    TySynD _ _ _ -> notData
    ClassD _ _ _ _ _ -> notData
    InstanceD _ _ _ _ -> notData
    SigD _ _ -> notData
    KiSigD _ _ -> notData
    ForeignD _ -> notData
    InfixD _ _ _ -> notData
    DefaultD _ -> notData
    PragmaD _ -> notData
    DataFamilyD _ _ _ -> notData
    OpenTypeFamilyD _ -> notData
    ClosedTypeFamilyD _ _ -> notData
    PatSynD _ _ _ -> notData
    PatSynSigD _ _ -> notData
    RoleAnnotD _ _ -> notData
    StandaloneDerivD _ _ _ -> notData
    DefaultSigD _ _ -> notData
    TySynEqn _ _ _ -> notData
  where
    notData = Left (NotDerivable tyName "only data and newtype declarations are supported")
    fmod = optFieldModifier opts
    cmod = optConModifier opts
    deriveFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = case jsonTagProblem tyName conTagOf cons of
          Just err -> Left err
          Nothing -> case jsonCollision cons of
            Just key -> Left (DuplicateJsonKey key)
            Nothing -> Right [toJSONDec cons, parseJSONDec cons, encodingDec]
    -- Modifier-induced key collisions refuse fail-closed: two
    -- constructors mapping to one tag, or two fields of one record
    -- mapping to one label, would emit duplicate JSON keys.
    jsonCollision cons = case firstDup (map conTagOf cons) of
      Just tag -> Just tag
      Nothing -> firstFieldCollision cons
    conTagOf c = case c of
      NormalC cn _ -> conTagFor cmod cn
      RecC cn _ -> conTagFor cmod cn
      -- Total 'Con' enumeration: exotic constructors share the
      -- explicit unknown tag, so a second one collides.
      InfixC _ _ _ -> "unknown"
      ForallC _ _ _ -> "unknown"
      GadtC _ _ _ -> "unknown"
      RecGadtC _ _ _ -> "unknown"
    firstFieldCollision [] = Nothing
    firstFieldCollision (RecC _ fs : rest) = case firstDup [fieldLabelFor fmod n | (n, _, _) <- fs] of
      Just label -> Just label
      Nothing -> firstFieldCollision rest
    firstFieldCollision (_other : rest) = firstFieldCollision rest
    toJSONDec cons =
      let n = mkNameQ Nothing "toJSON"
          x = newName 7 "x" 1
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map toJSONMatch cons))) []]
    toJSONMatch c = case c of
      NormalC cn _ -> Match (ConP cn []) (NormalB (LitE (StringL (conTagFor cmod cn)))) []
      RecC cn fs -> Match (ConP cn (map (VarP . (\(a, _, _) -> a)) fs))
        (NormalB (LitE (StringL (conTagFor cmod cn ++ "{" ++ joinWith "," [fieldLabelFor fmod n | (n, _, _) <- fs] ++ "}")))) []
      -- Total 'Con' enumeration: exotic constructors encode to the
      -- explicit unknown tag (was a silent catch-all, now
      -- compiler-checked against future 'Con' extensions).
      InfixC _ _ _ -> unknownMatch
      ForallC _ _ _ -> unknownMatch
      GadtC _ _ _ -> unknownMatch
      RecGadtC _ _ _ -> unknownMatch
      where
        unknownMatch = Match WildP (NormalB (LitE (StringL "unknown"))) []
    parseJSONDec cons =
      let n = mkNameQ Nothing "parseJSON"
          x = newName 7 "y" 2
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map parseJSONMatch cons))) []]
    parseJSONMatch c = case c of
      NormalC cn _ -> Match (LitP (StringL (conTagFor cmod cn))) (NormalB (ConE cn)) []
      RecC cn fs -> Match (LitP (StringL (conTagFor cmod cn ++ "{" ++ joinWith "," [fieldLabelFor fmod n | (n, _, _) <- fs] ++ "}"))) (NormalB (ConE cn)) []
      -- Total 'Con' enumeration: exotic constructors decode to the
      -- explicit unknown tag (was a silent catch-all, now
      -- compiler-checked against future 'Con' extensions).
      InfixC _ _ _ -> unknownMatch
      ForallC _ _ _ -> unknownMatch
      GadtC _ _ _ -> unknownMatch
      RecGadtC _ _ _ -> unknownMatch
      where
        unknownMatch = Match WildP (NormalB (LitE (StringL "unknown"))) []
    encodingDec =
      let n = mkNameQ Nothing ("jsonEncoding" ++ nameBase tyName)
      in FunD n [Clause [] (NormalB (LitE (StringL (sumEncodingKey (optSumEncoding opts) (optOmitNothingFields opts))))) []]

-- | The prism name 'makePrisms' derives for one constructor: @_@ plus
-- the constructor base, mirroring @lens@'s @_Just@\/@_Left@ convention.
prismNameFor :: Name -> Name
prismNameFor n = mkNameQ Nothing ("_" ++ nameBase n)

-- | Generate one @_Con@ review prism per constructor of a data or
-- newtype declaration: a case function that rebuilds the matching
-- constructor and passes every other value through. Each prism is a
-- 'SigD'\/'FunD' pair typed over the applied type constructor, so
-- polymorphic sums keep their parameters. Unknown types fail closed;
-- exotic constructors ('ForallC', 'GadtC', 'RecGadtC') fail closed
-- because their binders have no prism-shaped review.
makePrisms :: ReifyEnv -> Integer -> Name -> Either DeriveError [Dec]
makePrisms env seed tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotDerivable tyName "unknown type")
  Just e -> case tyConDec e of
    DataD _ _ _ _ cons _ -> prismsFor cons
    NewtypeD _ _ _ _ c _ -> prismsFor [c]
    -- Total 'Dec' enumeration: every non-data declaration is not
    -- prism-shaped (was a silent catch-all, now compiler-checked
    -- against future 'Dec' extensions).
    FunD _ _ -> notData
    ValD _ _ _ -> notData
    TySynD _ _ _ -> notData
    ClassD _ _ _ _ _ -> notData
    InstanceD _ _ _ _ -> notData
    SigD _ _ -> notData
    KiSigD _ _ -> notData
    ForeignD _ -> notData
    InfixD _ _ _ -> notData
    DefaultD _ -> notData
    PragmaD _ -> notData
    DataFamilyD _ _ _ -> notData
    OpenTypeFamilyD _ -> notData
    ClosedTypeFamilyD _ _ -> notData
    PatSynD _ _ _ -> notData
    PatSynSigD _ _ -> notData
    RoleAnnotD _ _ -> notData
    StandaloneDerivD _ _ _ -> notData
    DefaultSigD _ _ -> notData
    TySynEqn _ _ _ -> notData
  where
    recT = appliedTyCon env tyName
    notData = Left (NotDerivable tyName "only data and newtype declarations are supported")
    notSimple = Left (NotDerivable tyName "prisms require simple constructors")
    prismsFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = case firstDup (concatMap conBaseNames cons) of
          Just dup -> Left (NotDerivable tyName ("duplicate constructor: " ++ dup))
          Nothing -> fmap concat (mapM (prismFor (length cons)) (zip [(0 :: Int) ..] cons))
    conBaseNames c = case c of
      NormalC cn _ -> [nameBase cn]
      RecC cn _ -> [nameBase cn]
      InfixC _ cn _ -> [nameBase cn]
      ForallC _ _ k -> conBaseNames k
      GadtC ns _ _ -> map nameBase ns
      RecGadtC ns _ _ -> map nameBase ns
    prismFor _ (i, c) = case c of
      NormalC cn fs -> Right (mkPrism i cn (length fs))
      RecC cn fs -> Right (mkPrism i cn (length fs))
      -- Total 'Con' enumeration: exotic constructors have no
      -- prism-shaped review (was a silent catch-all, now
      -- compiler-checked against future 'Con' extensions).
      InfixC _ _ _ -> notSimple
      ForallC _ _ _ -> notSimple
      GadtC _ _ _ -> notSimple
      RecGadtC _ _ _ -> notSimple
    mkPrism i cn arity =
      let pN = prismNameFor cn
          base = nameBase cn
          s = newName seed ("s" ++ base ++ show i) 1
          vars = [newName seed ("a" ++ base ++ show i ++ "_" ++ show j) (2 + j) | j <- [0 .. arity - 1]]
          -- Total strict tail recursion over the variable spine
          -- (was a lazy left fold): the application accumulator is
          -- forced at every step, byte-identical output.
          goApp acc [] = acc
          goApp acc (e : rest) =
            let acc' = AppE acc e in acc' `seq` goApp acc' rest
          rebuilt = goApp (ConE cn) (map VarE vars)
      in [ SigD pN (arrowT recT recT)
         , FunD pN [Clause [VarP s]
             (NormalB (CaseE (VarE s)
               [ Match (ConP cn (map VarP vars)) (NormalB rebuilt) []
               , Match WildP (NormalB (VarE s)) []
               ])) []]
         ]

-- | The class name 'makeClassy' derives for one record type: @Has@ plus
-- the type base, mirroring @lens@'s @HasStore@ convention.
classyNameFor :: Name -> Name
classyNameFor n = mkNameQ Nothing ("Has" ++ nameBase n)

-- | Generate a @Has<T>@ class with one @lens<F>@ method per record
-- field plus its instance, which implements every method through the
-- record's own field accessor. Non-record and unknown types fail
-- closed exactly like 'makeLenses', as do empty records
-- ('NoFields') and blank or colliding fields ('DuplicateField', via
-- the shared 'dupFieldOf' rule): an empty class would splice back
-- as a vacuous @Has<T>@ with no methods, silently disagreeing with
-- the lens derivation over the same record.
makeClassy :: ReifyEnv -> Integer -> Name -> Either DeriveError [Dec]
makeClassy env seed tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotARecord tyName)
  Just e -> case recordCon (tyConDec e) of
    Nothing -> Left (NotARecord tyName)
    Just (_con, []) -> Left (NoFields tyName)
    Just (_con, fs) -> case dupFieldOf fs of
      Just bad -> Left (DuplicateField bad)
      Nothing -> Right [classD fs, instD fs]
  where
    cN = classyNameFor tyName
    recT = appliedTyCon env tyName
    methodN fname = mkNameQ Nothing ("lens" ++ capitalize (nameBase fname))
    classD fs = ClassD [] cN [] []
      [SigD (methodN fname) (arrowT recT fty) | (fname, fty) <- fs]
    instD fs = InstanceD Nothing [] (AppT (ConT cN) recT)
      [ FunD (methodN fname)
          [Clause [VarP r] (NormalB (AppE (VarE fname) (VarE r))) []]
      | (fname, _) <- fs
      , let r = newName seed ("this" ++ nameBase fname) 1
      ]

-- | Lowercase the first character of a label, if it is uppercase ASCII.
lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (c : cs) = lowerChar c : cs

-- | Strip a fixed prefix, if present.
stripPrefix :: String -> String -> Maybe String
stripPrefix [] s = Just s
stripPrefix _ [] = Nothing
stripPrefix (p : ps) (c : cs)
  | p == c = stripPrefix ps cs
  | otherwise = Nothing

-- | Join rendered fragments with a separator: reuse
-- 'PureThAst.intercalate' (single 'ShowS' pass) instead of a local
-- quadratic recursion.
joinWith :: String -> [String] -> String
joinWith = intercalate
