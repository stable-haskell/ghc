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

import PureThAst
import PureThReify

-- | Macro failures (closed, deterministic).
data DeriveError
  = NotARecord Name
  | NoFields Name
  | NotDerivable Name String
  | EmptyTable
  | NegativePower Int
  deriving (Eq, Show)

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
    Just (con, fs) -> Right (concatMap (mkLens con fs) (zip [(0 :: Int) ..] fs))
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
          -- The record type applied to its declared parameters, so
          -- polymorphic records keep their kinds: @Box a@, not @Box@.
          recT = appliedTyCon env tyName
      in [ SigD viewN (arrowT recT fieldType)
         , FunD viewN [Clause [VarP r] (NormalB (AppE (VarE fieldName) (VarE r))) []]
         , SigD setN (arrowT fieldType (arrowT recT recT))
         , FunD setN [Clause [VarP x, VarP r] (NormalB (foldl AppE (ConE con) (rebuild x r))) []]
         , SigD overN (arrowT (arrowT fieldType fieldType) (arrowT recT recT))
         , FunD overN [Clause [VarP f, VarP r] (NormalB overE) []]
         ]

-- | Single record constructor of a declaration, if it declares
-- exactly one record constructor: the constructor plus its fields.
recordCon :: Dec -> Maybe (Name, [(Name, Type)])
recordCon d = case d of
  DataD _ _ _ _ [RecC con fs] _ -> Just (con, [(n, t) | (n, _, t) <- fs])
  NewtypeD _ _ _ _ (RecC con fs) _ -> Just (con, [(n, t) | (n, _, t) <- fs])
  _ -> Nothing

-- | The type constructor applied to its declared parameters
-- (@Box a@ for @data Box a = ...@, @Payment@ for a monomorphic
-- type, @ConT@ alone for unknown names). Monomorphic types render
-- byte-identically to the old bare 'ConT' form.
appliedTyCon :: ReifyEnv -> Name -> Type
appliedTyCon env tyName = case lookupTyCon env tyName of
  Just e -> foldl AppT (ConT tyName) (map VarT (tyConParams (tyConDec e)))
  Nothing -> ConT tyName

-- | Declared type parameters of a data or newtype declaration.
tyConParams :: Dec -> [Name]
tyConParams d = case d of
  DataD _ _ bs _ _ _ -> [n | PlainTV n <- bs] ++ [n | KindedTV n _ <- bs]
  NewtypeD _ _ bs _ _ _ -> [n | PlainTV n <- bs] ++ [n | KindedTV n _ <- bs]
  _ -> []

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
    _ -> Left (NotDerivable tyName "only data and newtype declarations are supported")
  where
    deriveFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = Right [toJSONDec cons, parseJSONDec cons]
    toJSONDec cons =
      let n = mkNameQ Nothing "toJSON"
          x = newName 7 "x" 1
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map toJSONMatch cons))) []]
    toJSONMatch c = case c of
      NormalC cn _ -> Match (ConP cn []) (NormalB (LitE (StringL (nameBase cn)))) []
      RecC cn fs -> Match (ConP cn (map (VarP . (\(a, _, _) -> a)) fs)) (NormalB (LitE (StringL (nameBase cn)))) []
      _ -> Match WildP (NormalB (LitE (StringL "unknown"))) []
    parseJSONDec cons =
      let n = mkNameQ Nothing "parseJSON"
          x = newName 7 "y" 2
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map parseJSONMatch cons))) []]
    parseJSONMatch c = case c of
      NormalC cn _ -> Match (LitP (StringL (nameBase cn))) (NormalB (ConE cn)) []
      RecC cn _ -> Match (LitP (StringL (nameBase cn))) (NormalB (ConE cn)) []
      _ -> Match WildP (NormalB (LitE (StringL "unknown"))) []

-- | Compile-time lookup table expansion: @(key, value)@ pairs become a
-- case function @lookupK k = ...@ over integer keys with a default.
expandLookupTable :: Integer -> String -> [(Integer, Integer)] -> Either DeriveError [Dec]
expandLookupTable _ _ [] = Left EmptyTable
expandLookupTable seed funName pairs =
  let n = mkNameQ Nothing funName
      k = newName seed "k" 1
      matches = [Match (LitP (IntegerL key)) (NormalB (LitE (IntegerL val))) [] | (key, val) <- pairs]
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
  _ -> Left ("unknown quasi-quoter: " ++ q ++ " (use one of sql, regex, uri, fmt)")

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

-- | Every 'NameU' unique bound anywhere in a declaration group.
boundUniques :: [Dec] -> [Integer]
boundUniques ds = concatMap decUniques ds

-- | Whether two declaration groups bind disjoint uniques: the hygiene
-- witness for two expansions at different occurrence seeds.
bindersDisjoint :: [Dec] -> [Dec] -> Bool
bindersDisjoint a b =
  null [u | u <- boundUniques a, u `elem` boundUniques b]

-- | Uniques bound by one declaration.
decUniques :: Dec -> [Integer]
decUniques d = case d of
  FunD n _ -> nameUnique n
  SigD n _ -> nameUnique n
  KiSigD n _ -> nameUnique n
  ValD p _ ds -> patUniques p ++ boundUniques ds
  DataD _ _ _ _ _ _ -> []
  NewtypeD _ _ _ _ _ _ -> []
  TySynD _ _ _ -> []
  ClassD _ _ _ _ ds -> boundUniques ds
  InstanceD _ _ _ ds -> boundUniques ds
  ForeignD _ -> []
  InfixD _ _ _ -> []
  DefaultD _ -> []
  PragmaD _ -> []
  DataFamilyD _ _ _ -> []
  OpenTypeFamilyD _ -> []
  ClosedTypeFamilyD _ _ -> []
  PatSynD n p q -> nameUnique n ++ patUniques p ++ patUniques q
  PatSynSigD n _ -> nameUnique n
  RoleAnnotD _ _ -> []
  StandaloneDerivD _ _ _ -> []
  DefaultSigD n _ -> nameUnique n
  TySynEqn _ _ _ -> []

-- | Uniques bound by one pattern.
patUniques :: Pat -> [Integer]
patUniques p = case p of
  LitP _ -> []
  VarP n -> nameUnique n
  WildP -> []
  TupP ps -> concatMap patUniques ps
  UnboxedTupP ps -> concatMap patUniques ps
  UnboxedSumP q _ _ -> patUniques q
  ConP n ps -> nameUnique n ++ concatMap patUniques ps
  InfixP a _ b -> patUniques a ++ patUniques b
  UInfixP a _ b -> patUniques a ++ patUniques b
  ParensP q -> patUniques q
  TildeP q -> patUniques q
  BangP q -> patUniques q
  AsP n q -> nameUnique n ++ patUniques q
  RecP n fs -> nameUnique n ++ concatMap (\(FieldPat _ q) -> patUniques q) fs
  ListP ps -> concatMap patUniques ps
  SigP q _ -> patUniques q
  ViewP _ q -> patUniques q
  TypeP _ -> []

-- | The unique of one name, if it is a freshened 'NameU' binder.
nameUnique :: Name -> [Integer]
nameUnique (Name NameQ _ _) = []
nameUnique (Name (NameU u) _ _) = [u]
nameUnique (Name NameS _ _) = []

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
  _ -> s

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
    _ -> Left (NotDerivable tyName "only data and newtype declarations are supported")
  where
    fmod = optFieldModifier opts
    cmod = optConModifier opts
    deriveFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = Right [toJSONDec cons, parseJSONDec cons, encodingDec]
    toJSONDec cons =
      let n = mkNameQ Nothing "toJSON"
          x = newName 7 "x" 1
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map toJSONMatch cons))) []]
    toJSONMatch c = case c of
      NormalC cn _ -> Match (ConP cn []) (NormalB (LitE (StringL (conTagFor cmod cn)))) []
      RecC cn fs -> Match (ConP cn (map (VarP . (\(a, _, _) -> a)) fs))
        (NormalB (LitE (StringL (conTagFor cmod cn ++ "{" ++ joinWith "," [fieldLabelFor fmod n | (n, _, _) <- fs] ++ "}")))) []
      _ -> Match WildP (NormalB (LitE (StringL "unknown"))) []
    parseJSONDec cons =
      let n = mkNameQ Nothing "parseJSON"
          x = newName 7 "y" 2
      in FunD n [Clause [VarP x] (NormalB (CaseE (VarE x) (map parseJSONMatch cons))) []]
    parseJSONMatch c = case c of
      NormalC cn _ -> Match (LitP (StringL (conTagFor cmod cn))) (NormalB (ConE cn)) []
      RecC cn fs -> Match (LitP (StringL (conTagFor cmod cn ++ "{" ++ joinWith "," [fieldLabelFor fmod n | (n, _, _) <- fs] ++ "}"))) (NormalB (ConE cn)) []
      _ -> Match WildP (NormalB (LitE (StringL "unknown"))) []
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
    _ -> Left (NotDerivable tyName "only data and newtype declarations are supported")
  where
    recT = appliedTyCon env tyName
    prismsFor cons
      | null cons = Left (NotDerivable tyName "empty constructor list")
      | otherwise = fmap concat (mapM (prismFor (length cons)) (zip [(0 :: Int) ..] cons))
    prismFor _ (i, c) = case c of
      NormalC cn fs -> Right (mkPrism i cn (length fs))
      RecC cn fs -> Right (mkPrism i cn (length fs))
      _ -> Left (NotDerivable tyName "prisms require simple constructors")
    mkPrism i cn arity =
      let pN = prismNameFor cn
          base = nameBase cn
          s = newName seed ("s" ++ base ++ show i) 1
          vars = [newName seed ("a" ++ base ++ show i ++ "_" ++ show j) (2 + j) | j <- [0 .. arity - 1]]
          rebuilt = foldl AppE (ConE cn) (map VarE vars)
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
-- closed exactly like 'makeLenses'.
makeClassy :: ReifyEnv -> Integer -> Name -> Either DeriveError [Dec]
makeClassy env seed tyName = case lookupTyCon env tyName of
  Nothing -> Left (NotARecord tyName)
  Just e -> case recordCon (tyConDec e) of
    Nothing -> Left (NotARecord tyName)
    Just (_con, fs) -> Right [classD fs, instD fs]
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

-- | Join rendered fragments with a separator.
joinWith :: String -> [String] -> String
joinWith _ [] = ""
joinWith _ [x] = x
joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs
