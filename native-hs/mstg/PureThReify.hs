-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Deterministic reification for 'PureTH'.
--
-- A 'ReifyEnv' is an explicit, immutable snapshot of the declarations
-- visible at one splice occurrence: type constructors with their
-- constructors, classes with their methods, and variables with their
-- types. 'reify', 'reifyInstances', 'reifyRoles' and 'reifyType' are
-- total queries over that snapshot; unknown names fail closed with a
-- 'ReifyError' instead of consulting the host toolchain.
--
-- Name freshening ('newName') is seeded deterministically per splice
-- occurrence: the same @(occurrenceSeed, base)@ pair always yields the
-- same 'Name', and different occurrences never collide. There is no
-- global mutable counter, so concurrent splice expansion is repeatable.
module PureThReify
  ( ReifyError (..)
  , TyConEntry (..)
  , ClassEntry (..)
  , VarEntry (..)
  , ReifyEnv (..)
  , emptyReifyEnv
  , envFromDecs
  , envFromDecsChecked
  , reify
  , reifyType
  , reifyInstances
  , reifyRoles
  , newName
  , newNameChecked
  , litBytes
  , isImmutableLit
  , lookupTyCon
  , lookupClass
  , lookupVar
  ) where

import PureThAst

-- | Reification failures (closed, deterministic).
data ReifyError
  = UnknownName Name
  | NotATyCon Name
  | NotAClass Name
  | NoInstances Name
  | BlankFreshNameBase
  | NegativeFreshCounter Int
  | DuplicateTyCon Name
  | DuplicateClass Name
  | DuplicateVar Name
  | DuplicateDataCon Name
  | BlankEntryName Name
  deriving (Eq, Show)

-- | A type constructor entry: its declaration plus instances.
data TyConEntry = TyConEntry
  { tyConDec :: Dec
  , tyConInstances :: [Dec]
  , tyConRoles :: [Role]
  } deriving (Eq, Show)

-- | A class entry: its declaration plus instances.
data ClassEntry = ClassEntry
  { classDec :: Dec
  , classInstances :: [Dec]
  } deriving (Eq, Show)

-- | A variable entry: its type and optional defining declaration.
data VarEntry = VarEntry
  { varType :: Type
  , varDec :: Maybe Dec
  } deriving (Eq, Show)

-- | An immutable reification snapshot.
data ReifyEnv = ReifyEnv
  { envTyCons :: [(Name, TyConEntry)]
  , envClasses :: [(Name, ClassEntry)]
  , envVars :: [(Name, VarEntry)]
  , envDataCons :: [(Name, (Name, Type))]
  } deriving (Eq, Show)

-- | The empty environment.
emptyReifyEnv :: ReifyEnv
emptyReifyEnv = ReifyEnv [] [] [] []

-- | Build an environment from a declaration group. Instance
-- declarations attach to the named type constructor or class.
envFromDecs :: [Dec] -> ReifyEnv
envFromDecs ds = goInsert emptyReifyEnv ds
  where
    -- Total strict tail recursion over the declaration group (was a
    -- lazy left fold): the environment accumulator is forced at every
    -- step, byte-identical output.
    goInsert acc [] = acc
    goInsert acc (d : rest) =
      let acc' = insert acc d in acc' `seq` goInsert acc' rest
    insert env d = case d of
      DataD _ n _ _ cons _ ->
        registerCons n cons
          (env { envTyCons = (n, TyConEntry d [] (defaultRoles d)) : envTyCons env })
      NewtypeD _ n _ _ c _ ->
        registerCons n [c]
          (env { envTyCons = (n, TyConEntry d [] (defaultRoles d)) : envTyCons env })
      TySynD n _ _ ->
        env { envTyCons = (n, TyConEntry d [] [NominalR]) : envTyCons env }
      DataFamilyD n _ _ ->
        env { envTyCons = (n, TyConEntry d [] [NominalR]) : envTyCons env }
      ClassD _ n _ _ _ ->
        env { envClasses = (n, ClassEntry d []) : envClasses env }
      InstanceD _ _ t _ -> attachInstance env t d
      SigD n t ->
        env { envVars = (n, VarEntry t Nothing) : envVars env }
      -- Definitions never overwrite a signature: 'reifyType' prefers
      -- the declared type when both are present.
      FunD n _ -> insertVar env n d
      ValD (VarP n) _ _ -> insertVar env n d
      -- Non-variable value bindings bind no single name.
      ValD _ _ _ -> env
      RoleAnnotD n rs -> addRoles env n rs
      -- Total 'Dec' enumeration: every non-reified declaration form
      -- leaves the environment unchanged (was a silent catch-all, now
      -- compiler-checked against future 'Dec' extensions).
      KiSigD _ _ -> env
      ForeignD _ -> env
      InfixD _ _ _ -> env
      DefaultD _ -> env
      PragmaD _ -> env
      OpenTypeFamilyD _ -> env
      ClosedTypeFamilyD _ _ -> env
      PatSynD _ _ _ -> env
      PatSynSigD _ _ -> env
      StandaloneDerivD _ _ _ -> env
      DefaultSigD _ _ -> env
      TySynEqn _ _ _ -> env
-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes environment construction to single-pass
-- traversals:
--
-- * 'headTypeNames' threads an accumulator ('headTypeNamesD'):
--   O(1) cons per head name, no nested @(++)@ re-copying.
-- * Instance and role attachment ('attachOne', 'addRoles') extract
--   and re-install the target entry in one traversal
--   ('extractFirst') instead of a lookup pass plus a filter pass.
--   The move-to-front order and instance snoc order are unchanged,
--   so reification results are identical.
--
-- No new flags, no benchmark-specific behavior: reification
-- outcomes are byte-identical to the pre-B3 implementation.
    -- An instance attaches to every type constructor and class named
    -- in its head, so 'instance Show Point' is found from 'Point'.
    attachInstance e t inst = goAttach e (headTypeNames t)
      where
        -- Total strict tail recursion over the head-type names (was
        -- a lazy left fold): the accumulator is forced at every step,
        -- byte-identical output.
        goAttach acc [] = acc
        goAttach acc (n : rest) =
          let acc' = attachOne inst acc n in acc' `seq` goAttach acc' rest
    headTypeNames ty = headTypeNamesD ty []
    headTypeNamesD ty acc = case ty of
      ConT n -> n : acc
      PromotedT n -> n : acc
      VarT _ -> acc
      AppT f x -> headTypeNamesD f (headTypeNamesD x acc)
      SigT x _ -> headTypeNamesD x acc
      ParensT x -> headTypeNamesD x acc
      ForallT _ _ x -> headTypeNamesD x acc
      InfixT a _ b -> headTypeNamesD a (headTypeNamesD b acc)
      UInfixT a _ b -> headTypeNamesD a (headTypeNamesD b acc)
      AppKindT x _ -> headTypeNamesD x acc
      -- Total 'Type' enumeration: every non-nominal type form
      -- contributes no head name (was a silent catch-all, now
      -- compiler-checked against future 'Type' extensions).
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
      ImplicitParamT _ _ -> acc
    -- Extract the first entry matching a predicate in one pass,
    -- returning it (when present) plus the remainder in order.
    extractFirst _ [] = (Nothing, [])
    extractFirst p (entry : rest)
      | p entry = (Just entry, rest)
      | otherwise = let (found, rest') = extractFirst p rest in (found, entry : rest')
    attachOne inst e n = case extractFirst ((== n) . fst) (envTyCons e) of
      (Just (_, x), rest) -> e { envTyCons = (n, x { tyConInstances = tyConInstances x ++ [inst] }) : rest }
      (Nothing, _) -> case extractFirst ((== n) . fst) (envClasses e) of
        (Just (_, c), rest) -> e { envClasses = (n, c { classInstances = classInstances c ++ [inst] }) : rest }
        (Nothing, _) -> e
    addRoles env n rs = case extractFirst ((== n) . fst) (envTyCons env) of
      (Just (_, e), rest) -> env { envTyCons = (n, e { tyConRoles = rs }) : rest }
      (Nothing, _) -> env
    insertVar e n d = case alookup n (envVars e) of
      Just _ -> e
      Nothing -> e { envVars = (n, VarEntry (ConT (mkNameQ Nothing "Unknown")) (Just d)) : envVars e }
    registerCons parent cons e =
      e { envDataCons = [(cn, (parent, conType parent c)) | c <- cons, cn <- conNames c] ++ envDataCons e }
    conNames c = case c of
      NormalC n _ -> [n]
      RecC n _ -> [n]
      InfixC _ n _ -> [n]
      ForallC _ _ k -> conNames k
      GadtC ns _ _ -> ns
      RecGadtC ns _ _ -> ns
    conType parent c = case c of
      NormalC _ fs -> foldr arrowT' (ConT parent) (map snd fs)
      RecC _ fs -> foldr arrowT' (ConT parent) [t | (_, _, t) <- fs]
      InfixC a _ b -> foldr arrowT' (ConT parent) [snd a, snd b]
      ForallC _ _ k -> conType parent k
      GadtC _ fs _ -> foldr arrowT' (ConT parent) (map snd fs)
      RecGadtC _ fs _ -> foldr arrowT' (ConT parent) [t | (_, _, t) <- fs]
    arrowT' a b = AppT (AppT ArrowT a) b

-- | Checked 'envFromDecs': refuse duplicate registrations in the
-- namespaces 'envFromDecs' prepends (type constructors, classes,
-- variable signatures, variable definitions, and data
-- constructors), where a later declaration would silently shadow
-- an earlier one and make reification depend on declaration
-- order. The first duplicate in input order is reported. A
-- signature plus its single definition is one variable (see
-- 'insertVar'), so signatures are counted apart from definitions:
-- a second definition of the same variable refuses even when a
-- signature is present. Blank registered names (empty or
-- whitespace-only bases) refuse as 'BlankEntryName' rather than
-- minting entries no source name could denote.
envFromDecsChecked :: [Dec] -> Either ReifyError ReifyEnv
envFromDecsChecked ds = case firstDuplicate ds of
  Just err -> Left err
  Nothing -> Right (envFromDecs ds)
  where
    firstDuplicate = go [] [] [] [] []
    go _ _ _ _ _ [] = Nothing
    go tys cls vars defs cons (d : rest) = case checkDec d of
      Just err -> Just err
      Nothing -> go (decTyConNames d ++ tys) (decClassNames d ++ cls)
                    (decSigNames d ++ vars) (decDefNames d ++ defs)
                    (decConNames d ++ cons) rest
      where
        checkDec dec = case firstBlank (registeredNames dec) of
          Just bad -> Just (BlankEntryName bad)
          Nothing -> firstOf
            [ dup DuplicateTyCon tys (decTyConNames dec)
            , dup DuplicateClass cls (decClassNames dec)
            , dup DuplicateVar vars (decSigNames dec)
            , dup DuplicateVar defs (decDefNames dec)
            , dup DuplicateDataCon cons (decConNames dec)
            ]
        registeredNames dec =
          decTyConNames dec ++ decClassNames dec ++ decSigNames dec
            ++ decDefNames dec ++ decConNames dec
        firstBlank [] = Nothing
        firstBlank (n : more)
          | isBlankBase (nameBase n) = Just n
          | otherwise = firstBlank more
        firstOf [] = Nothing
        firstOf (Just err : _) = Just err
        firstOf (Nothing : more) = firstOf more
        dup mk seen ns = case filter (`elem` seen) ns of
          (n : _) -> Just (mk n)
          [] -> dupWithin mk ns
        dupWithin _ [] = Nothing
        dupWithin mk (n : more)
          | n `elem` more = Just (mk n)
          | otherwise = dupWithin mk more

-- | Type constructor names one declaration registers (total).
decTyConNames :: Dec -> [Name]
decTyConNames d = case d of
  DataD _ n _ _ _ _ -> [n]
  NewtypeD _ n _ _ _ _ -> [n]
  TySynD n _ _ -> [n]
  DataFamilyD n _ _ -> [n]
  -- Total 'Dec' enumeration: non-type declarations register none.
  FunD _ _ -> []
  ValD _ _ _ -> []
  ClassD _ _ _ _ _ -> []
  InstanceD _ _ _ _ -> []
  SigD _ _ -> []
  KiSigD _ _ -> []
  ForeignD _ -> []
  InfixD _ _ _ -> []
  DefaultD _ -> []
  PragmaD _ -> []
  OpenTypeFamilyD _ -> []
  ClosedTypeFamilyD _ _ -> []
  PatSynD _ _ _ -> []
  PatSynSigD _ _ -> []
  RoleAnnotD _ _ -> []
  StandaloneDerivD _ _ _ -> []
  DefaultSigD _ _ -> []
  TySynEqn _ _ _ -> []

-- | Class names one declaration registers (total).
decClassNames :: Dec -> [Name]
decClassNames d = case d of
  ClassD _ n _ _ _ -> [n]
  -- Total 'Dec' enumeration: non-class declarations register none.
  DataD _ _ _ _ _ _ -> []
  NewtypeD _ _ _ _ _ _ -> []
  FunD _ _ -> []
  ValD _ _ _ -> []
  TySynD _ _ _ -> []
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

-- | Variable signature names one declaration registers (total).
decSigNames :: Dec -> [Name]
decSigNames d = case d of
  SigD n _ -> [n]
  -- Total 'Dec' enumeration: non-signature declarations register none.
  DataD _ _ _ _ _ _ -> []
  NewtypeD _ _ _ _ _ _ -> []
  FunD _ _ -> []
  ValD _ _ _ -> []
  TySynD _ _ _ -> []
  ClassD _ _ _ _ _ -> []
  InstanceD _ _ _ _ -> []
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

-- | Variable definition names one declaration registers (total):
-- a function name, or a plain variable pattern in a value binding.
-- Pattern bindings with no single head variable register none,
-- matching 'insertVar'.
decDefNames :: Dec -> [Name]
decDefNames d = case d of
  FunD n _ -> [n]
  ValD (VarP n) _ _ -> [n]
  -- Total 'Dec' enumeration: non-definition declarations define none.
  ValD _ _ _ -> []
  DataD _ _ _ _ _ _ -> []
  NewtypeD _ _ _ _ _ _ -> []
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

-- | Whether a name base is empty or whitespace-only: such a base
-- denotes no source-level identifier.
isBlankBase :: String -> Bool
isBlankBase s = all isBlankChar s
  where
    isBlankChar c =
      c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'

-- | Data constructor names one declaration registers (total).
decConNames :: Dec -> [Name]
decConNames d = case d of
  DataD _ _ _ _ cons _ -> concatMap conNameList cons
  NewtypeD _ _ _ _ c _ -> conNameList c
  -- Total 'Dec' enumeration: non-data declarations register none.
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
    conNameList c = case c of
      NormalC n _ -> [n]
      RecC n _ -> [n]
      InfixC _ n _ -> [n]
      ForallC _ _ k -> conNameList k
      GadtC ns _ _ -> ns
      RecGadtC ns _ _ -> ns

-- | Default roles: every parameter is 'RepresentationalR' for data and
-- newtype declarations without an explicit annotation.
defaultRoles :: Dec -> [Role]
defaultRoles d = case d of
  DataD _ _ bs _ _ _ -> map (const RepresentationalR) bs
  NewtypeD _ _ bs _ _ _ -> map (const RepresentationalR) bs
  -- Total 'Dec' enumeration: every non-data declaration carries no
  -- roles (was a silent catch-all, now compiler-checked against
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

-- | Association lookup.
alookup :: Eq a => a -> [(a, b)] -> Maybe b
alookup _ [] = Nothing
alookup k ((x, y) : rest)
  | k == x = Just y
  | otherwise = alookup k rest

-- | Reify a name to its 'Info'.
reify :: ReifyEnv -> Name -> Either ReifyError Info
reify env n =
  case alookup n (envTyCons env) of
    Just e -> Right (TyConI (tyConDec e))
    Nothing -> case alookup n (envClasses env) of
      Just c -> Right (ClassI (classDec c) (classInstances c))
      Nothing -> case alookup n (envVars env) of
        Just v -> Right (VarI n (varType v) (varDec v))
        Nothing -> case alookup n (envDataCons env) of
          Just (parent, t) -> Right (DataConI n t parent)
          Nothing -> Left (UnknownName n)

-- | Reify the type of a variable name.
reifyType :: ReifyEnv -> Name -> Either ReifyError Type
reifyType env n = case alookup n (envVars env) of
  Just v -> Right (varType v)
  Nothing -> Left (UnknownName n)

-- | All instance declarations for a type constructor or class name.
reifyInstances :: ReifyEnv -> Name -> Either ReifyError [Dec]
reifyInstances env n =
  case alookup n (envTyCons env) of
    Just e -> Right (tyConInstances e)
    Nothing -> case alookup n (envClasses env) of
      Just c -> Right (classInstances c)
      Nothing -> Left (NoInstances n)

-- | Roles of a type constructor's parameters.
reifyRoles :: ReifyEnv -> Name -> Either ReifyError [Role]
reifyRoles env n = case alookup n (envTyCons env) of
  Just e -> Right (tyConRoles e)
  Nothing -> Left (NotATyCon n)

-- | Look up a type constructor entry.
lookupTyCon :: ReifyEnv -> Name -> Maybe TyConEntry
lookupTyCon env n = alookup n (envTyCons env)

-- | Look up a class entry.
lookupClass :: ReifyEnv -> Name -> Maybe ClassEntry
lookupClass env n = alookup n (envClasses env)

-- | Look up a variable entry.
lookupVar :: ReifyEnv -> Name -> Maybe VarEntry
lookupVar env n = alookup n (envVars env)

-- | Deterministically freshen a name for one splice occurrence.
-- The @occurrenceSeed@ identifies the splice site (for example a hash
-- of the splice source and its position); the same @(seed, base)@ pair
-- always yields the same 'Name'. Counter values distinguish multiple
-- fresh names inside one expansion.
newName :: Integer -> String -> Int -> Name
newName occurrenceSeed base counter =
  mkNameU (freshUniq occurrenceSeed base counter) base

-- | Checked 'newName': an empty base, a base containing a blank
-- anywhere (not only whitespace-only bases: @"a b"@ would mint a
-- name no identifier can denote), or a negative counter refuses
-- fail-closed instead of minting a fresh name that later expansions
-- could silently share. Same deterministic unique as 'newName' on
-- the accepted path.
newNameChecked :: Integer -> String -> Int -> Either ReifyError Name
newNameChecked occurrenceSeed base counter
  | null base || any isBlankChar base = Left BlankFreshNameBase
  | counter < 0 = Left (NegativeFreshCounter counter)
  | otherwise = Right (newName occurrenceSeed base counter)
  where
    isBlankChar c =
      c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f'

-- Note [Injective fresh uniques]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The previous mixer reduced @(seed, base, counter)@ modulo 2^64, so
-- distinct triples collided: solving
-- @seedOffset * 6364136223846793005 + 40503 * 1442695040888963407 == 0@
-- modulo 2^64 gives a seed/certain counter pair minting the /same/
-- 'NameU' unique for the same base. 'freshUniq' instead encodes the
-- triple injectively into one 'Integer': a Cantor pairing of the
-- zigzag-encoded seed and counter paired with a length-framed base
-- code (digits are @fromEnum c + 1@ in base 1114113, seeded with
-- @length + 1@, so distinct bases never share a code). Pairing and
-- framing are both injective on naturals, hence distinct
-- @(seed, base, counter)@ triples always yield distinct uniques,
-- with no modulus and no dependence on hash quality.
freshUniq :: Integer -> String -> Int -> Integer
freshUniq occurrenceSeed base counter =
  pairNat (pairNat (zigzag occurrenceSeed) (zigzag (toInteger counter))) (baseCode base)
  where
    zigzag n = if n >= 0 then 2 * n else -2 * n - 1
    pairNat a b = (a + b) * (a + b + 1) `div` 2 + b
    baseCode = goBase (toInteger (length base) + 1)
    goBase acc [] = acc
    goBase acc (c : rest) =
      let acc' = acc * 1114113 + toInteger (fromEnum c) + 1
      in acc' `seq` goBase acc' rest

-- | Bytes of an immutable @StringPrimL@ literal: each stored
-- character must lie in @[0,255]@ (the @Word8@ range @stringPrimL@
-- accepts). Any other literal, or a prim string carrying a character
-- outside the byte range, yields 'Nothing'. A byte literal is frozen
-- data: constructing one never touches a hardware address, so it is
-- not a foreign-pointer escape (cf. TH_StringPrimL).
litBytes :: Lit -> Maybe [Integer]
litBytes l = case l of
  StringPrimL s
    | all inByteRange s -> Just (map (toInteger . fromEnum) s)
    | otherwise -> Nothing
  IntegerL _ -> Nothing
  IntPrimL _ -> Nothing
  WordPrimL _ -> Nothing
  FloatPrimL _ -> Nothing
  DoublePrimL _ -> Nothing
  StringL _ -> Nothing
  CharL _ -> Nothing
  where
    inByteRange c = let n = fromEnum c in n >= 0 && n <= 255

-- | Whether a literal is immutable pure data that may be spliced
-- without evaluation: every finite literal qualifies, except a
-- @StringPrimL@ whose characters leave the byte range (such a
-- literal cannot denote a @Word8@ sequence and fails closed).
isImmutableLit :: Lit -> Bool
isImmutableLit l = case l of
  StringPrimL _ -> litBytes l /= Nothing
  IntegerL _ -> True
  IntPrimL _ -> True
  WordPrimL _ -> True
  FloatPrimL _ -> True
  DoublePrimL _ -> True
  StringL _ -> True
  CharL _ -> True
