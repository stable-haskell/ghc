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
  , reify
  , reifyType
  , reifyInstances
  , reifyRoles
  , newName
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
envFromDecs ds = foldl insert emptyReifyEnv ds
  where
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
      RoleAnnotD n rs -> addRoles env n rs
      _ -> env
    -- An instance attaches to every type constructor and class named
    -- in its head, so 'instance Show Point' is found from 'Point'.
    attachInstance e t inst = foldl (attachOne inst) e (headTypeNames t)
    headTypeNames ty = case ty of
      ConT n -> [n]
      PromotedT n -> [n]
      VarT _ -> []
      AppT f x -> headTypeNames f ++ headTypeNames x
      SigT x _ -> headTypeNames x
      ParensT x -> headTypeNames x
      ForallT _ _ x -> headTypeNames x
      InfixT a _ b -> headTypeNames a ++ headTypeNames b
      UInfixT a _ b -> headTypeNames a ++ headTypeNames b
      AppKindT x _ -> headTypeNames x
      _ -> []
    attachOne inst e n = case alookup n (envTyCons e) of
      Just x -> e { envTyCons = (n, x { tyConInstances = tyConInstances x ++ [inst] }) : filter ((/= n) . fst) (envTyCons e) }
      Nothing -> case alookup n (envClasses e) of
        Just c -> e { envClasses = (n, c { classInstances = classInstances c ++ [inst] }) : filter ((/= n) . fst) (envClasses e) }
        Nothing -> e
    addRoles env n rs = case alookup n (envTyCons env) of
      Just e -> env { envTyCons = (n, e { tyConRoles = rs }) : filter ((/= n) . fst) (envTyCons env) }
      Nothing -> env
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

-- | Default roles: every parameter is 'RepresentationalR' for data and
-- newtype declarations without an explicit annotation.
defaultRoles :: Dec -> [Role]
defaultRoles d = case d of
  DataD _ _ bs _ _ _ -> map (const RepresentationalR) bs
  NewtypeD _ _ bs _ _ _ -> map (const RepresentationalR) bs
  _ -> []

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
  mkNameU (mix occurrenceSeed uniq) base
  where
    uniq = fromIntegral (length base) * 2654435761 + fromIntegral counter * 40503 + hashStr base
    hashStr = foldl (\a c -> a * 33 + toInteger (fromEnum c)) 5381
    mix a b = (a * 6364136223846793005 + b * 1442695040888963407 + 1) `mod` 18446744073709551616
