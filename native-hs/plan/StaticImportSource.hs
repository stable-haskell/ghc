-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-only provenance for newly admitted static reference operands.
-- Permissions never travel on the wire and never authorize another field.
module StaticImportSource
  ( StaticImport (..), sourceConstructorValue, sourceStaticReference
  , sourceStaticImports, checkedStaticImports, staticImportRows
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast

data StaticImport = StaticImport
  { siDefinition :: LM.Identity, siConstructor :: LM.Identity, siArgument :: Int
  , siTarget :: LM.Identity, siLifetime :: String, siArgumentCount :: Int
  } deriving (Eq, Show)

identity :: Entity -> String -> AstIdent -> Either String LM.Identity
identity entity ns i = case i of
  AstIdent e (Just u) (Just m) n name parent ordinal
    | e==entity, n==ns, not (null u), not (null m), not (null name)
    , maybe True (\x -> x>=0 && x<=2147483647) ordinal ->
      Right (LM.Identity (if e==ConstructorEntity then "constructor" else "binding") u m name ns (fmap fromInteger ordinal) parent)
  _ -> Left "static source reference lacks its full role-bearing identity"

-- | Return the existing declared descriptor, never synthesize one by name.
-- A dead-end marker never decides descriptor lookup: a bottoming
-- external GHC proved never to return still declares its arity,
-- lifecycle and representations, and reads replay those facts.
sourceConstructorValue :: AstDoc -> AstIdent -> Maybe LM.Identity
sourceConstructorValue doc value
  | Right _ <- identity BindingEntity "v" value
  , [(0,"constructor","con-worker",Just [AstRep "lifted"],_)] <-
      [(a,l,d,r,e) | AstExternal i a l d r e <- astExternals doc,i==value]
  , [(ctor,tc,tag,0,FieldReps [])] <-
      [(c,t,g,a,r) | AstConstructor c t g a r <- astConstructors doc,sameName c value]
  , Right resolved <- identity ConstructorEntity "d" ctor
  , [entries] <- [es | AstTycon t es <- astTycons doc,t==tc]
  , [tag] == [g | (c,g) <- entries,c==ctor]
  , tag>=0, tag<=2147483647 = Just resolved
  | otherwise = Nothing
  where
    sameName a b = identUnit a==identUnit b && identModule a==identModule b
      && identName a==identName b && identOrdinal a==identOrdinal b && identParent a==identParent b

-- | Prove the actual source occurrence and its destination field before
-- mapping either a constructor worker or an imported lifted binding value.
sourceStaticReference :: AstDoc -> LM.Identity -> LM.Identity -> Int -> AstIdent
  -> Either String (LM.StaticArg, Maybe StaticImport)
sourceStaticReference doc def con position target = do
  (rawCon,args) <- case [(c,as) | AstBindGroup _ [AstBind b (AstConRhs _ c as _)] <- astItems doc,
      identity BindingEntity "v" (binderIdent b)==Right def] of
    [one] -> Right one
    _ -> Left "new static reference needs one exact source definition"
  actualCon <- identity ConstructorEntity "d" rawCon
  unless (actualCon==con) (Left "new static reference constructor disagrees with source")
  fields <- case [(a,rs) | AstConstructor c _ _ a (FieldReps rs) <- astConstructors doc,c==rawCon] of
    [(arity,rs)] | arity==toInteger (length rs) -> Right rs
    _ -> Left "new static reference lacks one source constructor field declaration"
  unless (length args==length fields) (Left "new static reference source field/argument count disagrees")
  unless (position>=0 && [(a,r) | (n,(a,r)) <- zip [0::Int ..] (zip args fields),n==position]
      == [(AstVar target,AstRep "lifted")])
    (Left "new static reference needs its exact lifted source field occurrence")
  case sourceConstructorValue doc target of
    Just ctor -> pure (LM.ArgStatic ctor "constructor",Just (StaticImport def con position ctor "constructor" (length args)))
    Nothing -> do
      ident <- identity BindingEntity "v" target
      -- A dead-end marker never decides the value proof: a bottoming
      -- global still declares its lifted value and lifecycle facts.
      kind <- case [(a,l,d,r,e) | AstExternal i a l d r e <- astExternals doc,i==target] of
        [(0,lf,details,Just [AstRep "lifted"],_)] -> case lf of
          "thunk" -> Right "caf"
          "constructor" -> Right "static"
          -- Unknown source metadata is a deferred lifted binding value, not
          -- evidence of CAF lifecycle or callable arity. The runtime resolver
          -- still checks the reachable binding's actual role.
          "absent" | details=="other" && LM.identOrd ident==Nothing -> Right "closure"
          _ -> Left "static external binding lacks a declared nullary value lifecycle"
        _ -> Left "static external binding lacks a unique lifted declaration"
      -- A failed con-worker proof must not fall back to a binding alias.
      unless (not (any (\(AstExternal i _ _ details _ _) -> i==target && details=="con-worker") (astExternals doc)))
        (Left "static constructor worker lacks its unique nullary descriptor proof")
      pure (LM.ArgStatic ident "binding",Just (StaticImport def con position ident kind (length args)))

sourceStaticImports :: AstDoc -> Either String [StaticImport]
sourceStaticImports doc = concat <$> mapM one definitions
  where
    definitions = [(b,c,as) | AstBindGroup _ [AstBind b (AstConRhs _ c as _)] <- astItems doc]
    own = [binderIdent b | AstString b _ <- astItems doc] ++
      [binderIdent b | AstBindGroup _ binds <- astItems doc,AstBind b _ <- binds]
    explicitConstructors = [c | AstConstructor c _ _ _ _ <- astConstructors doc]
    one (binder,c,args) = do
      def <- identity BindingEntity "v" (binderIdent binder)
      con <- identity ConstructorEntity "d" c
      concat <$> mapM (argument def con) (zip [0..] args)
    argument def con (position,AstVar target)
      | target `notElem` own, target `notElem` explicitConstructors = do
          (_,proof) <- sourceStaticReference doc def con position target
          pure (maybe [] (:[]) proof)
    argument _ _ _ = pure []

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. 'LM.StaticEntry' carries no 'Ord' instance, so row dedup
-- rides a keyed order-preserving dedup over the canonical identity
-- key plus lifetime (@O(N log N)@, byte-identical output).

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

staticImportRows :: [StaticImport] -> [LM.StaticEntry]
staticImportRows proofs = ordNubOn staticEntryKey
  [LM.StaticEntry (siTarget p) (siLifetime p) | p <- proofs,siLifetime p /= "constructor"]
  where
    staticEntryKey row = (LM.identityKey (LM.staticEntryId row), LM.staticEntryKind row)

checkedStaticImports :: AstDoc -> [LM.StaticEntry] -> [LM.Constructor] -> Either String [StaticImport]
checkedStaticImports doc rows ctors = do
  proofs <- sourceStaticImports doc
  mapM_ (\expected -> unless ([r | r <- rows,LM.staticEntryId r==LM.staticEntryId expected]==[expected])
    (Left "static external reference lacks its exact unique source-lifetime row")) (staticImportRows proofs)
  mapM_ (\p -> do
    checkCtor (siConstructor p)
    if siLifetime p=="constructor" then checkCtor (siTarget p) else pure ()) proofs
  pure proofs
  where
    checkCtor ident = case
      ([(tag,map repSpelling fields) | AstConstructor c _ tag _ (FieldReps fields) <- astConstructors doc,
          identity ConstructorEntity "d" c==Right ident], [c | c <- ctors,LM.ctorId c==ident]) of
      ([(tag,fields)],[c]) | tag==toInteger (LM.ctorTag c), fields==LM.ctorFieldReps c -> Right ()
      _ -> Left "new static reference request constructor layout disagrees with source"

