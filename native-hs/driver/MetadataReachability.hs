{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Actual-metadata graph seam, ported from the protected Python pruner's
-- _roots/_reachable and their metadata indexing prerequisites.
--
-- Caller prerequisites: finite canonical values from LinkMetadata.parseCanonical,
-- original whole-program production Linker validation, and binding these values
-- to that SAME immutable program snapshot. This is not that validation prepass.
-- In particular, do not replace raw values with stricter decodeManifest results:
-- opaque unreachable static rows must not be reinterpreted or rejected here.
--
-- This module has no IO, ZIP, hash, CRC, filter, class/payload or publication
-- operation. It returns full canonical identity keys only. The separate existing
-- string-ref PruneCore model and its bounds are not a substitute for this seam.
module MetadataReachability
  ( Reachability (..)
  , analyzeReachability
  , forceKeyStrings
  ) where

import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import LinkMetadata (JVal (..), linkFormat, linkVersion, renderCanonical)

-- | Sorted, duplicate-free full canonical identities, never short names.
data Reachability = Reachability
  { rootKeys :: [String]
  , reachableKeys :: [String]
  } deriving (Eq, Show)

type Fields = [(String, JVal)]
type Bindings = Map.Map String (String, Fields)
type Definitions = Map.Map String (Map.Map String Fields)

-- | Entry record plus link values in archive order. Duplicate module/binding
-- identities refuse globally, including unreachable bindings. Constructor tables
-- are retained by the eventual caller; their full keys are checked, not reached.
-- Error text is diagnostic; which error wins for multiply-invalid input is not
-- an API guarantee. No pruning/write may occur after a Left result.
analyzeReachability :: JVal -> [JVal] -> Either String Reachability
analyzeReachability entry links = do
  (declaring, entryKey) <- entryRoot entry
  (manifests, bindings, constructors) <- indexLinks links
  roots <- rootsFor declaring entryKey bindings
  let forwarded = forwardedModulesOf bindings
      byModule = bindingsByModule bindings
      staticByModule = staticKeysByModule manifests
  reached0 <- reach roots bindings constructors (staticDefinitions manifests)
                 forwarded byModule
  -- Note [Class-bound forwarding evidence]: a module declaring any
  -- binding with a "forwarded" key carries class-level GhcForwarders
  -- evidence whose payload is the SHA-256 of its ENTIRE manifest
  -- (Linker Note [Checked Forwarding Evidence]), so removing even one
  -- unreachable binding/static row from a still-reachable forwarded
  -- module breaks the verified pair. 'reach' therefore expands to
  -- every binding of a forwarded module once any binding of it is
  -- visited (their refs/static dependencies are traversed as required
  -- dependencies), and the module's static_defs row keys join the kept
  -- set here. The manifest bytes are preserved exactly: no digest is
  -- recomputed and nothing is re-signed by this driver. Presence of
  -- the key with any value triggers preservation (fail closed);
  -- malformed forwarded rows are refused by the original Linker
  -- validation and are never laundered into an altered pair.
  let preserved = Set.intersection forwarded
        (Set.fromList [owner | (key, (owner, _)) <- Map.toList bindings
                             , Set.member key reached0])
      reached = Set.union reached0
        (Set.fromList [k | m <- Set.toList preserved
                         , k <- Map.findWithDefault [] m staticByModule])
      !forcedRoots = forceKeyStrings (Set.toAscList roots)
      !forcedReached = forceKeyStrings (Set.toAscList reached)
  pure (Reachability forcedRoots forcedReached)

-- | Modules declaring at least one binding row carrying a "forwarded"
-- key (any value; see Note [Class-bound forwarding evidence]).
forwardedModulesOf :: Bindings -> Set.Set String
forwardedModulesOf bindings =
  Set.fromList [owner | (_, (owner, fields)) <- Map.toList bindings
                      , lookup "forwarded" fields /= Nothing]

bindingsByModule :: Bindings -> Map.Map String [String]
bindingsByModule bindings =
  Map.fromListWith (++) [(owner, [key]) | (key, (owner, _)) <- Map.toList bindings]

-- | Keyable static_defs row identities per declaring module. Rows of a
-- preserved forwarded module must survive filtering byte-identically,
-- including rows whose identity is no declared binding.
staticKeysByModule :: Map.Map String Fields -> Map.Map String [String]
staticKeysByModule manifests = Map.map rowKeys manifests
  where
    rowKeys fields = case lookup "static_defs" fields of
      Just (JArr values) -> [key | Just key <- map staticRowKey values]
      _ -> []
    staticRowKey (JObj rowFields) = case lookup "id" rowFields of
      Just value@(JObj (_ : _)) -> Just (renderCanonical value)
      _ -> Nothing
    staticRowKey _ = Nothing

-- | Fully evaluate canonical identity key Strings before they escape the
-- index. Unevaluated keys are render thunks that keep the binding, manifest
-- and constructor maps (and through them every supplied link value) alive
-- until some later stage happens to compare them.
forceKeyStrings :: [String] -> [String]
forceKeyStrings keys = forceKeys keys `seq` keys
  where
    forceKeys [] = ()
    forceKeys (key : rest) = forceChars key `seq` forceKeys rest
    forceChars [] = ()
    forceChars (character : rest) = character `seq` forceChars rest

object :: String -> JVal -> Either String Fields
object _ (JObj fields) = Right fields
object what _ = Left (what ++ " must be an object")

nonemptyString :: String -> Maybe JVal -> Either String String
nonemptyString _ (Just (JStr text)) | not (null text) = Right text
nonemptyString what _ = Left what

array :: String -> Maybe JVal -> Either String [JVal]
array _ (Just (JArr values)) = Right values
array what _ = Left what

identityKey :: String -> Maybe JVal -> Either String String
identityKey _ (Just value@(JObj (_ : _))) = Right (renderCanonical value)
identityKey what _ = Left (what ++ ": identity must be a non-empty object")

entryRoot :: JVal -> Either String (String, String)
entryRoot entry = do
  fields <- object "entry.json" entry
  -- B3: field-shape check over one member set plus an arity check
  -- (linear, no sort). The four expected names are distinct, so a
  -- four-field record whose name set equals the expected set carries
  -- exactly those names once each; duplicates or missing names
  -- refuse exactly like the old sorted comparison.
  let names = map fst fields
  if length names /= 4
    || Set.fromList names
      /= Set.fromList ["declaring_module", "entry", "io", "schema"]
    then Left "entry.json: unsupported executable-entry record"
    else pure ()
  -- Python's numeric equality treats True as 1. Preserve that graph-helper
  -- behavior; the mandatory original Linker prepass owns actual entry schema.
  if lookup "schema" fields `notElem` [Just (JNum 1), Just (JBool True)]
      || lookup "io" fields /= Just (JBool True)
    then Left "entry.json: expected schema 1 IO executable entry"
    else pure ()
  declaring <- nonemptyString "entry.json: missing declaring module or root identity"
                             (lookup "declaring_module" fields)
  let wanted = JObj [("entity", JStr "binding"), ("module", JStr ":Main")
                   , ("name", JStr "main"), ("ns", JStr "v"), ("unit", JStr "main")]
  key <- identityKey "entry root" (lookup "entry" fields)
  if key /= renderCanonical wanted
    then Left "entry.json: only the recorded unnumbered :Main.main root is supported"
    else pure (declaring, key)

indexLinks :: [JVal] -> Either String
  (Map.Map String Fields, Bindings, Set.Set String)
indexLinks [] = Left "program contains no link manifests"
indexLinks links = foldM add (Map.empty, Map.empty, Set.empty) links
  where
    add (!manifests, !bindings, !constructors) value = do
      fields <- object "link manifest" value
      name <- nonemptyString "link manifest: missing module name" (lookup "module" fields)
      if Map.member name manifests
        then Left ("duplicate manifest for module " ++ name)
        else pure ()
      if lookup "format" fields /= Just (JStr linkFormat)
          || lookup "version" fields /= Just (JNum linkVersion)
        then Left (name ++ ": expected " ++ linkFormat ++ " version " ++ show linkVersion)
        else pure ()
      _ <- nonemptyString (name ++ ": missing RTS ABI") (lookup "rts_abi" fields)
      rows <- array (name ++ ": bindings must be an array") (lookup "bindings" fields)
      cons <- array (name ++ ": constructors must be an array") (lookup "constructors" fields)
      constructors' <- foldM (addConstructor name) constructors (zip [0 :: Int ..] cons)
      bindings' <- foldM (addBinding name) bindings (zip [0 :: Int ..] rows)
      pure (Map.insert name fields manifests, bindings', constructors')

    addConstructor name keys (index, value) = do
      fields <- object (name ++ ": constructor " ++ show index) value
      key <- identityKey (name ++ ": constructor " ++ show index) (lookup "id" fields)
      pure (Set.insert key keys)

    addBinding name bindings (index, value) = do
      fields <- object (name ++ ": binding " ++ show index) value
      key <- identityKey (name ++ ": binding " ++ show index) (lookup "id" fields)
      if Map.member key bindings
        then Left (name ++ ": duplicate binding identity " ++ key)
        else pure (Map.insert key (name, fields) bindings)

rootsFor :: String -> String -> Bindings -> Either String (Set.Set String)
rootsFor declaring entryKey bindings = do
  case Map.lookup entryKey bindings of
    Nothing -> Left "recorded entry root is absent from the link manifests"
    Just (owner, _)
      | owner /= declaring ->
          Left "recorded entry root is not declared by entry.json's declaring module"
      | otherwise -> Right ()
  -- B3: single left-to-right pass over the binding table stopping
  -- at the second flush root (linear, constant space). Zero, one, or
  -- many decide exactly like the old whole-table comprehension,
  -- including the ambiguity refusal.
  case flushRoots (Map.toList bindings) of
    [] -> Right (Set.singleton entryKey)
    [key] -> Right (Set.fromList [entryKey, key])
    _ -> Left "ambiguous GHC.Internal.TopHandler.flushStdHandles root"
  where
    flushRoots = go []
      where
        go found [] = found
        -- B3: the two-root cap is a pattern match, not a 'length'
        -- retraversal of the accumulator per row.
        go found@(_ : _ : _) _ = found
        go found ((key, (owner, fields)) : rest)
          | isFlushRoot owner fields = go (key : found) rest
          | otherwise = go found rest
    isFlushRoot owner fields = owner == "GHC.Internal.TopHandler" && case lookup "id" fields of
      Just (JObj ident) ->
        lookup "module" ident == Just (JStr owner)
          && lookup "name" ident == Just (JStr "flushStdHandles")
          && lookup "ord" ident == Nothing
      _ -> False

-- Defining-module, last valid matching definition wins. Invalid/unkeyable
-- rows and non-array static_defs remain opaque, as in the Python oracle.
staticDefinitions :: Map.Map String Fields -> Definitions
staticDefinitions = Map.map definitions
  where
    definitions fields = case lookup "static_defs" fields of
      Just (JArr rows) -> addAll Map.empty rows
      _ -> Map.empty
    -- Total: explicit strict recursion over rows (no bare 'foldl'').
    addAll !defs [] = defs
    addAll !defs (row : rest) = addAll (add defs row) rest
    add defs (JObj fields) = case identityKey "static definition" (lookup "id" fields) of
      Right key -> Map.insert key fields defs
      Left _ -> defs
    add defs _ = defs

reach :: Set.Set String -> Bindings -> Set.Set String -> Definitions
      -> Set.Set String -> Map.Map String [String]
      -> Either String (Set.Set String)
reach roots bindings constructors definitions forwarded byModule =
  go Set.empty (Set.toList roots)
  where
    go !reached [] = Right reached
    go !reached (key : pending)
      | Set.member key reached = go reached pending
      | otherwise = case Map.lookup key bindings of
          Nothing -> Left ("reachable binding is missing: " ++ key)
          Just (owner, fields) -> do
            -- B3: the kind field is looked up once per binding instead
            -- of once per decision below.
            let kindField = lookup "kind" fields
            refs <- case lookup "refs" fields of
              Just (JArr values) -> Right values
              _ | kindField == Just (JStr "addr") -> Right []
                | otherwise -> Left ("reachable binding " ++ key ++ " has no refs array")
            work <- foldM (reference key) pending refs
            work' <- if kindField == Just (JStr "static")
              then staticEdges key owner work
              else Right work
            -- Note [Class-bound forwarding evidence]: visiting one
            -- binding of a forwarded module makes the whole module
            -- required, so enqueue every binding it declares; their
            -- own refs/static edges are then traversed normally.
            let work'' = if Set.member owner forwarded
                         then Map.findWithDefault [] owner byModule ++ work'
                         else work'
            go (Set.insert key reached) work''

    reference key work (JObj fields) = case lookup "entity" fields of
      Just (JStr "binding") -> do
        dep <- identityKey ("reference from " ++ key) (Just (JObj fields))
        pure (dep : work)
      Just (JStr "constructor") -> do
        con <- identityKey ("constructor reference from " ++ key) (Just (JObj fields))
        if Set.member con constructors
          then Right work
          else Left ("reachable binding " ++ key ++ " names a missing constructor")
      _ -> Left ("reachable binding " ++ key ++ " has an unsupported reference identity")
    reference key _ _ = Left ("binding " ++ key ++ " has a non-object reference")

    staticEdges key owner work = do
      fields <- case Map.lookup owner definitions >>= Map.lookup key of
        Nothing -> Left ("reachable static binding " ++ key ++ " has no static definition")
        Just value -> Right value
      args <- array ("static definition " ++ key ++ " has no args array")
                    (lookup "args" fields)
      foldM (staticArg key) work args

    staticArg key work (JObj fields) = case lookup "static" fields of
      Just value@(JObj ident)
        | lookup "entity" ident == Just (JStr "binding")
          && lookup "kind" fields /= Just (JStr "constructor") -> do
            dep <- identityKey ("static dependency from " ++ key) (Just value)
            pure (dep : work)
      _ -> Right work
    staticArg _ work _ = Right work
