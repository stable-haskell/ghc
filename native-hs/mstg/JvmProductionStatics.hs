-- SPDX-License-Identifier: Apache-2.0
-- | Static data in a production module is allocated by the RTS linker.
-- See Note [Static boot bindings].
module JvmProductionStatics (dataManifest) where

import Control.Monad (unless)
import Data.Char (isAscii, isAlphaNum, ord)
import Data.Int (Int64)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Numeric (showHex)
import Text.Read (readMaybe)
import qualified LinkMetadata as L
import MstgAst

-- Note [Static boot bindings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The linker ties the knot between top-level constructor objects. Preserve
-- the references by identity, including forward edges and address literals.
-- A code-free module still has one Code subclass and a link document. A
-- mixed module needs executable labels too, so reject it as a whole until
-- its code and static tables can be emitted together.
dataManifest :: (MstgIdent -> L.Identity) -> MstgModule -> Either String L.Manifest
dataManifest ident mm = do
  owner <- moduleOwner (mstgUnit mm) (mstgName mm)
  rows <- concat <$> mapM item (mstgItems mm)
  let bindings = map fst rows
      defs = [def | (_, Just def) <- rows]
      keys = Map.fromList [(L.identityKey (L.bindingId b), ()) | b <- bindings]
  unless (Map.size keys == length bindings) (bad "duplicate binding")
  mapM_ (checkRef keys) (concatMap L.bindingRefs bindings)
  ctors <- mapM ctor (mstgDataCons mm)
  let result = L.Manifest (mstgUnit mm) (mstgName mm) owner bindings [] [] ctors defs
  decoded <- L.decodeManifest (L.encodeManifest result)
  unless (decoded == result) (bad "manifest round-trip mismatch")
  pure result
  where
    bad why = Left ("production-rts: " ++ mstgName mm ++ ": " ++ why)
    -- A constructor worker has a value identity in the static
    -- argument list. The pruner also needs its constructor identity.
    workers = Map.fromList
      [(v, c) | MstgExternal v 0 "constructor" "con-worker" _ _ <- mstgExternals mm
              , let c = v { miNamespace = "d" }, Map.member c fields]
    fields = Map.fromList [(c, map repSpelling rs) | MstgDataCon c _ _ _ (FieldReps rs) <- mstgDataCons mm]
    item (MStringItem b bytes) = do
      unless (binderReps b == [MstgRep "addr"]) (bad "non-address string")
      pure [(row b [] L.KindAddr (Just bytes), Nothing)]
    item (MBindGroup _ binds) = mapM binding binds
    binding (MstgBind b (MConRhs _ c args _)) = do
      rs <- maybe (bad ("missing layout for " ++ miName c)) Right (Map.lookup c fields)
      unless (length rs == length args) (bad ("wrong field count for " ++ miName c))
      as <- sequence (zipWith arg rs args)
      let refs = ident c : [i | L.ArgStatic i _ <- as] ++
                 [ident k | MVarArg v <- args, Just k <- [Map.lookup v workers]]
          unique = Map.elems (Map.fromList [(L.identityKey r, r) | r <- refs])
      pure (row b unique L.KindStatic Nothing, Just (L.StaticDef (ident (binderIdent b)) (ident c) as))
    binding (MstgBind b _) = bad ("executable boot binding requires code: " ++ miName (binderIdent b))
    row b refs kind bytes = L.Binding (ident (binderIdent b)) refs kind Nothing Nothing Nothing Nothing bytes Nothing
    checkRef keys r
      | L.identEntity r == "binding", L.identModule r == mstgName mm,
        L.identUnit r == mstgUnit mm, Map.notMember (L.identityKey r) keys =
          bad ("unbound static reference " ++ L.identName r)
      | otherwise = Right ()
    ctor (MstgDataCon c _ tag arity (FieldReps rs))
      | tag > 0 && tag <= 2147483647 && arity == toInteger (length rs) =
          Right (L.Constructor (ident c) (fromInteger tag) (map repSpelling rs))
      | otherwise = bad ("invalid constructor layout " ++ miName c)
    ctor (MstgDataCon c _ _ _ (UnboxedLayout _)) = bad ("unboxed constructor " ++ miName c)
    arg rep (MVarArg v)
      | rep == "addr" = Right (L.ArgStatic (ident v) "addr")
      | rep `elem` ["lifted","unlifted","boxed"] =
          Right (L.ArgStatic (ident v) (if miNamespace v == "d" then "constructor" else "binding"))
      | otherwise = bad ("non-reference static variable " ++ miName v)
    arg "addr" (MLitArg NullAddrLit) = Right L.ArgNullAddr
    arg rep (MLitArg (NumberLit ty raw))
      | ty == rep, length raw <= 20, Just n <- readMaybe raw :: Maybe Integer,
        show n == raw, withinLane rep n =
          -- Linker decodes the bit pattern through Long.parseLong.
          Right (L.ArgWord (show (fromInteger n :: Int64)))
    arg rep (MLitArg _) = bad ("invalid static literal for " ++ rep)

withinLane :: String -> Integer -> Bool
withinLane rep n = case lookup rep lanes of
  Just (lo, hi) -> n >= lo && n < hi
  Nothing -> False
  where
    lanes = concat
      [[("int" ++ suffix, (-bound, bound)), ("word" ++ suffix, (0, 2 * bound))]
       | (suffix, bits) <- [("",64),("8",8),("16",16),("32",32),("64",64)] :: [(String, Int)]
       , let bound = 2 ^ (bits - 1)]

-- Match ghcjvm.rts.UnitPaths.modulePrefix, including versioned units.
moduleOwner :: String -> String -> Either String String
moduleOwner unit name
  | null unit || any (\c -> c < ' ' || c > '~') unit = Left "production-rts: bad unit"
  | null name || ".." `isInfixOf` name || any invalid name || take 1 name == "." || take 1 (reverse name) == "." =
      Left "production-rts: bad module"
  | otherwise = Right ("hs/" ++ concatMap escape unit ++ "/" ++ map slash name)
  where
    invalid c = not (isAscii c && (isAlphaNum c || c `elem` "._'"))
    escape 'z' = "zz"
    escape '.' = "zi"
    escape c | isAlphaNum c || c `elem` "_-" = [c]
             | otherwise = "zx" ++ showHex (ord c) ""
    slash '.' = '/'
    slash c = c
