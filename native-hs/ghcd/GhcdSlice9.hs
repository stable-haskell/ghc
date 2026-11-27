-- SPDX-License-Identifier: Apache-2.0
-- | Slice 9 transitive multi-package invalidation over real 207-boot
-- interfaces ('GhcdMain' self-check legs, 'GhcdSlice9Check', and the
-- @--mcp@ ABI plan in 'GhcdMcpTools').
--
-- 'loadBootInterfaces' reads the real boot-archive digests
-- (@.build\/boot-archive\/bootlib.index.json@ plus one @.jstg.json@
-- document per boot module): each entry carries the module name, the
-- 32-hex interface hash, and the @(module, hash)@ import edges straight
-- out of the archive's @interface@ object. A missing index, a missing
-- document, or a malformed hash fails closed with 'Left', never a
-- partial interface set. 'resolveClosure' splits one home module's
-- transitive import closure into home modules (re-checked by
-- 'IncrementalChecker.planAbiInvalidation') and pinned boot modules
-- (never invalidated); a reachable import cycle fails closed with
-- 'Left' ('detectCycle' reports the cycle path for diagnostics).
--
-- See Note [Slice 9 boot-backed invalidation].
module GhcdSlice9
  ( BootIface (..)
  , bootModuleNames
  , loadBootInterfaces
  , detectCycle
  , resolveClosure
  ) where

import Control.Exception (SomeException, try)
import Data.Char (isSpace)
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- Note [Slice 9 boot-backed invalidation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Home-workspace invalidation bottoms out at the boot archive: the 207
-- @.build\/boot-archive@ JSTG documents are the trusted interface
-- boundary (each carries a 32-hex @interface.hash@ plus hashed import
-- edges), so a home import that resolves into the boot set is reported
-- pinned and never scheduled for re-check. Home-to-home edges plan
-- through 'IncrementalChecker.planAbiInvalidation'; only cycles fail
-- closed, because an import cycle has no valid re-check order.
--
-- See Note [Slice 9 boot-backed invalidation] at 'loadBootInterfaces',
-- 'detectCycle' and 'resolveClosure'.

-- | One boot-archive interface digest: the module name, its 32-hex
-- interface hash, and its hashed import edges.
-- See Note [Slice 9 boot-backed invalidation].
data BootIface = BootIface
  { biModule :: !String
  , biHash :: !String
  , biImports :: ![(String, String)]
  } deriving (Eq, Show)

-- | Sorted boot module names: the pinned-import universe for
-- 'resolveClosure'.
bootModuleNames :: [BootIface] -> [String]
bootModuleNames ifaces = sort [biModule i | i <- ifaces]

-- | Total read with 'IOException' (and decoding errors) mapped to
-- 'Left'. The byte count is forced so lazy-IO failures surface here,
-- not at a later use site.
readFileSafe :: FilePath -> IO (Either String String)
readFileSafe p = do
  e <- (try (readFile p) :: IO (Either SomeException String))
  case e of
    Left err -> return (Left (p ++ ": " ++ show err))
    Right s -> let n = length s in n `seq` return (Right s)

-- | A 32-hex interface digest: exactly the archive's hash shape.
validHash :: String -> Bool
validHash h = length h == 32 && all isHex h
  where
    isHex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- | Total quoted-string reader: the body plus the remainder, 'Nothing'
-- on truncation or a missing opener.
takeQuoted :: String -> Maybe (String, String)
takeQuoted ('"' : cs) = go cs []
  where
    go [] _acc = Nothing
    go ('"' : rest) acc = Just (reverse acc, rest)
    go ('\\' : e : rest) acc = go rest (esc e : acc)
    go ('\\' : []) _acc = Nothing
    go (c : rest) acc = go rest (c : acc)
    esc 'n' = '\n'
    esc 't' = '\t'
    esc 'r' = '\r'
    esc c = c
takeQuoted _other = Nothing

-- | Skip whitespace, then expect one literal character.
expectChar :: Char -> String -> Maybe String
expectChar w s = case dropWhile isSpace s of
  (c : rest) | c == w -> Just rest
  _notW -> Nothing

-- | Remainder just past the first @"key" :@ occurrence, 'Nothing' when
-- the key never occurs with a colon.
seekKey :: String -> String -> Maybe String
seekKey s key = find s
  where
    pat = "\"" ++ key ++ "\""
    find [] = Nothing
    find t@(_ : rest)
      | pat `isPrefixOf` t = case expectChar ':' (drop (length pat) t) of
          Just v -> Just v
          Nothing -> find rest
      | otherwise = find rest

-- | Raw quoted span including both quotes, plus the remainder.
-- 'Nothing' on truncation or a missing opener.
spanQuoted :: String -> Maybe (String, String)
spanQuoted ('"' : cs) = go cs ['"']
  where
    go [] _acc = Nothing
    go ('"' : rest) acc = Just (reverse ('"' : acc), rest)
    go ('\\' : e : rest) acc = go rest (e : '\\' : acc)
    go ('\\' : []) _acc = Nothing
    go (c : rest) acc = go rest (c : acc)
spanQuoted _other = Nothing

-- | Raw balanced @{}@\/@[]@ span from an opening bracket, plus the
-- remainder. Strings (with backslash escapes) never affect depth.
-- 'Nothing' on truncation.
spanBalanced :: String -> Maybe (String, String)
spanBalanced s = go s 0 False []
  where
    go :: String -> Int -> Bool -> String -> Maybe (String, String)
    go [] _depth _inStr _acc = Nothing
    go (c : rest) depth inStr acc
      | inStr = case c of
          '\\' -> case rest of
            [] -> Nothing
            (e : rest2) -> go rest2 depth True (e : '\\' : acc)
          '"' -> go rest depth False ('"' : acc)
          _ch -> go rest depth True (c : acc)
      | c == '"' = go rest depth True ('"' : acc)
      | c == '{' || c == '[' = go rest (depth + 1) False (c : acc)
      | c == '}' || c == ']' =
          if depth <= 1
          then Just (reverse (c : acc), rest)
          else go rest (depth - 1) False (c : acc)
      | otherwise = go rest depth False (c : acc)

-- | Capture one JSON value starting at the first non-space character:
-- the raw value text plus the remainder. Total: scalars run to the
-- next top-level delimiter.
captureValue :: String -> Maybe (String, String)
captureValue s = case dropWhile isSpace s of
  v@('"' : _) -> spanQuoted v
  v@('{' : _) -> spanBalanced v
  v@('[' : _) -> spanBalanced v
  v -> case break (`elem` ",}") v of
    (scalar, rest) -> Just (scalar, rest)

-- | Top-level @(key, rawValue)@ pairs of one JSON object, in order.
-- Nested objects never leak their keys: values are captured balanced,
-- so a leading @bindings@ array cannot shadow the top-level
-- @"module"@ and @"interface"@ objects no matter the key order.
topFields :: String -> [(String, String)]
topFields s = case expectChar '{' s of
  Nothing -> []
  Just body -> loop body
  where
    loop t = case dropWhile isSpace t of
      ('}' : _rest) -> []
      trimmed -> case takeQuoted trimmed of
        Nothing -> []
        Just (k, rest1) -> case expectChar ':' rest1 of
          Nothing -> []
          Just rest2 -> case captureValue rest2 of
            Nothing -> []
            Just (val, rest3) -> (k, val) : case dropWhile isSpace rest3 of
              (',' : rest4) -> loop rest4
              _noComma -> []

-- | Every @"path"@ value in an archive index, in index order.
extractPaths :: String -> [String]
extractPaths s = case seekKey s "path" of
  Nothing -> []
  Just v -> case takeQuoted (dropWhile isSpace v) of
    Nothing -> []
    Just (p, rest) -> p : extractPaths rest

-- | Parse one archive document into its interface digest. Import
-- objects are read one brace-delimited object at a time, so a missing
-- key in one object never borrows its neighbour's values.
-- See Note [Slice 9 boot-backed invalidation].
parseBootDoc :: String -> String -> Either String BootIface
parseBootDoc rel s = do
  let fields = topFields s
  modObj <- note ("no module object in " ++ rel) (lookup "module" fields)
  nameVal <- note ("no module name in " ++ rel) (seekKey modObj "name")
  (name, _rest) <- note ("bad module name in " ++ rel)
    (takeQuoted (dropWhile isSpace nameVal))
  ifObj <- note ("no interface object in " ++ rel) (lookup "interface" fields)
  hashVal <- note ("no interface hash in " ++ rel) (seekKey ifObj "hash")
  (hash, _rest2) <- note ("bad interface hash in " ++ rel)
    (takeQuoted (dropWhile isSpace hashVal))
  if validHash hash
    then Right (BootIface name hash (parseImports ifObj))
    else Left ("bad interface hash in " ++ rel)
  where
    note e m = maybe (Left e) Right m

-- | Import edges of one @interface@ object: flat @{"module",
-- "hash"}@ objects only; anything else contributes nothing.
parseImports :: String -> [(String, String)]
parseImports s = case seekKey s "imports" of
  Nothing -> []
  Just v -> case expectChar '[' v of
    Nothing -> []
    Just arr -> go arr
  where
    go t = case dropWhile isSpace t of
      (']' : _rest) -> []
      ('{' : rest) ->
        let (obj, after) = break (== '}') rest
            edge = case (seekKey obj "module", seekKey obj "hash") of
              (Just mv, Just hv) ->
                case (takeQuoted (dropWhile isSpace mv)
                     , takeQuoted (dropWhile isSpace hv)) of
                  (Just (m, _u), Just (h, _v)) -> [(m, h)]
                  _noEdge -> []
              _noKeys -> []
        in edge ++ go (drop 1 after)
      _noBrace -> []

-- | Load every boot interface digest beneath an archive root (the
-- directory holding @bootlib.index.json@ and the @docs\/@ tree).
-- Total and fail-closed: 'Left' names the first missing or malformed
-- input, never a partial set.
-- See Note [Slice 9 boot-backed invalidation].
loadBootInterfaces :: FilePath -> IO (Either String [BootIface])
loadBootInterfaces root = do
  eIndex <- readFileSafe (root ++ "/bootlib.index.json")
  case eIndex of
    Left err -> return (Left err)
    Right index ->
      let paths = extractPaths index
      in if null paths
         then return (Left ("boot archive index has no docs: " ++ root))
         else do
           eDocs <- mapM (loadOne root) paths
           case [e | Left e <- eDocs] of
             (e : _rest) -> return (Left e)
             [] -> return (Right [i | Right i <- eDocs])
  where
    loadOne r rel = do
      eDoc <- readFileSafe (r ++ "/" ++ rel)
      case eDoc of
        Left err -> return (Left err)
        Right doc -> return (parseBootDoc rel doc)

-- | First import cycle over home @(module, imports)@ pairs, as the
-- sorted visit order reports it, or 'Nothing' for an acyclic graph.
-- Keys and dependencies visit in sorted order, so the reported cycle
-- is deterministic.
-- See Note [Slice 9 boot-backed invalidation].
detectCycle :: [(String, [String])] -> Maybe [String]
detectCycle pairs = go (sort (Map.keys env)) Set.empty
  where
    env = Map.fromListWith (++) [(m, nub is) | (m, is) <- pairs]
    go [] _done = Nothing
    go (k : ks) done
      | k `Set.member` done = go ks done
      | otherwise = case visit k done [] of
          (_done, Just cyc) -> Just cyc
          (done2, Nothing) -> go ks done2
    visit n done stack
      | n `elem` stack = (done, Just (dropWhile (/= n) stack ++ [n]))
      | n `Set.member` done = (done, Nothing)
      | otherwise =
          let deps = sort (Map.findWithDefault [] n env)
          in case foldDeps done deps (stack ++ [n]) of
               (done2, Just cyc) -> (done2, Just cyc)
               (done2, Nothing) -> (Set.insert n done2, Nothing)
    foldDeps doneAcc [] _stack = (doneAcc, Nothing)
    foldDeps doneAcc (m : ms) stack = case visit m doneAcc stack of
      (doneAcc2, Just cyc) -> (doneAcc2, Just cyc)
      (doneAcc2, Nothing) -> foldDeps doneAcc2 ms stack

-- | Split one home module's transitive import closure into @(home,
-- pinnedBoot)@: home modules plan through the ABI gate, boot modules
-- resolve into the archive set and are never invalidated. Imports
-- naming neither a home module nor a boot module are dropped (the
-- Slice-8 dangling-import tolerance); an unknown root or a reachable
-- import cycle fails closed with 'Left'.
-- See Note [Slice 9 boot-backed invalidation].
resolveClosure :: [(String, [String])] -> [BootIface] -> String
               -> Either String ([String], [String])
resolveClosure pairs boots root
  | not (Map.member root home || root `Set.member` bootSet) =
      Left ("unknown module " ++ root)
  | otherwise = case detectCycle homePairs of
      Just cyc -> Left ("cyclic import: " ++ unwords cyc)
      Nothing -> Right (sort homeClosure, sort pinned)
  where
    home = Map.fromListWith (++) [(m, nub is) | (m, is) <- pairs]
    bootSet = Set.fromList (bootModuleNames boots)
    reach seen [] = seen
    reach seen (m : ms)
      | m `Set.member` seen = reach seen ms
      | otherwise = case Map.lookup m home of
          Nothing -> reach (Set.insert m seen) ms
          Just is -> reach (Set.insert m seen) (is ++ ms)
    reached = reach Set.empty [root]
    homePairs =
      [(m, [i | i <- Map.findWithDefault [] m home, Map.member i home])
      | m <- Set.toList reached, Map.member m home]
    homeClosure = [m | m <- Set.toList reached, Map.member m home]
    pinned = [m | m <- Set.toList reached, m `Set.member` bootSet]
