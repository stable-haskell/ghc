{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Surface syntax for @{-# LANGUAGE JavaScriptFFI #-}@ declarations on
-- WasmGC: import/export declaration AST, 'JSVal' marshaling descriptors,
-- and fail-closed @$1@-placeholder validation.
--
-- The accepted surface mirrors GHC 9.14:
--
-- * @foreign import javascript unsafe\/safe\/interruptible "<snippet>" hsName
--   :: t1 -> ... -> IO tn@
-- * @foreign export javascript "exportName" hsFn :: t1 -> ... -> IO tn@
--
-- Haskell 'Closure' values never cross the boundary unwrapped
-- (INV-HEAP-005): the only reference-typed marshaling descriptor is
-- 'JT_JSVal', which lowers to @(ref null extern)@.  Any snippet that
-- names the @Closure@ token is rejected while parsing.
module WasmGcJsFfiAst
  ( JsSafety (..)
  , JsType (..)
  , JsImportDecl (..)
  , JsExportDecl (..)
  , parseJsType
  , renderJsType
  , PlaceholderIndexError (..)
  , parsePlaceholderIndex
  , parsePlaceholders
  , validateSnippet
  , snippetArity
  , isIOType
  , sortedPlaceholdersB3
  , validateSnippetB3
  ) where

import Data.Char (digitToInt, isAlphaNum, isDigit, isSpace)
import Data.List (nub, sort)
import qualified Data.Set as Set

-- | Import safety: @unsafe@ runs synchronously on the calling thread;
-- @safe@ and @interruptible@ may suspend on a 'Promise'.
data JsSafety
  = JsUnsafe
  | JsSafe
  | JsInterruptible
  deriving (Eq, Show)

-- | Marshaling descriptors. 'JT_JSVal' is the sole reference shape and
-- denotes a unified-GC JS object (@(ref null extern)@); every other
-- descriptor is unboxed numeric or unit. 'JT_IO' wraps result types.
data JsType
  = JT_JSVal
  | JT_JSString
  | JT_Int
  | JT_Int32
  | JT_Int64
  | JT_Word
  | JT_Word32
  | JT_Word64
  | JT_Double
  | JT_Bool
  | JT_Unit
  | JT_IO JsType
  deriving (Eq, Show)

-- | A @foreign import javascript@ declaration: Haskell name, raw JS
-- snippet, safety, argument types and result type.
data JsImportDecl = JsImportDecl
  { jiHsName :: String
  , jiSnippet :: String
  , jiSafety :: JsSafety
  , jiArgTypes :: [JsType]
  , jiResultType :: JsType
  } deriving (Eq, Show)

-- | A @foreign export javascript@ declaration: JS-visible name,
-- backing Haskell function name, argument types and result type.
data JsExportDecl = JsExportDecl
  { jeJsName :: String
  , jeHsName :: String
  , jeArgTypes :: [JsType]
  , jeResultType :: JsType
  } deriving (Eq, Show)

-- | Parse one marshaling descriptor token.
parseJsType :: String -> Either String JsType
parseJsType s = case words s of
  ["JSVal"] -> Right JT_JSVal
  ["JSString"] -> Right JT_JSString
  ["Int"] -> Right JT_Int
  ["Int32"] -> Right JT_Int32
  ["Int64"] -> Right JT_Int64
  ["Word"] -> Right JT_Word
  ["Word32"] -> Right JT_Word32
  ["Word64"] -> Right JT_Word64
  ["Double"] -> Right JT_Double
  ["Bool"] -> Right JT_Bool
  ["()"] -> Right JT_Unit
  ["IO", t] -> (JT_IO <$> parseJsType t)
  _ -> Left ("unknown JSFFI type: " ++ s)

-- | Render a descriptor back to its surface token.
renderJsType :: JsType -> String
renderJsType JT_JSVal = "JSVal"
renderJsType JT_JSString = "JSString"
renderJsType JT_Int = "Int"
renderJsType JT_Int32 = "Int32"
renderJsType JT_Int64 = "Int64"
renderJsType JT_Word = "Word"
renderJsType JT_Word32 = "Word32"
renderJsType JT_Word64 = "Word64"
renderJsType JT_Double = "Double"
renderJsType JT_Bool = "Bool"
renderJsType JT_Unit = "()"
renderJsType (JT_IO t) = "IO " ++ renderJsType t

-- | True for @IO@-wrapped result types.
isIOType :: JsType -> Bool
isIOType (JT_IO _) = True
isIOType _ = False

-- Note [Placeholder index bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Placeholder digit runs are parsed as 'Integer' and refused unless
-- they lie in @1 .. maxBound :: Int@ ('parsePlaceholderIndex').
-- @read@ at type 'Int' wraps silently past 'maxBound' (two's
-- complement wraparound with no exception), so a hostile snippet such
-- as @$18446744073709551617@ (@2^64 + 1@, which wraps to @1@) would
-- otherwise compute a garbage index instead of failing closed. Both
-- the emitter-side 'parsePlaceholders' here and the compiler-side
-- 'MstgJsFfiSites.maxPlaceholder' share 'parsePlaceholderIndex', so
-- the bound holds on every path that consumes a placeholder.
--
-- | Why one placeholder digit run fails: @$0@, past-'Int'-range, or
-- not digits at all. See Note [Placeholder index bounds].
data PlaceholderIndexError
  = PlaceholderIndexZero
  | PlaceholderIndexHuge
  | PlaceholderIndexMalformed
  deriving (Eq, Show)

-- | Parse one placeholder digit run, failing closed outside
-- @1 .. maxBound :: Int@. Total on all inputs (a non-digit run is
-- 'PlaceholderIndexMalformed'). See Note [Placeholder index bounds].
parsePlaceholderIndex :: String -> Either PlaceholderIndexError Int
parsePlaceholderIndex ds
  | null ds || any (not . isDigit) ds = Left PlaceholderIndexMalformed
  | n < 1 = Left PlaceholderIndexZero
  | n > toInteger (maxBound :: Int) = Left PlaceholderIndexHuge
  | otherwise = Right (fromInteger n)
  where
    -- Total decimal fold ('read' is partial): the guard above
    -- ensures a non-empty all-digit run, so the fold agrees with
    -- 'read' exactly. See Note [Placeholder index bounds].
    n = go ds 0
    go :: String -> Integer -> Integer
    go [] !acc = acc
    go (d : rest) !acc = go rest (acc * 10 + toInteger (digitToInt d))

-- | Collect every @$k@ positional placeholder index in a snippet,
-- failing closed on a bare @$@ (not followed by digits or an
-- interpolation brace), a @$0@, or a past-'Int'-range index.
-- See Note [Placeholder index bounds]. Template-literal
-- interpolation (@${ ... }@) is descended into so @`${$1}`@ counts
-- as a use of @$1@; an unterminated interpolation fails closed.
parsePlaceholders :: String -> Either String [Int]
parsePlaceholders = go
  where
    go [] = Right []
    go ('$' : '{' : rest) = do
      (inner, after) <- braceSpan rest
      ks1 <- go inner
      ks2 <- go after
      Right (ks1 ++ ks2)
    go ('$' : rest) = case span isDigit rest of
      ([], _) -> Left "jsffi snippet: bare $ without placeholder index"
      (ds, rest') -> case parsePlaceholderIndex ds of
        Left PlaceholderIndexZero ->
          Left "jsffi snippet: placeholder index must start at $1"
        Left PlaceholderIndexHuge ->
          Left "jsffi snippet: placeholder index out of range"
        Left PlaceholderIndexMalformed ->
          Left "jsffi snippet: bare $ without placeholder index"
        Right k -> (k :) <$> go rest'
    go (_ : rest) = go rest
    -- Split a @${@-opened span at its matching close brace,
    -- honouring nesting and quoted spans (with backslash escapes).
    braceSpan s = inBrace 1 s
    inBrace :: Int -> String -> Either String (String, String)
    inBrace _ [] = Left "jsffi snippet: unterminated ${ interpolation"
    inBrace n ('{' : cs) = do
      (inner, rest) <- inBrace (n + 1) cs
      Right ('{' : inner, rest)
    inBrace n ('}' : cs)
      | n <= 1 = Right ([], cs)
      | otherwise = do
          (inner, rest) <- inBrace (n - 1) cs
          Right ('}' : inner, rest)
    inBrace n (q : cs)
      | q == '\'' || q == '"' || q == '`' = do
          (lit, rest) <- quoted q cs
          (inner, after) <- inBrace n rest
          Right (q : lit ++ inner, after)
      | otherwise = do
          (inner, rest) <- inBrace n cs
          Right (q : inner, rest)
    quoted _ [] = Left "jsffi snippet: unterminated string in interpolation"
    quoted q ('\\' : c : cs) = do
      (lit, rest) <- quoted q cs
      Right ('\\' : c : lit, rest)
    quoted _ ('\\' : []) = Left "jsffi snippet: trailing escape in interpolation"
    quoted q (c : cs)
      | c == q = Right ([q], cs)
      | otherwise = do
          (lit, rest) <- quoted q cs
          Right (c : lit, rest)

-- | Highest placeholder index referenced by a snippet (0 when none).
snippetArity :: String -> Either String Int
snippetArity s = do
  ks <- parsePlaceholders s
  Right (foldr max 0 ks)

-- | Validate a snippet against an import arity: every @$k@ must
-- satisfy @1 <= k <= arity@, delimiters must balance outside string
-- literals, and the raw @Closure@ token (an unwrapped internal
-- Haskell closure escape, INV-HEAP-005) is refused.
validateSnippet :: Int -> String -> Either String ()
validateSnippet arity snippet = do
  ks <- parsePlaceholders snippet
  mapM_ (checkRange arity) (sort (nub ks))
  checkBalanced snippet
  checkNoClosure snippet
  where
    checkRange n k
      | k >= 1 && k <= n = Right ()
      | otherwise = Left ("jsffi snippet: $"
          ++ show k ++ " out of range for arity " ++ show n)

-- | Delimiter balance (@()@, @[]@, @{}@) outside single-, double- and
-- template-quoted spans (with backslash escapes honored).
checkBalanced :: String -> Either String ()
checkBalanced s = go s Nothing []
  where
    go [] Nothing [] = Right ()
    go [] (Just _) _ = Left "jsffi snippet: unterminated string literal"
    go [] Nothing (_ : _) = Left "jsffi snippet: unbalanced delimiter"
    go (c : cs) (Just q) stk
      | c == '\\' = case cs of
          [] -> Left "jsffi snippet: trailing escape in string literal"
          (_ : cs') -> go cs' (Just q) stk
      | c == q = go cs Nothing stk
      | otherwise = go cs (Just q) stk
    go (c : cs) Nothing stk
      | c == '\'' || c == '"' || c == '`' = go cs (Just c) stk
      | c `elem` ['(', '[', '{'] = go cs Nothing (c : stk)
      | c == ')' = pop '(' cs stk
      | c == ']' = pop '[' cs stk
      | c == '}' = pop '{' cs stk
      | otherwise = go cs Nothing stk
    pop want cs (top : rest)
      | top == want = go cs Nothing rest
      | otherwise = Left "jsffi snippet: mismatched delimiter"
    pop _ _ [] = Left "jsffi snippet: unbalanced delimiter"

-- | Refuse the raw @Closure@ identifier (an unwrapped internal
-- closure escape); longer identifiers merely containing the word
-- (for example @MyClosureVal@) and @Closure@ inside string literals
-- are left alone.
checkNoClosure :: String -> Either String ()
checkNoClosure s
  | any (== "Closure") (tokenize (stripStrings s)) =
      Left "jsffi snippet: raw Closure escape is forbidden (INV-HEAP-005)"
  | otherwise = Right ()

-- | Blank out single-, double- and template-quoted spans (honouring
-- backslash escapes) so token policing never fires on string data.
stripStrings :: String -> String
stripStrings [] = []
stripStrings (q : cs)
  | q == '\'' || q == '"' || q == '`' = ' ' : skip q cs
  | otherwise = q : stripStrings cs
  where
    skip _ [] = []
    skip d ('\\' : _ : rest) = ' ' : ' ' : skip d rest
    skip d (c : rest)
      | c == d = ' ' : stripStrings rest
      | otherwise = ' ' : skip d rest

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Sorted de-duplicated placeholder indices in one indexed pass:
-- output is identical to @sort (nub ks)@
-- (See Note [B3 WasmGC Host FFI Perf]).
sortedPlaceholdersB3 :: [Int] -> [Int]
sortedPlaceholdersB3 = Set.toAscList . Set.fromList

-- | Validate a snippet against an import arity in one indexed pass:
-- every @$k@ must satisfy @1 <= k <= arity@, delimiters must
-- balance outside string literals, and the raw @Closure@ token is
-- refused.  Contract and refusals match 'validateSnippet'
-- (See Note [B3 WasmGC Host FFI Perf]).
validateSnippetB3 :: Int -> String -> Either String ()
validateSnippetB3 arity snippet = do
  ks <- parsePlaceholders snippet
  mapM_ (checkRange arity) (sortedPlaceholdersB3 ks)
  checkBalanced snippet
  checkNoClosure snippet
  where
    checkRange n k
      | k >= 1 && k <= n = Right ()
      | otherwise = Left ("jsffi snippet: $"
          ++ show k ++ " out of range for arity " ++ show n)

-- | Split on runs of identifier characters.
tokenize :: String -> [String]
tokenize [] = []
tokenize s@(c : _)
  | isIdent c =
      let (tok, rest) = span isIdent s
      in tok : tokenize rest
  | isSpace c = tokenize (dropWhile isSpace s)
  | otherwise = tokenize (drop 1 s)
  where
    isIdent x = isAlphaNum x || x == '_' || x == '$'
