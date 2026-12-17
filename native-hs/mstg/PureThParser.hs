-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | Parser for Template Haskell surface syntax.
--
-- Total and pure: @parseSpliceUnit@ maps source text to 'PureThAst'
-- without touching 'IO', the filesystem, or the host toolchain. Every
-- failure is a 'ParseError' carrying a @(line, col)@ position; the
-- parser never calls 'error' and never probes the environment.
module PureThParser
  ( ParseError (..)
  , SpliceUnit (..)
  , parseSpliceUnit
  , parseExp
  , parsePat
  , parseType
  , parseDecs
  , isReserved
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import MstgTotal (snocView)
import PureThAst

-- | A parse failure with source position.
data ParseError = ParseError
  { peLine :: Int
  , peCol :: Int
  , peMsg :: String
  } deriving (Eq, Show)

-- | One top-level Template Haskell form.
data SpliceUnit
  = UnitQuoteExp Exp
  | UnitQuoteDec [Dec]
  | UnitQuoteType Type
  | UnitQuotePat Pat
  | UnitQuoteTyped Exp
  | UnitSplice SpliceKind Exp
  | UnitVarQuote Name
  | UnitTypeQuote Name
  | UnitQuasi String String
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Lexer
-- ---------------------------------------------------------------------------

-- | Tokens with positions.
data Tok = Tok Int Int TokK
  deriving (Eq, Show)

data TokK
  = TIdent String
  | TInt Integer
  | TStr String
  | TChar Char
  | TSym String
  deriving (Eq, Show)

-- | Lex source text into tokens, tracking @(line, col)@.
-- Note [B3 PureTH Mstg Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 133 linearizes this parser to O(N log N) with single-pass
-- traversals:
--
-- * Symbol scanning ('lexSym') tests characters with the 'isSymChar'
--   predicate (O(1) comparisons, no per-character list allocation or
--   traversal) and computes the longest operator once per symbol
--   token over the hoisted 'opTable' (the old code rebuilt the
--   table and recomputed the match twice per token).
-- * Bracket-quote splitting ('splitBracket') threads a 'ShowS'
--   difference list instead of @(acc ++ chunk)@ re-copying (the old
--   code copied the whole quote body per chunk: O(N^2) on large
--   quotes).
-- * Comma-separated element loops ('moreUnboxed', 'moreCxt')
--   accumulate in reverse and reverse once instead of
--   @(acc ++ [x])@ snocs.
-- * Token re-rendering ('renderToks') is a single 'ShowS' pass.
-- * Adjacent same-name 'FunD' merging ('mergeFunDs') collects each
--   name run once (@collectSame@) and concatenates once instead of
--   re-copying the growing clause prefix per pair.
-- * Token-level keyword\/operator table probes stay direct
--   comparisons over fixed tiny tables (O(1) constants, already
--   linear overall); only size-dependent scans moved to 'Set's
--   (see 'PureThImpurityGate').
--
-- No new flags, no benchmark-specific behavior: accepted language
-- and all parse outputs are byte-identical to the pre-B3
-- implementation.

-- | Operator table for longest-match symbol lexing, hoisted to top
-- level so it is allocated once (ordered longest-first for the
-- prefix match in 'longestOp').
opTable :: [String]
opTable =
  ["::", "=>", "->", "<-", "..", "||", "&&", "$$", "+#", "-#", "*#"
  , "==#", "/=#", "<#", "<=#", ">#", ">=#", "==", "/=", "<=", ">="
  , "++", ">>=", ">>", "=<<", "<<", "**", "^^", "<*>", "<$>"]

-- | Whether a character can start or continue an operator token
-- (O(1) comparisons; replaces the per-character @`elem` symChars@
-- list traversal).
isSymChar :: Char -> Bool
isSymChar c =
  c == '!' || c == '#' || c == '$' || c == '%' || c == '&'
    || c == '*' || c == '+' || c == '.' || c == '/' || c == '<'
    || c == '=' || c == '>' || c == '?' || c == '@' || c == '\\'
    || c == '^' || c == '|' || c == '-' || c == '~' || c == ':'
    || c == ';' || c == ','

lexSrc :: String -> Either ParseError [Tok]
lexSrc = go 1 1
  where
    go _ _ [] = Right []
    go l c (x : xs)
      | x == '\n' = go (l + 1) 1 xs
      | isSpace x = go l (c + 1) xs
      | x == '-' && take 2 (x : xs) == "--" =
          go l (c + 2) (dropWhile (/= '\n') (drop 2 (x : xs)))
      | x == '{' && take 2 (x : xs) == "{-" = goBlock l (c + 2) (drop 2 (x : xs))
      | isAlpha x || x == '_' = lexName l c (x : xs)
      | isDigit x = lexNum l c (x : xs)
      | x == '"' = lexStr l (c + 1) xs []
      | x == '\'' = lexChar l (c + 1) xs
      | otherwise = lexSym l c (x : xs)
    goBlock l c s = case s of
      [] -> Left (ParseError l c "unterminated {- comment -}")
      ('-' : '}' : rest) -> go l (c + 2) rest
      ('\n' : rest) -> goBlock (l + 1) 1 rest
      (_ : rest) -> goBlock l (c + 1) rest
    lexName l c s =
      let (w0, rest0) = span (\y -> isAlphaNum y || y == '_' || y == '\'' || y == '.' || y == '#') s
          -- A trailing '.' terminates the name (e.g. @forall a. ...@):
          -- only dots followed by a name character belong to a
          -- qualified name.
          dots = length (takeWhile (== '.') (reverse w0))
          w = take (length w0 - dots) w0
          rest = replicate dots '.' ++ rest0
      in fmap (Tok l c (TIdent w) :) (go l (c + length w) rest)
    lexNum l c s =
      let (w, rest) = span isDigit s
          -- Totality (INV-QUAL-004): explicit strict tail recursion
          -- over the digit word (identical value to the retired
          -- strict library fold on every input).
          n = digitsB3 0 w
          digitsB3 a [] = a
          digitsB3 a (d : ds) =
            let a' = a * 10 + toInteger (fromEnum d - fromEnum '0')
             in a' `seq` digitsB3 a' ds
          self = Tok l c (TInt n)
      in case rest of
        ('#' : '#' : r) -> fmap ((self :) . (Tok l (c + length w) (TSym "##") :)) (go l (c + length w + 2) r)
        ('#' : r) -> fmap ((self :) . (Tok l (c + length w) (TSym "#") :)) (go l (c + length w + 1) r)
        _ -> fmap (self :) (go l (c + length w) rest)
    lexStr l c s acc = case s of
      [] -> Left (ParseError l c "unterminated string")
      '"' : rest -> fmap (Tok l c (TStr (reverse acc)) :) (go l (c + 1) rest)
      '\\' : e : rest -> case esc e of
        Just ch -> lexStr l (c + 2) rest (ch : acc)
        Nothing -> Left (ParseError l c "invalid escape sequence in string")
      '\n' : _ -> Left (ParseError l c "newline in string")
      (y : rest) -> lexStr l (c + 1) rest (y : acc)
    -- Standard single-character escapes only. The old identity
    -- fallback silently decoded @"\\r"@ as @'r'@ and @"\\q"@ as
    -- @'q'@, so malformed input changed meaning instead of failing
    -- closed; unknown escapes now refuse the whole unit.
    esc 'n' = Just '\n'
    esc 't' = Just '\t'
    esc 'r' = Just '\r'
    esc '0' = Just '\NUL'
    esc 'a' = Just '\a'
    esc 'b' = Just '\b'
    esc 'f' = Just '\f'
    esc 'v' = Just '\v'
    esc '\\' = Just '\\'
    esc '"' = Just '"'
    esc '\'' = Just '\''
    esc _other = Nothing
    lexChar l c s = case s of
      -- A closed single character (or escape) not followed by a name
      -- character is a character literal; otherwise the mark opens a
      -- name quote ('name, ''Type, '(+)).
      ('\\' : e : '\'' : rest)
        | closedQuote rest -> case esc e of
            Just ch -> fmap (Tok l c (TChar ch) :) (go l (c + 4) rest)
            Nothing -> Left (ParseError l c "invalid escape sequence in character literal")
        | otherwise -> quoteSym
      (y : '\'' : rest)
        | closedQuote rest ->
            fmap (Tok l c (TChar y) :) (go l (c + 3) rest)
        | otherwise -> quoteSym
      _ -> quoteSym
      where
        quoteSym = fmap (Tok l c (TSym "'") :) (go l (c + 1) s)
        isNameChar z = isAlphaNum z || z == '_' || z == '\'' || z == '#'
        closedQuote [] = True
        closedQuote (z : _) = not (isNameChar z)
    lexSym l c s =
      let (w, rest) = span isSymChar s
          toks op r = fmap (Tok l c (TSym op) :) (go l (c + length op) r)
      in case w of
        "" -> paren l c s
        -- The longest operator is computed once per symbol token (the
        -- old code recomputed it for both the token and the drop
        -- length); the tail split is O(1) on the already-spanned word.
        _ -> let op = longestOp w in toks op (drop (length op) w ++ rest)
    longestOp w = case [o | o <- opTable, o `isPrefixOf'` w] of
      (o : _) -> o
      [] -> case w of
        (c : _) -> [c]
        [] -> []
    isPrefixOf' [] _ = True
    isPrefixOf' _ [] = False
    isPrefixOf' (a : as) (b : bs) = a == b && isPrefixOf' as bs
    paren l c (y : rest)
      | y `elem` ("()[]{}`,_" :: String) = fmap (Tok l c (TSym [y]) :) (go l (c + 1) rest)
      | otherwise = Left (ParseError l c ("unexpected character: " ++ [y]))
    paren l c [] = Left (ParseError l c "unexpected end of input")

-- ---------------------------------------------------------------------------
-- Parser state
-- ---------------------------------------------------------------------------

-- | Parser input: remaining tokens plus the position of the last token.
data P = P [Tok] Int Int

-- | A parse result.
type PR a = Either ParseError (a, P)

posOf :: P -> (Int, Int)
posOf (P [] l c) = (l, c)
posOf (P (Tok l c _ : _) _ _) = (l, c)

-- | Fail at the current position.
pfail :: P -> String -> Either ParseError a
pfail p m = let (l, c) = posOf p in Left (ParseError l c m)

peekK :: P -> Maybe TokK
peekK (P (Tok _ _ k : _) _ _) = Just k
peekK _ = Nothing

nextT :: P -> PR Tok
nextT (P [] l c) = Left (ParseError l c "unexpected end of input")
nextT (P (t@(Tok l c _) : ts) _ _) = Right (t, P ts l c)

eatSym :: String -> P -> PR ()
eatSym s p = case peekK p of
  Just (TSym t) | t == s -> fmap (\(_, p') -> ((), p')) (nextT p)
  _ -> pfail p ("expected `" ++ s ++ "'")

peekSym :: String -> P -> Bool
peekSym s p = peekK p == Just (TSym s)

peekIdent :: String -> P -> Bool
peekIdent s p = peekK p == Just (TIdent s)

-- | Whether the second token is the given symbol (the spaced typed
-- splice @$ $@ lexes as two tokens where @$$(@ is one).
secondSymIs :: String -> P -> Bool
secondSymIs s (P (_ : Tok _ _ (TSym t) : _) _ _) = t == s
secondSymIs _ _ = False

-- | Whether the tokens start a parenthesized splice operand:
-- @$(@, @$$(@, or the spaced @$ $(@. Only these forms are splice
-- atoms in argument position, so the infix @$@ operator in
-- @f $ x@ is never misread as a splice.
spliceAtomStart :: P -> Bool
spliceAtomStart (P (Tok _ _ (TSym "$") : Tok _ _ (TSym "$") : Tok _ _ (TSym "(") : _) _ _) = True
spliceAtomStart (P (Tok _ _ (TSym "$") : Tok _ _ (TSym "(") : _) _ _) = True
spliceAtomStart (P (Tok _ _ (TSym "$$") : Tok _ _ (TSym "(") : _) _ _) = True
spliceAtomStart _ = False

-- ---------------------------------------------------------------------------
-- Names
-- ---------------------------------------------------------------------------

-- | Parse a (possibly qualified) name token into a 'Name'.
toName :: String -> Name
toName s = case break (== '.') (reverse s) of
  (_, []) -> mkNameQ Nothing s
  (rb, _ : rm) -> mkNameQ (Just (reverse rm)) (reverse rb)

isConName :: String -> Bool
isConName (x : _) = x >= 'A' && x <= 'Z'
isConName _ = False

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Parse one top-level Template Haskell form.
parseSpliceUnit :: String -> Either ParseError SpliceUnit
parseSpliceUnit src0 =
  let src = dropWhile isSpace src0
  in case splitBracket src of
    Just (opener, inner, rest)
      | all isSpace rest -> parseOpener opener inner
      | otherwise -> Left (ParseError 1 (length src0 - length rest + 1) "trailing input after quote")
    Nothing
      -- A bracket-quote opener with no matching closer is a malformed
      -- slice: refuse it here instead of falling through to the
      -- expression parser, which would misreport the failure (and
      -- could accept opener-shaped text as an ordinary expression).
      | hasBracketOpener src -> Left (let (l, c) = posAtEnd src0 in ParseError l c "unterminated quote")
      | "$$" `isPref` src -> parseSpliced TypedSplice (drop 2 src)
      -- The canonical typed-splice render is the spaced form
      -- @$ $(e)@ ('PureThAst.showsExp'); accept it as typed so
      -- rendered splices reparse to the same unit.
      | Just rest <- spacedTypedRest src -> parseSpliced TypedSplice rest
      | "$" `isPref` src
      , take 1 (drop 1 src) /= "$" -> parseSpliced UntypedSplice (drop 1 src)
      | "''" `isPref` src -> parseNameQuote UnitTypeQuote (drop 2 src)
      | "'" `isPref` src -> parseNameQuote UnitVarQuote (drop 1 src)
      | otherwise -> do
          toks <- lexSrc src0
          (e, p') <- pExp (P toks 1 1)
          endOfInput p'
          Right (UnitQuoteExp e)
  where
    isPref [] _ = True
    isPref _ [] = False
    isPref (a : as) (b : bs) = a == b && isPref as bs
    hasBracketOpener s = case openBracket s of
      Just _ -> True
      Nothing -> False
    -- Rest after a spaced typed-splice prefix @$ $@ (the adjacent
    -- @$$@ form is handled by the prefix guard above and the lexer).
    spacedTypedRest s = case dropWhile isSpace (drop 1 s) of
      '$' : '$' : _ -> Nothing
      '$' : r -> Just r
      _ -> Nothing
    posAtEnd s = (countNl s + 1, colAtEnd s)
      where
        countNl [] = 0
        countNl (c : cs) = (if c == '\n' then 1 else 0) + countNl cs
        colAtEnd t = length (takeWhile (/= '\n') (reverse t)) + 1
    parseSpliced k rest = do
      toks <- lexSrc rest
      (e, p') <- pExp (P toks 1 1)
      endOfInput p'
      Right (UnitSplice k e)
    parseOpener opener inner = case opener of
      "[||" -> do
        e <- parseInnerExp inner
        Right (UnitQuoteTyped (TExpE e))
      "[|" -> fmap UnitQuoteExp (parseInnerExp inner)
      "[e|" -> fmap UnitQuoteExp (parseInnerExp inner)
      "[d|" -> fmap UnitQuoteDec (parseInnerDecs inner)
      "[t|" -> fmap UnitQuoteType (parseInnerType inner)
      "[p|" -> fmap UnitQuotePat (parseInnerPat inner)
      _ ->
        let q = takeWhile (\c -> isAlphaNum c || c == '_' || c == '\'') (drop 1 opener)
        in Right (UnitQuasi q inner)
    parseNameQuote mk rest = do
      toks <- lexSrc rest
      (n, p') <- pQuotedName (P toks 1 1)
      endOfInput p'
      Right (mk n)

-- | Parse an inner expression body.
parseInnerExp :: String -> Either ParseError Exp
parseInnerExp s = do
  toks <- lexSrc s
  (e, p') <- pExp (P toks 1 1)
  endOfInput p'
  Right e

-- | Parse an inner declaration body.
parseInnerDecs :: String -> Either ParseError [Dec]
parseInnerDecs s = do
  toks <- lexSrc s
  (ds, p') <- pDecs (P toks 1 1)
  endOfInput p'
  Right ds

-- | Parse an inner type body.
parseInnerType :: String -> Either ParseError Type
parseInnerType s = do
  toks <- lexSrc s
  (t, p') <- pType (P toks 1 1)
  endOfInput p'
  Right t

-- | Parse an inner pattern body.
parseInnerPat :: String -> Either ParseError Pat
parseInnerPat s = do
  toks <- lexSrc s
  (pt, p') <- pPat (P toks 1 1)
  endOfInput p'
  Right pt

-- | Split a leading bracket quote into @(opener, inner, rest)@ with
-- nesting-aware matching of the closing @|]@ or @||]@.
splitBracket :: String -> Maybe (String, String, String)
splitBracket s = do
  (opener, closer, after) <- openBracket s
  (inner, rest) <- go [closer] after id
  Just (opener, inner, rest)
  where
    go :: [String] -> String -> ShowS -> Maybe (String, String)
    go [] r acc = Just (acc "", r)
    go _ [] _ = Nothing
    go st@(c : cs) r acc
      -- A closer that leaves enclosing quotes open is inner text and is
      -- kept; only the final closer (empty stack) is consumed.
      -- Fragments compose with @(.)@ (O(1) per chunk) and are
      -- applied once at the end: the old @(acc ++ chunk)@ copied the
      -- whole quote body per chunk.
      | c == "||]" && take 3 r == "||]" = go cs (drop 3 r) (if null cs then acc else acc . showString "||]")
      | c == "|]" && take 2 r == "|]" && take 3 r /= "||]" = go cs (drop 2 r) (if null cs then acc else acc . showString "|]")
      | otherwise = case openBracket r of
          Just (o2, c2, r') -> go (c2 : st) r' (acc . showString o2)
          Nothing -> go st (drop 1 r) (acc . showString (take 1 r))

-- | Recognize a bracket-quote opener.
openBracket :: String -> Maybe (String, String, String)
openBracket ('[' : '|' : '|' : rest) = Just ("[||", "||]", rest)
openBracket ('[' : '|' : rest) = Just ("[|", "|]", rest)
openBracket ('[' : c : rest)
  | isAlpha c || c == '_' =
      let (q, r) = span (\x -> isAlphaNum x || x == '_' || x == '\'') (c : rest)
      in case r of
        ('|' : r') -> Just ("[" ++ q ++ "|", "|]", r')
        _ -> Nothing
openBracket _ = Nothing

-- | Require end of input.
endOfInput :: P -> Either ParseError ()
endOfInput (P [] _ _) = Right ()
endOfInput p = pfail p "trailing input"

-- | Parse an expression from source text.
parseExp :: String -> Either ParseError Exp
parseExp = parseInnerExp

-- | Parse a pattern from source text.
parsePat :: String -> Either ParseError Pat
parsePat = parseInnerPat

-- | Parse a type from source text.
parseType :: String -> Either ParseError Type
parseType = parseInnerType

-- | Parse declarations from source text.
parseDecs :: String -> Either ParseError [Dec]
parseDecs = parseInnerDecs

-- | Parse a quoted name (@'f@ or @'(+)@) from a token stream.
pQuotedName :: P -> PR Name
pQuotedName p = case peekK p of
  Just (TIdent s) -> do
    (_, p') <- nextT p
    Right (toName s, p')
  Just (TSym "(") -> do
    (_, p1) <- nextT p
    (t, p2) <- nextT p1
    op <- case t of
      Tok _ _ (TSym s) -> Right s
      Tok _ _ (TIdent s) -> Right s
      _ -> pfail p1 "expected operator in quoted name"
    (_, p3) <- eatSym ")" p2
    Right (toName op, p3)
  _ -> pfail p "expected quoted name"

-- ---------------------------------------------------------------------------
-- Expressions (precedence climbing)
-- ---------------------------------------------------------------------------

-- | Entry: full expression.
pExp :: P -> PR Exp
pExp p
  | peekSym "\\" p = pLambda p
  | peekIdent "let" p = pLet p
  | peekIdent "case" p = pCase p
  | peekIdent "if" p = pIf p
  | peekIdent "do" p = pDo p
  | otherwise = pSplicePrefix p

-- | @$(..)@ / @$$(..)@ nested inside expressions. The spaced typed
-- form @$ $(..)@ (the canonical 'PureThAst' render) lexes as two
-- @$@ tokens and is read as a typed splice here.
pSplicePrefix :: P -> PR Exp
pSplicePrefix p
  | peekSym "$" p && secondSymIs "$" p = do
      (_, p1) <- nextT p
      (_, p2) <- nextT p1
      (x, p3) <- pAtom p2
      Right (SpliceE TypedSplice "$$" x, p3)
  | otherwise = pSplicePrefix1 p

-- | Adjacent-token splice prefixes and the infix fallthrough.
pSplicePrefix1 :: P -> PR Exp
pSplicePrefix1 p = case peekK p of
  Just (TSym "$") -> do
    (_, p1) <- nextT p
    (x, p2) <- pAtom p1
    Right (SpliceE UntypedSplice "$" x, p2)
  Just (TSym "$$") -> do
    (_, p1) <- nextT p
    (x, p2) <- pAtom p1
    Right (SpliceE TypedSplice "$$" x, p2)
  _ -> pInfix0 p

-- | Level 0: @$@ (right associative).
pInfix0 :: P -> PR Exp
pInfix0 p = do
  (x, p1) <- pInfix1 p
  if peekSym "$" p1
    then do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix0 p2
      Right (InfixE (Just x) (varOp "$") (Just y), p3)
    else Right (x, p1)

-- | Level 1: @>>@, @>>=@ (right associative).
pInfix1 :: P -> PR Exp
pInfix1 p = do
  (x, p1) <- pInfix2 p
  case peekK p1 of
    Just (TSym o) | o == ">>" || o == ">>=" -> do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix1 p2
      Right (InfixE (Just x) (varOp o) (Just y), p3)
    _ -> Right (x, p1)

-- | Level 2: @||@ (right associative).
pInfix2 :: P -> PR Exp
pInfix2 p = do
  (x, p1) <- pInfix3 p
  if peekSym "||" p1
    then do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix2 p2
      Right (InfixE (Just x) (varOp "||") (Just y), p3)
    else Right (x, p1)

-- | Level 3: @&&@ (right associative).
pInfix3 :: P -> PR Exp
pInfix3 p = do
  (x, p1) <- pInfix4 p
  if peekSym "&&" p1
    then do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix3 p2
      Right (InfixE (Just x) (varOp "&&") (Just y), p3)
    else Right (x, p1)

-- | Level 4: comparisons (non associative: single step).
pInfix4 :: P -> PR Exp
pInfix4 p = do
  (x, p1) <- pInfix5 p
  case peekK p1 of
    Just (TSym o) | o `elem` ["==", "/=", "<", "<=", ">", ">="] -> do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix5 p2
      Right (InfixE (Just x) (varOp o) (Just y), p3)
    _ -> Right (x, p1)

-- | Level 5: @++@, @:@ (right associative).
pInfix5 :: P -> PR Exp
pInfix5 p = do
  (x, p1) <- pInfix6 p
  case peekK p1 of
    Just (TSym o) | o == "++" || o == ":" -> do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix5 p2
      Right (InfixE (Just x) (varOp o) (Just y), p3)
    _ -> Right (x, p1)

-- | Level 6: @+@, @-@ (left associative).
pInfix6 :: P -> PR Exp
pInfix6 p = do
  (x, p1) <- pInfix7 p
  goL x p1
  where
    goL x q = case peekK q of
      Just (TSym o) | o `elem` ["+", "-", "+#", "-#"] -> do
        (_, q1) <- nextT q
        (y, q2) <- pInfix7 q1
        goL (InfixE (Just x) (varOp o) (Just y)) q2
      _ -> Right (x, q)

-- | Level 7: @*@, @/@ and friends (left associative).
pInfix7 :: P -> PR Exp
pInfix7 p = do
  (x, p1) <- pInfix8 p
  goL x p1
  where
    goL x q = case peekK q of
      Just (TSym o) | o `elem` ["*", "/", "*#", "quot", "rem", "div", "mod"] -> do
        (_, q1) <- nextT q
        (y, q2) <- pInfix8 q1
        goL (InfixE (Just x) (varOp o) (Just y)) q2
      Just (TIdent o) | o `elem` ["quot", "rem", "div", "mod"] -> do
        (_, q1) <- nextT q
        (y, q2) <- pInfix8 q1
        goL (InfixE (Just x) (varOp o) (Just y)) q2
      _ -> Right (x, q)

-- | Level 8: @^@, @^^@, @**@ (right associative).
pInfix8 :: P -> PR Exp
pInfix8 p = do
  (x, p1) <- pInfix9 p
  case peekK p1 of
    Just (TSym o) | o == "^" || o == "^^" || o == "**" -> do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix8 p2
      Right (InfixE (Just x) (varOp o) (Just y), p3)
    _ -> Right (x, p1)

-- | Level 9: function composition @.@ (right associative) then application.
pInfix9 :: P -> PR Exp
pInfix9 p = do
  (x, p1) <- pApp p
  if peekSym "." p1 && not (peekSym ".." p1)
    then do
      (_, p2) <- nextT p1
      (y, p3) <- pInfix9 p2
      Right (InfixE (Just x) (varOp ".") (Just y), p3)
    else Right (x, p1)

-- | Operator variable.
varOp :: String -> Exp
varOp o = VarE (toName o)

-- | Function application: juxtaposition, plus @e @t@ type application.
pApp :: P -> PR Exp
pApp p = do
  (f, p1) <- pAtomPrefix p
  go f p1
  where
    go f q = case peekK q of
      Just (TSym "@") -> do
        (_, q1) <- nextT q
        (t, q2) <- pTypeAtom q1
        go (AppTypeE f t) q2
      _ | canStartAtom q -> do
        (x, q1) <- pAtomPrefix q
        go (AppE f x) q1
      _ -> Right (f, q)

-- | Reserved words terminate application and type-application loops.
isReserved :: String -> Bool
isReserved s = s `elem`
  [ "where", "in", "of", "then", "else", "let", "case", "do", "if"
  , "forall", "instance", "class", "data", "newtype", "type"
  , "deriving", "foreign", "import", "export", "infix", "infixl"
  , "infixr", "default", "pattern"
  ]

-- | Whether the next token can start an atomic expression.
canStartAtom :: P -> Bool
canStartAtom p = case peekK p of
  Just (TIdent s) -> not (isReserved s) && s `notElem` ["quot", "rem", "div", "mod"]
  Just (TInt _) -> True
  Just (TStr _) -> True
  Just (TChar _) -> True
  Just (TSym s) | s == "$" || s == "$$" -> spliceAtomStart p
  Just (TSym s) -> s `elem` ["(", "[", "'"]
  _ -> False

-- | Prefix negation and atoms.
pAtomPrefix :: P -> PR Exp
pAtomPrefix p
  | peekSym "-" p = do
      (_, p1) <- nextT p
      (x, p2) <- pAtomPrefix p1
      Right (AppE (VarE (toName "negate")) x, p2)
  | peekSym "'" p = do
      (_, p1) <- nextT p
      (n, p2) <- pQuotedName p1
      Right (if isConName (nameBase n) then ConE n else VarE n, p2)
  -- A splice is an atom-prefix form, so it can be an application
  -- argument or an infix operand, not only an expression head.
  | spliceAtomStart p = pSplicePrefix p
  | otherwise = pAtom p

-- | Atomic expressions.
pAtom :: P -> PR Exp
pAtom p = do
  (t, p1) <- nextT p
  case t of
    Tok _ _ (TIdent s)
      | s == "_" -> Right (VarE (mkNameS "_"), p1)
      | isConStr s -> Right (ConE (toName s), p1)
      | otherwise -> Right (VarE (toName s), p1)
    Tok _ _ (TInt n) -> case peekK p1 of
      Just (TSym "#") -> do
        (_, p2) <- nextT p1
        Right (LitE (IntPrimL n), p2)
      Just (TSym "##") -> do
        (_, p2) <- nextT p1
        Right (LitE (WordPrimL n), p2)
      _ -> Right (LitE (IntegerL n), p1)
    Tok _ _ (TStr s) -> case peekK p1 of
      Just (TSym "#") -> do
        (_, p2) <- nextT p1
        Right (LitE (StringPrimL s), p2)
      _ -> Right (LitE (StringL s), p1)
    Tok _ _ (TChar c) -> Right (LitE (CharL c), p1)
    Tok _ _ (TSym "(") -> pParen p1
    Tok _ _ (TSym "[") -> pBracketNested p1
    _ -> pfail p "expected expression"

-- | Base component of a possibly qualified name.
baseOf :: String -> String
baseOf s = reverse (takeWhile (/= '.') (reverse s))

-- | Whether the name starts with an uppercase letter (a constructor).
isConStr :: String -> Bool
isConStr s = case baseOf s of
  (c : _) -> c >= 'A' && c <= 'Z'
  _ -> False

-- | Parenthesized expression, tuple, unboxed tuple, or operator section.
pParen :: P -> PR Exp
pParen p = case peekK p of
  Just (TSym "#") -> pUnboxedTupBody p
  Just (TSym ")") -> do
    (_, p1) <- nextT p
    Right (TupE [], p1)
  Just (TSym o) | isOpSym o -> do
    (_, p1) <- nextT p
    case peekK p1 of
      Just (TSym ")") -> do
        (_, p2) <- nextT p1
        Right (VarE (toName o), p2)
      _ -> do
        (x, p2) <- pExp p1
        (_, p3) <- eatSym ")" p2
        Right (InfixE Nothing (varOp o) (Just x), p3)
  _ -> do
    (x, p1) <- pExp p
    case peekK p1 of
      Just (TSym ",") -> do
        (xs, p2) <- pCommaExps p1
        (_, p3) <- eatSym ")" p2
        Right (TupE (Just x : map Just xs), p3)
      Just (TSym ")") -> do
        (_, p2) <- nextT p1
        Right (ParensE x, p2)
      Just (TSym "::") -> do
        (_, p2) <- nextT p1
        (t, p3) <- pType p2
        (_, p4) <- eatSym ")" p3
        Right (SigE x t, p4)
      Just (TSym o) | isOpSym o -> do
        (_, p2) <- nextT p1
        case peekK p2 of
          Just (TSym ")") -> do
            (_, p3) <- nextT p2
            Right (InfixE (Just x) (varOp o) Nothing, p3)
          _ -> do
            (y, p3) <- pExp p2
            (_, p4) <- eatSym ")" p3
            Right (ParensE (InfixE (Just x) (varOp o) (Just y)), p4)
      _ -> pfail p1 "expected , :: ) or operator"

-- | Whether a symbol token is an operator.
isOpSym :: String -> Bool
isOpSym s = s `notElem` ["(", ")", "[", "]", "{", "}", ",", ";", "`", "_", "|", "||", "->", "<-", "=>", "::", "..", "@", "$", "$$", "'", "\"", "#", "##", "."] && all (`elem` ("!#$%&*+./<=>?@\\^|-~:," :: String)) s && not (null s)

-- | Comma-separated expressions after the first (tuple tail).
pCommaExps :: P -> Either ParseError ([Exp], P)
pCommaExps p = do
  (_, p1) <- nextT p
  (x, p2) <- pExp p1
  case peekK p2 of
    Just (TSym ",") -> do
      (xs, p3) <- pCommaExps p2
      Right (x : xs, p3)
    _ -> Right ([x], p2)

-- | Unboxed tuple body: the @#@ after @(@ has been seen.
pUnboxedTupBody :: P -> PR Exp
pUnboxedTupBody p = do
  (_, p1) <- nextT p
  case peekK p1 of
    Just (TSym "#") -> do
      (_, p2) <- nextT p1
      (_, p3) <- eatSym ")" p2
      Right (UnboxedTupE [], p3)
    _ -> do
      (x, p2) <- pExp p1
      case peekK p2 of
        -- Unboxed sum @(# e | alt/arity #)@, the 'PureThAst' render:
        -- the alternative index must lie in @[1..arity]@.
        Just (TSym "|") -> do
          (_, q1) <- nextT p2
          (altTok, q2) <- nextT q1
          alt <- case altTok of
            Tok _ _ (TInt n) -> Right n
            _ -> pfail q1 "expected unboxed-sum alternative index"
          (_, q3) <- eatSym "/" q2
          (arTok, q4) <- nextT q3
          arity <- case arTok of
            Tok _ _ (TInt n) -> Right n
            _ -> pfail q3 "expected unboxed-sum arity"
          if arity < 1 || alt < 1 || alt > arity
            then pfail p2 "unboxed-sum index out of range"
            else do
              (_, q5) <- eatSym "#" q4
              (_, q6) <- eatSym ")" q5
              Right (UnboxedSumE x (fromInteger alt) (fromInteger arity), q6)
        _ -> do
          (xs, p3) <- moreUnboxed p2 [x]
          (_, p4) <- eatSym "#" p3
          (_, p5) <- eatSym ")" p4
          -- Elements accumulate in reverse and reverse once (the old
          -- @(acc ++ [x])@ snoc re-copied the prefix per element).
          Right (UnboxedTupE (map Just xs), p5)
  where
    moreUnboxed q acc = case peekK q of
      Just (TSym ",") -> do
        (_, q1) <- nextT q
        (x, q2) <- pExp q1
        moreUnboxed q2 (x : acc)
      _ -> Right (reverse acc, q)

-- | Nested bracket forms inside expressions (list literals,
-- arithmetic sequences, nested quotes and quasiquotes).
pBracketNested :: P -> PR Exp
pBracketNested p = case peekK p of
  Just (TSym "|") -> do
    (_, p1) <- nextT p
    (ts, p2) <- gatherBody "|]" 1 p1
    Right (QuoteE QuoteExp (renderToks ts), p2)
  Just (TSym "||") -> do
    (_, p1) <- nextT p
    (ts, p2) <- gatherBody "||]" 1 p1
    Right (QuoteE QuoteTyped (renderToks ts), p2)
  Just (TIdent q) | q `elem` ["e", "d", "t", "p"] -> do
    (_, p1) <- nextT p
    (_, p1a) <- eatSym "|" p1
    (ts, p2) <- gatherBody "|]" 1 p1a
    let k = case q of
          "e" -> QuoteExp
          "d" -> QuoteDec
          "t" -> QuoteType
          _ -> QuotePat
    Right (QuoteE k (renderToks ts), p2)
  Just (TIdent q) | q == "comp" && not (secondSymIs "|" p) -> do
    (_, p1) <- nextT p
    (ss, p2) <- pStmts p1
    (_, p3) <- eatSym "]" p2
    Right (CompE ss, p3)
  Just (TIdent q) -> do
    (_, p1) <- nextT p
    (_, p1a) <- eatSym "|" p1
    (ts, p2) <- gatherBody "|]" 1 p1a
    Right (QuasiE q (renderToks ts), p2)
  _ -> do
    (x, p1) <- pExp p
    case peekK p1 of
      Just (TSym "]") -> do
        (_, p2) <- nextT p1
        Right (ListE [x], p2)
      Just (TSym ",") -> do
        (_, q1) <- nextT p1
        (y, q2) <- pExp q1
        case peekK q2 of
          -- @[e1, e2 ..]@ / @[e1, e2 .. e3]@ enumerations (the
          -- 'PureThAst' render of 'FromThenR'/'FromThenToR').
          Just (TSym "..") -> do
            (_, q3) <- nextT q2
            case peekK q3 of
              Just (TSym "]") -> do
                (_, q4) <- nextT q3
                Right (ArithSeqE (FromThenR x y), q4)
              _ -> do
                (z, q4) <- pExp q3
                (_, q5) <- eatSym "]" q4
                Right (ArithSeqE (FromThenToR x y z), q5)
          _ -> do
            (ys, q3) <- moreListElems q2 [y]
            (_, q4) <- eatSym "]" q3
            Right (ListE (x : ys), q4)
      Just (TSym "..") -> do
        (_, p2) <- nextT p1
        case peekK p2 of
          Just (TSym "]") -> do
            (_, p3) <- nextT p2
            Right (ArithSeqE (FromR x), p3)
          _ -> do
            (y, p3) <- pExp p2
            case peekK p3 of
              Just (TSym "]") -> do
                (_, p4) <- nextT p3
                Right (ArithSeqE (FromToR x y), p4)
              _ -> pfail p3 "expected ] in enumeration"
      _ -> pfail p1 "expected , .. or ]"
  where
    -- Remaining comma-separated list elements after the second.
    moreListElems q acc = case peekK q of
      Just (TSym ",") -> do
        (_, q1) <- nextT q
        (e, q2) <- pExp q1
        moreListElems q2 (e : acc)
      _ -> Right (reverse acc, q)

-- | Render tokens back to source text (nested quote bodies): one
-- 'ShowS' pass with O(1) append per token (the old recursion
-- re-copied the rendered prefix per token).
renderToks :: [Tok] -> String
renderToks ts = showsToks ts ""

-- | 'renderToks' as a 'ShowS' difference list.
showsToks :: [Tok] -> ShowS
showsToks [] = id
showsToks (t : ts) = showString (tokText t) . foldr (\u rest -> showChar ' ' . showString (tokText u) . rest) id ts

-- | Text of one token.
tokText :: Tok -> String
tokText (Tok _ _ k) = case k of
  TIdent s -> s
  TInt n -> show n
  TStr s -> show s
  TChar c -> show c
  TSym s -> s

-- | Gather tokens until the matching closer (@|]@ or @||]@),
-- tracking nested @[@ openers.
gatherBody :: String -> Int -> P -> Either ParseError ([Tok], P)
gatherBody closer depth p
  | depth <= 0 = Right ([], p)
  | otherwise = do
      (t, p1) <- nextT p
      case t of
        Tok _ _ (TSym "[") -> do
          (ts, p2) <- gatherBody closer (depth + 1) p1
          Right (t : ts, p2)
        Tok _ _ (TSym "|") | closer == "|]" -> case peekK p1 of
          Just (TSym "]") -> do
            (_, p2) <- nextT p1
            if depth == 1
              then Right ([], p2)
              else do
                (ts, p3) <- gatherBody closer (depth - 1) p2
                Right (t : Tok 0 0 (TSym "]") : ts, p3)
          _ -> do
            (ts, p2) <- gatherBody closer depth p1
            Right (t : ts, p2)
        Tok _ _ (TSym "||") | closer == "||]" -> case peekK p1 of
          Just (TSym "]") -> do
            (_, p2) <- nextT p1
            if depth == 1
              then Right ([], p2)
              else do
                (ts, p3) <- gatherBody closer (depth - 1) p2
                Right (t : Tok 0 0 (TSym "]") : ts, p3)
          _ -> do
            (ts, p2) <- gatherBody closer depth p1
            Right (t : ts, p2)
        _ -> do
          (ts, p2) <- gatherBody closer depth p1
          Right (t : ts, p2)

-- ---------------------------------------------------------------------------
-- Lambda, let, case, if, do
-- ---------------------------------------------------------------------------

-- | Lambda: @\ p1 p2 -> body@.
pLambda :: P -> PR Exp
pLambda p = do
  (_, p1) <- nextT p
  if peekIdent "case" p1
    then do
      (_, p2) <- nextT p1
      (cs, p3) <- pClauses p2
      Right (LamCaseE cs, p3)
    else do
      (ps, p2) <- pPatsUntilArrow p1
      (b, p3) <- pExp p2
      Right (LamE ps b, p3)

-- | Patterns until @->@.
pPatsUntilArrow :: P -> Either ParseError ([Pat], P)
pPatsUntilArrow p
  | peekSym "->" p = do
      (_, p1) <- nextT p
      Right ([], p1)
  | otherwise = do
      (x, p1) <- pPatAtom p
      (xs, p2) <- pPatsUntilArrow p1
      Right (x : xs, p2)

-- | Let: @let decs in body@ (single declaration group, @;@ separated).
pLet :: P -> PR Exp
pLet p = do
  (_, p1) <- nextT p
  (ds, p2) <- pDecsBlock p1
  if peekIdent "in" p2
    then do
      (_, p3) <- nextT p2
      (b, p4) <- pExp p3
      Right (LetE ds b, p4)
    else pfail p2 "expected in"

-- | Declaration block: one declaration, then more separated by @;@.
pDecsBlock :: P -> Either ParseError ([Dec], P)
pDecsBlock p = do
  (d, p1) <- pDec p
  case peekK p1 of
    Just (TSym ";") -> do
      (_, p2) <- nextT p1
      (ds, p3) <- pDecsBlock p2
      Right (d : ds, p3)
    _ -> Right ([d], p1)

-- | Case: @case scrut of alts@ with @;@ separated matches.
pCase :: P -> PR Exp
pCase p = do
  (_, p1) <- nextT p
  (s, p2) <- pExp p1
  if peekIdent "of" p2
    then do
      (_, p3) <- nextT p2
      (ms, p4) <- pMatches p3
      Right (CaseE s ms, p4)
    else pfail p2 "expected of"

-- | Case matches separated by @;@.
pMatches :: P -> Either ParseError ([Match], P)
pMatches p = do
  (m, p1) <- pMatch p
  case peekK p1 of
    Just (TSym ";") -> do
      (_, p2) <- nextT p1
      (ms, p3) <- pMatches p2
      Right (m : ms, p3)
    _ -> Right ([m], p1)

-- | One case match: @pat -> body@ with optional @where@.
pMatch :: P -> Either ParseError (Match, P)
pMatch p = do
  (pt, p1) <- pPat p
  (_, p1a) <- eatSym "->" p1
  (b, p2) <- pBody p1a
  (ds, p3) <- pWhere p2
  Right (Match pt b ds, p3)

-- | Lambda-case clauses (same shape as matches).
pClauses :: P -> Either ParseError ([Clause], P)
pClauses p = do
  (m, p1) <- pMatch p
  case peekK p1 of
    Just (TSym ";") -> do
      (_, p2) <- nextT p1
      (cs, p3) <- pClauses p2
      Right (matchToClause m : cs, p3)
    _ -> Right ([matchToClause m], p1)
  where
    matchToClause (Match pt b ds) = Clause [pt] b ds

-- | Optional @where@ declaration group (an empty group is allowed).
pWhere :: P -> Either ParseError ([Dec], P)
pWhere p
  | peekIdent "where" p = do
      (_, p1) <- nextT p
      case peekK p1 of
        Nothing -> Right ([], p1)
        _ -> pDecsBlock p1
  | otherwise = Right ([], p)

-- | A body: either guarded or normal.
pBody :: P -> Either ParseError (Body, P)
pBody p
  | peekSym "|" p = do
      (gs, p1) <- pGuards p
      Right (GuardedB gs, p1)
  | otherwise = do
      (x, p1) <- pExp p
      Right (NormalB x, p1)

-- | Guard list @| g = e | p <- rhs | ...@. Pattern guards carry no
-- right-hand side; they pair with unit in 'GuardedB'.
pGuards :: P -> Either ParseError ([(Guard, Exp)], P)
pGuards p = do
  (_, p1) <- nextT p
  (g, p2) <- pGuard p1
  (x, p3) <- case g of
    PatG _ -> Right (TupE [], p2)
    NormalG _ -> do
      (_, p2a) <- eatSym "=" p2
      pExp p2a
  case peekK p3 of
    Just (TSym "|") -> do
      (gs, p4) <- pGuards p3
      Right ((g, x) : gs, p4)
    _ -> Right ([(g, x)], p3)

-- | One guard: a pattern guard @pat <- exp@ or a boolean expression.
pGuard :: P -> Either ParseError (Guard, P)
pGuard p = do
  (x, p1) <- pExp p
  case peekK p1 of
    Just (TSym "<-") -> do
      (_, p2) <- nextT p1
      (y, p3) <- pExp p2
      case x of
        VarE n -> Right (PatG (BindS (VarP n) y), p3)
        _ -> Right (PatG (NoBindS y), p3)
    _ -> Right (NormalG x, p1)

-- | If: @if c then t else e@, or a multi-way if @if | g -> e ...@
-- (the 'PureThAst' render of 'MultiIfE').
pIf :: P -> PR Exp
pIf p = do
  (_, p1) <- nextT p
  if peekSym "|" p1
    then fmap (\(gs, p') -> (MultiIfE gs, p')) (pMultiIf p1)
    else pIfThenElse p1
  where
    pMultiIf q = do
      (_, q1) <- nextT q
      (g, q2) <- pGuard q1
      (_, q3) <- eatSym "->" q2
      (x, q4) <- pExp q3
      case peekK q4 of
        Just (TSym "|") -> do
          (gs, q5) <- pMultiIf q4
          Right ((g, x) : gs, q5)
        _ -> Right ([(g, x)], q4)
    pIfThenElse q = do
      (c, p2) <- pExp q
      if peekIdent "then" p2
        then do
          (_, p3) <- nextT p2
          (t, p4) <- pExp p3
          if peekIdent "else" p4
            then do
              (_, p5) <- nextT p4
              (f, p6) <- pExp p5
              Right (CondE c t f, p6)
            else pfail p4 "expected else"
        else pfail p2 "expected then"

-- | Do: @do { stmts }@ or @do stmt; stmt@.
pDo :: P -> PR Exp
pDo p = do
  (_, p1) <- nextT p
  (open, p2) <- case peekK p1 of
    Just (TSym "{") -> do
      (_, q) <- nextT p1
      Right (True, q)
    _ -> Right (False, p1)
  (ss, p3) <- pStmts p2
  p4 <- if open then fmap snd (eatSym "}" p3) else Right p3
  Right (DoE ss, p4)

-- | Statements separated by @;@.
pStmts :: P -> Either ParseError ([Stmt], P)
pStmts p = do
  (s, p1) <- pStmt p
  case peekK p1 of
    Just (TSym ";") -> do
      (_, p2) <- nextT p1
      case peekK p2 of
        Just (TSym "}") -> Right ([s], p2)
        _ -> do
          (ss, p3) <- pStmts p2
          Right (s : ss, p3)
    _ -> Right ([s], p1)

-- | One statement.
pStmt :: P -> Either ParseError (Stmt, P)
pStmt p
  | peekIdent "let" p = do
      (_, p1) <- nextT p
      (ds, p2) <- pDecsBlock p1
      Right (LetS ds, p2)
  | otherwise = do
      (x, p1) <- pExp p
      case peekK p1 of
        Just (TSym "<-") -> do
          (_, p2) <- nextT p1
          (y, p3) <- pExp p2
          case x of
            VarE n -> Right (BindS (VarP n) y, p3)
            _ -> do
              pt <- expToPat x
              Right (BindS pt y, p3)
        _ -> Right (NoBindS x, p1)

-- | Best-effort conversion of a variable-like expression to a pattern.
expToPat :: Exp -> Either ParseError Pat
expToPat e = case e of
  VarE n -> Right (VarP n)
  ConE n -> Right (ConP n [])
  LitE l -> Right (LitP l)
  ParensE x -> fmap ParensP (expToPat x)
  TupE xs -> fmap TupP (mapM maybePat xs)
  ListE xs -> fmap ListP (mapM expToPat xs)
  SigE x t -> fmap (`SigP` t) (expToPat x)
  AppE (ConE n) x -> fmap (ConP n . (: [])) (expToPat x)
  AppE (AppE (ConE n) _) _ -> Left (ParseError 1 1 ("constructor pattern too complex: " ++ renderName n))
  _ -> Left (ParseError 1 1 "not a pattern")
  where
    maybePat Nothing = Right WildP
    maybePat (Just x) = expToPat x

-- ---------------------------------------------------------------------------
-- Patterns
-- ---------------------------------------------------------------------------

-- | Full pattern (supports top-level @~@, record and operator forms).
pPat :: P -> PR Pat
pPat p
  | peekSym "~" p = do
      (_, p1) <- nextT p
      (x, p2) <- pPat p1
      Right (TildeP x, p2)
  | peekSym "!" p = do
      (_, p1) <- nextT p
      (x, p2) <- pPat p1
      Right (BangP x, p2)
  | otherwise = do
      (x, p1) <- pPatAtom p
      case peekK p1 of
        Just (TIdent o) | isConStr o -> do
          (_, p2) <- nextT p1
          (y, p3) <- pPat p2
          Right (InfixP x (toName o) y, p3)
        Just (TSym ":") -> do
          (_, p2) <- nextT p1
          (y, p3) <- pPat p2
          Right (InfixP x (toName ":") y, p3)
        Just (TSym "@") -> case x of
          VarP n -> do
            (_, p2) <- nextT p1
            (y, p3) <- pPat p2
            Right (AsP n y, p3)
          _ -> pfail p1 "as-pattern needs a variable"
        _ -> Right (x, p1)

-- | Atomic patterns.
pPatAtom :: P -> PR Pat
pPatAtom p = do
  (t, p1) <- nextT p
  case t of
    Tok _ _ (TIdent s)
      | s == "_" -> Right (WildP, p1)
      | isConStr s -> do
          (ps, p2) <- pManyPatAtoms p1
          Right (ConP (toName s) ps, p2)
      | otherwise -> Right (VarP (toName s), p1)
    Tok _ _ (TInt n) -> Right (LitP (IntegerL n), p1)
    Tok _ _ (TStr s) -> Right (LitP (StringL s), p1)
    Tok _ _ (TChar c) -> Right (LitP (CharL c), p1)
    Tok _ _ (TSym "(") -> pParenPat p1
    Tok _ _ (TSym "[") -> pListPat p1
    _ -> pfail p "expected pattern"

-- | Zero or more atomic patterns (constructor arguments).
pManyPatAtoms :: P -> Either ParseError ([Pat], P)
pManyPatAtoms p
  | canStartPat p = do
      (x, p1) <- pPatAtom p
      (xs, p2) <- pManyPatAtoms p1
      Right (x : xs, p2)
  | otherwise = Right ([], p)

-- | Whether the next token can start an atomic pattern.
canStartPat :: P -> Bool
canStartPat p = case peekK p of
  Just (TIdent _) -> True
  Just (TInt _) -> True
  Just (TStr _) -> True
  Just (TChar _) -> True
  Just (TSym s) -> s `elem` ["(", "["]
  _ -> False

-- | Parenthesized pattern: tuple, signature, or record update head.
pParenPat :: P -> PR Pat
pParenPat p = do
  (x, p1) <- pPat p
  case peekK p1 of
    Just (TSym ",") -> do
      (xs, p2) <- pCommaPats p1
      (_, p3) <- eatSym ")" p2
      Right (TupP (x : xs), p3)
    Just (TSym ")") -> do
      (_, p2) <- nextT p1
      Right (ParensP x, p2)
    Just (TSym "::") -> do
      (_, p2) <- nextT p1
      (t, p3) <- pType p2
      (_, p4) <- eatSym ")" p3
      Right (SigP x t, p4)
    _ -> pfail p1 "expected , :: or ) in pattern"

-- | Comma-separated pattern tail.
pCommaPats :: P -> Either ParseError ([Pat], P)
pCommaPats p = do
  (_, p1) <- nextT p
  (x, p2) <- pPat p1
  case peekK p2 of
    Just (TSym ",") -> do
      (xs, p3) <- pCommaPats p2
      Right (x : xs, p3)
    _ -> Right ([x], p2)

-- | List pattern.
pListPat :: P -> PR Pat
pListPat p = case peekK p of
  Just (TSym "]") -> do
    (_, p1) <- nextT p
    Right (ListP [], p1)
  _ -> do
    (x, p1) <- pPat p
    case peekK p1 of
      Just (TSym "]") -> do
        (_, p2) <- nextT p1
        Right (ListP [x], p2)
      Just (TSym ",") -> do
        (xs, p2) <- pCommaPats p1
        (_, p3) <- eatSym "]" p2
        Right (ListP (x : xs), p3)
      _ -> pfail p1 "expected , or ] in list pattern"

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | Full type (forall, context, arrows).
pType :: P -> PR Type
pType p
  | peekIdent "forall" p = do
      (_, p1) <- nextT p
      (bs, p2) <- pTyVarBinders p1
      (_, p2a) <- eatSym "." p2
      (x, p3) <- pType p2a
      Right (ForallT bs [] x, p3)
  | otherwise = do
      (mcx, p1) <- pOptCxt p
      (x, p2) <- pTypeArrow p1
      Right (case mcx of
        Nothing -> x
        Just cx -> ForallT [] cx x, p2)

-- | Optional constraint context.
pOptCxt :: P -> Either ParseError (Maybe Cxt, P)
pOptCxt p = case peekK p of
  Just (TSym "(") -> tryTupleCxt p
  Just (TIdent s) -> trySingleCxt s p
  _ -> Right (Nothing, p)
  where
    trySingleCxt s q = do
      (t, q1) <- pTypeApp q
      case peekK q1 of
        Just (TSym "=>") -> do
          (_, q2) <- nextT q1
          Right (Just [t], q2)
          where _ = s
        _ -> Right (Nothing, q)
    -- A failed speculation is not a constraint: restore the entry
    -- position and let the tuple/paren path report. The old shape
    -- propagated the inner failure, so @()@ never reached its
    -- 'TupleT 0' branch.
    tryTupleCxt q = case spec q of
      Right (Just cx, q') -> Right (Just cx, q')
      _ -> Right (Nothing, q)
      where
        spec r = do
          (_, q1) <- nextT r
          (t, q2) <- pType q1
          (ts, q3) <- moreCxt q2 [t]
          case peekK q3 of
            Just (TSym ")") -> do
              (_, q4) <- nextT q3
              case peekK q4 of
                Just (TSym "=>") -> do
                  (_, q5) <- nextT q4
                  Right (Just ts, q5)
                _ -> Right (Nothing, q)
            _ -> Right (Nothing, q)
    moreCxt q acc = case peekK q of
      Just (TSym ",") -> do
        (_, q1) <- nextT q
        (t, q2) <- pType q1
        moreCxt q2 (t : acc)
      -- Reversed accumulation with one final reverse (the old
      -- @(acc ++ [t])@ snoc re-copied the prefix per element).
      _ -> Right (reverse acc, q)

-- | Quantified binders until @.@.
pTyVarBinders :: P -> Either ParseError ([TyVarBndr], P)
pTyVarBinders p
  | peekSym "." p = Right ([], p)
  | otherwise = case peekK p of
      Just (TSym "(") -> do
        (_, p1) <- nextT p
        (n, p2) <- pTyVar p1
        (_, p2a) <- eatSym "::" p2
        (k, p3) <- pType p2a
        (_, p3a) <- eatSym ")" p3
        (bs, p4) <- pTyVarBinders p3a
        Right (KindedTV n k : bs, p4)
      Just (TIdent s) -> do
        (_, p1) <- nextT p
        (bs, p2) <- pTyVarBinders p1
        Right (PlainTV (toName s) : bs, p2)
      _ -> pfail p "expected type variable binder"

-- | One type variable name.
pTyVar :: P -> PR Name
pTyVar p = do
  (t, p1) <- nextT p
  case t of
    Tok _ _ (TIdent s) -> Right (toName s, p1)
    _ -> pfail p "expected type variable"

-- | Arrows (right associative).
pTypeArrow :: P -> PR Type
pTypeArrow p = do
  (x, p1) <- pTypeApp p
  if peekSym "->" p1
    then do
      (_, p2) <- nextT p1
      (y, p3) <- pTypeArrow p2
      Right (AppT (AppT ArrowT x) y, p3)
    else Right (x, p1)

-- | Type application.
pTypeApp :: P -> PR Type
pTypeApp p = do
  (f, p1) <- pTypeAtom p
  go f p1
  where
    go f q
      | canStartType q = do
          (x, q1) <- pTypeAtom q
          go (AppT f x) q1
      | otherwise = Right (f, q)

-- | Whether the next token can start an atomic type.
canStartType :: P -> Bool
canStartType p = case peekK p of
  Just (TIdent s) -> not (isReserved s)
  Just (TInt _) -> True
  Just (TStr _) -> True
  Just (TSym s) -> s `elem` ["(", "[", "'", "*"]
  _ -> False

-- | Atomic types.
pTypeAtom :: P -> PR Type
pTypeAtom p = do
  (t, p1) <- nextT p
  case t of
    Tok _ _ (TIdent s)
      | isConStr s -> Right (ConT (toName s), p1)
      | otherwise -> Right (VarT (toName s), p1)
    Tok _ _ (TSym "'") -> case peekK p1 of
      Just (TSym "[") -> do
        (_, p2) <- nextT p1
        (_, p3) <- eatSym "]" p2
        Right (PromotedNilT, p3)
      Just (TSym "(") -> do
        (_, p2) <- nextT p1
        (x, p3) <- pType p2
        (_, p4) <- eatSym ")" p3
        Right (ParensT x, p4)
      Just (TIdent s) -> do
        (_, p2) <- nextT p1
        Right (PromotedT (toName s), p2)
      _ -> pfail p1 "expected promoted type"
    Tok _ _ (TSym "(") -> pParenType p1
    Tok _ _ (TSym "[") -> do
      (x, p2) <- pType p1
      (_, p3) <- eatSym "]" p2
      Right (AppT ListT x, p3)
    Tok _ _ (TSym "*") -> Right (StarT, p1)
    Tok _ _ (TInt n) -> Right (LitT (NumTyLit n), p1)
    Tok _ _ (TStr s) -> Right (LitT (StrTyLit s), p1)
    _ -> pfail p "expected type"

-- | Parenthesized type: tuple, arrow, or grouping.
pParenType :: P -> PR Type
pParenType p = case peekK p of
  Just (TSym "->") -> do
    (_, p1) <- nextT p
    (_, p2) <- eatSym ")" p1
    Right (ArrowT, p2)
  Just (TSym ")") -> do
    (_, p1) <- nextT p
    Right (TupleT 0, p1)
  _ -> do
    (x, p1) <- pType p
    case peekK p1 of
      Just (TSym ",") -> do
        -- 'pCommaTypes' consumes the leading comma, each element, and
        -- the closing @)@, so no 'eatSym' follows here: the old shape
        -- ate @)@ twice and rejected every tuple type, leaving the
        -- strict spine fold below unreachable.
        (xs, p2) <- pCommaTypes p1
        let n = 1 + length xs
            -- Totality (INV-QUAL-004): explicit strict tail recursion
            -- building the left-nested application spine (identical
            -- type to the retired strict library fold on every input).
            spine acc [] = acc
            spine acc (t : ts) =
              let acc' = AppT acc t
               in acc' `seq` spine acc' ts
        Right (spine (TupleT n) (x : xs), p2)
      Just (TSym ")") -> do
        (_, p2) <- nextT p1
        Right (ParensT x, p2)
      Just (TSym "::") -> do
        (_, p2) <- nextT p1
        (k, p3) <- pType p2
        (_, p4) <- eatSym ")" p3
        Right (SigT x k, p4)
      _ -> pfail p1 "expected , ) or :: in type"

-- | Comma-separated type tail: the leading comma, each element, and the
-- closing @)@ are consumed here; the caller must not eat @)@ again.
pCommaTypes :: P -> Either ParseError ([Type], P)
pCommaTypes p = do
  (_, p1) <- nextT p
  (x, p2) <- pType p1
  case peekK p2 of
    Just (TSym ",") -> do
      (xs, p3) <- pCommaTypes p2
      Right (x : xs, p3)
    Just (TSym ")") -> do
      (_, p3) <- nextT p2
      Right ([x], p3)
    _ -> pfail p2 "expected , or ) in tuple type"

-- ---------------------------------------------------------------------------
-- Declarations
-- ---------------------------------------------------------------------------

-- | Top-level declarations (a block of one or more).
pDecs :: P -> Either ParseError ([Dec], P)
pDecs p = do
  (d, p1) <- pDec p
  (ds, p2) <- moreDecs p1
  Right (mergeFunDs (d : ds), p2)
  where
    moreDecs q = case peekK q of
      Just (TSym ";") -> do
        (_, q1) <- nextT q
        case peekK q1 of
          Nothing -> Right ([], q1)
          _ -> do
            (d, q2) <- pDec q1
            (ds, q3) <- moreDecs q2
            Right (d : ds, q3)
      _ -> Right ([], q)

-- | Merge adjacent same-name function equations into one 'FunD'.
-- | Merge adjacent same-name 'FunD's. Each maximal name run is
-- collected once ('collectSame') and concatenated once: the old
-- pairwise @(cs ++ cs2)@ re-merge re-copied the growing clause
-- prefix per pair (O(K^2) per K-clause run).
mergeFunDs :: [Dec] -> [Dec]
mergeFunDs [] = []
mergeFunDs (FunD n cs : rest) =
  let (same, rest') = collectSame n rest
  in FunD n (cs ++ concat same) : mergeFunDs rest'
mergeFunDs (d : rest) = d : mergeFunDs rest

-- | Split off the leading run of 'FunD's sharing one name, returning
-- their clause lists (in order) and the remainder.
collectSame :: Name -> [Dec] -> ([[Clause]], [Dec])
collectSame n (FunD m cs2 : rest)
  | n == m = let (same, rest') = collectSame n rest in (cs2 : same, rest')
collectSame _ rest = ([], rest)

-- | One declaration.
pDec :: P -> PR Dec
pDec p@(P toks _ _) = case toks of
  (Tok _ _ (TIdent "type") : Tok _ _ (TIdent "role") : _) -> pRoleAnnot p
  _ -> dispatchDec p

-- | Dispatch a declaration on its leading keyword.
dispatchDec :: P -> PR Dec
dispatchDec p
  | peekIdent "data" p = pData p
  | peekIdent "newtype" p = pNewtype p
  | peekIdent "type" p = pTySyn p
  | peekIdent "class" p = pClass p
  | peekIdent "instance" p = pInstance p
  | peekIdent "foreign" p = pForeign p
  | peekIdent "infix" p || peekIdent "infixl" p || peekIdent "infixr" p = pInfixDec p
  | peekIdent "deriving" p = pStandaloneDeriv p
  | peekIdent "pattern" p = pPatSyn p
  | otherwise = pValueOrSig p

-- | Value definition or type signature.
pValueOrSig :: P -> PR Dec
pValueOrSig p = do
  (n, p1) <- pDecHead p
  case peekK p1 of
    Just (TSym "::") -> do
      (_, p2) <- nextT p1
      (t, p3) <- pType p2
      Right (SigD n t, p3)
    _ -> do
      (ps, p2) <- pFunArgs p1
      (_, p2a) <- eatSym "=" p2
      (x, p3) <- pExp p2a
      (ds, p4) <- pWhere p3
      case ps of
        [] -> case x of
          _ -> Right (ValD (VarP n) (NormalB x) ds, p4)
        _ -> Right (FunD n [Clause ps (NormalB x) ds], p4)

-- | Declaration head name (identifier, bare operator, or
-- parenthesized operator).
pDecHead :: P -> PR Name
pDecHead p = case peekK p of
  Just (TIdent s) -> do
    (_, p1) <- nextT p
    Right (toName s, p1)
  Just (TSym s) | isOpSym s -> do
    (_, p1) <- nextT p
    Right (toName s, p1)
  Just (TSym "(") -> do
    (_, p1) <- nextT p
    (t, p2) <- nextT p1
    op <- case t of
      Tok _ _ (TSym s) -> Right s
      Tok _ _ (TIdent s) -> Right s
      _ -> pfail p1 "expected operator"
    (_, p3) <- eatSym ")" p2
    Right (toName op, p3)
  _ -> pfail p "expected declaration head"

-- | Function arguments (patterns) until @=@.
pFunArgs :: P -> Either ParseError ([Pat], P)
pFunArgs p
  | peekSym "=" p = Right ([], p)
  | canStartPat p = do
      (x, p1) <- pPatAtom p
      (xs, p2) <- pFunArgs p1
      Right (x : xs, p2)
  | otherwise = pfail p "expected = or pattern"

-- | @data Name vars = con | con ... [deriving ...]@.
pData :: P -> PR Dec
pData p = do
  (_, p1) <- nextT p
  (cx, p2) <- pDataCxt p1
  (n, p3) <- pTyVar p2
  (vs, p4) <- pDataVars p3
  (cons, p5) <- pDataBody p4
  (ders, p6) <- pDeriving p5
  Right (DataD cx n vs Nothing cons ders, p6)

-- | Optional datatype context.
pDataCxt :: P -> Either ParseError (Cxt, P)
pDataCxt p = do
  (mcx, p1) <- pOptCxt p
  Right (maybe [] id mcx, p1)

-- | Datatype variables.
pDataVars :: P -> Either ParseError ([TyVarBndr], P)
pDataVars p = case peekK p of
  Just (TIdent s) | not (isConStr s) -> do
    (_, p1) <- nextT p
    (vs, p2) <- pDataVars p1
    Right (PlainTV (toName s) : vs, p2)
  _ -> Right ([], p)

-- | Datatype body after the head.
pDataBody :: P -> Either ParseError ([Con], P)
pDataBody p
  | peekSym "=" p = do
      (_, p1) <- nextT p
      pCons p1
  | otherwise = Right ([], p)

-- | Constructor list separated by @|@.
pCons :: P -> Either ParseError ([Con], P)
pCons p = do
  (c, p1) <- pCon p
  case peekK p1 of
    Just (TSym "|") -> do
      (_, p2) <- nextT p1
      (cs, p3) <- pCons p2
      Right (c : cs, p3)
    _ -> Right ([c], p1)

-- | One constructor: @Name fields...@ or record.
pCon :: P -> Either ParseError (Con, P)
pCon p = do
  (n, p1) <- pTyVar p
  case peekK p1 of
    Just (TSym "{") -> do
      (_, p2) <- nextT p1
      (fs, p3) <- pRecFields p2
      Right (RecC n fs, p3)
    _ -> do
      (ts, p2) <- pConFields p1
      Right (NormalC n (map ((,) (Bang NoSourceUnpackedness NoSourceStrictness)) ts), p2)

-- | Constructor positional fields (atomic types).
pConFields :: P -> Either ParseError ([Type], P)
pConFields p
  | canStartType p = do
      (t, p1) <- pTypeAtom p
      (ts, p2) <- pConFields p1
      Right (t : ts, p2)
  | otherwise = Right ([], p)

-- | Record fields @f :: T, g :: U }@.
pRecFields :: P -> Either ParseError ([VarBangType], P)
pRecFields p = do
  (n, p1) <- pTyVar p
  (_, p1a) <- eatSym "::" p1
  (t, p2) <- pType p1a
  case peekK p2 of
    Just (TSym ",") -> do
      (_, p3) <- nextT p2
      (fs, p4) <- pRecFields p3
      Right ((n, Bang NoSourceUnpackedness NoSourceStrictness, t) : fs, p4)
    Just (TSym "}") -> do
      (_, p3) <- nextT p2
      Right ([(n, Bang NoSourceUnpackedness NoSourceStrictness, t)], p3)
    _ -> pfail p2 "expected , or } in record"

-- | Optional deriving clause.
pDeriving :: P -> Either ParseError ([DerivClause], P)
pDeriving p
  | peekIdent "deriving" p = do
      (_, p1) <- nextT p
      case peekK p1 of
        Just (TSym "(") -> do
          (_, p2) <- nextT p1
          (ts, p3) <- pDerivTypes p2
          Right ([DerivClause Nothing ts], p3)
        Just (TIdent s) | s `elem` ["stock", "anyclass", "newtype"] -> do
          (_, p2) <- nextT p1
          (t, p3) <- pType p2
          Right ([DerivClause (Just (stratOf s)) [t]], p3)
        _ -> do
          (t, p2) <- pType p1
          Right ([DerivClause Nothing [t]], p2)
  | otherwise = Right ([], p)
  where
    stratOf s
      | s == "stock" = StockStrategy
      | s == "anyclass" = AnyclassStrategy
      | otherwise = NewtypeStrategy

-- | Deriving class list @(A, B)@.
pDerivTypes :: P -> Either ParseError (Cxt, P)
pDerivTypes p = do
  (t, p1) <- pType p
  case peekK p1 of
    Just (TSym ",") -> do
      (_, p2) <- nextT p1
      (ts, p3) <- pDerivTypes p2
      Right (t : ts, p3)
    Just (TSym ")") -> do
      (_, p2) <- nextT p1
      Right ([t], p2)
    _ -> pfail p1 "expected , or ) in deriving"

-- | @newtype Name vars = Con fields [deriving ...]@.
pNewtype :: P -> PR Dec
pNewtype p = do
  (_, p1) <- nextT p
  (cx, p2) <- pDataCxt p1
  (n, p3) <- pTyVar p2
  (vs, p4) <- pDataVars p3
  (_, p4a) <- eatSym "=" p4
  (c, p5) <- pCon p4a
  (ders, p6) <- pDeriving p5
  Right (NewtypeD cx n vs Nothing c ders, p6)

-- | @type Name vars = Type@.
pTySyn :: P -> PR Dec
pTySyn p = do
  (_, p1) <- nextT p
  (n, p2) <- pDecHead p1
  (vs, p3) <- pDataVars p2
  (_, p3a) <- eatSym "=" p3
  (t, p4) <- pType p3a
  Right (TySynD n vs t, p4)

-- | @class [cx =>] Name vars [| fundeps] [where decs]@.
pClass :: P -> PR Dec
pClass p = do
  (_, p1) <- nextT p
  (cx, p2) <- pDataCxt p1
  (n, p3) <- pTyVar p2
  (vs, p4) <- pDataVars p3
  (ds, p5) <- pWhere p4
  Right (ClassD cx n vs [] ds, p5)

-- | @instance [overlap] cx => Type [where decs]@.
pInstance :: P -> PR Dec
pInstance p = do
  (_, p1) <- nextT p
  (mo, p2) <- pOverlap p1
  (cx, p3) <- pInstHead p2
  (t, p4) <- pType p3
  (ds, p5) <- pWhere p4
  Right (InstanceD mo cx t ds, p5)
  where
    pInstHead q = case peekK q of
      Just (TSym "(") -> do
        (mcx, q1) <- pOptCxt q
        Right (maybe [] id mcx, q1)
      _ -> Right ([], q)

-- | Overlap pragma word.
pOverlap :: P -> Either ParseError (Maybe Overlap, P)
pOverlap p = case peekK p of
  Just (TIdent s) | s `elem` ["overlappable", "overlapping", "overlaps", "incoherent"] -> do
    (_, p1) <- nextT p
    let o = case s of
          "overlappable" -> Overlappable
          "overlapping" -> Overlapping
          "overlaps" -> Overlaps
          _ -> Incoherent
    Right (Just o, p1)
  _ -> Right (Nothing, p)

-- | @foreign import ...@ / @foreign export ...@.
pForeign :: P -> PR Dec
pForeign p = do
  (_, p1) <- nextT p
  (isImport, p2) <- case peekK p1 of
    Just (TIdent "import") -> do
      (_, q) <- nextT p1
      Right (True, q)
    Just (TIdent "export") -> do
      (_, q) <- nextT p1
      Right (False, q)
    _ -> pfail p1 "expected import or export"
  (wordsBefore, p3) <- pForeignWords p2
  case wordsBefore of
    [] -> pfail p2 "expected calling convention and name"
    -- See Note [Total indexing over guarded lists] in MstgTotal: the
    -- outer match pins 'wordsBefore' non-empty, so 'Nothing' below is
    -- unreachable and fails closed instead of throwing.
    _ -> case snocView wordsBefore of
      Nothing -> pfail p2 "expected calling convention and name"
      Just (preWords, lname) -> do
        let n = toName lname
            pre = unwords preWords
        (_, p3a) <- eatSym "::" p3
        (t, p4) <- pType p3a
        Right (if isImport then ForeignD (ImportF "ccall" pre "" n t) else ForeignD (ExportF "ccall" pre n t), p4)

-- | Words (identifiers and string literals) before the @::@ in a
-- foreign declaration; the last word is the bound name.
pForeignWords :: P -> Either ParseError ([String], P)
pForeignWords p = case peekK p of
  Just (TIdent w) -> do
    (_, p1) <- nextT p
    (ws, p2) <- pForeignWords p1
    Right (w : ws, p2)
  Just (TStr s) -> do
    (_, p1) <- nextT p
    (ws, p2) <- pForeignWords p1
    Right (s : ws, p2)
  _ -> Right ([], p)

-- | @infix[l|r] n op@.
pInfixDec :: P -> PR Dec
pInfixDec p = do
  (t, p1) <- nextT p
  fx <- case t of
    Tok _ _ (TIdent "infixl") -> Right InfixL
    Tok _ _ (TIdent "infixr") -> Right InfixR
    _ -> Right InfixN
  (nTok, p2) <- nextT p1
  n <- case nTok of
    Tok _ _ (TInt k) -> Right (fromInteger k)
    _ -> pfail p1 "expected fixity level"
  (op, p3) <- pDecHead p2
  Right (InfixD fx n op, p3)

-- | @deriving [strategy] instance cx => Type@ (standalone deriving).
pStandaloneDeriv :: P -> PR Dec
pStandaloneDeriv p = do
  (_, p1) <- nextT p
  (ms, p2) <- case peekK p1 of
    Just (TIdent s) | s `elem` ["stock", "anyclass", "newtype"] -> do
      (_, q) <- nextT p1
      let st = case s of
            "stock" -> StockStrategy
            "anyclass" -> AnyclassStrategy
            _ -> NewtypeStrategy
      Right (Just st, q)
    _ -> Right (Nothing, p1)
  if peekIdent "instance" p2
    then do
      (_, p3) <- nextT p2
      (mcx, p4) <- pOptCxt p3
      (t, p5) <- pType p4
      Right (StandaloneDerivD ms (maybe [] id mcx) t, p5)
    else pfail p2 "expected instance"

-- | @pattern Name = pat@ (pattern synonym, simplified).
pPatSyn :: P -> PR Dec
pPatSyn p = do
  (_, p1) <- nextT p
  (n, p2) <- pDecHead p1
  (_, p2a) <- eatSym "=" p2
  (q, p3) <- pPat p2a
  Right (PatSynD n q q, p3)

-- | @type role Name role ...@.
pRoleAnnot :: P -> PR Dec
pRoleAnnot p = do
  (_, p1) <- nextT p
  (_, p2) <- nextT p1
  (n, p3) <- pTyVar p2
  (rs, p4) <- pRoles p3
  Right (RoleAnnotD n rs, p4)

-- | Role names.
pRoles :: P -> Either ParseError ([Role], P)
pRoles p = case peekK p of
  Just (TIdent s)
    | s == "nominal" -> extend NominalR
    | s == "representational" -> extend RepresentationalR
    | s == "phantom" -> extend PhantomR
    | s == "infer" -> extend InferR
  _ -> Right ([], p)
  where
    extend r = do
      (_, p1) <- nextT p
      (rs, p2) <- pRoles p1
      Right (r : rs, p2)
