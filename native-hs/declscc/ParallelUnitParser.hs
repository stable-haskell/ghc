-- SPDX-License-Identifier: Apache-2.0
-- | Multi-file Haskell subset lexer\/parser with a concurrent unit driver.
--
-- Parsing strategy: comments are stripped (preserving newlines and
-- column positions), the file is split into top-level blocks (a block
-- starts at every line whose first character is non-space), and each
-- block is parsed independently. Multi-clause bindings are consecutive
-- 'DVal' blocks with the same name, merged here. Indented continuations
-- (constructor lists, @where@ method bodies, @case@ alternatives, @let@
-- bindings) stay inside their block.
--
-- 'parseUnitParallel' parses every file of a unit on its own lightweight
-- thread ('Control.Concurrent.forkIO') and returns results in input
-- order, so a 400-file unit saturates all capabilities during @Parse@.
-- 'parseUnitParallelN' is the same driver over an explicit worker
-- count: @1@ (or below) is the sequential reference, @N > 1@ shards
-- tasks round-robin over canonical task position and merges back in
-- input order. Canonical digests must consume 'sortModulesCanonical'
-- (or 'renderUnitCanonical'), never worker-completion order.
-- Dependency-order digests must consume 'sortModulesDependencyOrder'
-- (or 'renderUnitDependencyOrder'), which additionally refuses
-- duplicate unit names and import cycles.
-- See Note [Deterministic -jN Parallel Parses].
module ParallelUnitParser
  ( ParseError (..)
  , UnitOrderError (..)
  , parseModuleText
  , parseBootText
  , parseUnitParallel
  , parseUnitParallelN
  , sortModulesCanonical
  , renderUnitCanonical
  , sortModulesDependencyOrder
  , renderUnitDependencyOrder
  ) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (group, sort, sortOn)

import SurfaceRecords (lowerRecords, recordConExpr, recordFieldsDecl, recordPat, recordUpdExpr)
import SurfaceSyntax

-- | A parse failure naming the file and the complaint.
data ParseError = ParseError
  { peFile :: String
  , peMsg :: String
  } deriving (Eq, Show)

-- ------------------------------------------------------------ tokens

data Tok
  = TIdent String
  | TSym String
  | TInt Integer
  | TChar Char
  | TStr String
  | TNewline
  deriving (Eq, Show)

keywords :: [String]
keywords =
  [ "module", "where", "import", "qualified", "as", "hiding"
  , "data", "newtype", "type", "class", "instance", "deriving"
  , "let", "in", "case", "of", "if", "then", "else"
  , "forall", "infix", "infixl", "infixr"
  ]

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- | Strip @--@ and nestable @{- -}@ comments, preserving newlines and
-- column positions (comment characters become spaces).
stripComments :: String -> String
stripComments = go (0 :: Int)
  where
    go _ [] = []
    -- Pragma brackets are preserved literally; they are not comments.
    go 0 ('{':'-':'#':cs) = '{' : '-' : '#' : go 0 cs
    go d ('-':'-':cs) | d == 0 = ' ' : ' ' : goLine d cs
    go d ('{':'-':cs) = ' ' : ' ' : go (d + 1) cs
    go d ('-':'}':cs) | d > 0 = ' ' : ' ' : go (d - 1) cs
    go d ('"':cs) | d == 0 = '"' : goStr cs
    go d ('\'':cs) | d == 0 = '\'' : goChar cs
    go d (c:cs)
      | d > 0 = (if c == '\n' then '\n' else ' ') : go d cs
      | otherwise = c : go d cs
    goLine _ [] = []
    goLine d ('\n':cs) = '\n' : go d cs
    goLine d (_:cs) = ' ' : goLine d cs
    goStr [] = []
    goStr ('\\':c:cs) = '\\' : c : goStr cs
    goStr ('"':cs) = '"' : stripComments cs
    goStr ('\n':cs) = '\n' : goStr cs
    goStr (c:cs) = c : goStr cs
    goChar [] = []
    goChar ('\\':c:cs) = '\\' : c : goChar cs
    goChar ('\'':cs) = '\'' : stripComments cs
    goChar ('\n':cs) = '\n' : goChar cs
    goChar (c:cs) = c : goChar cs

-- | Split into top-level blocks: a new block starts at each line whose
-- first character is non-space. Blank lines attach to the current block.
-- So does a column-0 line following an open @class@\/@instance ... where@
-- header (the header's own line ends with the word @where@ and no body
-- line has attached yet): layout-style column-0 method bodies belong to
-- their header, exactly like indented ones. Anything else at column 0
-- starts a new block.
splitBlocks :: String -> [String]
splitBlocks src = reverse (map (unlines . reverse) (go [] [] (lines src)))
  where
    go cur acc [] = (if null cur then acc else cur : acc)
    go cur acc (l:ls)
      | null cur && all isSpace l = go cur acc ls
      | startsBlock l && not (attaches cur) =
          go [l] (if null cur then acc else cur : acc) ls
      | otherwise = go (l : cur) acc ls
    startsBlock l = case l of
      (c : _) -> not (isSpace c)
      [] -> False
    attaches cur = case (reverse cur, cur) of
      ((firstLine : _), (prevLine : _)) ->
        isClassInstLine firstLine && endsWithWhere prevLine
      _ -> False
    isClassInstLine l = case words l of
      ("class" : _) -> True
      ("instance" : _) -> True
      _ -> False
    endsWithWhere l = case reverse (words l) of
      ("where" : _) -> True
      _ -> False

tokenize :: String -> [Tok]
tokenize [] = []
tokenize ('\n':cs) = TNewline : tokenize cs
tokenize ('{':'-':'#':cs) = TSym "{-#" : tokenize cs
tokenize ('#':'-':'}':cs) = TSym "#-}" : tokenize cs
tokenize (c:cs)
  | isSpace c = tokenize cs
  | isAlpha c || c == '_' = lexIdent (c:cs)
  | isDigit c = lexNum (c:cs)
  | c == '"' = lexStr cs
  | c == '\'' = lexChr cs
  | c `elem` punct = TSym [c] : tokenize cs
  | otherwise = lexSym (c:cs)
  where
    punct = "()[]{},;`" ++ "\\"

lexNum :: String -> [Tok]
lexNum s =
  let (ds, rest) = span isDigit s
  in TInt (strictLeft (\acc d -> acc * 10 + toInteger (fromEnum d - fromEnum '0')) 0 ds)
    : tokenize rest

lexStr :: String -> [Tok]
lexStr = go []
  where
    go acc [] = TStr (reverse acc) : []
    go acc ('"':cs) = TStr (reverse acc) : tokenize cs
    go acc ('\\':c:cs) = go (esc c : acc) cs
    go acc ('\n':_) = TStr (reverse acc) : []
    go acc (c:cs) = go (c : acc) cs
    esc 'n' = '\n'
    esc 't' = '\t'
    esc c = c

lexChr :: String -> [Tok]
lexChr s = case s of
  ('\\':c:'\'':cs) -> TChar (esc c) : tokenize cs
  (c:'\'':cs) -> TChar c : tokenize cs
  _ -> TSym "'" : tokenize s
  where
    esc 'n' = '\n'
    esc 't' = '\t'
    esc c = c

symChars :: [Char]
symChars = "!#$%&*+./<=>?@\\^|-~:"

-- | @lexSym@ only ever sees a non-empty string starting at a
-- symbol character (every other leading character is claimed by an
-- earlier 'tokenize' equation), so the span below is non-empty.
lexSym :: String -> [Tok]
lexSym s =
  let (w, rest) = span (`elem` symChars) s
  in case w of
    "{-#" -> TSym "{-#" : tokenize rest
    "#-}" -> TSym "#-}" : tokenize rest
    (_ : _) -> TSym w : tokenize rest
    [] -> case s of
      (c : cs) -> TSym [c] : tokenize cs
      [] -> []

-- ------------------------------------------------------------ parser core

newtype P a = P { runP :: [Tok] -> Either String (a, [Tok]) }

instance Functor P where
  fmap f (P g) = P $ \ts -> case g ts of
    Left e -> Left e
    Right (a, ts') -> Right (f a, ts')

instance Applicative P where
  pure a = P $ \ts -> Right (a, ts)
  P f <*> P g = P $ \ts -> case f ts of
    Left e -> Left e
    Right (h, ts') -> case g ts' of
      Left e -> Left e
      Right (a, ts'') -> Right (h a, ts'')

instance Monad P where
  P g >>= k = P $ \ts -> case g ts of
    Left e -> Left e
    Right (a, ts') -> runP (k a) ts'

-- | Push one token back onto the input. Expression-level operator
-- loops use this to preserve a newline they speculatively consumed:
-- a newline NOT followed by an operator of the same level ends the
-- expression but still separates @let@ bindings and @case@
-- alternatives downstream.
unnext :: Tok -> P ()
unnext t = P $ \ts -> Right ((), t : ts)

-- | Attempt a parse, restoring the input on failure. Separator-driven
-- lists (@case@ alternatives, @let@ bindings, class\/instance members)
-- use this to tell "another member follows" from "the block ended":
-- the separator newline is consumed speculatively and given back when
-- the member parse fails.
tryP :: P a -> P (Maybe a)
tryP (P g) = P $ \ts -> case g ts of
  Left _ -> Right (Nothing, ts)
  Right (x, ts') -> Right (Just x, ts')

pfail :: String -> P a
pfail e = P $ \_ -> Left e

peek :: P (Maybe Tok)
peek = P $ \ts -> Right (case ts of
  [] -> Nothing
  (t : _) -> Just t, ts)

next :: P Tok
next = P $ \ts -> case ts of
  [] -> Left "unexpected end of input"
  (t : rest) -> Right (t, rest)

skipNewlines :: P ()
skipNewlines = do
  m <- peek
  case m of
    Just TNewline -> next >> skipNewlines
    _ -> return ()

expectSym :: String -> P ()
expectSym s = do
  skipNewlines
  t <- next
  case t of
    TSym w | w == s -> return ()
    _ -> pfail ("expected `" ++ s ++ "' but found " ++ show t)

expectIdent :: String -> P ()
expectIdent w = do
  skipNewlines
  t <- next
  case t of
    TIdent v | v == w -> return ()
    _ -> pfail ("expected keyword `" ++ w ++ "' but found " ++ show t)

anyIdent :: P String
anyIdent = do
  skipNewlines
  t <- next
  case t of
    TIdent v -> return v
    _ -> pfail ("expected identifier but found " ++ show t)

-- | Split a possibly-qualified name into qualifier and occurrence.
splitQual :: String -> (Maybe ModName, Name)
splitQual w = case break (== '.') w of
  (q, '.':rest) | not (null q) && not (null rest) ->
    case splitQual rest of
      (Nothing, n) -> (Just q, n)
      (Just q2, n) -> (Just (q ++ "." ++ q2), n)
  _ -> (Nothing, w)

isConName :: String -> Bool
isConName [] = False
isConName (c : _) = c >= 'A' && c <= 'Z'

-- ------------------------------------------------------------ types

-- | Parse a surface type (no contexts; @=>@ is refused loudly).
parseTy :: P Ty
parseTy = do
  qs <- parseForall
  t <- parseFunTy
  return (if null qs then t else TForall qs t)

parseForall :: P [Name]
parseForall = do
  skipNewlines
  m <- peek
  case m of
    Just (TIdent "forall") -> do
      _ <- next
      vs <- many1 anyIdent
      expectSym "."
      return vs
    _ -> return []
  where
    many1 p = do
      a <- p
      rest <- manyP p
      return (a : rest)
    manyP p = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | v `notElem` ["where", "of", "in", "then", "else", "let", "case", "if", "data", "instance"] -> do
          a <- p
          as <- manyP p
          return (a : as)
        _ -> return []

parseFunTy :: P Ty
parseFunTy = do
  a <- parseAppTy
  skipNewlines
  m <- peek
  case m of
    Just (TSym "->") -> next >> (TFun a <$> parseFunTy)
    _ -> return a

parseAppTy :: P Ty
parseAppTy = do
  parts <- many1A parseAtomTy
  case parts of
    [] -> pfail "expected type application"
    (x : xs) -> return (strictLeft TApp x xs)
  where
    many1A p = do
      a <- p
      rest <- manyA p
      return (a : rest)
    manyA p = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | isConName v || v `notElem` keywords -> do
          a <- p
          as <- manyA p
          return (a : as)
        Just (TSym "(") -> do
          a <- p
          as <- manyA p
          return (a : as)
        Just (TSym "[") -> do
          a <- p
          as <- manyA p
          return (a : as)
        _ -> return []

parseAtomTy :: P Ty
parseAtomTy = do
  skipNewlines
  t <- next
  case t of
    TIdent v
      | v `elem` keywords -> pfail ("unexpected keyword in type: " ++ v)
      | isConName (snd (splitQual v)) -> return (TCon v)
      | otherwise -> return (TVar v)
    TSym "(" -> do
      t' <- parseTy
      expectSym ")"
      return t'
    TSym "[" -> do
      t' <- parseTy
      expectSym "]"
      return (TList t')
    _ -> pfail ("expected type but found " ++ show t)

-- ------------------------------------------------------------ patterns

parsePat :: P Pat
parsePat = parseConsPat
  where
    parseConsPat = do
      a <- parseAppPat
      skipNewlines
      m <- peek
      case m of
        Just (TSym ":") -> next >> (PCon ":" . (a :) . (: []) <$> parseConsPat)
        _ -> return a
    parseAppPat = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | isConName (snd (splitQual v)) -> do
          _ <- next
          r <- peek
          case r of
            Just (TSym "{") -> parseRecordPat v
            _ -> do
              args <- manyAtomPat
              return (PCon (snd (splitQual v)) args)
        _ -> parseAtomPat
    -- Constructor pattern arguments stay on the constructor's line:
    -- crossing a newline would eat the next alternative as an argument.
    manyAtomPat = do
      m <- peek
      case m of
        Just (TIdent _) -> do
          a <- parseAtomPat
          as <- manyAtomPat
          return (a : as)
        Just (TInt _) -> do
          a <- parseAtomPat
          as <- manyAtomPat
          return (a : as)
        Just (TSym "(") -> do
          a <- parseAtomPat
          as <- manyAtomPat
          return (a : as)
        _ -> return []

-- | One atomic pattern (also the argument form of a @\cases@ alternative).
parseAtomPat :: P Pat
parseAtomPat = do
  skipNewlines
  t <- next
  case t of
    TIdent "_" -> return PWild
    TIdent "True" -> return (PBool True)
    TIdent "False" -> return (PBool False)
    TSym "[" -> do
      skipNewlines
      m <- peek
      case m of
        Just (TSym "]") -> next >> return (PCon "[]" [])
        _ -> pfail "list patterns other than `[]` are outside the supported subset"
    -- Qualified names are not binders: @M.x@ in pattern position
    -- is refused loudly instead of binding a dotted name.
    -- An unqualified constructor name is a nullary pattern.
    -- Nested arguments stay in parentheses ('(ConsF r NilF)').
    -- See Note [Nested Constructor Pattern Desugaring] in 'DeclSccToMstg'.
    -- @x\@p@ binds @x@ to the whole scrutinee and matches @p@; the
    -- @\@@ must follow the name on the same line.
    -- See Note [As-Pattern Desugaring] in 'DeclSccToMstg'.
    TIdent v | not (isConName (snd (splitQual v))) && '.' `notElem` v -> do
      at <- peek
      case at of
        Just (TSym "@") -> next >> (PAs v <$> parseAtomPat)
        _ -> return (PVar v)
    TIdent v | isConName (snd (splitQual v)) && '.' `notElem` v -> do
      r <- peek
      case r of
        Just (TSym "{") -> parseRecordPat v
        _ -> return (PCon (snd (splitQual v)) [])
    TInt n -> return (PLit n)
    -- @(f -> p)@ is a view pattern: try an expression followed by
    -- @->@ first, else a plain parenthesised pattern.
    -- See Note [View Pattern Desugaring] in 'SurfaceSyntax'.
    TSym "(" -> do
      v <- tryP (parseExpr <* expectSym "->")
      p <- case v of
        Just f -> PView f <$> parsePat
        Nothing -> parsePat
      expectSym ")"
      return p
    _ -> pfail ("expected pattern but found " ++ show t)

-- | @C { f = p, g, .. }@ after the constructor name: the record pattern
-- is lowered by 'lowerRecords'.
-- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
parseRecordPat :: Name -> P Pat
parseRecordPat c
  | '.' `elem` c = pfail "qualified record constructors are outside the supported subset"
  | otherwise = do
      (binds, wild) <- parseRecBinds parsePat PVar
      return (recordPat c binds wild)

-- | The braces of a record construction, update or pattern: @f = x@
-- bindings, @f@ puns (read as @f = f@) and a trailing @..@. The first
-- argument parses a field's value, the second reads a pun.
parseRecBinds :: P a -> (Name -> a) -> P ([(Name, a)], Bool)
parseRecBinds value pun = do
  expectSym "{"
  go
  where
    go = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym "}") -> next >> return ([], False)
        Just (TSym "..") -> do
          _ <- next
          expectSym "}"
          return ([], True)
        _ -> do
          f <- anyIdent
          if '.' `elem` f || isConName f
            then pfail ("`" ++ f ++ "` is not a plain record field name")
            else return ()
          skipNewlines
          e <- peek
          v <- case e of
            Just (TSym "=") -> next >> value
            _ -> return (pun f)
          skipNewlines
          sep <- next
          case sep of
            TSym "," -> do
              (rest, wild) <- go
              return ((f, v) : rest, wild)
            TSym "}" -> return ([(f, v)], False)
            _ -> pfail ("expected `,' or `}' in record syntax but found " ++ show sep)

-- ------------------------------------------------------------ expressions

-- | Entry: lowest precedence (@$@, right associative). A newline
-- ends the expression unless @$@ follows it (in which case the
-- application continues on the next line).
parseExpr :: P Expr
parseExpr = do
  a <- parseOr
  m <- peek
  case m of
    Just (TSym "$") -> next >> (EInfix "$" a <$> parseExpr)
    Just TNewline -> do
      _ <- next
      m2 <- peek
      case m2 of
        Just (TSym "$") -> next >> (EInfix "$" a <$> parseExpr)
        _ -> unnext TNewline >> return a
    _ -> return a

parseOr, parseAnd, parseEq, parseCons, parseAdd, parseMul :: P Expr
parseOr = chainl1 parseAnd ["||"]
parseAnd = chainl1 parseEq ["&&"]
parseEq = chain1 parseCons ["==", "/=", "<", ">", "<=", ">="]
parseCons = chainr1 parseAdd [":"]
parseAdd = chainl1 parseMul ["+", "-"]
parseMul = chainl1 parseApp ["*", "/"]

-- | Left-associative operator chain. A newline continues the chain
-- only when an operator of the same level follows it; otherwise the
-- newline is pushed back so @let@\/@case@ separators still see it.
chainl1 :: P Expr -> [String] -> P Expr
chainl1 p ops = do
  a <- p
  loop a
  where
    loop acc = do
      m <- peek
      case m of
        Just (TSym o) | o `elem` ops -> do
          _ <- next
          b <- p
          loop (EInfix o acc b)
        Just TNewline -> do
          _ <- next
          m2 <- peek
          case m2 of
            Just (TSym o) | o `elem` ops -> do
              _ <- next
              b <- p
              loop (EInfix o acc b)
            _ -> unnext TNewline >> return acc
        _ -> return acc

chain1 :: P Expr -> [String] -> P Expr
chain1 = chainl1

chainr1 :: P Expr -> [String] -> P Expr
chainr1 p ops = do
  a <- p
  m <- peek
  case m of
    Just (TSym o) | o `elem` ops -> do
      _ <- next
      b <- p
      return (EInfix o a b)
    Just TNewline -> do
      _ <- next
      m2 <- peek
      case m2 of
        Just (TSym o) | o `elem` ops -> do
          _ <- next
          b <- p
          return (EInfix o a b)
        _ -> unnext TNewline >> return a
    _ -> return a

parseApp :: P Expr
parseApp = do
  f <- parseAtom
  args <- manyArg
  return (strictLeft EApp f args)
  where
    -- Application arguments stay on the callee's line: crossing a
    -- newline here would eat the next @case@ alternative or the next
    -- declaration as an argument.
    manyArg = do
      m <- peek
      case m of
        Just t | startsAtom t -> do
          a <- parseAtom
          as <- manyArg
          return (a : as)
        _ -> return []
    startsAtom t = case t of
      TIdent v -> v `notElem` reservedExpr
      TInt _ -> True
      TChar _ -> True
      TStr _ -> True
      TSym "(" -> True
      TSym "[" -> True
      TSym "\\" -> True
      _ -> False
    reservedExpr =
      [ "let", "in", "case", "of", "if", "then", "else", "where"
      , "module", "import", "data", "instance", "forall", "hiding"
      , "qualified", "as", "do"
      ]

-- | An atom with any record braces that follow it: @C { .. }@ builds a
-- record, @e { .. }@ updates one.
-- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
parseAtom :: P Expr
parseAtom = parseBareAtom >>= recordSuffix
  where
    recordSuffix e = do
      m <- peek
      case m of
        Just (TSym "{") -> do
          (binds, wild) <- parseRecBinds parseExpr (EVar Nothing)
          e' <- case e of
            EVar Nothing c | isConName c -> return (recordConExpr c binds wild)
            EVar (Just _) c | isConName c ->
              pfail "qualified record constructors are outside the supported subset"
            _ | wild -> pfail "`..` is not allowed in a record update"
              | null binds -> pfail "empty record update"
              | otherwise -> return (recordUpdExpr e binds)
          recordSuffix e'
        _ -> return e

parseBareAtom :: P Expr
parseBareAtom = do
  skipNewlines
  t <- next
  case t of
    TInt n -> return (ELit (LInt n))
    TChar c -> return (ELit (LChar c))
    TStr s -> return (ELit (LString s))
    TSym "(" -> do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ")") -> next >> return (EVar Nothing "()")
        _ -> do
          e <- parseExpr
          expectSym ")"
          return e
    TSym "[" -> parseListLit
    -- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
    TSym "\\" -> do
      m <- peek
      case m of
        Just (TIdent "case") -> next >> parseLamCase ((: []) <$> parsePat)
        Just (TIdent "cases") -> next >> parseLamCase (many1Pat [])
        _ -> do
          vs <- many1Lam
          expectSym "->"
          ELam vs <$> parseExpr
    TIdent v | v == "let" -> parseLet
    TIdent v | v == "case" -> parseCase
    TIdent v | v == "if" -> parseIf
    TIdent v -> return (uncurry EVar (splitQual v))
    TSym "$" -> do
      expectSym "("
      n <- anyIdent
      expectSym ")"
      return (ESplice n)
    TSym "-" -> do
      a <- parseAtom
      case a of
        ELit (LInt n) -> return (ELit (LInt (negate n)))
        _ -> return (EInfix "-" (ELit (LInt 0)) a)
    _ -> pfail ("expected expression but found " ++ show t)
  where
    many1Lam = do
      v <- anyIdent
      vs <- manyLam
      return (v : vs)
    manyLam = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | v `notElem` ["->", "where", "of", "in", "then", "else"] -> do
          _ <- next
          vs <- manyLam
          return (v : vs)
        _ -> return []

-- | List literals, comprehensions and arithmetic sequences.
-- See Note [List Comprehension and Arithmetic Sequence Desugaring] in
-- 'SurfaceSyntax'.
parseListLit :: P Expr
parseListLit = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym "]") -> next >> return (EVar Nothing "[]")
    _ -> do
      e <- parseExpr
      skipNewlines
      m' <- peek
      case m' of
        Just (TSym "|") -> next >> parseQuals e
        Just (TSym "..") -> next >> rangeEnd (lowerEnumFromTo e)
        Just (TSym ",") -> do
          _ <- next
          b <- parseExpr
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym "..") ->
              next >> rangeEnd (\c -> lowerEnumFromThenTo e b c)
            _ -> rest (EInfix ":" e) b
        _ -> rest id e
  where
    -- @rest k x@: the elements so far are @k [x]@ (@k@ conses the prefix).
    rest k x = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ",") -> next >> (parseExpr >>= rest (k . EInfix ":" x))
        Just (TSym "]") -> next >> return (k (EInfix ":" x (EVar Nothing "[]")))
        _ -> pfail "expected `,` or `]` in list literal"
    -- The upper bound of a range; an open-ended range is refused.
    rangeEnd mk = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym "]") -> pfail "open-ended arithmetic sequences are outside the DeclSCC subset"
        _ -> do
          c <- parseExpr
          expectSym "]"
          either pfail return (mk c)
    parseQuals e = do
      q <- parseQual
      qs <- moreQuals
      either pfail return (lowerListComp e (q : qs))
    moreQuals = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ",") -> next >> ((:) <$> parseQual <*> moreQuals)
        Just (TSym "]") -> next >> return []
        _ -> pfail "expected `,` or `]` in list comprehension"
    -- @p <- e@, @let v = e@, or a Boolean guard.
    parseQual = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent "let") -> do
          _ <- next
          v <- anyIdent
          expectSym "="
          QLet . (: []) . (,) v <$> parseExpr
        _ -> do
          g <- tryP (parsePat <* expectSym "<-")
          case g of
            Just p -> QGen p <$> parseExpr
            Nothing -> QGuard <$> parseExpr

-- | The alternatives of @\case@ (one pattern each) or @\cases@ (one or
-- more atomic patterns each), separated like @case@ alternatives and
-- lowered by 'lowerLamCase'.
-- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
parseLamCase :: P [Pat] -> P Expr
parseLamCase pats = do
  skipSep
  a <- parseAlt
  as <- manyAlt
  either pfail return (lowerLamCase (a : as))
  where
    parseAlt = do
      ps <- pats
      expectSym "->"
      e <- parseExpr
      return (ps, e)
    manyAlt = do
      m <- peekSep
      case m of
        True -> do
          _ <- next
          r <- tryP parseAlt
          case r of
            Just a -> (a :) <$> manyAlt
            Nothing -> return []
        False -> return []
    skipSep = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ";") -> next >> skipNewlines
        _ -> return ()
    peekSep = do
      m <- peek
      case m of
        Just (TSym ";") -> return True
        Just TNewline -> return True
        _ -> return False

-- | Atomic patterns up to (not including) the @->@ of a @\cases@
-- alternative; at least one is required.
many1Pat :: [Pat] -> P [Pat]
many1Pat acc = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym "->") | not (null acc) -> return (reverse acc)
    _ -> parseAtomPat >>= \p -> many1Pat (p : acc)

parseLet :: P Expr
parseLet = do
  bs <- parseBindings
  expectIdent "in"
  ELet bs <$> parseExpr
  where
    parseBindings = do
      skipSep
      b <- parseOne
      bs <- manyB
      return (b : bs)
    parseOne = do
      v <- anyIdent
      expectSym "="
      e <- parseExpr
      return (v, e)
    manyB = do
      m <- peekSep
      case m of
        True -> do
          _ <- next
          r <- tryP parseOne
          case r of
            Just b -> (b :) <$> manyB
            Nothing -> return []
        False -> return []
    skipSep = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ";") -> next >> skipNewlines
        _ -> return ()
    peekSep = do
      m <- peek
      case m of
        Just (TSym ";") -> return True
        Just TNewline -> return True
        _ -> return False

parseCase :: P Expr
parseCase = do
  s <- parseExpr
  expectIdent "of"
  alts <- parseAlts
  either pfail return (lowerViewCase s alts)
  where
    parseAlts = do
      skipSep
      a <- parseAlt
      as <- manyAlt
      return (a : as)
    parseAlt = do
      p <- parsePat
      expectSym "->"
      e <- parseExpr
      return (p, e)
    manyAlt = do
      m <- peekSep
      case m of
        True -> do
          _ <- next
          r <- tryP parseAlt
          case r of
            Just a -> (a :) <$> manyAlt
            Nothing -> return []
        False -> return []
    skipSep = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ";") -> next >> skipNewlines
        _ -> return ()
    peekSep = do
      m <- peek
      case m of
        Just (TSym ";") -> return True
        Just TNewline -> return True
        _ -> return False

-- | @if c then t else f@, or a multi-way @if | g -> e | ...@ whose
-- alternatives lower through 'guardedRhs'.
-- See Note [MultiWayIf Desugaring] in 'SurfaceSyntax'.
parseIf :: P Expr
parseIf = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym "|") -> parseMultiIf []
    _ -> parseIfThenElse

parseMultiIf :: [(Guard, Expr)] -> P Expr
parseMultiIf acc = do
  expectSym "|"
  g <- parseGuard
  expectSym "->"
  e <- parseExpr
  more <- tryP (skipNewlines >> peek >>= \t -> case t of
    Just (TSym "|") -> return ()
    _ -> pfail "no more alternatives")
  let acc' = acc ++ [(g, e)]
  case more of
    Just () -> parseMultiIf acc'
    Nothing -> either pfail return (guardedRhs acc')

parseIfThenElse :: P Expr
parseIfThenElse = do
  c <- parseExpr
  expectIdent "then"
  t <- parseExpr
  expectIdent "else"
  EIf c t <$> parseExpr

-- ------------------------------------------------------------ module header

parseHeader :: P (ModName, Maybe [ExportSpec])
parseHeader = do
  expectIdent "module"
  m <- anyIdent
  skipNewlines
  me <- peek
  exps <- case me of
    Just (TSym "(") -> next >> Just <$> parseExports
    _ -> return Nothing
  expectIdent "where"
  return (m, exps)

parseExports :: P [ExportSpec]
parseExports = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym ")") -> next >> return []
    _ -> do
      e <- parseOneExport
      skipNewlines
      m2 <- peek
      case m2 of
        Just (TSym ",") -> next >> (e :) <$> parseExports
        Just (TSym ")") -> next >> return [e]
        _ -> pfail "expected `,` or `)` in export list"
  where
    parseOneExport = do
      skipNewlines
      v <- anyIdent
      if v == "module"
        then XMod <$> anyIdent
        else do
          skipNewlines
          m <- peek
          case m of
            Just (TSym "(") -> do
              _ <- next
              skipNewlines
              m2 <- peek
              case m2 of
                Just (TSym "..") -> next >> expectSym ")" >> return (XData v Nothing)
                _ -> do
                  cs <- parseConList
                  expectSym ")"
                  return (XData v (Just cs))
            _ -> return (XVar v)
    parseConList = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ")") -> return []
        _ -> do
          c <- anyIdent
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym ",") -> next >> (c :) <$> parseConList
            _ -> return [c]

-- ------------------------------------------------------------ imports

parseImport :: P ImportDecl
parseImport = do
  expectIdent "import"
  skipNewlines
  m <- peek
  qual <- case m of
    Just (TIdent "qualified") -> next >> return True
    _ -> return False
  skipNewlines
  m2 <- peek
  src <- case m2 of
    Just (TSym "{-#") -> do
      _ <- next
      expectIdent "SOURCE"
      expectSym "#-}"
      return True
    _ -> return False
  modN <- anyIdent
  skipNewlines
  m3 <- peek
  alias <- case m3 of
    Just (TIdent "as") -> next >> Just <$> anyIdent
    _ -> return Nothing
  skipNewlines
  m4 <- peek
  (hiding, specs) <- case m4 of
    Just (TIdent "hiding") -> do
      _ <- next
      ss <- parseImpSpecs
      return (True, Just ss)
    Just (TSym "(") -> do
      ss <- parseImpSpecs
      return (False, Just ss)
    _ -> return (False, Nothing)
  return ImportDecl
    { impQualified = qual
    , impSource = src
    , impMod = modN
    , impAlias = alias
    , impHiding = hiding
    , impSpecs = specs
    }

parseImpSpecs :: P [ImpSpec]
parseImpSpecs = do
  expectSym "("
  skipNewlines
  m <- peek
  case m of
    Just (TSym ")") -> next >> return []
    _ -> do
      i <- parseOneImp
      skipNewlines
      m2 <- peek
      case m2 of
        Just (TSym ",") -> next >> (i :) <$> parseImpSpecsTail
        Just (TSym ")") -> next >> return [i]
        _ -> pfail "expected `,` or `)` in import list"
  where
    parseImpSpecsTail = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ")") -> next >> return []
        _ -> do
          i <- parseOneImp
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym ",") -> next >> (i :) <$> parseImpSpecsTail
            Just (TSym ")") -> next >> return [i]
            _ -> pfail "expected `,` or `)` in import list"
    parseOneImp = do
      skipNewlines
      v <- anyIdent
      if v == "module"
        then IVar . ("module " ++) <$> anyIdent
        else do
          skipNewlines
          m <- peek
          case m of
            Just (TSym "(") -> do
              _ <- next
              skipNewlines
              m2 <- peek
              case m2 of
                Just (TSym "..") -> next >> expectSym ")" >> return (IData v Nothing)
                _ -> do
                  cs <- parseConListI
                  expectSym ")"
                  return (IData v (Just cs))
            _ -> return (IVar v)
    parseConListI = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ")") -> return []
        _ -> do
          c <- anyIdent
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym ",") -> next >> (c :) <$> parseConListI
            _ -> return [c]

-- ------------------------------------------------------------ declarations

-- | Parse one top-level block into declarations (a value block yields
-- exactly one single-clause 'DVal'; consecutive same-name 'DVal's are
-- merged by 'parseModuleText').
parseBlock :: P [Decl]
parseBlock = do
  skipNewlines
  m <- peek
  case m of
    Nothing -> return []
    Just (TIdent "data") -> parseData
    Just (TIdent "newtype") -> parseNewtype
    Just (TIdent "type") -> (: []) <$> parseTypeSyn
    Just (TIdent "class") -> (: []) <$> parseClass
    Just (TIdent "instance") -> (: []) <$> parseInstance
    Just (TSym "$") -> do
      _ <- next
      expectSym "("
      n <- anyIdent
      expectSym ")"
      return [DSplice n]
    Just (TIdent _) -> parseSigOrVal
    Just t -> pfail ("unexpected top-level input: " ++ show t)

parseSigOrVal :: P [Decl]
parseSigOrVal = do
  v <- anyIdent
  skipNewlines
  m <- peek
  case m of
    Just (TSym "::") -> do
      _ <- next
      t <- parseTy
      -- Refuse contexts loudly: they are outside the supported subset.
      skipNewlines
      m2 <- peek
      case m2 of
        Just (TSym "=>") -> pfail "type contexts (`=>`) are outside the supported subset"
        _ -> return [DSig v t]
    _ -> do
      pats <- manyClausePats
      e <- parseRhs
      return [DVal v [(pats, e)]]
  where
    manyClausePats = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym "=") -> return []
        Just (TSym "|") -> return []
        Just _ -> do
          p <- parsePat
          ps <- manyClausePats
          return (p : ps)
        Nothing -> return []

-- | Right-hand side of one clause: @= e@ or boolean guards
-- @| g = e@ (one or more, on following lines too).
-- See Note [Boolean Guard Desugaring] in 'SurfaceSyntax'.
parseRhs :: P Expr
parseRhs = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym "|") -> parseGuards []
    _ -> expectSym "=" >> parseExpr
  where
    parseGuards acc = do
      expectSym "|"
      g <- parseGuard
      expectSym "="
      e <- parseExpr
      more <- tryP (skipNewlines >> peek >>= \t -> case t of
        Just (TSym "|") -> return ()
        _ -> pfail "no more guards")
      let acc' = acc ++ [(g, e)]
      case more of
        Just () -> parseGuards acc'
        Nothing -> either pfail return (guardedRhs acc')

-- | One guard qualifier: @pat <- e@ or a boolean condition. The
-- pattern attempt is speculative; @<-@ decides.
-- See Note [Pattern Guard Desugaring] in 'SurfaceSyntax'.
parseGuard :: P Guard
parseGuard = do
  bound <- tryP (do p <- parsePat
                    expectSym "<-"
                    return p)
  case bound of
    Just p -> GPat p <$> parseExpr
    Nothing -> GBool <$> parseExpr

parseData :: P [Decl]
parseData = do
  expectIdent "data"
  n <- anyIdent
  params <- manyTyParams
  skipNewlines
  m <- peek
  case m of
    Just (TSym "=") -> do
      _ <- next
      ctors <- parseCtors
      skipDeriving
      return (DData n params (map fst ctors)
        : [ recordFieldsDecl n c fs | (ConDecl c _, fs@(_ : _)) <- ctors ])
    _ -> pfail "abstract `data` without `=` is only allowed in .hs-boot files"
  where
    manyTyParams = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | not (isConName v) && v `notElem` keywords -> do
          _ <- next
          vs <- manyTyParams
          return (v : vs)
        _ -> return []
    parseCtors = do
      c <- parseCtor
      skipNewlines
      m <- peek
      case m of
        Just (TSym "|") -> next >> (c :) <$> parseCtors
        _ -> return [c]
    parseCtor = do
      skipNewlines
      c <- anyIdent
      r <- peek
      case r of
        Just (TSym "{") -> do
          fields <- parseRecordFields
          return (ConDecl c (map snd fields), map fst fields)
        _ -> do
          args <- manyCtorArgs
          return (ConDecl c args, [])
    -- Each constructor argument is one atomic type; parenthesize
    -- applications such as @(Wrap a)@. (Bare @Wrap a@ would read as two
    -- arguments; Haskell would need kind information to decide.)
    manyCtorArgs = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | v `notElem` ("deriving" : keywords) -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        Just (TSym "(") -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        Just (TSym "[") -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        _ -> return []
    skipDeriving = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent "deriving") -> next >> skipDerivingBody
        _ -> return ()

-- | The @{ f, g :: T, h :: U }@ field list of a record constructor, one
-- entry per field name. Record syntax is lowered by 'lowerRecords'.
-- See Note [Record Syntax Desugaring] in 'SurfaceRecords'.
parseRecordFields :: P [(Name, Ty)]
parseRecordFields = do
  expectSym "{"
  go
  where
    go = do
      names <- fieldNames
      expectSym "::"
      t <- parseTy
      skipNewlines
      sep <- next
      let here = [ (n, t) | n <- names ]
      case sep of
        TSym "," -> (here ++) <$> go
        TSym "}" -> return here
        _ -> pfail ("expected `,' or `}' in a record declaration but found " ++ show sep)
    fieldNames = do
      n <- anyIdent
      skipNewlines
      m <- peek
      case m of
        Just (TSym ",") -> next >> (n :) <$> fieldNames
        _ -> return [n]

parseNewtype :: P [Decl]
parseNewtype = do
  expectIdent "newtype"
  n <- anyIdent
  params <- manyTyParams
  expectSym "="
  skipNewlines
  c <- anyIdent
  r <- peek
  (args, fields) <- case r of
    Just (TSym "{") -> do
      fs <- parseRecordFields
      return (map snd fs, map fst fs)
    _ -> do
      as <- manyCtorArgs
      return (as, [])
  skipDeriving
  case args of
    [a] -> return (DNewtype n params (ConDecl c [a])
      : [ recordFieldsDecl n c fields | not (null fields) ])
    _ -> pfail "newtype constructor must take exactly one argument"
  where
    manyTyParams = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | not (isConName v) && v `notElem` keywords -> do
          _ <- next
          vs <- manyTyParams
          return (v : vs)
        _ -> return []
    manyCtorArgs = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | v `notElem` ("deriving" : keywords) -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        Just (TSym "(") -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        Just (TSym "[") -> do
          a <- parseAtomTy
          as <- manyCtorArgs
          return (a : as)
        _ -> return []
    skipDeriving = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent "deriving") -> next >> skipDerivingBody
        _ -> return ()

-- | Skip a @deriving@ clause body: either one atomic type or a
-- balanced parenthesized list such as @(Eq, Show)@.
skipDerivingBody :: P ()
skipDerivingBody = do
  skipNewlines
  m <- peek
  case m of
    Just (TSym "(") -> next >> skipBalanced 1
    Just (TIdent _) -> next >> return ()
    Just t -> pfail ("expected deriving body but found " ++ show t)
    Nothing -> pfail "expected deriving body but found end of input"
  where
    skipBalanced :: Int -> P ()
    skipBalanced 0 = return ()
    skipBalanced n = do
      t <- next
      case t of
        TSym "(" -> skipBalanced (n + 1)
        TSym ")" -> skipBalanced (n - 1)
        _ -> skipBalanced n

parseTypeSyn :: P Decl
parseTypeSyn = do
  expectIdent "type"
  n <- anyIdent
  params <- manyTyParams
  expectSym "="
  DTypeSyn n params <$> parseTy
  where
    manyTyParams = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent v) | not (isConName v) && v `notElem` keywords -> do
          _ <- next
          vs <- manyTyParams
          return (v : vs)
        _ -> return []

parseClass :: P Decl
parseClass = do
  expectIdent "class"
  n <- anyIdent
  params <- manyTyParams
  skipNewlines
  m <- peek
  ms <- case m of
    Just (TIdent "where") -> next >> parseMethods
    _ -> return []
  return (DClass n params ms)
  where
    manyTyParams = do
      skipNewlines
      mm <- peek
      case mm of
        Just (TIdent v) | not (isConName v) && v `notElem` ("where" : keywords) -> do
          _ <- next
          vs <- manyTyParams
          return (v : vs)
        _ -> return []
    parseMethods = do
      skipSep
      m <- peek
      case m of
        Nothing -> return []
        Just _ -> do
          v <- anyIdent
          expectSym "::"
          t <- parseTy
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym "=>") -> pfail "method contexts (`=>`) are outside the supported subset"
            _ -> return ()
          rest <- parseMethodsRest
          return ((v, t) : rest)
    parseMethodsRest = do
      m <- peekSep
      case m of
        True -> do
          _ <- next
          r <- tryP parseMethodsCont
          case r of
            Just ms -> return ms
            Nothing -> return []
        False -> return []
    parseMethodsCont = do
      skipNewlines
      m <- peek
      case m of
        Nothing -> return []
        Just _ -> do
          v <- anyIdent
          expectSym "::"
          t <- parseTy
          rest <- parseMethodsRest
          return ((v, t) : rest)
    skipSep = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ";") -> next >> skipNewlines
        _ -> return ()
    peekSep = do
      m <- peek
      case m of
        Just (TSym ";") -> return True
        Just TNewline -> return True
        _ -> return False

parseInstance :: P Decl
parseInstance = do
  expectIdent "instance"
  cls <- anyIdent
  skipNewlines
  m <- peek
  headTy <- case m of
    Just (TIdent "where") -> pfail ("instance head type missing for class " ++ cls)
    _ -> parseAppTy
  skipNewlines
  m2 <- peek
  ms <- case m2 of
    Just (TIdent "where") -> next >> parseMethods
    _ -> return []
  return (DInst cls headTy ms)
  where
    -- Consecutive clauses of one method merge, exactly like top-level
    -- 'DVal' merging in 'parseModuleText'.
    parseMethods = do
      skipSep
      m <- peek
      case m of
        Nothing -> return []
        Just _ -> do
          (v, c) <- parseMethodClause
          rest <- parseMethodsRest
          return (mergeMethod (v, c) rest)
    parseMethodClause = do
      v <- anyIdent
      pats <- manyPats
      e <- parseRhs
      return (v, (pats, e))
    mergeMethod (v, c) [] = [(v, [c])]
    mergeMethod (v, c) ((v2, cs) : rest)
      | v == v2 = (v, c : cs) : rest
      | otherwise = (v, [c]) : (v2, cs) : rest
    manyPats = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym "=") -> return []
        Just (TSym "|") -> return []
        Just _ -> do
          p <- parsePat
          ps <- manyPats
          return (p : ps)
        Nothing -> return []
    parseMethodsRest = do
      m <- peekSep
      case m of
        True -> do
          _ <- next
          r <- tryP parseMethodsCont
          case r of
            Just ms -> return ms
            Nothing -> return []
        False -> return []
    parseMethodsCont = do
      skipNewlines
      m <- peek
      case m of
        Nothing -> return []
        Just _ -> do
          (v, c) <- parseMethodClause
          rest <- parseMethodsRest
          return (mergeMethod (v, c) rest)
    skipSep = do
      skipNewlines
      m <- peek
      case m of
        Just (TSym ";") -> next >> skipNewlines
        _ -> return ()
    peekSep = do
      m <- peek
      case m of
        Just (TSym ";") -> return True
        Just TNewline -> return True
        _ -> return False

lexIdent :: String -> [Tok]
lexIdent s =
  let (w, rest) = span (\c -> isAlphaNum c || c == '_' || c == '\'') s
  in case rest of
    -- Unspaced dots join into qualified names (@M.x@); spaced dots
    -- stay separate, so @(.)@ composition keeps lexing as an operator.
    ('.' : r@(d : _)) | isAlpha d || d == '_' ->
      case lexIdent r of
        TIdent w2 : toks -> TIdent (w ++ "." ++ w2) : toks
        toks -> TIdent w : TSym "." : toks
    _ -> TIdent w : tokenize rest

-- ------------------------------------------------------------ entry points

runOnTokens :: P a -> [Tok] -> Either String a
runOnTokens p toks = case runP p toks of
  Left e -> Left e
  Right (a, rest) ->
    case dropNewlines rest of
      [] -> Right a
      extra -> Left ("trailing input: " ++ show (take 3 extra))
  where
    dropNewlines = dropWhile (== TNewline)

-- | Parse one @.hs@ file. The first block must be the module header;
-- leading blank\/comment-only lines are attached to it.
parseModuleText :: String -> String -> Either ParseError Module
parseModuleText fname src =
  let noComments = stripComments src
  in case splitBlocks noComments of
    [] -> Left (ParseError fname "empty file")
    (hdr : blocks) ->
      case runP parseHeader (tokenize hdr) of
        Left e -> Left (ParseError fname ("module header: " ++ e))
        Right ((mname, exps), _) ->
          case parseRest blocks [] [] of
            Left e -> Left (ParseError fname e)
            Right (imps, decls) -> either (Left . ParseError fname) Right
              (lowerRecords Module
                { modName = mname
                , modExports = exps
                , modImports = reverse imps
                , modDecls = mergeDecls decls
                })
  where
    parseRest [] imps decls = Right (imps, concat (reverse decls))
    parseRest (b : bs) imps decls
      | all isSpace b = parseRest bs imps decls
      | otherwise = case dropWhile (== TNewline) (tokenize b) of
          TIdent "import" : _ ->
            case runOnTokens parseImport (tokenize b) of
              Left e -> Left ("import: " ++ e)
              Right imp -> parseRest bs (imp : imps) decls
          toks -> case runOnTokens parseBlock toks of
            Left e -> Left ("declaration: " ++ e)
            Right ds -> parseRest bs imps (ds : decls)

-- | Merge consecutive single-clause 'DVal's with the same name into one
-- multi-clause binding. Signatures stay separate; the resolver attaches
-- them.
mergeDecls :: [Decl] -> [Decl]
mergeDecls [] = []
mergeDecls (DVal v cs : DVal v2 cs2 : rest) | v == v2 =
  mergeDecls (DVal v (cs ++ cs2) : rest)
mergeDecls (d : rest) = d : mergeDecls rest

-- | Parse one legacy @.hs-boot@ file: an optional module header plus
-- abstract @data@ declarations and signatures. Value bodies and
-- @instance@ declarations are refused: a boot file must never
-- contribute implementations.
parseBootText :: String -> String -> Either ParseError [BootDecl]
parseBootText fname src =
  let noComments = stripComments src
  in case splitBlocks noComments of
    [] -> Right []
    (hdr : blocks) ->
      let bodyBlocks = case runP parseHeader (tokenize hdr) of
            Left _ -> hdr : blocks
            Right _ -> blocks
      in concat <$> mapM parseBootBlock bodyBlocks
  where
    parseBootBlock b
      | all isSpace b = Right []
      | otherwise = case runOnTokens parseBootDecl (tokenize b) of
          Left e -> Left (ParseError fname ("boot declaration: " ++ e))
          Right d -> Right [d]
    parseBootDecl = do
      skipNewlines
      m <- peek
      case m of
        Just (TIdent "data") -> do
          _ <- next
          n <- anyIdent
          skipNewlines
          m2 <- peek
          case m2 of
            Just (TSym "=") -> pfail "boot `data` must be abstract (no `=`)"
            _ -> return (BData n)
        Just (TIdent "newtype") -> BNewtype <$> (next >> anyIdent)
        Just (TIdent "type") -> do
          _ <- next
          n <- anyIdent
          _ <- manyParams
          return (BTypeSyn n)
          where
            manyParams = do
              skipNewlines
              mm <- peek
              case mm of
                Just (TIdent v) | not (isConName v) && v `notElem` keywords -> do
                  _ <- next
                  vs <- manyParams
                  return (v : vs)
                _ -> return []
        Just (TIdent "import") -> pfail "boot imports belong in the .hs file"
        Just (TIdent _) -> do
          v <- anyIdent
          expectSym "::"
          t <- parseTy
          return (BSig v t)
        Just t -> pfail ("unexpected boot input: " ++ show t)
        Nothing -> pfail "empty boot block"

-- Note [Deterministic -jN Parallel Parses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Audit (2026-12-07, @-j1@ vs @-j4@ vs @-j8@): the parse stage holds
-- no nondeterminism source of its own. Parsing is a pure function of
-- one file's text ('parseModuleText'); there is no 'HashMap' or
-- hash-ordered serialization in this module, no temp-file path, and
-- no timestamp in any parsed value. Within a file, 'splitBlocks'
-- splits on column-0 layout and 'mergeDecls' merges consecutive
-- same-name 'DVal' clauses left to right, so block and clause order
-- are fixed by the source text. Across files, every schedule below
-- returns results through per-task slots in input order, so worker
-- arrival order is unobservable; worker sharding is a pure function
-- of canonical task position (@i `mod` n@), exactly like
-- 'DeclSccReproWaves.runWaveTasks'. Merging in worker-completion
-- order would drift under scheduling (the committed triad pins
-- this); the canonical merge cannot. Dependency order
-- ('sortModulesDependencyOrder') is a pure function of parsed
-- module values (names plus in-unit imports): Kahn's loop always
-- emits the smallest dependency-free module name, so the output
-- order is fixed by the import graph alone -- never by input-file
-- order, worker sharding, or arrival order. Duplicate unit names
-- and import cycles (self-imports included) are refused as
-- 'UnitOrderError' with byte-identical messages on every worker
-- count; imports naming modules outside the unit are provided
-- externally and never affect the order. Each worker forces its parse to
-- weak-head normal form before 'putMVar', so parse work happens on
-- the worker and per-task failures surface deterministically in
-- input order. Downstream digests and manifests must consume
-- 'sortModulesCanonical' (or 'renderUnitCanonical'): input-file
-- order and worker order never feed a digest. Duplicate module or
-- constructor inputs stay 'Left'/'ResError' failures downstream;
-- 'sortOn' is stable, so equal keys keep input order and refusal is
-- deterministic for identical inputs on every worker count.
-- See Note [Reproducible -jN Waves] in 'DeclSccReproWaves'.
--
-- | Parse every file of a unit concurrently (one lightweight thread
-- per file) and return results in input order.
-- See Note [Deterministic -jN Parallel Parses].
parseUnitParallel :: [(String, String)] -> IO [Either ParseError Module]
parseUnitParallel files = parseUnitParallelN (length files) files

-- | Parse every file of a unit over @N@ workers and return results
-- in input order. @N <= 1@ (or a one-file unit) is the sequential
-- reference: a pure map with zero threads. @N > 1@ shards tasks
-- round-robin over canonical task position, so @-j1@, @-j4@, and
-- @-j8@ return bit-for-bit identical result lists for identical
-- inputs regardless of thread scheduling order.
-- See Note [Deterministic -jN Parallel Parses].
parseUnitParallelN :: Int -> [(String, String)] -> IO [Either ParseError Module]
parseUnitParallelN jobs files
  | max 1 jobs <= 1 || length files <= 1 =
      return (map (uncurry parseModuleText) files)
  | otherwise = do
      slots <- mapM (const newEmptyMVar) files
      let pairs = zip files slots
          n = min (max 1 jobs) (length pairs)
          indexed = zip [0 :: Int ..] pairs
          byWorker wid =
            [(task, slot) | (i, (task, slot)) <- indexed, i `mod` n == wid]
      mapM_ (\wid -> forkIO (mapM_ runTask (byWorker wid))) [0 .. n - 1]
      mapM takeMVar slots
  where
    runTask ((fname, src), slot) =
      let r = parseModuleText fname src in r `seq` putMVar slot r

-- | Canonical module order: ascending 'modName'. 'Data.List.sortOn'
-- is stable, so duplicate names keep input order and downstream
-- duplicate refusal is deterministic for identical inputs.
-- See Note [Deterministic -jN Parallel Parses].
sortModulesCanonical :: [Module] -> [Module]
sortModulesCanonical = sortOn modName

-- | Canonical whole-unit rendering: modules in 'sortModulesCanonical'
-- order, each rendered as its name, imports, and declarations in
-- stored (source) order. Byte equality of this rendering across
-- @-j1@\/@-j4@\/@-j8@ is the reproducibility contract; it never
-- observes worker-completion order, temp paths, or timestamps.
-- See Note [Deterministic -jN Parallel Parses].
renderUnitCanonical :: [Module] -> String
renderUnitCanonical mods = renderUnitModules (sortModulesCanonical mods)

-- | One whole-unit rendering worker: modules in the given order, each
-- rendered as its name, imports, and declarations in stored (source)
-- order. Both canonical renderings share it, so they agree
-- field-for-field and differ only in module order.
-- See Note [Deterministic -jN Parallel Parses].
renderUnitModules :: [Module] -> String
renderUnitModules ms =
  unlines [modName m ++ "\n" ++ show (modImports m) ++ "\n" ++ show (modDecls m)
          | m <- ms]

-- | A refused unit order: duplicate unit names or an import cycle.
-- The message is a pure function of the parsed modules, hence
-- byte-identical on every worker count for identical inputs.
-- See Note [Deterministic -jN Parallel Parses].
data UnitOrderError = UnitOrderError
  { uoeMsg :: String
  } deriving (Eq, Show)

-- | Deterministic dependency order over one parsed unit: dependencies
-- first, ties broken by ascending module name. Refuses duplicate unit
-- names and import cycles (self-imports included); imports naming
-- modules outside the unit are provided externally and ignored. A
-- pure function of module values, so @-j1@\/@-j4@\/@-j8@ and shuffled
-- input-file order all seal identical results.
-- See Note [Deterministic -jN Parallel Parses].
sortModulesDependencyOrder :: [Module] -> Either UnitOrderError [Module]
sortModulesDependencyOrder mods =
  case dups of
    _ : _ -> Left (UnitOrderError ("duplicate unit names: " ++ show dups))
    [] -> case topoOrder [(modName m, depsOf m) | m <- mods] of
      Left cyclic ->
        Left (UnitOrderError ("cyclic unit imports: " ++ show cyclic))
      Right order -> Right [m | n <- order, m <- mods, modName m == n]
  where
    names :: [ModName]
    names = map modName mods
    dups :: [ModName]
    dups = [n | (n : _ : _) <- group (sort names)]
    depsOf :: Module -> [ModName]
    depsOf m =
      sort [impMod i | i <- modImports m, impMod i `elem` names]

-- | Kahn's loop over @(name, in-unit dependencies)@ pairs: always emit
-- the smallest dependency-free name first. Each step removes exactly
-- one module, so the loop terminates; when no dependency-free module
-- remains, the sorted leftovers are exactly the cyclic remainder.
topoOrder :: [(ModName, [ModName])] -> Either [ModName] [ModName]
topoOrder pairs = go pairs []
  where
    go :: [(ModName, [ModName])] -> [ModName] -> Either [ModName] [ModName]
    go [] acc = Right (reverse acc)
    go rest acc =
      case sort [n | (n, ds) <- rest, null ds] of
        [] -> Left (sort (map fst rest))
        (n : _) ->
          let rest' = [(m, filter (/= n) ds) | (m, ds) <- rest, m /= n]
          in go rest' (n : acc)

-- | Dependency-order whole-unit rendering: 'renderUnitModules' over
-- 'sortModulesDependencyOrder'. Byte equality of this rendering
-- across @-j1@\/@-j4@\/@-j8@ and across shuffled input-file order is
-- the dependency-order reproducibility contract; refusals surface
-- byte-identical 'UnitOrderError' messages instead.
-- See Note [Deterministic -jN Parallel Parses].
renderUnitDependencyOrder :: [Module] -> Either UnitOrderError String
renderUnitDependencyOrder mods =
  renderUnitModules <$> sortModulesDependencyOrder mods
