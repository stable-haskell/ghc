-- SPDX-License-Identifier: Apache-2.0
-- | Layout-aware, error-tolerant Green concrete syntax tree ('GreenCst').
--
-- PRD Part I Slice 1: module-root indentation-aware block chunking with a
-- lexer mode stack (nested block comments, coordinate pragmas, string gaps,
-- QuasiQuote islands), per-chunk CPP macro dependency masks, flat infix
-- chains for post-rename re-association, and typed recovery nodes
-- ('ExprHole', 'TypeHole', 'PatHole', 'DeclErrorStub').
--
-- The tree is immutable: interior nodes carry only a kind, a width and a
-- content hash, so unchanged subtrees are shared by pointer across epochs.
-- Damage repair re-lexes only chunks intersecting the damage range and
-- stops at the first chunk whose entry checkpoint is unchanged.
module GreenCst
  ( Line
  , Col
  , Span (..)
  , TokKind (..)
  , Tok (..)
  , Checkpoint (..)
  , modeTag
  , Chunk (..)
  , BodyStyle (..)
  , ModuleDoc (..)
  , HoleKind (..)
  , GKind (..)
  , Green (..)
  , RepairStats (..)
    -- * Chunking
  , chunkModule
  , applyEdit
  , declSccDigests
  , cppAffected
  , logicalLine
  , rebuildGreens
    -- * Green tree
  , greenOfChunk
  , greenOfModule
  , chainOps
  , reassociate
  , respunCount
  , isStub
  , stubError
    -- * Fixity environment
  , Assoc (..)
  , FixityEnv
  , defaultFixity
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Bits (xor)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, ord)
import Data.List (nub)
import Data.Word (Word64)

-- ------------------------------------------------------------ positions

type Line = Int
type Col = Int

-- | Half-open source span: inclusive start, exclusive end.
data Span = Span
  { spStartLine :: !Line
  , spStartCol :: !Col
  , spEndLine :: !Line
  , spEndCol :: !Col
  } deriving (Eq, Ord, Show)

-- ------------------------------------------------------------ tokens

-- | Lexical token kinds. Layout keywords are classified so hole recovery
-- can recognise dangling 'do' blocks and operator sections.
data TokKind
  = TkIdent String
  | TkOp String
  | TkKwWhere | TkKwLet | TkKwDo | TkKwOf | TkKwMdo | TkKwRec | TkKwCase
  | TkLambda
  | TkLBrace | TkRBrace | TkSemi
  | TkLParen | TkRParen | TkLBracket | TkRBracket
  | TkComma | TkArrow | TkLArrow | TkEq | TkPipe
  | TkPragma String
  | TkQQ String
  | TkString String
  | TkCharLit
  | TkHoleTok
  deriving (Eq, Ord, Show)

data Tok = Tok
  { tokKind :: !TokKind
  , tokLine :: !Line
  , tokCol :: !Col
  , tokText :: !String
  } deriving (Eq, Show)

tokWidth :: Tok -> Int
tokWidth = length . tokText

-- ------------------------------------------------------------ lexer modes

-- | Normative lexer mode stack (PRD @3.1): nested block comments count
-- depth so @{\-\# INLINE f \#-\}@ never misparses as a comment open;
-- whole-pragma spans, strings with @\\ ... \\@ gaps, and @[qq|...|]@
-- islands each suspend layout.
data LexMode
  = MNormal
  | MBlock
  | MDString
  | MSChar
  -- | QuasiQuote island: quoter name plus whether the island is bounded.
  -- An island with no @|]@ closer anywhere ahead is bounded at the next
  -- blank line, so an unclosed @[qq|@ can never swallow sibling chunks.
  | MQQ String Bool
  deriving (Eq, Show)

modeTag :: LexMode -> String
modeTag MNormal = "N"
modeTag MBlock = "B"
modeTag MDString = "S"
modeTag MSChar = "C"
modeTag (MQQ q b) = "Q" ++ q ++ if b then "!" else ""

-- ------------------------------------------------------------ checkpoints

-- | Layout checkpoint recorded at every chunk entry: the module-body
-- layout column (or brace-group marker), the lexical mode stack, and the
-- CPP conditional stack. Damage repair stops at the first chunk whose
-- entry checkpoint is unchanged.
data Checkpoint = Checkpoint
  { cpLayout :: !String
  , cpModes :: ![String]
  , cpCpp :: ![String]
  } deriving (Eq, Ord, Show)

-- ------------------------------------------------------------ chunks

-- | One module-body chunk: raw token vector plus the metadata the
-- incremental pipeline needs.
data Chunk = Chunk
  { chunkKey :: !String
  , chunkStartLine :: !Line
  , chunkEndLine :: !Line
  , chunkEntry :: !Checkpoint
  , chunkExit :: !Checkpoint
  , chunkToks :: ![Tok]
  , chunkMacroDeps :: ![String]
  , chunkDimmed :: !Bool
  , chunkLeading :: ![String]
  , chunkHash :: !Word64
  } deriving (Eq, Show)

data BodyStyle
  = BodyLayout !Col
  | BodyBraces
  deriving (Eq, Show)

-- | A lexed\/chunked module. 'docWhereLine' and 'docBraceCol' record
-- the recovered header so incremental repair can reuse them when the
-- damage sits below the header.
data ModuleDoc = ModuleDoc
  { docName :: !String
  , docStyle :: !BodyStyle
  , docLines :: ![String]
  , docChunks :: ![Chunk]
  , docLineDirs :: ![(Line, Line)]
  , docConfig :: ![(String, Bool)]
  , docWhereLine :: !Line
  , docBraceCol :: !(Maybe Col)
  } deriving (Eq, Show)

-- ------------------------------------------------------------ hashes

fnvOffset :: Word64
fnvOffset = 14695981039346656037

fnvPrime :: Word64
fnvPrime = 1099511628211

hashStep :: Word64 -> Char -> Word64
hashStep h c = (h `xor` fromIntegral (ord c)) * fnvPrime

hashStr :: String -> Word64
hashStr = foldl' hashStep fnvOffset

hashCombine :: Word64 -> Word64 -> Word64
hashCombine a b = (a `xor` b) * fnvPrime + 0x9e3779b97f4a7c15

hashToks :: [Tok] -> Word64
hashToks = foldl' (\h t -> hashCombine h (hashStr (tokText t))) fnvOffset

-- | First and last elements of a known-non-empty list. All call sites
-- pass non-empty lists by construction (chunks always carry tokens,
-- accumulators are flushed only when non-empty).
ends :: [a] -> (a, a)
ends [] = error "GreenCst.ends: empty list"
ends (x : xs) = (x, lastOf x xs)
  where
    lastOf y [] = y
    lastOf _ (y : ys) = lastOf y ys

-- ------------------------------------------------------------ scanner

data ScanState = ScanState
  { ssLine :: !Line
  , ssCol :: !Col
  , ssModes :: ![LexMode]
  , ssToks :: ![Tok]
  , ssLineDirs :: ![(Line, Line)]
  } deriving (Show)

pushTok :: TokKind -> Line -> Col -> String -> ScanState -> ScanState
pushTok k l c t st = st { ssToks = Tok k l c t : ssToks st }

-- | Scan one full source text into tokens, recording @{\-\# LINE \#-\}@
-- coordinate rewrites as a side channel.
scanToks :: String -> ([Tok], [(Line, Line)])
scanToks src = go (ScanState 1 0 [MNormal] [] []) src

-- | Top-level scan driver shared by every mode handler.
go :: ScanState -> String -> ([Tok], [(Line, Line)])
go st [] = case ssModes st of
  (MQQ q _ : _) ->
    let t = Tok (TkQQ (q ++ "!")) (ssLine st) (ssCol st) ("[" ++ q ++ "|")
    in (reverse (t : ssToks st), nub (reverse (ssLineDirs st)))
  _ -> (reverse (ssToks st), nub (reverse (ssLineDirs st)))
go st s = case ssModes st of
  (MQQ q bounded : rest) -> scanQQ st s q bounded rest
  (MDString : rest) -> scanDString st s rest
  (MSChar : rest) -> scanSChar st s rest
  (MBlock : rest) -> scanBlock st s rest
  (MNormal : _) -> scanNormal st s
  [] -> scanNormal st s

-- | Scan inside a @[name| ... |]@ island: opaque until the matching @|]@.
-- A bounded island (no closer anywhere ahead) ends at the next blank
-- line as an unclosed island, releasing sibling chunks below it.
scanQQ :: ScanState -> String -> String -> Bool -> [LexMode] -> ([Tok], [(Line, Line)])
scanQQ st s q bounded rest = case s of
  ('|' : ']' : cs) ->
    let st' = st { ssModes = rest
                 , ssCol = ssCol st + 2
                 , ssToks = Tok (TkQQ q) (ssLine st) (ssCol st) ("[" ++ q ++ "|") : ssToks st
                 }
    in go st' cs
  ('\n' : cs)
    | bounded && isBlankAhead cs ->
        let st' = st { ssModes = rest
                     , ssLine = ssLine st + 1
                     , ssCol = 0
                     , ssToks = Tok (TkQQ (q ++ "!")) (ssLine st) (ssCol st)
                                  ("[" ++ q ++ "|") : ssToks st
                     }
        in go st' cs
    | otherwise ->
        go (st { ssLine = ssLine st + 1, ssCol = 0 }) cs
  (_ : cs) ->
    go (st { ssCol = ssCol st + 1 }) cs
  [] -> go st []

-- | Is the upcoming text blank to end of line\/input?
isBlankAhead :: String -> Bool
isBlankAhead s = case dropWhile (\c -> c == ' ' || c == '\t') s of
  [] -> True
  ('\n' : _) -> True
  _ -> False

-- | Naive forward scan for an island closer. Heuristic recovery only:
-- valid closed islands always carry a real closer.
hasCloser :: String -> Bool
hasCloser [] = False
hasCloser ('|' : ']' : _) = True
hasCloser (_ : cs) = hasCloser cs

-- | Scan inside a double-quoted string, honouring escapes and newlines
-- (layout suspended inside both).
scanDString :: ScanState -> String -> [LexMode] -> ([Tok], [(Line, Line)])
scanDString st s rest = case s of
  [] -> go st []
  ('\\' : _ : cs) -> go (st { ssCol = ssCol st + 2 }) cs
  ('"' : cs) ->
    let st' = st { ssModes = rest, ssCol = ssCol st + 1 }
    in go (pushTok (TkString "") (ssLine st) (ssCol st) "\"\"" st') cs
  -- A bare newline inside a string is illegal Haskell (multi-line strings
  -- use @\\@ gaps, matched above): terminate the string here so an
  -- unterminated literal cannot swallow sibling chunks.
  ('\n' : cs) ->
    go (st { ssModes = rest, ssLine = ssLine st + 1, ssCol = 0 }) cs
  (_ : cs) -> go (st { ssCol = ssCol st + 1 }) cs

scanSChar :: ScanState -> String -> [LexMode] -> ([Tok], [(Line, Line)])
scanSChar st s rest = case s of
  [] -> go st []
  ('\\' : _ : cs) -> go (st { ssCol = ssCol st + 2 }) cs
  ('\'' : cs) ->
    let st' = st { ssModes = rest, ssCol = ssCol st + 1 }
    in go (pushTok TkCharLit (ssLine st) (ssCol st) "c" st') cs
  ('\n' : cs) ->
    go (st { ssModes = rest, ssLine = ssLine st + 1, ssCol = 0 }) cs
  (_ : cs) -> go (st { ssCol = ssCol st + 1 }) cs

-- | Nested block comments: depth counted, and @{\-\#@ openers inside a
-- comment are consumed as comment text, so pragmas nested inside
-- comments (or vice versa) never confuse the mode stack.
scanBlock :: ScanState -> String -> [LexMode] -> ([Tok], [(Line, Line)])
scanBlock st s rest = case s of
  [] -> go st []
  ('{' : '-' : cs) ->
    go (st { ssModes = MBlock : MBlock : rest, ssCol = ssCol st + 2 }) cs
  ('-' : '}' : cs) ->
    go (st { ssModes = rest, ssCol = ssCol st + 2 }) cs
  ('\n' : cs) -> go (st { ssLine = ssLine st + 1, ssCol = 0 }) cs
  (_ : cs) -> go (st { ssCol = ssCol st + 1 }) cs

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\'' || c == '#'

isOpChar :: Char -> Bool
isOpChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

kwKind :: String -> Maybe TokKind
kwKind "where" = Just TkKwWhere
kwKind "let" = Just TkKwLet
kwKind "do" = Just TkKwDo
kwKind "of" = Just TkKwOf
kwKind "mdo" = Just TkKwMdo
kwKind "rec" = Just TkKwRec
kwKind "case" = Just TkKwCase
kwKind _ = Nothing

-- | Top-level normal-mode scan. Whole-pragma spans are consumed in one
-- step (first @\#-\}@ closes) so @LINE@ coordinate pragmas are recorded
-- exactly once, at the pragma that carries them.
scanNormal :: ScanState -> String -> ([Tok], [(Line, Line)])
scanNormal st s = case s of
  [] -> go st []
  ('\n' : cs) -> go (st { ssLine = ssLine st + 1, ssCol = 0 }) cs
  ('-' : '-' : cs) ->
    case dropWhile (/= '\n') cs of
      [] -> go st []
      (_ : more) -> go (st { ssLine = ssLine st + 1, ssCol = 0 }) more
  ('{' : '-' : '#' : _) -> scanPragmaWhole st s
  ('{' : '-' : cs) ->
    go (st { ssModes = MBlock : ssModes st, ssCol = ssCol st + 2 }) cs
  ('\\' : c2 : cs)
    | isSpace c2 -> emit TkLambda "\\" (c2 : cs)
  ('\\' : []) -> emit TkLambda "\\" []
  ('_' : []) -> emit TkHoleTok "_" []
  ('_' : c2 : cs)
    | not (isIdentChar c2) -> emit TkHoleTok "_" (c2 : cs)
  (c : cs)
    | isSpace c -> go (st { ssCol = ssCol st + 1 }) cs
    | c == '"' -> go (st { ssModes = MDString : ssModes st, ssCol = ssCol st + 1 }) cs
    | c == '\'' ->
        case charClose cs of
          Just _ -> go (st { ssModes = MSChar : ssModes st, ssCol = ssCol st + 1 }) cs
          Nothing -> go (st { ssCol = ssCol st + 1 }) cs
    | c == '[' ->
        case qqOpen cs of
          Just (q, rest) ->
            let bounded = not (hasCloser rest)
            in go (st { ssModes = MQQ q bounded : ssModes st
                      , ssCol = ssCol st + 1 + length q + 1 }) rest
          Nothing -> emitSingle TkLBracket "[" cs
    | isIdentStart c ->
        let (w, rest) = span isIdentChar s
            k = maybe (TkIdent w) id (kwKind w)
        in emit k w rest
    | isDigit c ->
        let (w, rest) = span (\x -> isAlphaNum x || x == '.' || x == '_') s
        in emit (TkIdent w) w rest
    | isOpChar c ->
        let (w, rest) = span isOpChar s
        in emit (classifyOp w) w rest
    | c == '(' -> emitSingle TkLParen "(" cs
    | c == ')' -> emitSingle TkRParen ")" cs
    | c == ']' -> emitSingle TkRBracket "]" cs
    | c == '{' -> emitSingle TkLBrace "{" cs
    | c == '}' -> emitSingle TkRBrace "}" cs
    | c == ';' -> emitSingle TkSemi ";" cs
    | c == ',' -> emitSingle TkComma "," cs
    | otherwise -> go (st { ssCol = ssCol st + 1 }) cs
  where
    emit k w rest =
      go (pushTok k (ssLine st) (ssCol st) w st { ssCol = ssCol st + length w }) rest
    emitSingle k w rest = emit k w rest

-- | Classify an operator-text run: arrows, equals and pipes first, so a
-- fixity edit only ever touches 'TkOp' spines.
classifyOp :: String -> TokKind
classifyOp "->" = TkArrow
classifyOp "<-" = TkLArrow
classifyOp "=" = TkEq
classifyOp "|" = TkPipe
classifyOp w = TkOp w

-- | Recognise a @[name|@ QuasiQuote open with a non-empty quoter name.
-- ASCII pipes only: unicode brackets are never QQ delimiters (lexer,
-- never byte scan). @[|@ (unboxed sums) is not a QQ open.
qqOpen :: String -> Maybe (String, String)
qqOpen s =
  let (q, rest) = span (\c -> isAlphaNum c || c == '_') s
  in case rest of
       ('|' : more) | not (null q) -> Just (q, more)
       _ -> Nothing

-- | Look ahead for a same-line closing quote: @'x'@ or @'\\n'@. A lone
-- apostrophe (as in @don't@) is skipped, never a char-literal open.
charClose :: String -> Maybe String
charClose (_ : q : rest) | q == '\'' = Just rest
charClose ('\\' : _ : q : rest) | q == '\'' = Just rest
charClose _ = Nothing

-- | Consume a whole @{\-\# ... \#-\}@ span at once; the first @\#-\}@
-- closes. A @LINE n@ head is recorded as a coordinate rewrite. An
-- unterminated pragma (no closer anywhere ahead) is bounded at end of
-- line, so it cannot swallow sibling chunks.
scanPragmaWhole :: ScanState -> String -> ([Tok], [(Line, Line)])
scanPragmaWhole st s =
  let after = drop 3 s
  in if hasPragmaCloser after
     then wholeSpan st s after
     else endOfLineSpan st s after

hasPragmaCloser :: String -> Bool
hasPragmaCloser [] = False
hasPragmaCloser ('#' : '-' : '}' : _) = True
hasPragmaCloser (_ : cs) = hasPragmaCloser cs

wholeSpan :: ScanState -> String -> String -> ([Tok], [(Line, Line)])
wholeSpan st _s after =
  let (body, rest, dLines, dCols) = takePragma after (ssLine st) (ssCol st + 3) [] 0
      st1 = st { ssLine = dLines, ssCol = dCols }
      st2 = recordLine st st1 body
      st3 = pushTok (TkPragma body) (ssLine st) (ssCol st) "{-# #-}" st2
  in go st3 rest

endOfLineSpan :: ScanState -> String -> String -> ([Tok], [(Line, Line)])
endOfLineSpan st _s after =
  let (body, rest) = break (== '\n') after
      st1 = recordLine st (st { ssCol = ssCol st + 3 + length body }) body
      st2 = pushTok (TkPragma (body ++ "!")) (ssLine st) (ssCol st)
              "{-# ! #-}" st1
  in case rest of
       [] -> go st2 []
       (_ : more) -> go (st2 { ssLine = ssLine st + 1, ssCol = 0 }) more

recordLine :: ScanState -> ScanState -> String -> ScanState
recordLine st0 st1 body = case words body of
  ("LINE" : n : _) ->
    case reads n :: [(Int, String)] of
      [(v, _)] -> st1 { ssLineDirs = (ssLine st0, v) : ssLineDirs st1 }
      _ -> st1
  _ -> st1

-- | Take pragma body up to the first @\#-\}@, tracking position.
takePragma :: String -> Line -> Col -> String -> Int -> (String, String, Line, Col)
takePragma s l c acc _ = case s of
  [] -> (reverse acc, [], l, c)
  ('#' : '-' : '}' : rest) -> (reverse acc, rest, l, c + 3)
  ('\n' : rest) -> takePragma rest (l + 1) 1 ('\n' : acc) 0
  (ch : rest) -> takePragma rest l (c + 1) (ch : acc) 0

-- ------------------------------------------------------------ CPP

-- | Preprocessing directives that affect chunk visibility and macro
-- dependency masks. @NativeHsCpp@ runs as a real stage: inactive @#if@
-- branches are retained as dimmed nodes, and a @#define@ edit
-- invalidates exactly the chunks whose mask intersects the macro.
data CppDir
  = DirIf String | DirIfdef String | DirIfndef String
  | DirElif String | DirElse | DirEndif | DirDefine String | DirIgnore
  deriving (Eq, Show)

-- | One conditional frame: the tested macro, whether any branch has been
-- taken yet, and whether this branch is effectively active.
data Frame = Frame
  { frMacro :: !String
  , frTaken :: !Bool
  , frActive :: !Bool
  } deriving (Eq, Show)

type CppStack = [Frame]

isDirectiveLine :: String -> Bool
isDirectiveLine l = case dropWhile (\c -> c == ' ' || c == '\t') l of
  ('#' : _) -> True
  _ -> False

parseDirective :: String -> CppDir
parseDirective l =
  let stripped = dropWhile (\c -> c == ' ' || c == '\t') l
      afterHash = case dropWhile (/= '#') stripped of
                    [] -> ""
                    (_ : rest) -> rest
  in case words afterHash of
       ("if" : m : _) -> DirIf (macroHead m)
       ("ifdef" : m : _) -> DirIfdef (macroHead m)
       ("ifndef" : m : _) -> DirIfndef (macroHead m)
       ("elif" : m : _) -> DirElif (macroHead m)
       ("else" : _) -> DirElse
       ("endif" : _) -> DirEndif
       ("define" : m : _) -> DirDefine (macroHead m)
       _ -> DirIgnore

macroHead :: String -> String
macroHead = takeWhile (\c -> isAlphaNum c || c == '_')

macroVal :: [(String, Bool)] -> String -> Bool
macroVal cfg m = maybe False id (lookup m cfg)

parentsActive :: CppStack -> Bool
parentsActive = all frActive

-- | Step the conditional stack over one directive.
stepCpp :: [(String, Bool)] -> CppDir -> CppStack -> CppStack
stepCpp cfg d st = case d of
  DirIf m ->
    let v = macroVal cfg m && parentsActive st
    in Frame m v v : st
  DirIfdef m ->
    let v = macroVal cfg m && parentsActive st
    in Frame m v v : st
  DirIfndef m ->
    let v = not (macroVal cfg m) && parentsActive st
    in Frame m v v : st
  DirElif m -> case st of
    (f : fs) ->
      let v = macroVal cfg m && parentsActive fs && not (frTaken f)
      in Frame (frMacro f) (frTaken f || v) v : fs
    [] -> st
  DirElse -> case st of
    (f : fs) ->
      let v = parentsActive fs && not (frTaken f)
      in f { frTaken = True, frActive = v } : fs
    [] -> st
  DirEndif -> case st of
    (_ : fs) -> fs
    [] -> []
  DirDefine _ -> st
  DirIgnore -> st

-- | Per-line CPP view: enclosing stack, macro dependency mask, effective
-- visibility, and the directive (if any) carried by the line.
data CppInfo = CppInfo
  { ciStack :: !CppStack
  , ciDeps :: ![String]
  , ciActive :: !Bool
  , ciDir :: !(Maybe CppDir)
  } deriving (Show)

buildLineInfo :: [(String, Bool)] -> [String] -> Map.Map Line CppInfo
buildLineInfo cfg ls = Map.fromList (goLines ls [] 1)
  where
    goLines [] _ _ = []
    goLines (l : rest) st n
      | isDirectiveLine l =
          let d = parseDirective l
              info = CppInfo st (nub (map frMacro st)) (parentsActive st) (Just d)
          in (n, info) : goLines rest (stepCpp cfg d st) (n + 1)
      | otherwise =
          let info = CppInfo st (nub (map frMacro st)) (parentsActive st) Nothing
          in (n, info) : goLines rest st (n + 1)

infoAt :: Map.Map Line CppInfo -> Line -> CppInfo
infoAt m n = Map.findWithDefault (CppInfo [] [] True Nothing) n m

-- ------------------------------------------------------------ chunking

-- | Recover the module header: name, the @where@ line, and the column of
-- an explicit-brace group opener when present.
findHeader :: [Tok] -> (String, Line, Maybe Col)
findHeader toks = case dropWhile (\t -> tokKind t /= TkIdent "module") toks of
  (m : rest) ->
    let nm = case [tokText t | t <- rest, isNameTok (tokKind t)] of
               (w : _) -> w
               [] -> "Main"
        wls = [t | t <- rest, tokKind t == TkKwWhere]
    in case wls of
         (w : _) -> (nm, tokLine w, braceOn (tokLine w) rest)
         [] -> (nm, tokLine m, Nothing)
  [] -> ("Main", 0, Nothing)
  where
    isNameTok (TkIdent _) = True
    isNameTok _ = False
    braceOn wl rest =
      case [tokCol t | t <- rest, tokKind t == TkLBrace, tokLine t == wl] of
        (c : _) -> Just c
        [] -> Nothing

-- | Module-body layout column: the offside column established by @where@.
-- This is the module root of chunking, not column 0: top-level
-- declarations may sit at an indented module-body column.
-- | Columns are 0-based (LSP 3.17): a top-level declaration at the
-- left margin sits at column 0, an indented module body higher.
findBodyCol :: [Tok] -> Line -> Col
findBodyCol toks whereLine =
  case [tokCol t | t <- toks, tokLine t > whereLine] of
    (c : _) -> c
    [] -> 0

isDirKey :: String -> Bool
isDirKey k = take 1 k == "#"

-- | Chunk a module under the given CPP configuration.
chunkModule :: [(String, Bool)] -> String -> ModuleDoc
chunkModule cfg src = chunkModuleLines cfg (lines src)

chunkModuleLines :: [(String, Bool)] -> [String] -> ModuleDoc
chunkModuleLines cfg ls =
  let src = unlines ls
      (toks, lineDirs) = scanToks src
      (name, whereLine, mBrace) = findHeader toks
      style = case mBrace of
                Just _ -> BodyBraces
                Nothing -> BodyLayout (findBodyCol toks whereLine)
      info = buildLineInfo cfg ls
      dirLines = Set.fromList [n | (n, l) <- zip [1 ..] ls, isDirectiveLine l]
      isBody t = not (tokLine t `Set.member` dirLines) && bodyOk t
      bodyOk t = case mBrace of
                   -- Layout: strictly below the @where@ line.
                   Nothing -> tokLine t > whereLine
                   -- Explicit braces: below, or on the @where@ line past
                   -- the group opener.
                   Just bc -> tokLine t > whereLine
                              || (tokLine t == whereLine && tokCol t > bc)
      bodyToks = filter isBody toks
      dirChunks = [mkDirChunk info ls n l | (n, l) <- zip [1 ..] ls, isDirectiveLine l]
      declChunks = case style of
                     BodyLayout col -> emitLayout info ls col 0 bodyToks
                     BodyBraces -> emitBraces info ls 0 bodyToks
      chunks = assignKeys (mergeByLine dirChunks declChunks)
  in ModuleDoc name style ls chunks lineDirs cfg whereLine mBrace

mergeByLine :: [Chunk] -> [Chunk] -> [Chunk]
mergeByLine ds bs = goMerge ds bs
  where
    goMerge [] ys = ys
    goMerge xs [] = xs
    goMerge (x : xs) (y : ys)
      | chunkStartLine x <= chunkStartLine y = x : goMerge xs (y : ys)
      | otherwise = y : goMerge (x : xs) ys

-- | Disambiguate duplicate binder keys with a stable occurrence suffix.
assignKeys :: [Chunk] -> [Chunk]
assignKeys = assignKeysFrom Map.empty

-- | Occurrence-suffixed assignment resuming from prefix counts, so
-- incremental repair keeps sibling keys stable.
assignKeysFrom :: Map.Map String Int -> [Chunk] -> [Chunk]
assignKeysFrom seen0 = goAssign seen0
  where
    goAssign _ [] = []
    goAssign seen (c : cs)
      | isDirKey (chunkKey c) = c : goAssign seen cs
      | otherwise =
          let base = chunkKey c
              n = Map.findWithDefault 0 base seen
              key = if n == 0 then base else base ++ "#" ++ show n
          in c { chunkKey = key } : goAssign (Map.insert base (n + 1) seen) cs

-- | Strip an occurrence suffix (@#7@) back to the base binder key.
stripOcc :: String -> String
stripOcc s = case span isDigit (reverse s) of
  (ds, '#' : base) | not (null ds) -> reverse base
  _ -> s

-- | Leading gap lines (comments\/blanks) between the previous chunk end
-- and this chunk start are retained for hover, but excluded from the
-- content hash so comment-only edits keep the chunk hash stable.
gapLeading :: [String] -> Line -> Line -> [String]
gapLeading ls prevEnd start =
  [l | (i, l) <- zip [1 ..] ls, i > prevEnd, i < start]

mkCheckpoint :: BodyStyle -> CppInfo -> Checkpoint
mkCheckpoint style ci = Checkpoint
  { cpLayout = case style of
                 BodyLayout col -> "L" ++ show col
                 BodyBraces -> "B"
  , cpModes = ["N"]
  , cpCpp = map (\f -> (if frActive f then "+" else "-") ++ frMacro f) (ciStack ci)
  }

mkChunk :: BodyStyle -> Map.Map Line CppInfo -> [String] -> Line -> [Tok] -> Chunk
mkChunk style info ls prevEnd toks =
  let (t0, t1) = ends toks
      s = tokLine t0
      e = tokLine t1
      ciS = infoAt info s
      ciE = infoAt info e
      base = case [tokText t | t <- toks, isNameish (tokKind t)] of
               (w : _) -> w
               [] -> "#anon" ++ show s
      h = hashCombine (hashToks toks)
            (hashStr (show (ciActive ciS) ++ unwords (ciDeps ciS)))
  in Chunk base s e (mkCheckpoint style ciS) (mkCheckpoint style ciE)
       toks (ciDeps ciS) (not (ciActive ciS))
       (gapLeading ls prevEnd s) h
  where
    isNameish (TkIdent _) = True
    isNameish (TkOp _) = True
    isNameish TkKwWhere = True
    isNameish TkKwLet = True
    isNameish TkKwDo = True
    isNameish TkKwCase = True
    isNameish TkKwMdo = True
    isNameish TkKwRec = True
    isNameish _ = False

mkDirChunk :: Map.Map Line CppInfo -> [String] -> Line -> String -> Chunk
mkDirChunk info _ls n l =
  let ci = infoAt info n
      h = hashCombine (hashStr l) (hashStr (show (ciActive ci) ++ unwords (ciDeps ci)))
  in Chunk ("#L" ++ show n) n n (mkCheckpoint (BodyLayout 0) ci)
       (mkCheckpoint (BodyLayout 0) ci) [] (ciDeps ci)
       (not (ciActive ci)) [] h

-- | Layout emission: a new chunk starts at a token on the module-body
-- layout column that is the first token of its line.
emitLayout :: Map.Map Line CppInfo -> [String] -> Col -> Line -> [Tok] -> [Chunk]
emitLayout info ls col prevEnd0 toks = goEmit toks [] (-1) prevEnd0 []
  where
    style = BodyLayout col
    goEmit [] cur _ prevEnd acc = reverse (flush cur prevEnd acc)
    goEmit (t : rest) cur prevLine prevEnd acc
      | not (null cur) && tokCol t == col && tokLine t /= prevLine
        && not (isPragmaTok t) =
          goEmit (t : rest) [] (tokLine t) prevLine (flush cur prevEnd acc)
      | otherwise = goEmit rest (t : cur) (tokLine t) prevEnd acc
    flush [] _ acc = acc
    flush cur prevEnd acc = mkChunk style info ls prevEnd (reverse cur) : acc
    isPragmaTok t = case tokKind t of
      TkPragma _ -> True
      _ -> False

-- | Brace emission: chunk boundaries are @;@ separators at brace depth 0
-- of the module group; nested groups never split.
emitBraces :: Map.Map Line CppInfo -> [String] -> Line -> [Tok] -> [Chunk]
emitBraces info ls prevEnd0 toks = goBrace toks (0 :: Int) [] prevEnd0 []
  where
    style = BodyBraces
    goBrace [] _ cur prevEnd acc = reverse (flush cur prevEnd acc)
    goBrace (t : rest) depth cur prevEnd acc = case tokKind t of
      TkLBrace -> goBrace rest (depth + 1) (t : cur) prevEnd acc
      TkRBrace
        | depth == 0 -> goBrace rest depth [] (tokLine t) (flush (t : cur) prevEnd acc)
        | otherwise -> goBrace rest (depth - 1) (t : cur) prevEnd acc
      TkSemi
        | depth == 0 -> goBrace rest depth [] (tokLine t) (flush cur prevEnd acc)
        | otherwise -> goBrace rest depth (t : cur) prevEnd acc
      _ -> goBrace rest depth (t : cur) prevEnd acc
    flush [] _ acc = acc
    flush cur prevEnd acc =
      let ts = reverse cur
      in mkChunk style info ls prevEnd ts : acc

-- ------------------------------------------------------------ green tree

-- | Typed recovery nodes: incomplete brackets, lambdas, @do@-blocks and
-- operator sections become holes; a declaration chunk that fails to parse
-- becomes a @DeclErrorStub@ while siblings keep their @DeclSCC@s.
data HoleKind = HKExpr | HKType | HKPat deriving (Eq, Show)

data GKind
  = GModule | GDecl | GSig | GExpr | GType | GPat
  | GInfixChain | GLeafTok | GHole HoleKind | GStub | GQQIsland | GDimmed
  deriving (Eq, Show)

-- | Immutable green node: kind + width + content hash + children.
-- Unchanged subtrees are shared by pointer across epochs.
data Green = Green
  { gKind :: !GKind
  , gWidth :: !Int
  , gHash :: !Word64
  , gKids :: ![Green]
  , gNote :: !String
  } deriving (Eq, Show)

mkLeaf :: Tok -> Green
mkLeaf t = Green GLeafTok (tokWidth t) (hashStr (show (tokKind t) ++ tokText t)) [] (tokText t)

mkNode :: GKind -> [Green] -> String -> Green
mkNode k kids note = Green k w h kids note
  where
    w = sum (map gWidth kids)
    h = foldl' hashCombine (hashStr (show k ++ "\0" ++ note)) (map gHash kids)

qqIsland :: String -> Bool -> Green
qqIsland q unclosed = Green GQQIsland (length q + 3)
  (hashStr ("QQ" ++ q ++ show unclosed)) [] (q ++ if unclosed then "!" else "")

isQQUnclosed :: Tok -> Bool
isQQUnclosed t = case tokKind t of
  TkQQ q -> case reverse q of
    ('!' : _) -> True
    _ -> False
  _ -> False

isQQ :: Tok -> Bool
isQQ t = case tokKind t of
  TkQQ _ -> True
  _ -> False

-- | Parse one chunk into a green node. Inactive @#if@ branches become
-- dimmed nodes (navigable, never checked); broken chunks become
-- @DeclErrorStub@s preserving span, prefix and the first error.
greenOfChunk :: [String] -> Chunk -> Green
greenOfChunk ls c
  | isDirKey (chunkKey c) = mkNode GDecl [] ("cpp:" ++ chunkKey c)
  | chunkDimmed c = mkNode GDimmed (map mkLeaf (chunkToks c)) "inactive-cpp"
  | otherwise =
      let toks = chunkToks c
          (qqs, rest) = ([t | t <- toks, isQQ t], [t | t <- toks, not (isQQ t)])
          unclosed = any isQQUnclosed qqs
          base = parseToks ls c rest
          withQQ g = case qqs of
                       [] -> g
                       _ -> mkNode (gKind g) (gKids g ++ map qqLeaf qqs) (gNote g)
          qqLeaf t = case tokKind t of
                       TkQQ q -> qqIsland (takeWhile (/= '!') q) (isQQUnclosed t)
                       _ -> mkLeaf t
      in if null rest && not (null qqs) && not unclosed
         then mkNode GDecl (map qqLeaf qqs) "qq-decl"
         else withQQ base

-- | Parse non-QQ tokens of a chunk.
parseToks :: [String] -> Chunk -> [Tok] -> Green
parseToks _ls c toks
  | null toks = mkNode GStub [] ("empty chunk @" ++ show (chunkStartLine c))
  | bal /= 0 = mkNode GStub (map mkLeaf toks)
      ("unbalanced " ++ balWhat ++ " @" ++ show (chunkStartLine c)
       ++ ": " ++ take 80 (unwords (map tokText toks)))
  | dangling || hasHole =
      mkNode (GHole (classifyHole toks)) (map mkLeaf toks)
        ("hole @" ++ show (chunkStartLine c))
  | otherwise = mkDecl toks
  where
    bal = bracketBalance toks
    balWhat = if bal > 0 then "open" else "close"
    dangling = case reverse toks of
                 (t : _) -> isDangling (tokKind t)
                 [] -> False
    hasHole = any (\t -> tokKind t == TkHoleTok) toks

-- | Net bracket balance over @()[]{}@, ignoring islands and strings.
bracketBalance :: [Tok] -> Int
bracketBalance = foldl' step 0 . map tokKind
  where
    step n TkLParen = n + 1
    step n TkRParen = n - 1
    step n TkLBracket = n + 1
    step n TkRBracket = n - 1
    step n TkLBrace = n + 1
    step n TkRBrace = n - 1
    step n _ = n

isDangling :: TokKind -> Bool
isDangling TkEq = True
isDangling TkArrow = True
isDangling TkLArrow = True
isDangling TkComma = True
isDangling TkLambda = True
isDangling TkKwDo = True
isDangling TkKwMdo = True
isDangling TkKwLet = True
isDangling TkKwOf = True
isDangling TkPipe = True
isDangling TkLBracket = True
isDangling TkLParen = True
isDangling (TkOp _) = True
isDangling _ = False

headWord :: [Tok] -> String
headWord toks = case [tokText t | t <- toks, isNameish (tokKind t)] of
  (w : _) -> w
  [] -> ""
  where
    isNameish (TkIdent _) = True
    isNameish _ = False

-- | Hole classification: type keywords give 'TypeHole', a @(==)@-style
-- signature hole gives 'TypeHole', a bound RHS gives 'ExprHole',
-- otherwise 'PatHole' (case arms \/ pattern position).
classifyHole :: [Tok] -> HoleKind
classifyHole toks
  | hw `elem` ["type", "data", "newtype", "class"] = HKType
  | any (\t -> tokKind t == TkOp "::") toks = HKType
  | any (\t -> tokKind t == TkEq) toks = HKExpr
  | otherwise = HKPat
  where hw = headWord toks

-- | Split a declaration at the top-level @=@ into signature and body;
-- the body (and type bodies) use flat infix spines.
mkDecl :: [Tok] -> Green
mkDecl toks
  | hw `elem` ["data", "newtype", "type", "class", "instance"] =
      mkNode GDecl [splitInfix GType toks] hw
  | otherwise = case break (\t -> tokKind t == TkEq) toks of
      (_, []) -> mkNode GDecl [splitInfix GExpr toks] hw
      (lhs, _ : rhs) ->
        mkNode GDecl [mkNode GSig (map mkLeaf lhs) hw, splitInfix GExpr rhs] hw
  where hw = headWord toks

-- | Build an expression\/type\/pattern green node, using a flat
-- 'GInfixChain' spine when top-level operators are present. Operator
-- tokens live on the spine note; operands are the child nodes.
splitInfix :: GKind -> [Tok] -> Green
splitInfix k toks = case splitTop toks (0 :: Int) [] [] [] of
  ([single], []) -> mkNode k (map mkLeaf single) ""
  (operands, ops) ->
    mkNode GInfixChain (map (\o -> mkNode k (map mkLeaf o) "") operands)
      (unwords ops)
  where
    splitTop [] _ cur segs ops = (reverse (reverse cur : segs), reverse ops)
    splitTop (t : ts) depth cur segs ops = case tokKind t of
      TkLParen -> splitTop ts (depth + 1) (t : cur) segs ops
      TkLBracket -> splitTop ts (depth + 1) (t : cur) segs ops
      TkLBrace -> splitTop ts (depth + 1) (t : cur) segs ops
      TkRParen -> splitTop ts (depth - 1) (t : cur) segs ops
      TkRBracket -> splitTop ts (depth - 1) (t : cur) segs ops
      TkRBrace -> splitTop ts (depth - 1) (t : cur) segs ops
      TkOp o
        | depth == 0 -> splitTop ts 0 [] (reverse cur : segs) (o : ops)
      _ -> splitTop ts depth (t : cur) segs ops

greenOfModule :: ModuleDoc -> [Green]
greenOfModule doc =
  [greenOfChunk (docLines doc) c | c <- docChunks doc, not (isDirKey (chunkKey c))]

-- | Operator names carried by flat infix spines anywhere in the tree.
chainOps :: Green -> [String]
chainOps g
  | gKind g == GInfixChain = words (gNote g) ++ concatMap chainOps (gKids g)
  | otherwise = concatMap chainOps (gKids g)

isStub :: Green -> Bool
isStub g = gKind g == GStub

stubError :: Green -> Maybe String
stubError g
  | gKind g == GStub = Just (gNote g)
  | otherwise = Nothing

-- ------------------------------------------------------------ fixity

data Assoc = AssocL | AssocR | AssocN deriving (Eq, Show)

type FixityEnv = Map.Map String (Int, Assoc)

-- | Standard Prelude fixities. 'FixityEnv' is hashed into @H_sig@: a
-- fixity-only edit changes @H_sig@ without touching bodies.
defaultFixity :: FixityEnv
defaultFixity = Map.fromList
  [ (".", (9, AssocR)), ("!!", (9, AssocL))
  , ("^", (8, AssocR)), ("^^", (8, AssocR)), ("**", (8, AssocR))
  , ("*", (7, AssocL)), ("/", (7, AssocL))
  , ("+", (6, AssocL)), ("-", (6, AssocL))
  , (":", (5, AssocR)), ("++", (5, AssocR))
  , ("==", (4, AssocN)), ("/=", (4, AssocN))
  , ("<", (4, AssocN)), ("<=", (4, AssocN))
  , (">", (4, AssocN)), (">=", (4, AssocN)), ("elem", (4, AssocN))
  , ("&&", (3, AssocR)), ("||", (2, AssocR))
  , (">>", (1, AssocL)), (">>=", (1, AssocL))
  , ("$", (0, AssocR)), ("$!", (0, AssocR)), ("seq", (0, AssocR))
  ]

opFix :: FixityEnv -> String -> (Int, Assoc)
opFix fx o = Map.findWithDefault (9, AssocL) o fx

-- | Re-associate flat infix spines using the (imported ∪ local)
-- fixity environment. Runs as a separate pass after rename: changing any
-- fixity re-runs only the affected chain spines.
reassociate :: FixityEnv -> Green -> Green
reassociate fx g
  | gKind g == GInfixChain =
      case (gKids g, words (gNote g)) of
        (e : es, os) | length os == length es ->
          fst (climb fx 0 e (zip os es))
        _ -> g
  | null (gKids g) = g
  | otherwise = mkNode (gKind g) (map (reassociate fx) (gKids g)) (gNote g)

-- | Precedence climb over a flat spine.
climb :: FixityEnv -> Int -> Green -> [(String, Green)] -> (Green, [(String, Green)])
climb _ _ lhs [] = (lhs, [])
climb fx minP lhs ((op, rhs) : rest) =
  let (p, assoc) = opFix fx op
  in if p < minP
     then (lhs, (op, rhs) : rest)
     else
       let nextMin = case assoc of
                       AssocL -> p + 1
                       AssocR -> p
                       AssocN -> p + 1
           (rhs', rest') = climb fx nextMin rhs rest
           node = mkNode GExpr [lhs, mkOpNote op, rhs'] op
       in climb fx minP node rest'

mkOpNote :: String -> Green
mkOpNote op = Green GExpr (length op) (hashStr op) [] op

-- | Count chains mentioning an operator whose fixity differs between the
-- two environments: exactly the spines a fixity edit must respun.
respunCount :: FixityEnv -> FixityEnv -> Green -> Int
respunCount old new g = goChain g
  where
    goChain n
      | gKind n == GInfixChain =
          (if any changed (words (gNote n)) then 1 else 0)
          + sum (map goChain (gKids n))
      | otherwise = sum (map goChain (gKids n))
    changed o = Map.lookup o old /= Map.lookup o new

-- ------------------------------------------------------------ repair

-- | Damage-repair statistics: chunks whose content hash changed
-- (re-lexed, re-parsed, re-shared) out of the module total.
data RepairStats = RepairStats
  { rsTouched :: !Int
  , rsTotal :: !Int
  } deriving (Eq, Show)

-- | Scan a source suffix starting at an absolute line number, in the
-- top-level normal mode. Chunk boundaries only ever occur in normal
-- mode, so suffix re-scans resume exactly where prefix chunks end.
scanToksFrom :: Line -> String -> ([Tok], [(Line, Line)])
scanToksFrom ln src = go (ScanState ln 0 [MNormal] [] []) src

-- | Diff two chunk sequences by @(key, hash)@: the @DeclSCC@ survival
-- signal and the repair-touch count.
diffStats :: ModuleDoc -> ModuleDoc -> RepairStats
diffStats old newDoc =
  let oldMap = Map.fromList [(chunkKey c, chunkHash c) | c <- docChunks old]
      touched = length
        [c | c <- docChunks newDoc
           , Map.lookup (chunkKey c) oldMap /= Just (chunkHash c)]
  in RepairStats touched (length (docChunks newDoc))

-- | Full re-chunk fallback for header damage and degenerate inputs.
fullRechunk :: ModuleDoc -> [String] -> (ModuleDoc, RepairStats)
fullRechunk doc newLines =
  let newDoc = chunkModuleLines (docConfig doc) newLines
  in (newDoc, diffStats doc newDoc)

-- | Apply a line-span edit (@[startLine, endLine)@, 1-based, @endLine@
-- exclusive) with bounded damage repair: prefix chunks before the damage
-- are reused by pointer, only the damaged region is re-lexed, and
-- re-lexing stops at the first chunk whose entry checkpoint is unchanged
-- with identical source tails. Only chunks whose content hash changed
-- count as touched (typically 1 for a single-decl edit).
applyEdit :: ModuleDoc -> Line -> Line -> [String] -> (ModuleDoc, RepairStats)
applyEdit doc sl el newLs =
  let old = docLines doc
      newLines = take (sl - 1) old ++ newLs ++ drop (el - 1) old
  in if null newLines || sl <= docWhereLine doc
     then fullRechunk doc newLines
     else incremental doc sl newLines

-- | Bounded repair given the spliced line vector.
incremental :: ModuleDoc -> Line -> [String] -> (ModuleDoc, RepairStats)
incremental doc sl newLines =
  let old = docLines doc
      cfg = docConfig doc
      wl = docWhereLine doc
      style = docStyle doc
      info = buildLineInfo cfg newLines
      dirAt ns = [mkDirChunk info newLines n l
                 | (n, l) <- zip [ns ..] (drop (ns - 1) newLines)
                 , isDirectiveLine l]
      dirLines = Set.fromList [n | (n, l) <- zip [1 ..] newLines, isDirectiveLine l]
      bodyOk t = case style of
        BodyLayout _ -> tokLine t > wl
        BodyBraces -> case docBraceCol doc of
          Nothing -> tokLine t > wl
          Just bc -> tokLine t > wl
                     || (tokLine t == wl && tokCol t > bc)
      isBodyT t = not (tokLine t `Set.member` dirLines) && bodyOk t
      (keepPrefix, rest) = span (\c -> chunkEndLine c < sl) (docChunks doc)
      prevEnd = case keepPrefix of
        [] -> 0
        _ -> chunkEndLine (snd (ends keepPrefix))
      restartLine = case rest of
        (c : _) -> chunkStartLine c
        [] -> sl
      (suffixToks, suffixDirs) =
        scanToksFrom restartLine (unlines (drop (restartLine - 1) newLines))
      bodyToks = filter isBodyT suffixToks
      newDecl = case style of
        BodyLayout col -> emitLayout info newLines col prevEnd bodyToks
        BodyBraces -> emitBraces info newLines prevEnd bodyToks
      prefixCounts = Map.fromListWith (+)
        [(stripOcc (chunkKey c), 1)
        | c <- keepPrefix, not (isDirKey (chunkKey c))]
      newAssigned = assignKeysFrom prefixCounts (mergeByLine (dirAt restartLine) newDecl)
      delta = length newLines - length old
      newDirs = [(p, v) | (p, v) <- docLineDirs doc, p < restartLine] ++ suffixDirs
      finish chunks =
        let newDoc = ModuleDoc (docName doc) style newLines chunks newDirs cfg
                         (docWhereLine doc) (docBraceCol doc)
        in (newDoc, diffStats doc newDoc)
  in case alignTail newLines old delta newAssigned rest of
       Nothing -> finish (keepPrefix ++ newAssigned)
       Just (k, o) ->
         finish (keepPrefix ++ take k newAssigned ++ dropChunk o rest)
  where
    dropChunk o = dropWhile (\c -> chunkKey c /= chunkKey o
                                   || chunkHash c /= chunkHash o)

-- | Find the first rebuilt chunk whose entry checkpoint matches an old
-- chunk at the shifted line with identical source tails from there on:
-- re-lexing stops here and the old suffix is reused.
alignTail :: [String] -> [String] -> Int -> [Chunk] -> [Chunk]
          -> Maybe (Int, Chunk)
alignTail newLines oldLines delta = goNew 0
  where
    goNew _ [] _ = Nothing
    goNew k (n : ns) olds =
      case [o | o <- olds
              , chunkEntry o == chunkEntry n
              , chunkStartLine o == chunkStartLine n - delta
              , drop (chunkStartLine n - 1) newLines
                == drop (chunkStartLine o - 1) oldLines] of
        (o : _) -> Just (k, o)
        [] -> goNew (k + 1) ns olds

-- | Stable per-chunk digests (@(key, hash)@, directive chunks excluded):
-- the @DeclSCC@ survival signal. A mid-keystroke edit must leave every
-- sibling digest unchanged.
declSccDigests :: ModuleDoc -> [(String, Word64)]
declSccDigests doc =
  [(chunkKey c, chunkHash c) | c <- docChunks doc, not (isDirKey (chunkKey c))]

-- | Chunks whose macro dependency mask intersects the macro: exactly the
-- set a @#define@ edit invalidates, including chunks whose own bytes
-- never changed.
cppAffected :: String -> ModuleDoc -> [String]
cppAffected m doc =
  [chunkKey c | c <- docChunks doc
              , not (isDirKey (chunkKey c))
              , m `elem` chunkMacroDeps c]

-- | Resolve a physical line through @{\-\# LINE \#-\}@ coordinate
-- rewrites recorded by the lexer.
-- | Resolve a physical line through @{\-\# LINE \#-\}@ coordinate
-- rewrites. A @LINE n@ pragma declares the *next* line logical @n@.
logicalLine :: ModuleDoc -> Line -> Line
logicalLine doc l =
  case [(p, v) | (p, v) <- docLineDirs doc, p <= l] of
    [] -> l
    here -> let (p, v) = snd (ends here) in v + (l - p - 1)

-- | Rebuild green nodes with memo sharing keyed by @(chunkHash, key)@:
-- unchanged chunks hit the memo (@O(1)@ clone), so the 99% unchanged
-- file is shared by pointer. Returns the new memo, the greens, and the
-- hit count.
rebuildGreens :: Map.Map (Word64, String) Green -> ModuleDoc
              -> (Map.Map (Word64, String) Green, [Green], Int)
rebuildGreens memo doc = goMemo memo [] 0 (docChunks doc)
  where
    ls = docLines doc
    goMemo m acc hits [] = (m, reverse acc, hits)
    goMemo m acc hits (c : cs)
      | isDirKey (chunkKey c) = goMemo m acc hits cs
      | otherwise =
          let k = (chunkHash c, chunkKey c)
          in case Map.lookup k m of
               Just g -> goMemo m (g : acc) (hits + 1) cs
               Nothing ->
                 let g = greenOfChunk ls c
                 in goMemo (Map.insert k g m) (g : acc) hits cs
