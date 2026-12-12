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
  , BracketIssue (..)
  , bracketIssues
  , bracketMissingClosers
    -- * Chunking
  , chunkModule
  , scanToks
  , applyEdit
  , clampEditSpan
  , splicedLines
  , editCommutes
  , commutationFailures
  , sequentialCommutationFailures
  , verifyEditCommutation
  , commutationProjection
  , applyEditSchedule
  , declSccDigests
  , cppAffected
  , logicalLine
  , rebuildGreens
  , renderGreenCst
  , spanOfTok
  , moduleDiagnostics
  , chunkBinders
  , chunkSignature
  , chunkTokenAt
  , chunkTokenSpanAt
  , isBinderOp
  , qualifiedBase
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
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Bits (xor)
import Data.Char (isAlpha, isAlphaNum, isDigit, isHexDigit, isOctDigit, isSpace, ord)
import Data.List (isInfixOf, isPrefixOf, partition)
import Data.Maybe (fromMaybe)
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

-- ------------------------------------------------------------ design notes
--
-- Note [Lossless trivia]
-- ~~~~~~~~~~~~~~~~~~~~~~
-- Every source character belongs to exactly one token's 'tokText', so
-- @concatMap tokText toks == src@ holds for every 'scanToks' result.
-- Whitespace runs, newlines, line comments and (possibly nested) block
-- comments are emitted as 'TkTrivia' tokens carrying their exact text;
-- strings, character literals, QuasiQuote islands and pragmas likewise
-- carry their exact slice (quotes, escapes, string gaps and closers
-- included). Trivia never participates in layout decisions (see the
-- filtering in 'greenOfChunk' and 'parseToks'), while 'hashToks' covers
-- all tokens so comment-only edits still disturb chunk hashes.
--
-- Note [QuasiQuote disambiguation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @[q|@ opens a QuasiQuote island only when (a) the quoter is a dotted
-- identifier such as @M.qq@, and (b) either a @|]@ closer exists ahead
-- with no @<-@ before it, or no closer exists and no @<-@ appears before
-- the next blank line ('arrowBeforeBlank'); otherwise @[@ lexes as
-- 'TkLBracket' so @[x|x<-xs]@ stays ordinary list-comprehension tokens.
-- Island bytes accumulate in the 'MQQ' frame and are emitted as a single
-- 'TkQQ' token (See Note [Lossless trivia]). A closer-less island
-- is bounded at the next blank line (or EOF) and marked with a @!@
-- suffix.
--
-- Note [CPP expression evaluation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'evalCppExpr' parses @#if@/@#elif@ expressions over 'CppTok' with @!@
-- binding over @&&@ over @||@, plus parentheses, @defined(X)@ and
-- @defined X@, bare macros (an unknown macro evaluates active and is
-- recorded in the dependency mask) and @MIN_VERSION_pkg(a,b,c)@ (config
-- lookup on the @"MIN_VERSION_pkg"@ key, defaulting to active).
-- 'buildLineInfo' threads the defines environment through the module
-- (@#define@ records the bare name as 'True', @#undef@ as 'False', in
-- active branches only); 'stepCpp' keeps its conditional-stack shape and
-- per-line masks come from the enclosing frame dependencies.
--
-- Note [Checkpoint commutation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'scanOut' captures the lexer-mode tag stack at every token and line
-- start in a single pass; 'mkCheckpoint' records those true tags at chunk
-- entry and exit. 'fixupExits' then rewrites every exit to the true
-- post-chunk state (the next chunk's entry, or the final scan modes), so
-- the exit of the last kept chunk is exactly the restart state of the
-- re-scanned suffix. 'scanToksFrom' restarts the scan from an explicit
-- mode stack at an absolute line; 'incremental' re-scans only the suffix
-- from the first damaged chunk with restart @[MNormal]@, and falls back
-- to 'fullRechunk' when the edit is at or above the first body line,
-- when no prefix chunk is kept, or when the restart state is not
-- @["N"]@ (a token spanning the restart line would otherwise be split
-- differently than in a fresh parse). The kept prefix ends at
-- 'chunkMaxLine' (trailing trivia included) and 'splitKeep' additionally
-- re-emits the last kept chunk when the next chunk starts after the edit
-- line, since fresh trailing trivia would otherwise extend into the
-- edited lines. 'splitKeep' pops through trailing directive chunks to
-- the last kept declaration chunk: fresh trivia attribution skips
-- directive lines, so an edit below @#endif@\/@#if@ can still extend the
-- kept declaration's trailing trivia, and an edit can turn the next line
-- into its continuation. 'dropOverlap' skips the kept leading trivia by
-- full-token equality, so the first body token is the boundary token a
-- fresh parse flushes on; 'emitLayout' resumes with the
-- kept emitter state ('prevEnd'\/'prevSig') and occurrence keys stay
-- stable via 'assignKeysFrom'. Hence @applyEdit == chunkModule@ on
-- block-comment open\/close and declaration-column shifts.
--
-- Note [Line indexing]
-- ~~~~~~~~~~~~~~~~~~~~
-- 'chunkModuleLines' and 'incremental' each build a single 'Seq.Seq' line
-- vector and thread it through 'gapLeading' and chunk construction,
-- giving @O(log n)@ line lookup with no per-chunk full-list scans;
-- 'alignTail' compares 'Seq' tails only for checkpoint-matching
-- candidates at zero line delta. 'ordNub' replaces 'nub' with
-- insertion-ordered 'Set'-based deduplication. Every match in this module
-- is total: no 'error', 'head', 'tail', 'fromJust', 'read' or 'foldr1'.

-- ------------------------------------------------------------ tokens

-- | Lexical token kinds. Layout keywords are classified so hole recovery
-- can recognise dangling 'do' blocks and operator sections. 'TkTrivia'
-- carries whitespace, newlines and comments with their exact source text
-- (See Note [Lossless trivia]).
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
  | TkTrivia String
  deriving (Eq, Ord, Show)

data Tok = Tok
  { tokKind :: !TokKind
  , tokLine :: !Line
  , tokCol :: !Col
  , tokText :: !String
  } deriving (Eq, Show)

tokWidth :: Tok -> Int
tokWidth = length . tokText

-- | Trivia tokens never drive layout, parsing or naming decisions.
isTriviaTok :: Tok -> Bool
isTriviaTok t = case tokKind t of
  TkTrivia _u1 -> True
  _u2 -> False

-- ------------------------------------------------------------ lexer modes

-- | Normative lexer mode stack (PRD @3.1): nested block comments count
-- depth so @{\-\# INLINE f \#-\}@ never misparses as a comment open;
-- whole-pragma spans, strings with @\\ ... \\@ gaps, and @[qq|...|]@
-- islands each suspend layout. String, character, comment and island
-- frames carry their start position plus the exact reversed text scanned
-- so far (See Note [Lossless trivia]), while prefix scans still yield
-- truthful restart stacks (See Note [Checkpoint commutation]).
data LexMode
  = MNormal
  | MBlock !Line !Col !String
  | MDString !Line !Col !String
  | MSChar !Line !Col !String
  -- | QuasiQuote island: quoter name, whether the island is bounded
  -- (See Note [QuasiQuote disambiguation]), start position and reversed
  -- island text. An island with no @|]@ closer anywhere ahead is bounded
  -- at the next blank line, so an unclosed @[qq|@ can never swallow
  -- sibling chunks.
  | MQQ String Bool !Line !Col !String
  deriving (Eq, Show)

modeTag :: LexMode -> String
modeTag MNormal = "N"
modeTag (MBlock _ _ _) = "B"
modeTag (MDString _ _ _) = "S"
modeTag (MSChar _ _ _) = "C"
modeTag (MQQ q b _ _ _) = "Q" ++ q ++ if b then "!" else ""

-- ------------------------------------------------------------ checkpoints

-- | Layout checkpoint recorded at every chunk entry: the module-body
-- layout column (or brace-group marker), the lexical mode stack, and the
-- CPP conditional stack. Damage repair stops at the first chunk whose
-- entry checkpoint is unchanged (See Note [Checkpoint commutation]).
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
hashStr s = goHash fnvOffset s
  where
    goHash h [] = h
    goHash h (c : cs) =
      let h' = hashStep h c
      in h' `seq` goHash h' cs

hashCombine :: Word64 -> Word64 -> Word64
hashCombine a b = (a `xor` b) * fnvPrime + 0x9e3779b97f4a7c15

-- | Hash over all chunk tokens, trivia included (see Note [Lossless
-- trivia]): comment-only edits disturb the digest, while leading gap
-- lines stay excluded via 'gapLeading'.
hashToks :: [Tok] -> Word64
hashToks toks = goToks fnvOffset toks
  where
    goToks h [] = h
    goToks h (t : ts) =
      let h' = hashCombine h (hashStr (tokText t))
      in h' `seq` goToks h' ts

-- | Insertion-ordered deduplication backed by a 'Set': @O(n log n)@.
-- See Note [Line indexing].
ordNub :: Ord a => [a] -> [a]
ordNub xs = goOrd Set.empty xs
  where
    goOrd :: Ord a => Set.Set a -> [a] -> [a]
    goOrd _ [] = []
    goOrd s (y : ys)
      | y `Set.member` s = goOrd s ys
      | otherwise = y : goOrd (Set.insert y s) ys

-- | Total last-element projection with a degenerate fallback.
lastLineOf :: Line -> [Line] -> Line
lastLineOf d [] = d
lastLineOf _ [x] = x
lastLineOf d (_ : xs) = lastLineOf d xs

-- | Total last-token projection.
lastTokMaybe :: [Tok] -> Maybe Tok
lastTokMaybe [] = Nothing
lastTokMaybe [t] = Just t
lastTokMaybe (_ : ts) = lastTokMaybe ts

-- ------------------------------------------------------------ scanner

data ScanState = ScanState
  { ssLine :: !Line
  , ssCol :: !Col
  , ssModes :: ![LexMode]
  , ssToks :: ![Tok]
  , ssLineDirs :: ![(Line, Line)]
  -- Mode side channels accumulate as prepended association lists during
  -- the scan (O(1) cons per token/line) and are frozen into 'Map's once
  -- in 'scanOut' via 'Map.fromList' over the chronology-restored list:
  -- identical maps to per-step 'Map.insert' (same key order, same
  -- last-wins resolution) at a fraction of the allocation, since the
  -- scan no longer threads ever-larger map thunks through every
  -- character step. See Note [Checkpoint commutation].
  , ssTokMode :: ![((Line, Col), [String])]
  , ssLineMode :: ![(Line, [String])]
  } deriving (Show)

-- | Full single-pass scan result: the token stream, coordinate rewrites,
-- the per-token mode-tag map and the line-start mode map, plus the final
-- mode stack. See Note [Checkpoint commutation].
data ScanOut = ScanOut
  { soToks :: ![Tok]
  , soDirs :: ![(Line, Line)]
  , soModeAt :: !(Map.Map (Line, Col) [String])
  , soLineMode :: !(Map.Map Line [String])
  , soFinalModes :: ![String]
  } deriving (Show)

-- | Emit a token and record the current mode-tag stack at its position
-- (See Note [Checkpoint commutation]).
pushTok :: TokKind -> Line -> Col -> String -> ScanState -> ScanState
pushTok k l c t st = st
  { ssToks = Tok k l c t : ssToks st
  , ssTokMode = ((l, c), map modeTag (ssModes st)) : ssTokMode st
  }

-- | Advance past a newline already accounted inside a mode accumulator
-- (comment, string gap or island): no trivia is emitted, the line-start
-- mode map is updated. See Note [Lossless trivia].
stepLine :: ScanState -> ScanState
stepLine st = st
  { ssLine = ssLine st + 1
  , ssCol = 0
  , ssLineMode = ((ssLine st + 1), map modeTag (ssModes st)) : ssLineMode st
  }

-- | Emit a newline trivia token and advance. See Note [Lossless trivia].
newlineStep :: ScanState -> ScanState
newlineStep st =
  stepLine (pushTok (TkTrivia "\n") (ssLine st) (ssCol st) "\n" st)

-- | Scan one full source text into tokens, recording @{\-\# LINE \#-\}@
-- coordinate rewrites as a side channel. See Note [Lossless trivia].
scanToks :: String -> ([Tok], [(Line, Line)])
scanToks src = let o = scanOut [MNormal] 1 src in (soToks o, soDirs o)

-- | Scan a (possibly suffix) source text from an explicit restart mode
-- stack and absolute start line in a single pass. See Note [Checkpoint
-- commutation].
scanOut :: [LexMode] -> Line -> String -> ScanOut
scanOut modes ln src =
  let st0 = ScanState ln 0 modes [] [] [] [(ln, map modeTag modes)]
      st1 = go st0 src
  in ScanOut (reverse (ssToks st1)) (ordNub (reverse (ssLineDirs st1)))
       (Map.fromList (reverse (ssTokMode st1)))
       (Map.fromList (reverse (ssLineMode st1)))
       (map modeTag (ssModes st1))

-- | Restartable scan entry: lex a (possibly suffix) source text from the
-- given lexer-mode stack at the given absolute start line. The fresh
-- chunker calls it with @[MNormal]@; incremental repair derives the
-- restart stack by scanning the prefix lines (see Note [Checkpoint
-- commutation]).
scanToksFrom :: [LexMode] -> Line -> String -> ScanOut
scanToksFrom = scanOut

-- | Top-level scan driver shared by every mode handler.
go :: ScanState -> String -> ScanState
go st [] = closeModes st
go st s = case ssModes st of
  (MQQ q b sl sc acc : rest) -> scanQQ st s q b sl sc acc rest
  (MDString sl sc acc : rest) -> scanDString st s sl sc acc rest
  (MSChar sl sc acc : rest) -> scanSChar st s sl sc acc rest
  (MBlock sl sc acc : rest) -> scanBlock st s sl sc acc rest
  (MNormal : _) -> scanNormal st s
  [] -> scanNormal st s

-- | Unwind any open frames at end of input, emitting each as an
-- unterminated (lossless) token. See Note [Lossless trivia].
closeModes :: ScanState -> ScanState
closeModes st = case ssModes st of
  (MQQ q _ sl sc acc : rest) ->
    closeModes (pushTok (TkQQ (q ++ "!")) sl sc ("[" ++ q ++ "|" ++ reverse acc)
      (st { ssModes = rest }))
  (MDString sl sc acc : rest) ->
    let txt = '"' : reverse acc
    in closeModes (pushTok (TkString txt) sl sc txt (st { ssModes = rest }))
  (MSChar sl sc acc : rest) ->
    let txt = '\'' : reverse acc
    in closeModes (pushTok TkCharLit sl sc txt (st { ssModes = rest }))
  (MBlock sl sc acc : rest) ->
    closeComment False st "" sl sc acc rest
  _u3 -> st

-- | Close one block-comment level, merging nested text into the parent
-- frame or emitting a single exact trivia token. See Note [Lossless
-- trivia].
closeComment :: Bool -> ScanState -> String -> Line -> Col -> String -> [LexMode] -> ScanState
closeComment closed st cs sl sc acc rest =
  let inner = "{-" ++ reverse acc ++ (if closed then "-}" else "")
      st1 = st { ssModes = rest
               , ssCol = if closed then ssCol st + 2 else ssCol st
               }
  in case rest of
       (MBlock sl2 sc2 acc2 : rest2) ->
         go (st1 { ssModes = MBlock sl2 sc2 (reverse inner ++ acc2) : rest2 }) cs
       _u4 -> go (pushTok (TkTrivia inner) sl sc inner st1) cs

-- | Scan inside a @[name| ... |]@ island: opaque until the matching @|]@.
-- Island bytes accumulate in the frame so the emitted 'TkQQ' token
-- carries the exact slice (see Notes [Lossless trivia] and [QuasiQuote
-- disambiguation]). A bounded island (no closer anywhere ahead) ends at
-- the next blank line as an unclosed island, releasing sibling chunks
-- below it.
scanQQ :: ScanState -> String -> String -> Bool -> Line -> Col -> String -> [LexMode] -> ScanState
scanQQ st s q bounded sl sc acc rest = case s of
  ('|' : ']' : cs) ->
    let txt = "[" ++ q ++ "|" ++ reverse acc ++ "|]"
        st1 = st { ssModes = rest, ssCol = ssCol st + 2 }
    in go (pushTok (TkQQ q) sl sc txt st1) cs
  ('\n' : cs)
    | bounded && isBlankAhead cs ->
        let txt = "[" ++ q ++ "|" ++ reverse acc
            st1 = pushTok (TkQQ (q ++ "!")) sl sc txt (st { ssModes = rest })
        in go (newlineStep st1) cs
    | otherwise ->
        go (stepLine (st { ssModes = MQQ q bounded sl sc ('\n' : acc) : rest })) cs
  (c : cs) ->
    go (st { ssModes = MQQ q bounded sl sc (c : acc) : rest
           , ssCol = ssCol st + 1 }) cs
  [] -> closeModes st

-- | Is the upcoming text blank to end of line\/input?
isBlankAhead :: String -> Bool
isBlankAhead s = case dropWhile (\c -> c == ' ' || c == '\t') s of
  [] -> True
  ('\n' : _) -> True
  _u5 -> False

-- | Forward search for an island closer, returning the island text
-- before the first @|]@. See Note [QuasiQuote disambiguation].
findCloser :: String -> Maybe String
findCloser s = goFind [] s
  where
    goFind :: String -> String -> Maybe String
    goFind acc rest = case rest of
      [] -> Nothing
      ('|' : ']' : _) -> Just (reverse acc)
      (c : cs) -> goFind (c : acc) cs

-- | Naive forward scan for an island closer. Heuristic recovery only:
-- valid closed islands always carry a real closer.
hasCloser :: String -> Bool
hasCloser s = case findCloser s of
  Just _u6 -> True
  Nothing -> False

-- | Scan inside a double-quoted string, accumulating the exact text
-- including quotes, escapes and gaps. A backslash-newline string gap
-- advances the line (See Note [Lossless trivia]); a bare newline is
-- illegal Haskell, so it terminates the literal as error recovery instead
-- of swallowing sibling chunks. A trailing 'MagicHash' @#@ run is
-- absorbed into the same token.
scanDString :: ScanState -> String -> Line -> Col -> String -> [LexMode] -> ScanState
scanDString st s sl sc acc rest = case s of
  ('\\' : c2 : cs)
    | c2 == '\n' ->
        go (stepLine (st { ssModes = MDString sl sc ('\n' : '\\' : acc) : rest })) cs
    | otherwise ->
        go (st { ssModes = MDString sl sc (c2 : '\\' : acc) : rest
               , ssCol = ssCol st + 2 }) cs
  ('\\' : []) ->
    go (st { ssModes = MDString sl sc ('\\' : acc) : rest
           , ssCol = ssCol st + 1 }) []
  ('"' : cs) ->
    let (hashes, cs') = span (== '#') cs
        txt = '"' : reverse acc ++ "\"" ++ hashes
        st1 = st { ssModes = rest, ssCol = ssCol st + 1 + length hashes }
    in go (pushTok (TkString txt) sl sc txt st1) cs'
  ('\n' : cs) ->
    let txt = '"' : reverse acc
        st1 = pushTok (TkString txt) sl sc txt (st { ssModes = rest })
    in go (newlineStep st1) cs
  (c : cs) ->
    go (st { ssModes = MDString sl sc (c : acc) : rest
           , ssCol = ssCol st + 1 }) cs
  [] -> closeModes st

-- | Scan inside a character literal with the exact slice preserved (no
-- more @"c"@ erasure). Entry is gated by 'validCharBody', so the closer
-- below always exists on the same line; the newline and EOF arms are
-- defensive error recovery. A trailing 'MagicHash' @#@ run is absorbed
-- into the same token.
scanSChar :: ScanState -> String -> Line -> Col -> String -> [LexMode] -> ScanState
scanSChar st s sl sc acc rest = case s of
  ('\\' : c2 : cs)
    | c2 == '\n' ->
        go (stepLine (st { ssModes = MSChar sl sc ('\n' : '\\' : acc) : rest })) cs
    | otherwise ->
        go (st { ssModes = MSChar sl sc (c2 : '\\' : acc) : rest
               , ssCol = ssCol st + 2 }) cs
  ('\\' : []) ->
    go (st { ssModes = MSChar sl sc ('\\' : acc) : rest
           , ssCol = ssCol st + 1 }) []
  ('\'' : cs) ->
    let (hashes, cs') = span (== '#') cs
        txt = '\'' : reverse acc ++ "'" ++ hashes
        st1 = st { ssModes = rest, ssCol = ssCol st + 1 + length hashes }
    in go (pushTok TkCharLit sl sc txt st1) cs'
  ('\n' : cs) ->
    let txt = '\'' : reverse acc
        st1 = pushTok TkCharLit sl sc txt (st { ssModes = rest })
    in go (newlineStep st1) cs
  (c : cs) ->
    go (st { ssModes = MSChar sl sc (c : acc) : rest
           , ssCol = ssCol st + 1 }) cs
  [] -> closeModes st

-- | Nested block comments: depth counted, and @{\-\#@ openers inside a
-- comment are consumed as comment text, so pragmas nested inside
-- comments (or vice versa) never confuse the mode stack. The whole
-- comment is one exact 'TkTrivia' token (See Note [Lossless trivia]).
scanBlock :: ScanState -> String -> Line -> Col -> String -> [LexMode] -> ScanState
scanBlock st s sl sc acc rest = case s of
  ('{' : '-' : cs) ->
    go (st { ssModes = MBlock (ssLine st) (ssCol st) ""
                       : MBlock sl sc ('-' : '{' : acc) : rest
           , ssCol = ssCol st + 2 }) cs
  ('-' : '}' : cs) -> closeComment True st cs sl sc acc rest
  ('\n' : cs) ->
    go (stepLine (st { ssModes = MBlock sl sc ('\n' : acc) : rest })) cs
  (c : cs) ->
    go (st { ssModes = MBlock sl sc (c : acc) : rest
           , ssCol = ssCol st + 1 }) cs
  [] -> closeModes st

-- | Look ahead for a same-line closing quote after an opening apostrophe.
-- Handles the full escape inventory (@\\x41@, @\\NUL@, @\\^C@, octal and
-- decimal escapes, named escapes) and returns the text after the closing
-- quote. A quote followed by another quote is never a character open
-- (preserving @''T@ and @'[a]@ ticks as operators); a lone apostrophe
-- (as in @don't@) is skipped. See Note [Lossless trivia].
validCharBody :: String -> Maybe String
validCharBody s = case s of
  [] -> Nothing
  ('\'' : _) -> Nothing
  ('\\' : cs) -> case escapeRest cs of
    Just rest -> case rest of
      ('\'' : more) -> Just more
      _u7 -> Nothing
    Nothing -> Nothing
  ('\n' : _) -> Nothing
  (_ : cs) -> case cs of
    ('\'' : more) -> Just more
    _u8 -> Nothing

-- | Consume one character-literal escape body, returning the text after
-- the escape.
escapeRest :: String -> Maybe String
escapeRest s = case s of
  [] -> Nothing
  ('^' : c : cs)
    | c >= '@' && c <= '_' -> Just cs
    | otherwise -> Nothing
  ('x' : cs) -> hexRest cs
  ('X' : cs) -> hexRest cs
  ('o' : cs) -> octRest cs
  ('&' : cs) -> Just cs
  (c : cs)
    | c `elem` ("abfnrtv\\\'\"" :: String) -> Just cs
    | c >= '0' && c <= '9' -> Just (dropWhile isDigit (c : cs))
    | isAlpha c -> namedRest (c : cs)
    | otherwise -> Nothing

hexRest :: String -> Maybe String
hexRest s = case span isHexDigit s of
  ([], _) -> Nothing
  (_ : _, r) -> Just r

octRest :: String -> Maybe String
octRest s = case span isOctDigit s of
  ([], _) -> Nothing
  (_ : _, r) -> Just r

namedRest :: String -> Maybe String
namedRest s =
  let (w, r) = span isAlpha s
  in if w `elem` charEscapeNames then Just r else Nothing

-- | Single-word ASCII escape names admitted in character literals.
charEscapeNames :: [String]
charEscapeNames =
  [ "NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL"
  , "BS", "HT", "LF", "VT", "FF", "CR", "SO", "SI"
  , "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB"
  , "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US", "SP", "DEL"
  ]

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\'' || c == '#'

isOpChar :: Char -> Bool
isOpChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

isQuoterChar :: Char -> Bool
isQuoterChar c = isAlphaNum c || c == '_'

-- | Scan a (possibly qualified) identifier: @ident ('.' identStart ...)*@
-- with no spaces is one 'TkIdent' (@Data.List.map@), while a lone @.@
-- or @..@ stays operator tokens.
spanQualified :: String -> (String, String)
spanQualified s =
  let (w0, r0) = span isIdentChar s
  in qualLoop w0 r0
  where
    qualLoop :: String -> String -> (String, String)
    qualLoop acc rest = case rest of
      ('.' : c : cs)
        | isIdentStart c ->
            let (w, r) = span isIdentChar (c : cs)
            in qualLoop (acc ++ "." ++ w) r
      _u9 -> (acc, rest)

isNumChar :: Char -> Bool
isNumChar x = isAlphaNum x || x == '.' || x == '_'

-- | Scan one numeric literal: hex\/binary\/octal cores, float exponents
-- and trailing 'MagicHash' suffixes (@42#@, @1.0#@, @1#@, @2##@) all stay
-- a single token.
scanNumber :: String -> (String, String)
scanNumber s =
  let (core, r1) = span isNumChar s
      (core2, r2) = grabExp core r1
      (hashes, r3) = span (== '#') r2
  in (core2 ++ hashes, r3)

-- | Absorb a trailing @[eEpP][+-]?digits@ exponent run.
grabExp :: String -> String -> (String, String)
grabExp core r1
  | lastIsExp core = case r1 of
      (s : cs)
        | (s == '+' || s == '-') && startsDigit cs ->
            let (ds, r) = span isDigit cs
            in (core ++ [s] ++ ds, r)
      _ | startsDigit r1 ->
              let (ds, r) = span isDigit r1
              in (core ++ ds, r)
        | otherwise -> (core, r1)
  | otherwise = (core, r1)

startsDigit :: String -> Bool
startsDigit (c : _) = isDigit c
startsDigit [] = False

lastIsExp :: String -> Bool
lastIsExp [] = False
lastIsExp [c] = c == 'e' || c == 'E' || c == 'p' || c == 'P'
lastIsExp (_ : cs) = lastIsExp cs

kwKind :: String -> Maybe TokKind
kwKind s = case s of
  "where" -> Just TkKwWhere
  "let" -> Just TkKwLet
  "do" -> Just TkKwDo
  "of" -> Just TkKwOf
  "mdo" -> Just TkKwMdo
  "rec" -> Just TkKwRec
  "case" -> Just TkKwCase
  _u10 -> Nothing

-- | Top-level normal-mode scan. Whole-pragma spans are consumed in one
-- step (first @\#-\}@ closes) so @LINE@ coordinate pragmas are recorded
-- exactly once, at the pragma that carries them. Every character lands
-- in exactly one token (See Note [Lossless trivia]): @--@ always starts
-- a line comment (Haskell Report) but is emitted as trivia, and any
-- otherwise unclassified character becomes single-character trivia
-- rather than being dropped.
scanNormal :: ScanState -> String -> ScanState
scanNormal st s = case s of
  [] -> go st []
  ('\n' : cs) -> go (newlineStep st) cs
  ('\r' : '\n' : cs) ->
    go (stepLine (pushTok (TkTrivia "\r\n") (ssLine st) (ssCol st) "\r\n" st)) cs
  ('\r' : cs) ->
    go (stepLine (pushTok (TkTrivia "\r") (ssLine st) (ssCol st) "\r" st)) cs
  ('-' : '-' : cs) ->
    let (com, rest) = break (== '\n') cs
        txt = '-' : '-' : com
        st1 = st { ssCol = ssCol st + length txt }
    in go (pushTok (TkTrivia txt) (ssLine st) (ssCol st) txt st1) rest
  ('{' : '-' : '#' : _) -> scanPragmaWhole st s
  ('{' : '-' : cs) ->
    go (st { ssModes = MBlock (ssLine st) (ssCol st) "" : ssModes st
           , ssCol = ssCol st + 2 }) cs
  ('\\' : c2 : cs)
    | isSpace c2 -> emit TkLambda "\\" (c2 : cs)
  ('\\' : []) -> emit TkLambda "\\" []
  ('_' : []) -> emit TkHoleTok "_" []
  ('_' : c2 : cs)
    | not (isIdentChar c2) -> emit TkHoleTok "_" (c2 : cs)
  (c : cs)
    | c == ' ' || c == '\t' || c == '\v' || c == '\f' ->
        let (ws, rest) = span (\x -> x == ' ' || x == '\t' || x == '\v' || x == '\f') s
        in emit (TkTrivia ws) ws rest
    | c == '"' ->
        go (st { ssModes = MDString (ssLine st) (ssCol st) "" : ssModes st
               , ssCol = ssCol st + 1 }) cs
    | c == '\'' -> case cs of
        ('\'' : _) -> emit (TkOp "'") "'" cs
        _u11 -> case validCharBody cs of
          Just _u12 ->
            go (st { ssModes = MSChar (ssLine st) (ssCol st) "" : ssModes st
                   , ssCol = ssCol st + 1 }) cs
          Nothing -> emit (TkOp "'") "'" cs
    | c == '[' -> case qqOpenAt cs of
        Just (q, more) ->
          let bounded = not (hasCloser more)
          in go (st { ssModes = MQQ q bounded (ssLine st) (ssCol st) "" : ssModes st
                    , ssCol = ssCol st + 1 + length q + 1 }) more
        Nothing -> emit TkLBracket "[" cs
    | isIdentStart c ->
        let (w, rest) = spanQualified s
            k = if '.' `elem` w then TkIdent w else fromMaybe (TkIdent w) (kwKind w)
        in emit k w rest
    | isDigit c ->
        let (w, rest) = scanNumber s
        in emit (TkIdent w) w rest
    | isOpChar c ->
        let (w, rest) = span isOpChar s
        in emit (classifyOp w) w rest
    | c == '(' -> emit TkLParen "(" cs
    | c == ')' -> emit TkRParen ")" cs
    | c == ']' -> emit TkRBracket "]" cs
    | c == '{' -> emit TkLBrace "{" cs
    | c == '}' -> emit TkRBrace "}" cs
    | c == ';' -> emit TkSemi ";" cs
    | c == ',' -> emit TkComma "," cs
    | c == '`' -> emit (TkOp "`") "`" cs
    | otherwise -> emit (TkTrivia [c]) [c] cs
  where
    emit :: TokKind -> String -> String -> ScanState
    emit k w rest =
      go (pushTok k (ssLine st) (ssCol st) w (st { ssCol = ssCol st + length w })) rest

-- | Classify an operator-text run: arrows, equals and pipes first, so a
-- fixity edit only ever touches 'TkOp' spines.
classifyOp :: String -> TokKind
classifyOp s = case s of
  "->" -> TkArrow
  "<-" -> TkLArrow
  "=" -> TkEq
  "|" -> TkPipe
  _u13 -> TkOp s

-- | Recognise a @[quoter|@ QuasiQuote open with a (possibly dotted)
-- quoter name. ASCII pipes only: unicode brackets are never QQ
-- delimiters (lexer, never byte scan). @[|@ (unboxed sums) is not a QQ
-- open. See Note [QuasiQuote disambiguation].
qqQuoter :: String -> Maybe (String, String)
qqQuoter s =
  let (w, r) = span isQuoterChar s
  in case w of
       (c : _) | isIdentStart c -> loopQuoter w r
       _u14 -> Nothing

loopQuoter :: String -> String -> Maybe (String, String)
loopQuoter acc s = case s of
  ('.' : cs) ->
    let (w2, r2) = span isQuoterChar cs
    in case w2 of
         (c : _) | isIdentStart c -> loopQuoter (acc ++ "." ++ w2) r2
         _u15 -> doneQuoter acc s
  _u16 -> doneQuoter acc s

doneQuoter :: String -> String -> Maybe (String, String)
doneQuoter acc s = case s of
  ('|' : more) -> Just (acc, more)
  _u17 -> Nothing

-- | Treat @[q|@ as a QuasiQuote open when a @|]@ closer exists ahead
-- with no @<-@ before it (so @[x|x<-xs]@ lexes as list-comprehension
-- tokens), or when no closer exists but no @<-@ appears before the next
-- blank line (an unclosed island, bounded at that blank line, so
-- @tmpl = [qq|hello@ stays an opaque island). See Note [QuasiQuote
-- disambiguation].
qqOpenAt :: String -> Maybe (String, String)
qqOpenAt s = case qqQuoter s of
  Nothing -> Nothing
  Just (q, afterPipe) -> case findCloser afterPipe of
    Just mid
      | ("<-" `isInfixOf` mid) -> Nothing
      | otherwise -> Just (q, afterPipe)
    Nothing
      | arrowBeforeBlank afterPipe -> Nothing
      | otherwise -> Just (q, afterPipe)

-- | Does @<-@ occur before the next blank line? A list comprehension
-- names its generator on the opening lines, so an arrow there rules out
-- a QuasiQuote island; a closer-less island without one is kept opaque.
-- See Note [QuasiQuote disambiguation].
arrowBeforeBlank :: String -> Bool
arrowBeforeBlank =
  any ("<-" `isInfixOf`) . takeWhile (not . blankLn) . lines
  where
    blankLn l = all (\c -> c == ' ' || c == '\t' || c == '\r') l

-- | Consume a whole @{\-\# ... \#-\}@ span at once; the first @\#-\}@
-- closes. A @LINE n@ head is recorded as a coordinate rewrite. An
-- unterminated pragma (no closer anywhere ahead) is bounded at end of
-- line with its newline preserved as trivia, so it cannot swallow
-- sibling chunks. The token carries the exact slice (see Note [Lossless
-- trivia]).
scanPragmaWhole :: ScanState -> String -> ScanState
scanPragmaWhole st s =
  let after = drop 3 s
  in if hasPragmaCloser after
     then wholeSpan st s after
     else endOfLineSpan st s after

hasPragmaCloser :: String -> Bool
hasPragmaCloser [] = False
hasPragmaCloser ('#' : '-' : '}' : _) = True
hasPragmaCloser (_ : cs) = hasPragmaCloser cs

wholeSpan :: ScanState -> String -> String -> ScanState
wholeSpan st _s after =
  let (body, rest, dLines, dCols) = takePragma after (ssLine st) (ssCol st + 3) []
      txt = "{-#" ++ body ++ "#-}"
      st1 = st { ssLine = dLines, ssCol = dCols }
      st2 = recordLine st st1 body
      st3 = pushTok (TkPragma body) (ssLine st) (ssCol st) txt st2
  in go st3 rest

endOfLineSpan :: ScanState -> String -> String -> ScanState
endOfLineSpan st _s after =
  let (body, rest) = break (== '\n') after
      txt = "{-#" ++ body
      st1 = recordLine st (st { ssCol = ssCol st + 3 + length body }) body
      st2 = pushTok (TkPragma (body ++ "!")) (ssLine st) (ssCol st) txt st1
  in case rest of
       [] -> go st2 []
       (_ : more) -> go (newlineStep st2) more

recordLine :: ScanState -> ScanState -> String -> ScanState
recordLine st0 st1 body = case words body of
  ("LINE" : n : _) ->
    case reads n :: [(Int, String)] of
      [(v, _)] -> st1 { ssLineDirs = (ssLine st0, v) : ssLineDirs st1 }
      _u18 -> st1
  _u19 -> st1

-- | Take pragma body up to the first @\#-\}@, tracking position.
takePragma :: String -> Line -> Col -> String -> (String, String, Line, Col)
takePragma s l c acc = case s of
  [] -> (reverse acc, [], l, c)
  ('#' : '-' : '}' : rest) -> (reverse acc, rest, l, c + 3)
  ('\n' : rest) -> takePragma rest (l + 1) 0 ('\n' : acc)
  (ch : rest) -> takePragma rest l (c + 1) (ch : acc)

-- ------------------------------------------------------------ CPP

-- | Preprocessing directives that affect chunk visibility and macro
-- dependency masks. @#if@\/@#elif@ carry the raw expression text;
-- 'evalCppExpr' parses it (See Note [CPP expression evaluation]).
-- @NativeHsCpp@ runs as a real stage: inactive @#if@ branches are
-- retained as dimmed nodes, and a @#define@ edit invalidates exactly the
-- chunks whose mask intersects the macro.
data CppDir
  = DirIf String | DirIfdef String | DirIfndef String
  | DirElif String | DirElse | DirEndif | DirDefine String | DirUndef String | DirIgnore
  deriving (Eq, Show)

-- | One conditional frame: the head macro, the full dependency list of
-- the controlling expression, whether any branch has been taken yet, and
-- whether this branch is effectively active.
data Frame = Frame
  { frMacro :: !String
  , frDeps :: ![String]
  , frTaken :: !Bool
  , frActive :: !Bool
  } deriving (Eq, Show)

type CppStack = [Frame]

-- | All macros a frame depends on: the head macro plus the controlling
-- expression dependencies, deduplicated in order.
frameDeps :: Frame -> [String]
frameDeps f = ordNub (filter (not . null) (frMacro f : frDeps f))

isDirectiveLine :: String -> Bool
isDirectiveLine l = case dropWhile (\c -> c == ' ' || c == '\t') l of
  ('#' : _) -> True
  _u20 -> False

parseDirective :: String -> CppDir
parseDirective l =
  let stripped = dropWhile (\c -> c == ' ' || c == '\t') l
      afterHash = case dropWhile (/= '#') stripped of
                    [] -> ""
                    (_ : rest) -> rest
  in case words afterHash of
       ("if" : m : ms) -> DirIf (unwords (m : ms))
       ("ifdef" : m : _) -> DirIfdef (macroHead m)
       ("ifndef" : m : _) -> DirIfndef (macroHead m)
       ("elif" : m : ms) -> DirElif (unwords (m : ms))
       ("else" : _) -> DirElse
       ("endif" : _) -> DirEndif
       ("define" : m : _) -> DirDefine (macroHead m)
       ("undef" : m : _) -> DirUndef (macroHead m)
       _u21 -> DirIgnore

macroHead :: String -> String
macroHead = takeWhile (\c -> isAlphaNum c || c == '_')

-- | First identifier of an expression, used as the frame head macro.
exprHead :: String -> String
exprHead e = case words e of
  (w : _) -> macroHead w
  [] -> ""

parentsActive :: CppStack -> Bool
parentsActive = all frActive

-- | Step the conditional stack over one directive. @#define@ and
-- @#undef@ leave the stack alone here; 'applyDir' updates the defines
-- environment. See Note [CPP expression evaluation].
stepCpp :: Map.Map String Bool -> CppDir -> CppStack -> CppStack
stepCpp defs d st = case d of
  DirIf e ->
    let (v, deps) = evalCppExpr defs e
        act = v && parentsActive st
    in Frame (exprHead e) deps act act : st
  DirIfdef m ->
    let v = Map.findWithDefault False m defs && parentsActive st
    in Frame m [m] v v : st
  DirIfndef m ->
    let v = not (Map.findWithDefault False m defs) && parentsActive st
    in Frame m [m] v v : st
  DirElif e -> case st of
    (f : fs) ->
      let (v0, deps) = evalCppExpr defs e
          v = v0 && parentsActive fs && not (frTaken f)
      in Frame (frMacro f) deps (frTaken f || v) v : fs
    [] -> st
  DirElse -> case st of
    (f : fs) ->
      let v = parentsActive fs && not (frTaken f)
      in f { frTaken = True, frActive = v } : fs
    [] -> st
  DirEndif -> case st of
    (_ : fs) -> fs
    [] -> []
  DirDefine _u22 -> st
  DirUndef _u23 -> st
  DirIgnore -> st

-- | Apply one directive to the defines environment and conditional
-- stack. Defines update only in active branches (matching @cpphs@
-- skipped-group behaviour). See Note [CPP expression evaluation].
applyDir :: Map.Map String Bool -> CppDir -> CppStack
         -> (CppStack, Map.Map String Bool)
applyDir defs d st = case d of
  DirDefine m
    | null m -> (st, defs)
    | otherwise ->
        (st, if parentsActive st then Map.insert m True defs else defs)
  DirUndef m
    | null m -> (st, defs)
    | otherwise ->
        (st, if parentsActive st then Map.insert m False defs else defs)
  _u24 -> (stepCpp defs d st, defs)

-- | Per-line CPP view: enclosing stack, macro dependency mask, effective
-- visibility, and the directive (if any) carried by the line.
data CppInfo = CppInfo
  { ciStack :: !CppStack
  , ciDeps :: ![String]
  , ciActive :: !Bool
  , ciDir :: !(Maybe CppDir)
  } deriving (Show)

buildLineInfo :: [(String, Bool)] -> [String] -> Map.Map Line CppInfo
buildLineInfo cfg ls
  -- Fast path: with no configured macros and no directive lines, every
  -- line carries the identical default 'CppInfo' (empty stack, no deps,
  -- active, no directive), so the map is empty and 'infoAt' answers the
  -- default for every line. Bit-for-bit identical to the full build,
  -- skipping an O(N) map construction on the overwhelmingly common
  -- directive-free file. See Note [Checkpoint commutation].
  | null cfg && not (any isDirectiveLine ls) = Map.empty
  | otherwise = Map.fromList (goLines ls [] (Map.fromList cfg) 1)
  where
    goLines :: [String] -> CppStack -> Map.Map String Bool -> Line -> [(Line, CppInfo)]
    goLines [] _ _ _ = []
    goLines (l : rest) st defs n
      | isDirectiveLine l =
          let d = parseDirective l
              deps = ordNub (concatMap frameDeps st)
              info = CppInfo st deps (parentsActive st) (Just d)
              (st2, defs2) = applyDir defs d st
          in (n, info) : goLines rest st2 defs2 (n + 1)
      | otherwise =
          let deps = ordNub (concatMap frameDeps st)
              info = CppInfo st deps (parentsActive st) Nothing
          in (n, info) : goLines rest st defs (n + 1)

infoAt :: Map.Map Line CppInfo -> Line -> CppInfo
infoAt m n = Map.findWithDefault (CppInfo [] [] True Nothing) n m

-- ------------------------------------------------------------ CPP expressions

-- | Tokens of a @#if@\/@#elif@ expression. See Note [CPP expression
-- evaluation].
data CppTok
  = CTNot | CTAnd | CTOr | CTLParen | CTRParen | CTComma | CTDefined
  | CTIdent String
  | CTNum
  deriving (Eq, Show)

tokCpp :: String -> [CppTok]
tokCpp s = case s of
  [] -> []
  ('!' : cs) -> CTNot : tokCpp cs
  ('&' : '&' : cs) -> CTAnd : tokCpp cs
  ('|' : '|' : cs) -> CTOr : tokCpp cs
  ('(' : cs) -> CTLParen : tokCpp cs
  (')' : cs) -> CTRParen : tokCpp cs
  (',' : cs) -> CTComma : tokCpp cs
  (c : cs)
    | isSpace c -> tokCpp cs
    | isAlpha c || c == '_' ->
        let (w, r) = span (\x -> isAlphaNum x || x == '_') s
        in (if w == "defined" then CTDefined else CTIdent w) : tokCpp r
    | isDigit c -> CTNum : tokCpp (dropWhile (\x -> isAlphaNum x || x == '_') cs)
    | otherwise -> tokCpp cs

collectCppIdents :: [CppTok] -> [String]
collectCppIdents [] = []
collectCppIdents (CTIdent m : ts) = m : collectCppIdents ts
collectCppIdents (_ : ts) = collectCppIdents ts

isMinVerHead :: String -> Bool
isMinVerHead m = "MIN_VERSION_" `isPrefixOf` m

afterParen :: [CppTok] -> [CppTok]
afterParen [] = []
afterParen (CTRParen : r) = r
afterParen (_ : ts) = afterParen ts

-- | Evaluate a @#if@\/@#elif@ expression against the defines
-- environment, returning the effective value and every macro referenced
-- (See Note [CPP expression evaluation]). Malformed input evaluates
-- active with the referenced macros recorded; evaluation is total.
evalCppExpr :: Map.Map String Bool -> String -> (Bool, [String])
evalCppExpr defs s =
  let (v, d, r) = parseCppOr defs (tokCpp s)
  in (v, ordNub (d ++ collectCppIdents r))

parseCppOr :: Map.Map String Bool -> [CppTok] -> (Bool, [String], [CppTok])
parseCppOr defs ts =
  let (v, d, r) = parseCppAnd defs ts
  in orLoop v d r
  where
    orLoop :: Bool -> [String] -> [CppTok] -> (Bool, [String], [CppTok])
    orLoop v d r = case r of
      (CTOr : ts2) ->
        let (v2, d2, r2) = parseCppAnd defs ts2
        in orLoop (v || v2) (d ++ d2) r2
      _u25 -> (v, d, r)

parseCppAnd :: Map.Map String Bool -> [CppTok] -> (Bool, [String], [CppTok])
parseCppAnd defs ts =
  let (v, d, r) = parseCppNot defs ts
  in andLoop v d r
  where
    andLoop :: Bool -> [String] -> [CppTok] -> (Bool, [String], [CppTok])
    andLoop v d r = case r of
      (CTAnd : ts2) ->
        let (v2, d2, r2) = parseCppNot defs ts2
        in andLoop (v && v2) (d ++ d2) r2
      _u26 -> (v, d, r)

parseCppNot :: Map.Map String Bool -> [CppTok] -> (Bool, [String], [CppTok])
parseCppNot defs ts = case ts of
  (CTNot : rest) ->
    let (v, d, r) = parseCppNot defs rest
    in (not v, d, r)
  _u27 -> parseCppPrim defs ts

parseCppPrim :: Map.Map String Bool -> [CppTok] -> (Bool, [String], [CppTok])
parseCppPrim defs ts = case ts of
  (CTDefined : CTLParen : CTIdent m : CTRParen : r) -> (Map.member m defs, [m], r)
  (CTDefined : CTIdent m : r) -> (Map.member m defs, [m], r)
  (CTIdent m : r)
    | isMinVerHead m -> (Map.findWithDefault True m defs, [m], afterParen r)
    | otherwise -> (Map.findWithDefault True m defs, [m], r)
  (CTLParen : r) ->
    let (v, d, r2) = parseCppOr defs r
    in case r2 of
         (CTRParen : r3) -> (v, d, r3)
         _u28 -> (v, d, r2)
  _u29 -> (True, collectCppIdents ts, [])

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
    isNameTok :: TokKind -> Bool
    isNameTok (TkIdent _) = True
    isNameTok _ = False
    braceOn :: Line -> [Tok] -> Maybe Col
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
isDirKey k = case k of
  ('#' : _) -> True
  _u30 -> False

-- | Directive-chunk keys only (@#L<n>@, minted by 'mkDirChunk'): a
-- strict subset of 'isDirKey', which also covers anonymous pragma
-- chunks (@#anon<n>@) that /do/ participate in the fresh emitter's
-- declaration chain. See Note [Directive-aware leading-gap restart].
isDirChunkKey :: String -> Bool
isDirChunkKey k = case k of
  ('#' : 'L' : _) -> True
  _uDirKey -> False

-- | Chunk a module under the given CPP configuration.
chunkModule :: [(String, Bool)] -> String -> ModuleDoc
chunkModule cfg src = chunkModuleLines cfg (lines src)

chunkModuleLines :: [(String, Bool)] -> [String] -> ModuleDoc
chunkModuleLines cfg ls =
  let lseq = Seq.fromList ls
      src = unlines ls
      -- A single scan supplies everything: 'scanOut' captures the tokens,
      -- coordinate rewrites, per-token and line-start mode maps in one
      -- pass (see Notes [Lossless trivia] and [Checkpoint commutation]).
      -- ('scanToks' is the preserved two-projection lossless-lexer entry.)
      mout = scanToksFrom [MNormal] 1 src
      toks = soToks mout
      lineDirs = soDirs mout
      sig = [t | t <- toks, not (isTriviaTok t)]
      (name, whereLine, mBrace) = findHeader sig
      style = case mBrace of
                Just _u31 -> BodyBraces
                Nothing -> BodyLayout (findBodyCol sig whereLine)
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
      dirChunks = [mkDirChunk info (soLineMode mout) n l
                  | (n, l) <- zip [1 ..] ls, isDirectiveLine l]
      declChunks = case style of
                     BodyLayout col -> emitLayout info lseq (soModeAt mout) col 0 (-1) bodyToks
                     BodyBraces -> emitBraces info lseq (soModeAt mout) 0 bodyToks
      chunks = fixupExits (soFinalModes mout)
                 (assignKeys (mergeByLine dirChunks declChunks))
  in ModuleDoc name style ls chunks lineDirs cfg whereLine mBrace

-- | Rewrite every chunk exit to the true post-chunk lexer state: the
-- entry modes of the following chunk, or the final scan modes for the
-- last chunk. A chunk's own exit previously recorded the modes at its
-- last significant token, which misses state changes in trailing trivia
-- (a block comment opened after the last token). The fixed-up exits are
-- what make suffix-only repair sound: the exit of the last kept chunk
-- is exactly the restart state of the re-lexed suffix, so 'applyEdit'
-- needs no prefix scan (See Note [Checkpoint commutation]).
fixupExits :: [String] -> [Chunk] -> [Chunk]
fixupExits finals = goFix
  where
    goFix :: [Chunk] -> [Chunk]
    goFix [] = []
    goFix [c] = [c { chunkExit = (chunkExit c) { cpModes = finals } }]
    goFix (c : d : cs) =
      (c { chunkExit = (chunkExit c) { cpModes = cpModes (chunkEntry d) } })
      : goFix (d : cs)

mergeByLine :: [Chunk] -> [Chunk] -> [Chunk]
mergeByLine ds bs = goMerge ds bs
  where
    goMerge :: [Chunk] -> [Chunk] -> [Chunk]
    goMerge [] ys = ys
    goMerge xs [] = xs
    goMerge (x : xs) (y : ys)
      | chunkStartLine x <= chunkStartLine y = x : goMerge xs (y : ys)
      | otherwise = y : goMerge (x : xs) ys

-- | Disambiguate duplicate binder keys with a stable occurrence suffix.
assignKeys :: [Chunk] -> [Chunk]
assignKeys = assignKeysFrom Map.empty

-- | Occurrence-suffixed assignment resuming from prefix counts, so
-- incremental repair keeps sibling keys stable (see Note [Checkpoint
-- commutation]).
assignKeysFrom :: Map.Map String Int -> [Chunk] -> [Chunk]
assignKeysFrom seen0 = goAssign seen0
  where
    goAssign :: Map.Map String Int -> [Chunk] -> [Chunk]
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
  _u32 -> s

-- | Leading gap lines (comments\/blanks) between the previous chunk end
-- and this chunk start are retained for hover, but excluded from the
-- content hash so comment-only edits above keep the chunk hash stable.
-- Lookup is @O(log n)@ over the shared line vector (see Note [Line
-- indexing]).
gapLeading :: Seq.Seq String -> Line -> Line -> [String]
gapLeading lseq prevEnd start =
  [s | i <- [prevEnd + 1 .. start - 1], Just s <- [Seq.lookup (i - 1) lseq]]

mkCheckpoint :: BodyStyle -> CppInfo -> [String] -> Checkpoint
mkCheckpoint style ci modes = Checkpoint
  { cpLayout = case style of
                 BodyLayout col -> "L" ++ show col
                 BodyBraces -> "B"
  , cpModes = modes
  , cpCpp = map (\f -> (if frActive f then "+" else "-") ++ frMacro f) (ciStack ci)
  }

lookupModes :: Map.Map (Line, Col) [String] -> Tok -> [String]
lookupModes m t = Map.findWithDefault ["N"] (tokLine t, tokCol t) m

mkChunk :: BodyStyle -> Map.Map Line CppInfo -> Seq.Seq String
        -> Map.Map (Line, Col) [String] -> Line -> [Tok] -> Chunk
mkChunk style info lseq mmodes prevEnd toks =
  let sig = [t | t <- toks, not (isTriviaTok t)]
      s = case sig of
            [] -> prevEnd + 1
            (t : _) -> tokLine t
      e = case sig of
            [] -> prevEnd
            _u33 -> lastLineOf prevEnd [tokLine t | t <- sig]
      ciS = infoAt info s
      ciE = infoAt info e
      base = case [tokText t | t <- sig, isNameish (tokKind t)] of
               (w : _) -> w
               [] -> "#anon" ++ show s
      h = hashCombine (hashToks toks)
            (hashStr (show (ciActive ciS) ++ unwords (ciDeps ciS)))
      entryM = case sig of
                 (t : _) -> lookupModes mmodes t
                 [] -> ["N"]
      exitM = case lastTokMaybe sig of
                Just t -> lookupModes mmodes t
                Nothing -> ["N"]
  in Chunk base s e (mkCheckpoint style ciS entryM) (mkCheckpoint style ciE exitM)
       toks (ciDeps ciS) (not (ciActive ciS))
       (gapLeading lseq prevEnd s) h
  where
    isNameish :: TokKind -> Bool
    isNameish (TkIdent _) = True
    isNameish (TkOp _) = True
    isNameish TkKwWhere = True
    isNameish TkKwLet = True
    isNameish TkKwDo = True
    isNameish TkKwCase = True
    isNameish TkKwMdo = True
    isNameish TkKwRec = True
    isNameish _ = False

mkDirChunk :: Map.Map Line CppInfo -> Map.Map Line [String] -> Line -> String -> Chunk
mkDirChunk info lmodes n l =
  let ci = infoAt info n
      modes = Map.findWithDefault ["N"] n lmodes
      h = hashCombine (hashStr l) (hashStr (show (ciActive ci) ++ unwords (ciDeps ci)))
  in Chunk ("#L" ++ show n) n n (mkCheckpoint (BodyLayout 0) ci modes)
       (mkCheckpoint (BodyLayout 0) ci modes) [] (ciDeps ci)
       (not (ciActive ci)) [] h

-- | Layout emission: a new chunk starts at a significant (non-trivia)
-- token on the module-body layout column that is the first significant
-- token of its line. Pragma tokens never start chunks. Trivia rides
-- along inside the current chunk (See Note [Lossless trivia]).
emitLayout :: Map.Map Line CppInfo -> Seq.Seq String -> Map.Map (Line, Col) [String]
           -> Col -> Line -> Line -> [Tok] -> [Chunk]
emitLayout info lseq mmodes col prevEnd0 prevSig0 toks =
  goEmit toks [] False prevSig0 prevEnd0 []
  where
    style :: BodyStyle
    style = BodyLayout col
    goEmit :: [Tok] -> [Tok] -> Bool -> Line -> Line -> [Chunk] -> [Chunk]
    goEmit [] cur _ _ prevEnd acc = reverse (flush cur prevEnd acc)
    goEmit (t : rest) cur hasSig prevSig prevEnd acc
      | isTriviaTok t = goEmit rest (t : cur) hasSig prevSig prevEnd acc
      | hasSig && tokCol t == col && tokLine t /= prevSig
        && not (isPragmaTok t) =
          let ch = mkChunk style info lseq mmodes prevEnd (reverse cur)
          in goEmit (t : rest) [] False (tokLine t) (chunkEndLine ch) (ch : acc)
      | otherwise = goEmit rest (t : cur) True (tokLine t) prevEnd acc
    flush :: [Tok] -> Line -> [Chunk] -> [Chunk]
    flush [] _ acc = acc
    flush cur prevEnd acc = mkChunk style info lseq mmodes prevEnd (reverse cur) : acc
    isPragmaTok :: Tok -> Bool
    isPragmaTok t = case tokKind t of
      TkPragma _u34 -> True
      _u35 -> False

-- | Brace emission: chunk boundaries are @;@ separators at brace depth 0
-- of the module group; nested groups never split. Trivia rides along
-- (See Note [Lossless trivia]).
emitBraces :: Map.Map Line CppInfo -> Seq.Seq String -> Map.Map (Line, Col) [String]
           -> Line -> [Tok] -> [Chunk]
emitBraces info lseq mmodes prevEnd0 toks = goBrace toks (0 :: Int) [] prevEnd0 []
  where
    style :: BodyStyle
    style = BodyBraces
    goBrace :: [Tok] -> Int -> [Tok] -> Line -> [Chunk] -> [Chunk]
    goBrace [] _ cur prevEnd acc = reverse (flush cur prevEnd acc)
    goBrace (t : rest) depth cur prevEnd acc = case tokKind t of
      TkLBrace -> goBrace rest (depth + 1) (t : cur) prevEnd acc
      TkRBrace
        | depth == 0 ->
            let chs = flush (t : cur) prevEnd acc
            in case chs of
                 (ch : _) -> goBrace rest depth [] (chunkEndLine ch) chs
                 [] -> goBrace rest depth [] prevEnd chs
        | otherwise -> goBrace rest (depth - 1) (t : cur) prevEnd acc
      TkSemi
        | depth == 0 ->
            let chs = flush cur prevEnd acc
            in case chs of
                 (ch : _) -> goBrace rest depth [] (chunkEndLine ch) chs
                 [] -> goBrace rest depth [] prevEnd chs
        | otherwise -> goBrace rest depth (t : cur) prevEnd acc
      _u36 -> goBrace rest depth (t : cur) prevEnd acc
    flush :: [Tok] -> Line -> [Chunk] -> [Chunk]
    flush [] _ acc = acc
    flush cur prevEnd acc =
      let ts = reverse cur
      in mkChunk style info lseq mmodes prevEnd ts : acc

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
    h = combineAll (hashStr (show k ++ "\0" ++ note)) (map gHash kids)
    combineAll acc [] = acc
    combineAll acc (x : xs) =
      let acc' = hashCombine acc x
      in acc' `seq` combineAll acc' xs

qqIsland :: String -> Bool -> Green
qqIsland q unclosed = Green GQQIsland (length q + 3)
  (hashStr ("QQ" ++ q ++ show unclosed)) [] (q ++ if unclosed then "!" else "")

isQQUnclosed :: Tok -> Bool
isQQUnclosed t = case tokKind t of
  TkQQ q -> case reverse q of
    ('!' : _) -> True
    _u37 -> False
  _u38 -> False

isQQ :: Tok -> Bool
isQQ t = case tokKind t of
  TkQQ _u39 -> True
  _u40 -> False

-- | Parse one chunk into a green node. Inactive @#if@ branches become
-- dimmed nodes (navigable, never checked); broken chunks become
-- @DeclErrorStub@s preserving span, prefix and the first error. Trivia
-- is filtered before parsing (See Note [Lossless trivia]).
greenOfChunk :: [String] -> Chunk -> Green
greenOfChunk _ls c
  | isDirKey (chunkKey c) = mkNode GDecl [] ("cpp:" ++ chunkKey c)
  | chunkDimmed c = mkNode GDimmed (map mkLeaf (chunkToks c)) "inactive-cpp"
  | otherwise =
      let sig = [t | t <- chunkToks c, not (isTriviaTok t)]
          (qqs, rest) = partition isQQ sig
          unclosed = any isQQUnclosed qqs
          base = parseToks _ls c rest
          withQQ g = case qqs of
                       [] -> g
                       _u41 -> mkNode (gKind g) (gKids g ++ map qqLeaf qqs) (gNote g)
          qqLeaf t = case tokKind t of
                       TkQQ q -> qqIsland (takeWhile (/= '!') q) (isQQUnclosed t)
                       _u42 -> mkLeaf t
      in if null rest && not (null qqs) && not unclosed
         then mkNode GDecl (map qqLeaf qqs) "qq-decl"
         else withQQ base

-- | Parse (trivia-free) tokens of a chunk.
parseToks :: [String] -> Chunk -> [Tok] -> Green
parseToks _ls c toks
  | null sig = mkNode GStub [] ("empty chunk @" ++ show (chunkStartLine c))
  | not (null issues) = mkNode GStub (map mkLeaf sig)
      ("unbalanced bracket @" ++ show (chunkStartLine c) ++ ": "
       ++ firstIssue ++ ": " ++ take 80 (unwords (map tokText sig)))
  | dangling || hasHole =
      mkNode (GHole (classifyHole sig)) (map mkLeaf sig)
        ("hole @" ++ show (chunkStartLine c))
  | otherwise = mkDecl sig
  where
    sig = [t | t <- toks, not (isTriviaTok t)]
    issues = bracketIssues sig
    firstIssue = case issues of
      (i : _rest) -> describeBracketIssue i
      [] -> "none"
    dangling = case reverse sig of
                 (t : _) -> isDangling (tokKind t)
                 [] -> False
    hasHole = any (\t -> tokKind t == TkHoleTok) sig

-- Note [Bracket mismatch recovery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A net bracket count cannot see type mismatches: @(x]@ nets
-- to zero yet never parses. 'bracketIssues' therefore matches brackets
-- with a typed stack over @()\[\]{}@ (trivia, strings and QQ islands are
-- distinct token kinds, so they never nest): a closer matching the stack
-- top pops it; a closer matching a different opener is a
-- 'BracketMismatch' carrying the expected closer, and recovery pops the
-- top opener (treats the closer as its close) so later tokens keep
-- matching deterministically; a closer on an empty stack is a
-- 'BracketUnmatchedClose' and is dropped; openers still on the stack at
-- end of input become 'BracketUnclosed' issues, innermost first. Every
-- issue pins the exact offending token, and 'parseToks' stubs the chunk
-- (siblings keep their own greens) instead of misparsing it as a decl.
-- 'bracketMissingClosers' is the safe repair text: the closers for the
-- still-unclosed openers, innermost first, suitable for one insertion
-- at the chunk tail. Mismatches and unmatched closers have no safe
-- automatic repair (the intended grouping is ambiguous), so no
-- insertion is offered for them alone.
-- See Note [Bracket mismatch recovery].

-- | One typed bracket fault at an exact token. See Note [Bracket
-- mismatch recovery].
data BracketIssue
  = BracketUnclosed Tok Char
    -- ^ Opener never closed; the 'Char' is its expected closer.
  | BracketMismatch Tok Char
    -- ^ Closer token; the 'Char' is the closer its opener expected.
  | BracketUnmatchedClose Tok
    -- ^ Closer with no opener on the stack.
  deriving (Eq, Show)

-- | Human-readable rendering of one bracket fault at its token span.
describeBracketIssue :: BracketIssue -> String
describeBracketIssue (BracketUnclosed t c) =
  "unclosed opener '" ++ tokText t ++ "' at " ++ show (tokLine t)
  ++ ":" ++ show (tokCol t) ++ ", missing '" ++ [c] ++ "'"
describeBracketIssue (BracketMismatch t c) =
  "mismatched closer '" ++ tokText t ++ "' at " ++ show (tokLine t)
  ++ ":" ++ show (tokCol t) ++ ", expected '" ++ [c] ++ "'"
describeBracketIssue (BracketUnmatchedClose t) =
  "unmatched closer '" ++ tokText t ++ "' at " ++ show (tokLine t)
  ++ ":" ++ show (tokCol t)

-- | Typed bracket matching with deterministic recovery. See Note
-- [Bracket mismatch recovery].
bracketIssues :: [Tok] -> [BracketIssue]
bracketIssues toks = goB toks [] []
  where
    goB :: [Tok] -> [(Tok, Char)] -> [BracketIssue] -> [BracketIssue]
    goB [] stack acc =
      reverse acc ++ [BracketUnclosed t c | (t, c) <- stack]
    goB (t : ts) stack acc = case tokKind t of
      TkLParen -> goB ts ((t, ')') : stack) acc
      TkLBracket -> goB ts ((t, ']') : stack) acc
      TkLBrace -> goB ts ((t, '}') : stack) acc
      TkRParen -> closeB ')' t ts stack acc
      TkRBracket -> closeB ']' t ts stack acc
      TkRBrace -> closeB '}' t ts stack acc
      _other -> goB ts stack acc
    closeB :: Char -> Tok -> [Tok] -> [(Tok, Char)] -> [BracketIssue]
          -> [BracketIssue]
    closeB want t ts stack acc = case stack of
      [] -> goB ts [] (BracketUnmatchedClose t : acc)
      ((_o, got) : rest)
        | got == want -> goB ts rest acc
        | otherwise -> goB ts rest (BracketMismatch t got : acc)

-- | Closers still missing after typed recovery, innermost first:
-- inserting this text at the chunk tail closes every unclosed opener.
-- Empty when nothing is unclosed (balanced input, or only
-- mismatch\/unmatched faults, which have no safe automatic repair).
bracketMissingClosers :: [Tok] -> String
bracketMissingClosers toks =
  [c | BracketUnclosed _uTok c <- bracketIssues toks]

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
    isNameish :: TokKind -> Bool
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
    splitTop :: [Tok] -> Int -> [Tok] -> [[Tok]] -> [String] -> ([[Tok]], [String])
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
      _u43 -> splitTop ts depth (t : cur) segs ops

greenOfModule :: ModuleDoc -> [Green]
greenOfModule doc =
  [greenOfChunk (docLines doc) c | c <- docChunks doc, not (isDirKey (chunkKey c))]

-- Note [Deterministic CST diagnostics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'moduleDiagnostics' is the single diagnostic projection shared by
-- incremental repair and the LSP pull/push paths: every recovery node
-- contributes one diagnostic per hole token at that token's exact
-- 'Span' (never the enclosing chunk's start line, which misplaces a
-- hole on a continuation line), a stub covers its first-to-last
-- significant tokens, and a dangling hole with no hole token pins to
-- the last significant token. Directive chunks and dimmed (inactive
-- CPP) chunks contribute nothing, matching the checked/navigable
-- split. The result is sorted by @(span, message)@ and deduplicated
-- through a 'Set' fold, so the same document always yields byte-equal
-- diagnostics regardless of edit history, and incremental repair
-- commutes with a fresh 'chunkModule' on diagnostics exactly as on
-- chunks. See Note [Deterministic CST diagnostics].

-- | Exact half-open 'Span' of one token.
spanOfTok :: Tok -> Span
spanOfTok t = Span (tokLine t) (tokCol t) (tokLine t)
              (tokCol t + tokWidth t)

-- | Covering span of a chunk's significant tokens, falling back to
-- the chunk's line range for a token-free chunk.
coverSpan :: Chunk -> [Tok] -> Span
coverSpan c [] = Span (chunkStartLine c) 0 (chunkEndLine c) 0
coverSpan _ (t : ts) = case ts of
  [] -> spanOfTok t
  _uLast -> let lastTok = lastTokOf t ts
            in Span (tokLine t) (tokCol t) (tokLine lastTok)
                   (tokCol lastTok + tokWidth lastTok)
  where
    lastTokOf :: Tok -> [Tok] -> Tok
    lastTokOf acc [] = acc
    lastTokOf _acc (x : xs) = lastTokOf x xs

-- | Diagnostics of one chunk at exact token spans. See Note
-- [Deterministic CST diagnostics].
chunkDiagnostics :: [String] -> Chunk -> [(Span, String)]
chunkDiagnostics ls c
  | isDirKey (chunkKey c) = []
  | chunkDimmed c = []
  | otherwise =
      let g = greenOfChunk ls c
          sig = [t | t <- chunkToks c, not (isTriviaTok t)]
          holes = [t | t <- sig, tokKind t == TkHoleTok]
      in case gKind g of
           GStub -> [(coverSpan c sig, "error: " ++ gNote g)]
           GHole _uKind
             | null holes -> case reverse sig of
                 (t : _rest) -> [(spanOfTok t, "hole: " ++ gNote g)]
                 [] -> [(coverSpan c sig, "hole: " ++ gNote g)]
             | otherwise ->
                 [(spanOfTok t, "hole: " ++ gNote g) | t <- holes]
           _uOther -> []

-- | All diagnostics of a module: @(span, message)@ pairs sorted by
-- span then message and deduplicated, so equal documents always
-- produce equal diagnostics. See Note [Deterministic CST diagnostics].
moduleDiagnostics :: ModuleDoc -> [(Span, String)]
moduleDiagnostics doc =
  Set.toList (Set.fromList
    (concatMap (chunkDiagnostics (docLines doc)) (docChunks doc)))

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
        _u44 -> g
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
    goChain :: Green -> Int
    goChain n
      | gKind n == GInfixChain =
          (if any changed (words (gNote n)) then 1 else 0)
          + sum (map goChain (gKids n))
      | otherwise = sum (map goChain (gKids n))
    changed :: String -> Bool
    changed o = Map.lookup o old /= Map.lookup o new

-- ------------------------------------------------------------ repair

-- | Damage-repair statistics: chunks whose content hash changed
-- (re-lexed, re-parsed, re-shared) out of the module total.
data RepairStats = RepairStats
  { rsTouched :: !Int
  , rsTotal :: !Int
  } deriving (Eq, Show)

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

-- Note [Fail-closed edit spans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'applyEdit' funnels every span through 'clampEditSpan' before splicing:
-- negative starts clamp to the first line, reversed spans (@el < sl@)
-- normalize to the ordered range, and gigaline positions clamp to one
-- past the last line. A reversed span previously spliced
-- @take (sl-1) ++ newLs ++ drop (el-1)@, duplicating the @[el, sl)@
-- overlap instead of replacing it; clamping makes the splice the
-- ordered-range replacement a fresh 'chunkModule' of the same line
-- vector would chunk, so commutation (@fst (applyEdit doc sl el new)@
-- agrees with @chunkModule@ on the spliced lines) holds on every input,
-- including corrupt ones. Clamping is total and deterministic: the same
-- invalid span always repairs to the same valid one, and valid spans
-- pass through unchanged.

-- | Clamp an edit span to the valid range for a line vector of length
-- @n@: starts below 1 clamp to 1, ends past @n + 1@ clamp to @n + 1@,
-- reversed spans normalize to the ordered range, and a negative @n@
-- is treated as the empty vector. The result always satisfies
-- @1 <= sl' <= el' <= max 1 (n + 1)@; valid spans are returned
-- unchanged. See Note [Fail-closed edit spans].
clampEditSpan :: Int -> Line -> Line -> (Line, Line)
clampEditSpan n sl el =
  let nC = max 0 n
      slC = max 1 (min sl (nC + 1))
      elC = max 1 (min el (nC + 1))
  in (min slC elC, max slC elC)

-- | Apply a line-span edit (@[startLine, endLine)@, 1-based, @endLine@
-- exclusive) with bounded damage repair: prefix chunks before the damage
-- are reused by pointer, only the damaged region is re-lexed, and
-- re-lexing stops at the first chunk whose entry checkpoint is unchanged
-- with identical source tails. Only chunks whose content hash changed
-- count as touched (typically 1 for a single-decl edit). Invalid spans
-- fail closed through 'clampEditSpan' (See Note [Fail-closed edit
-- spans]) before any splicing, so commutation with 'chunkModule' holds
-- on every input. See Note [Checkpoint commutation].
-- Note [Edit commutation verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'editCommutes' is the executable form of the checkpoint-commutation
-- invariant (See Note [Checkpoint commutation]): it splices the clamped
-- edit into the old line vector, runs bounded 'applyEdit' repair, and
-- compares the result against a fresh 'chunkModuleLines' parse of the
-- same vector under 'commutationProjection'. The projection covers the
-- line vector, every chunk record (key, span, entry/exit checkpoints,
-- tokens, macro deps, hash), and the diagnostic projection, so a
-- mismatch anywhere -- a stale trailing-trivia attribution, a restart
-- inside a comment or island, a shifted declaration column -- is a
-- hard refusal rather than silent drift. 'commutationFailures' names
-- every offending span (in input order) so fuzz harnesses can shrink a
-- failing schedule without re-running the whole corpus, and
-- 'verifyEditCommutation' is its boolean fold. Invalid spans are
-- clamped before splicing on both sides (See Note [Fail-closed edit
-- spans]), so corrupt schedules verify (or fail) deterministically
-- instead of throwing. Complexity is one bounded repair plus one
-- fresh parse per edit: @O(n)@ in the module size, no quadratic scans.
-- Schedules are judged step by step against the evolving document
-- (See Note [Sequential edit schedules]).

-- | Observable projection used by the commutation verifier: the line
-- vector, the full chunk records, and the module diagnostics. Two
-- documents that agree here are indistinguishable to every downstream
-- consumer (layout, CPP masks, hole recovery, diagnostics).
-- See Note [Edit commutation verification].
commutationProjection :: ModuleDoc -> ([String], [Chunk], [(Span, String)])
commutationProjection d =
  (docLines d, docChunks d, moduleDiagnostics d)

-- | The line vector 'applyEdit' would splice for this span: clamped
-- first (See Note [Fail-closed edit spans]), so the result always has
-- length @n - el' + sl' + length newLs@ for the ordered clamp range.
-- See Note [Edit commutation verification].
splicedLines :: ModuleDoc -> Line -> Line -> [String] -> [String]
splicedLines doc sl el newLs =
  let old = docLines doc
      (slC, elC) = clampEditSpan (length old) sl el
  in take (slC - 1) old ++ newLs ++ drop (elC - 1) old

-- | True exactly when bounded repair of this edit agrees with a fresh
-- parse of the spliced lines under 'commutationProjection'.
-- See Note [Edit commutation verification].
editCommutes :: ModuleDoc -> Line -> Line -> [String] -> Bool
editCommutes doc sl el newLs =
  let (repaired, _stats) = applyEdit doc sl el newLs
      fresh = chunkModuleLines (docConfig doc) (splicedLines doc sl el newLs)
  in commutationProjection repaired == commutationProjection fresh

-- Note [Sequential edit schedules]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A schedule of edits addresses the /evolving/ document: each span is
-- in the coordinates of the text produced by the edits before it, so
-- verifying a schedule must fold 'applyEdit' over it and judge each
-- edit against the document that edit actually lands on. Checking
-- every edit against the original document instead -- the previous
-- behaviour of 'commutationFailures' -- splices later edits into the
-- wrong lines whenever an earlier edit inserts or deletes lines: an
-- edit meant for the shifted declaration is judged (and may pass)
-- against the line it would have replaced before the shift, so the
-- schedule verifies while the sequentially applied result clobbers a
-- different line than the one that was verified.
-- 'sequentialCommutationFailures' folds the schedule in order,
-- recording the spans that fail 'editCommutes' at their step and
-- continuing with the repaired document (never a fresh parse), so
-- later coordinates keep the caller's intended meaning even after a
-- failure. 'commutationFailures' and 'verifyEditCommutation' now
-- carry exactly this sequential semantics; 'applyEditSchedule' is
-- the same fold without the per-step check, so
-- @applyEditSchedule doc edits@ is the document whose projections the
-- verifier compared at the final step. Complexity is one bounded
-- repair plus one fresh parse per edit, as for single edits.
--
-- See Note [Sequential edit schedules] at 'applyEditSchedule',
-- 'sequentialCommutationFailures', 'commutationFailures', and
-- 'verifyEditCommutation'.

-- | Apply a schedule of edits in order, each span addressing the
-- document produced by the preceding edits.
-- See Note [Sequential edit schedules].
applyEditSchedule :: ModuleDoc -> [(Line, Line, [String])] -> ModuleDoc
applyEditSchedule doc edits =
  foldl (\d (sl, el, newLs) -> fst (applyEdit d sl el newLs)) doc edits

-- | The spans (in input order) whose edits do not commute with a
-- fresh parse /at their step of the schedule/: each edit is judged
-- against the evolving document produced by the preceding edits, and
-- verification continues from the repaired document after a failure.
-- Empty means the whole schedule verifies.
-- See Note [Sequential edit schedules].
sequentialCommutationFailures :: ModuleDoc -> [(Line, Line, [String])] -> [(Line, Line)]
sequentialCommutationFailures doc edits = goSched doc [] edits
  where
    goSched _ acc [] = reverse acc
    goSched cur acc ((sl, el, newLs) : rest) =
      let acc' = if editCommutes cur sl el newLs then acc else (sl, el) : acc
      in goSched (fst (applyEdit cur sl el newLs)) acc' rest

-- | The spans (in input order) whose edits do not commute with a fresh
-- parse of the sequentially spliced lines. Empty means the whole
-- schedule verifies. This is 'sequentialCommutationFailures' under
-- its historical name.
-- See Note [Sequential edit schedules].
commutationFailures :: ModuleDoc -> [(Line, Line, [String])] -> [(Line, Line)]
commutationFailures doc edits = sequentialCommutationFailures doc edits

-- | Boolean fold of 'commutationFailures': @True@ exactly when every
-- edit in the schedule commutes with a fresh parse at its step.
-- See Note [Sequential edit schedules].
verifyEditCommutation :: ModuleDoc -> [(Line, Line, [String])] -> Bool
verifyEditCommutation doc edits = null (commutationFailures doc edits)

applyEdit :: ModuleDoc -> Line -> Line -> [String] -> (ModuleDoc, RepairStats)
applyEdit doc sl el newLs =
  let old = docLines doc
      (slC, elC) = clampEditSpan (length old) sl el
      newLines = take (slC - 1) old ++ newLs ++ drop (elC - 1) old
      firstBody = case [chunkStartLine c | c <- docChunks doc
                                          , not (isDirKey (chunkKey c))] of
                    [] -> slC
                    (b : _) -> b
  in if null newLines || slC <= docWhereLine doc || slC <= firstBody
     then fullRechunk doc newLines
     else incremental doc slC newLines

-- Note [Directive-aware leading-gap restart]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A fresh parse emits declaration chunks with @prevEnd = 0@ and chains
-- each chunk's @prevEnd@ from the previous /declaration/ chunk only
-- (directive chunks merge in afterwards by line), so a declaration's
-- 'chunkLeading' gap spans every line since the last declaration --
-- module header and @#ifdef@\/@#endif@ lines included. The earlier
-- incremental repair seeded the suffix emitter with the last kept
-- chunk's end line /including/ trailing directive chunks, so an edit
-- inside or below a CPP region re-emitted the first suffix declaration
-- with those gap lines silently dropped: @applyEdit@ then disagreed
-- with a fresh parse on 'chunkLeading' alone and 'editCommutes'
-- failed for every CPP call. 'fastRepair' now seeds @prevEnd@ from
-- the last kept non-directive chunk (0 when the kept prefix holds
-- none), exactly the fresh emitter's chain, so leading-gap
-- attribution commutes across directive boundaries as well. The
-- filter is 'isDirChunkKey' (@#L<n>@ directive chunks only), not
-- 'isDirKey': anonymous pragma chunks (@#anon<n>@) ride the fresh
-- emitter chain, so excluding them would re-break commutation
-- around @{\-\# LINE \#-\}@ pragmas instead.
--
-- See Note [Directive-aware leading-gap restart] at 'fastRepair'.

-- | Bounded repair given the edit start line and the spliced line
-- vector. Only the suffix from the first damaged chunk is re-scanned:
-- the restart state comes from the fixed-up exit checkpoint of the last
-- kept chunk (see 'fixupExits'), so no prefix scan is needed. A restart
-- inside a comment, string or island falls back to 'fullRechunk', as
-- does an edit at or above the first body line or inside the very first
-- chunk (no kept prefix to restart from). Otherwise the re-emitted
-- suffix is bit-for-bit what a fresh parse produces (see Note [Checkpoint
-- commutation]).
incremental :: ModuleDoc -> Line -> [String] -> (ModuleDoc, RepairStats)
incremental doc sl newLines
  | sl <= firstBody = fullRechunk doc newLines
  | otherwise = case lastChunk keepPrefix of
      Nothing -> fullRechunk doc newLines
      Just lastKept
        | cpModes (chunkExit lastKept) /= ["N"] -> fullRechunk doc newLines
        | otherwise -> fastRepair lastKept
  where
    cfg = docConfig doc
    wl = docWhereLine doc
    style = docStyle doc
    firstBody = case [chunkStartLine c | c <- docChunks doc
                                        , not (isDirKey (chunkKey c))] of
                  [] -> sl
                  (b : _) -> b
    -- A chunk is kept only when every one of its tokens (including
    -- trailing trivia) precedes the edit: trailing gap lines and comments
    -- can otherwise extend past 'chunkEndLine' into the edited span. The
    -- last kept chunk is always re-emitted ('splitKeep'): the edit can
    -- remove its successor's boundary token, in which case fresh trailing
    -- trivia of the kept chunk extends into the edited lines (see Note
    -- [Checkpoint commutation]).
    (keepPrefix, rest) =
      splitKeep (span (\c -> chunkMaxLine c < sl) (docChunks doc))
    restartLine = case rest of
      (c : _) -> chunkStartLine c
      [] -> sl
    lseq = Seq.fromList newLines
    info = buildLineInfo cfg newLines
    hasDirs = any isDirectiveLine newLines
    dirLinesNew
      | hasDirs = Set.fromList [n | (n, l) <- zip [1 ..] newLines
                                  , isDirectiveLine l]
      | otherwise = Set.empty
    bodyOk t = case style of
      BodyLayout _u45 -> tokLine t > wl
      BodyBraces -> case docBraceCol doc of
        Nothing -> tokLine t > wl
        Just bc -> tokLine t > wl
                   || (tokLine t == wl && tokCol t > bc)
    isBodyT t = not (tokLine t `Set.member` dirLinesNew) && bodyOk t
    prevEnd = case [chunkEndLine c | c <- keepPrefix
                                    , not (isDirChunkKey (chunkKey c))] of
                   [] -> 0
                   es -> lastLineOf 0 es
    prevSig = case [chunkEndLine c | c <- keepPrefix
                                   , not (isDirKey (chunkKey c))] of
                [] -> -1
                es -> lastLineOf (-1) es
    prefixCounts = Map.fromListWith (+)
      [(stripOcc (chunkKey c), 1)
      | c <- keepPrefix, not (isDirKey (chunkKey c))]
    -- Suffix-only repair from the last kept chunk: a single scan of the
    -- suffix lines with absolute numbering, re-emitted with the kept
    -- emitter state, then exit-fixed and spliced after the kept prefix.
    -- See Note [Directive-aware leading-gap restart].
    fastRepair :: Chunk -> (ModuleDoc, RepairStats)
    fastRepair lastKept =
      let sufOut = scanToksFrom [MNormal] restartLine
                     (unlines (drop (restartLine - 1) newLines))
          mmodes = soModeAt sufOut
          lmodes = soLineMode sufOut
          -- Suffix tokens overlapping the kept tail (leading trivia of
          -- the restart line already attributed to the kept chunk) are
          -- dropped by full-token equality, so the first body token is
          -- exactly the boundary token a fresh parse would flush on.
          bodyToks = filter isBodyT
                       (dropOverlap (chunkToks lastKept) (soToks sufOut))
          newDecl = case style of
            BodyLayout col ->
              emitLayout info lseq mmodes col prevEnd prevSig bodyToks
            BodyBraces -> emitBraces info lseq mmodes prevEnd bodyToks
          -- Directive chunks regenerate from the restart line, not the
          -- edit line: 'splitKeep' pops trailing directives (with lines
          -- below 'sl') back into the re-emitted suffix, and every popped
          -- directive must come back with its post-edit conditional stack
          -- (See Note [Checkpoint commutation]). Kept directives all start
          -- strictly before the restart line (a declaration and a
          -- directive never share a start line), so nothing regenerates
          -- twice.
          dirChunksNew
            | hasDirs = [mkDirChunk info lmodes n l
                        | (n, l) <- zip [1 ..] newLines
                        , n >= restartLine, isDirectiveLine l]
            | otherwise = []
          newAssigned = assignKeysFrom prefixCounts
                          (mergeByLine dirChunksNew newDecl)
          newDirs = [(p, v) | (p, v) <- docLineDirs doc, p < sl]
                    ++ [(p, v) | (p, v) <- soDirs sufOut, p >= sl]
          chunks = fixBoundary (soFinalModes sufOut) keepPrefix newAssigned
          newDoc = ModuleDoc (docName doc) style newLines chunks
                     newDirs cfg (docWhereLine doc) (docBraceCol doc)
      in (newDoc, diffStats doc newDoc)

-- | Boundary-only exit fixup: 'fixupExits' rewrites every chunk exit to
-- the next chunk entry, but every kept chunk except the last already
-- carries that value (kept chunks are shared by pointer with identical
-- successors, so their exits are unchanged). Only the last kept chunk
-- (its successor is now the re-emitted suffix) and the fresh suffix
-- chain need fixing: O(suffix) with a bit-for-bit identical result.
-- See Note [Checkpoint commutation].
fixBoundary :: [String] -> [Chunk] -> [Chunk] -> [Chunk]
fixBoundary finals keep newAssigned =
  case unsnoc keep of
    Nothing -> fixupExits finals newAssigned
    Just (ki, kl) ->
      let firstEntry = case newAssigned of
            (c : _) -> cpModes (chunkEntry c)
            [] -> finals
          kl' = kl { chunkExit = (chunkExit kl) { cpModes = firstEntry } }
      in ki ++ [kl'] ++ fixupExits finals newAssigned

-- | Total last-chunk projection.
lastChunk :: [Chunk] -> Maybe Chunk
lastChunk [] = Nothing
lastChunk [c] = Just c
lastChunk (_ : cs) = lastChunk cs

-- | Maximum token line of a chunk: the end of its trailing trivia, which
-- can extend past 'chunkEndLine' (the last significant token). Directive
-- chunks carry no tokens, so their line stands. Used to split the kept
-- prefix: only chunks ending strictly before the edit line are reused.
-- Tokens are emitted in source order (See Note [Lossless trivia]:
-- @concatMap tokText toks == src@), so the last token carries the maximum
-- line and this projection is @O(1)@: the prefix split scans chunk
-- headers only, never token vectors (the old fold re-scanned every kept
-- chunk's tokens per repair). The 'max' guard keeps the projection total
-- on any input order.
-- See Note [Checkpoint commutation].
chunkMaxLine :: Chunk -> Line
chunkMaxLine c = case lastTokMaybe (chunkToks c) of
  Just t -> max (chunkEndLine c) (tokLine t)
  Nothing -> chunkEndLine c

-- | Total unsnoc.
unsnoc :: [a] -> Maybe ([a], a)
unsnoc [] = Nothing
unsnoc [x] = Just ([], x)
unsnoc (x : xs) = case unsnoc xs of
  Nothing -> Nothing
  Just (ys, y) -> Just (x : ys, y)

-- | Always re-emit the last kept declaration chunk: the edit can remove
-- its successor's boundary token (a replaced declaration line turning
-- into a comment), in which case fresh trailing trivia of the kept chunk
-- extends into the edited lines. Trailing directive chunks never block
-- the pop: fresh trivia attribution skips directive lines, so an edit
-- below @#endif@\/@#if@ can still extend the kept declaration's trailing
-- trivia, and an edit can turn the next line into its continuation (an
-- operator-led line after a removed binder). Directive chunks carry no
-- tokens and are re-emitted verbatim. See Note [Checkpoint commutation].
splitKeep :: ([Chunk], [Chunk]) -> ([Chunk], [Chunk])
splitKeep ([], rest) = ([], rest)
splitKeep (keep, rest) = case popDecl keep of
  Just (ki, popped) -> (ki, popped ++ rest)
  Nothing -> (keep, rest)
  where
    -- | Pop the last declaration chunk plus any trailing directive chunks.
    -- 'Nothing' when the kept prefix holds no declaration chunk (all
    -- directives): there is nothing to re-emit, keep the old split.
    popDecl :: [Chunk] -> Maybe ([Chunk], [Chunk])
    popDecl ks = case unsnoc ks of
      Just (ki, kl)
        | isDirKey (chunkKey kl) ->
            case popDecl ki of
              Just (ki2, popped) -> Just (ki2, popped ++ [kl])
              Nothing -> Nothing
        | otherwise -> Just (ki, [kl])
      Nothing -> Nothing

-- | Drop the longest prefix of the fresh token stream that already ends
-- the kept token stream (full-token equality, positions included, so
-- only genuinely shared leading trivia is skipped): the first index
-- where @take (i+1)@ of the fresh stream stops matching the kept tail.
-- The bound is the kept chunk's length only: past the fresh stream's end
-- @take@ stops growing while the kept side keeps its full length, so the
-- comparison fails there exactly as the old @min (length kept)
-- (length new)@ guard did, but without forcing the length of the whole
-- suffix token stream (one @O(N)@ scan per repair) up front. The
-- per-step agreement checks are unchanged. See Note [Checkpoint
-- commutation].
dropOverlap :: [Tok] -> [Tok] -> [Tok]
dropOverlap kept new = drop (goOverlap (reverse kept) new 0 lk) new
  where
    lk = length kept
    goOverlap :: [Tok] -> [Tok] -> Int -> Int -> Int
    goOverlap rk rest i bound
      | i >= bound = i
      | take (i + 1) rest == reverse (take (i + 1) rk) =
          goOverlap rk rest (i + 1) bound
      | otherwise = i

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
    here -> let (p, v) = lastPair (0, l) here in v + (l - p - 1)
  where
    lastPair :: (Line, Line) -> [(Line, Line)] -> (Line, Line)
    lastPair d [] = d
    lastPair _ [x] = x
    lastPair d (_ : xs) = lastPair d xs

-- | Rebuild green nodes with memo sharing keyed by @(chunkHash, key)@:
-- unchanged chunks hit the memo (@O(1)@ clone), so the 99% unchanged
-- file is shared by pointer. Returns the new memo, the greens, and the
-- hit count.
rebuildGreens :: Map.Map (Word64, String) Green -> ModuleDoc
              -> (Map.Map (Word64, String) Green, [Green], Int)
rebuildGreens memo doc = goMemo memo [] 0 (docChunks doc)
  where
    ls = docLines doc
    goMemo :: Map.Map (Word64, String) Green -> [Green] -> Int -> [Chunk]
           -> (Map.Map (Word64, String) Green, [Green], Int)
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

-- Note [CST completion and hover lookups]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Completion and hover must be answerable from the document alone:
-- 'chunkBinders' is the sorted, deduplicated base-binder vocabulary of
-- the non-directive, non-dimmed chunks (occurrence suffixes stripped),
-- 'chunkSignature' extracts the declared type text of the first chunk
-- whose significant tokens open with @name ::@ (whitespace collapsed,
-- 'Nothing' when the binder carries no signature chunk), and
-- 'chunkTokenAt' is the identifier token covering a 1-based-line,
-- 0-based-column cursor (half-open, per 'spanOfTok'). All three are
-- pure total projections of the 'ModuleDoc': no subprocess, no GHC
-- invocation, same document always yields the same sorted result.
-- Dimmed (inactive CPP) chunks are invisible, matching the
-- diagnostics split. See Note [CST completion and hover lookups] in
-- 'LspServer.cstCompletionItems' and 'LspServer.cstHoverAt'.

-- | Sorted base binders of all live chunks in the module.
chunkBinders :: ModuleDoc -> [String]
chunkBinders doc =
  Set.toList (Set.fromList
    [ stripOcc (chunkKey c)
    | c <- docChunks doc
    , not (isDirKey (chunkKey c))
    , not (chunkDimmed c)
    , not (null (stripOcc (chunkKey c)))
    ])

-- | Declared signature text for one binder, from its @name ::@ chunk.
chunkSignature :: ModuleDoc -> String -> Maybe String
chunkSignature doc name =
  case [c | c <- docChunks doc
          , not (isDirKey (chunkKey c))
          , not (chunkDimmed c)
          , stripOcc (chunkKey c) == name
          , isSigChunk c name] of
    (c : _rest) -> sigTextOf doc c
    [] -> Nothing
  where
    isSigChunk :: Chunk -> String -> Bool
    isSigChunk c n = case [tokKind t | t <- chunkToks c, not (isTriviaTok t)] of
      (TkIdent w : TkOp op : _rest2) -> w == n && op == "::"
      (TkLParen : TkOp w : TkRParen : TkOp op : _rest3) ->
        w == n && op == "::" && isBinderOp w
      (TkOp w : TkOp op : _rest4) -> w == n && op == "::" && isBinderOp w
      _uSig -> False

-- | Signature text after the first top-level @::@ of a chunk's source
-- lines (parenthesis depth zero, so a colon-carrying operator binder
-- such as @(:++) ::@ does not swallow the signature colon),
-- whitespace-collapsed; empty text is 'Nothing' (fail closed).
sigTextOf :: ModuleDoc -> Chunk -> Maybe String
sigTextOf doc c =
  let ls = drop (chunkStartLine c - 1)
             (take (chunkEndLine c) (docLines doc))
      txt = unwords (words (afterSig (unlines ls)))
  in if null txt then Nothing else Just txt
  where
    afterSig :: String -> String
    afterSig = scanSig 0
      where
        scanSig :: Int -> String -> String
        scanSig _d [] = ""
        scanSig 0 (':' : ':' : rest) = rest
        scanSig d ('(' : cs) = scanSig (d + 1) cs
        scanSig d (')' : cs) = scanSig (max 0 (d - 1)) cs
        scanSig d (_c : cs) = scanSig d cs

-- | Split a possibly qualified identifier spelling into its
-- qualifier (everything before the last dot) and base binder name:
-- @Data.List.map@ is @(Just "Data.List", "map")@ and a bare @map@
-- is @(Nothing, "map")@. Total: the empty spelling is
-- @(Nothing, "")@. See Note [CST completion and hover lookups].
qualifiedBase :: String -> (Maybe String, String)
qualifiedBase w =
  let (revBase, rest) = span (/= '.') (reverse w)
  in case rest of
       ('.' : revQual) -> (Just (reverse revQual), reverse revBase)
       _uQBase -> (Nothing, reverse revBase)

-- | 'True' when an operator spelling can name a binder: a non-empty
-- run of operator characters other than the punctuation spellings
-- @::@ (signature), ranges, and the backtick/quote
-- delimiters. A leading dot is admitted so a qualified operator use
-- (@ALib.+++@ lexes @ALib@ then @.+++@) keeps its qualifier dot in
-- the token text; 'qualifiedBase' then yields the base binder.
isBinderOp :: String -> Bool
isBinderOp w = case w of
  [] -> False
  _uNotOp -> all isOpChar w && w `notElem` ["::", "..", "`", "'"]

-- | Identifier token covering @(line, col)@ with its half-open
-- column span @(text, startCol, endCol)@, or 'Nothing'. The text is
-- the full lexed token, so a qualified spelling arrives whole
-- (@ALib.longerName@); callers that resolve binders compare the
-- 'qualifiedBase' of the text. Operator tokens spelling a binder
-- ('isBinderOp', e.g. @++@ in @x ++ y@ or @(+++)@ headings) are
-- name tokens too, while numeric literals (lexed 'TkIdent' but
-- digit-led), the @::@ punctuation operator, and all other token
-- kinds refuse fail-closed. See Note [CST completion and hover
-- lookups].
chunkTokenSpanAt :: ModuleDoc -> Line -> Col -> Maybe (String, Int, Int)
chunkTokenSpanAt doc line col =
  case [x
        | c <- docChunks doc
        , not (isDirKey (chunkKey c))
        , not (chunkDimmed c)
        , t <- chunkToks c
        , x <- identAt t] of
    (x : _rest) -> Just x
    [] -> Nothing
  where
    identAt :: Tok -> [(String, Int, Int)]
    identAt t = case tokKind t of
      TkIdent w
        | (ch : _rest) <- w
        , isIdentStart ch
        , tokLine t == line
        , col >= tokCol t
        , col < tokCol t + tokWidth t -> [(w, tokCol t, tokCol t + tokWidth t)]
      TkOp w
        | isBinderOp w
        , tokLine t == line
        , col >= tokCol t
        , col < tokCol t + tokWidth t -> [(w, tokCol t, tokCol t + tokWidth t)]
      _uTok -> []

-- | Identifier token covering @(line, col)@, or 'Nothing'.
chunkTokenAt :: ModuleDoc -> Line -> Col -> Maybe String
chunkTokenAt doc line col = case chunkTokenSpanAt doc line col of
  Just (w, _sc, _ec) -> Just w
  Nothing -> Nothing

-- | Render a lexed\/chunked module back to source text.
renderGreenCst :: ModuleDoc -> String
renderGreenCst = unlines . docLines
