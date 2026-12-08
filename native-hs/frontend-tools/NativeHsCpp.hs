{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | In-process Haskell CPP: a faithful, dependency-light reimplementation
-- of @clang -E -undef -traditional -x c@ for Haskell sources.
--
-- The preprocessor understands the directives GHC Haskell sources use:
-- @#define@ (object-like and function-like, including @...@ variadics),
-- @#undef@, @#ifdef@/@#ifndef@/@#if@/@#elif@/@#else@/@#endif@, @defined@,
-- @MIN_VERSION_*@-style command-line macros, @#include@/@#import@
-- (@\"..\"@ and @<..>@ with include directories), @#line@ (both @#line@
-- and GNU @# N \"file\"@ forms), @#error@ (fatal), @#warning@ (ignored),
-- @#pragma once@ (second inclusions are skipped), @#ident@ (verbatim
-- passthrough) and @#sccs@ (rewritten to @#ident@).
--
-- Haskell lexical life is preserved the way the reference tool treats
-- it: @--@ comments are ordinary text (macros still expand inside them,
-- exactly as @clang -traditional@ does), @\"...\"@ strings and @\'..\'@
-- character literals shield their contents from macro substitution, and
-- a lone tick (as in @f'@) is an ordinary character, never the start of
-- a literal.  Traditional mode never treats @\/\/@ as a comment.
--
-- Output is byte-compatible with the reference tool: one output line per
-- input line (directives become blank lines), modulo the end-of-file
-- spans and long-blank-run resyncs documented in
-- See Note [Linemarker emission]; linemarker emission on file
-- transitions and @#line@ directives, resync markers after long blank
-- runs, and the fixed @\<built-in\>@ / @\<command line\>@ prologue.
-- See Note [Linemarker emission] and
-- See Note [Toolchain built-in padding].
--
-- Unsupported surface (deliberately untested, fails closed or passes
-- through without crashing): unterminated character literals inside
-- macro bodies, trigraphs, and @#assert@/@#unassert@ (rejected, matching
-- the reference tool).
--
-- Pinned toolchain: GHC 9.14 (@base@, @directory@ and @time@ only).
module NativeHsCpp
  ( -- * Configuration
    CppConfig (..)
  , CppFlag (..)
  , defaultCppConfig
    -- * Errors
  , CppError (..)
    -- * Entry point
  , cppPreprocess
  ) where

import Control.Exception (IOException, evaluate, try)
import Data.Bits ((.&.), (.|.), complement, xor)
import Data.Char (isAlpha, isAlphaNum, isDigit, ord)
import Data.List (intercalate)
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (doesFileExist, getCurrentDirectory)

-- Note [Traditional entry spacing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- In traditional mode the reference tool substitutes macro arguments as
-- raw text (no token pasting, no stringizing: @#x@ stays @#@ plus the
-- argument, @a ## b@ stays verbatim).  To keep the substituted text
-- lexically separate it inserts padding spaces at two places; both are
-- reproduced here (see 'substParam', verified against @clang -E -undef
-- -traditional@, Apple clang 15 and 21):
--
-- * after the substituted text when the next body character is one of
--   @+ - . /@ (unconditional: @a-b@ with @a=10@ gives @10 -10@);
-- * before the substituted text when the previous body character is @.@
--   (unconditional: @.a@ gives @. 10@), or when the pair formed with the
--   first argument character would merge into @\/\/@, @\/\*@, @--@ or
--   @++@ (so @\/a@ with @\/x@ gives @\/ \/x@ but with @x@ gives @\/x@).
--
-- See Note [Traditional entry spacing] in HsCppCheck for the differential
-- fixtures that pin this down.
--
-- Note [Column-zero directives]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Traditional mode only honours a directive when @#@ is the very first
-- character of the (backslash-joined) logical line.  A line with leading
-- whitespace such as @"   #define FOO 7"@ passes through untouched and
-- defines nothing.  Likewise a function-like macro is only invoked when
-- @(@ immediately follows the name: @CALLME (1)@ is left alone.  A @/*@
-- comment between the name and the parenthesis also defeats the call
-- (@F\/\*c\*\/ (1)@ expands nothing).  See Note [Column-zero
-- directives] in HsCppCheck for the fixtures.
--
-- Note [Linemarker emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every input line maps to exactly one output line; directives that
-- produce no output (and skipped conditional groups) become blank lines
-- so downstream line numbers survive preprocessing.  Markers are emitted
-- on file entry (@# 1 \"path\" 1@), on return (@# N \"path\" 2@), and for
-- @#line@ / GNU @# N \"file\"@ directives (which show the newly set
-- position).  The fixed prologue references @\<built-in\>@ and
-- @\<command line\>@; the blank run inside it is toolchain-version
-- dependent, See Note [Toolchain built-in padding].  A @#pragma once@
-- file that is included again (like a repeated @#import@) contributes a
-- single blank line and no markers.  At file end the reference tool
-- drops the empty span implied by a trailing newline after a
-- marker-less directive, and collapses a trailing run of directive
-- blanks to one ('dropTrailingPhantom' and trailing 'psTrail'
-- trimming); content and marker-emitting directives keep their spans.
-- A marker-emitting directive (@#line@, GNU @# N@, @#include@,
-- @#import@) emits no blank span of its own when the previous output
-- line already starts with @#@.
--
-- A long run of collapsible blanks (directive and skipped spans, counted
-- in output lines via 'psTrail') collapses when the next non-blank line
-- is emitted: runs of 9 or more blanks shrink to a single blank when the
-- preceding output line is content (no blank at all when it already
-- starts with @#@) followed by a @# N "file"@ resync marker naming the
-- upcoming coordinates (no flags).  Shorter runs pass through 1:1, and
-- blank input lines always pass through (they are content, never part of
-- a collapsible run).  A coordinate-setting @#line@\/GNU marker
-- supersedes the resync (its own marker establishes the position, so
-- only the collapsed blank is emitted); every other non-blank emission
-- (content, @#ident@\/@#sccs@ echoes, @#include@ entry markers) is
-- preceded by the resync.  Runs ending at end-of-file or at an include
-- return only collapse to one blank with no resync ('collapseTrail').
-- Verified against @clang -E -undef -traditional@ (Apple clang 21):
-- 8 skipped lines stay verbatim, 9 collapse with a resync, and the run
-- accumulates across live directives between skipped groups.
--
-- Note [Toolchain built-in padding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Between @# 1 \"\<built-in\>\" 3@ and @# 1 \"\<command line\>\" 1@ the
-- reference tool emits one blank line per predefined macro slot its
-- build carries: 8 on Apple clang 21, 4 on Apple clang 15.  Nothing in
-- the input controls the count, so an in-process implementation cannot
-- derive it; 'cppBuiltinBlanks' carries the calibrated value instead.
-- HsCppCheck measures it from the reference output on every run, passes
-- it in, reports it, and still compares the full outputs byte for byte.
-- The default (4) matches the qualification fleet's Apple clang 15.

-- | One @-D@\/@-U@ flag, in command-line order (later flags win).
data CppFlag
  = CppDefine String
    -- ^ The raw @-D@ argument: @NAME@, @NAME=BODY@, or
    -- @NAME(params)=replacement@ (used for @MIN_VERSION_*@-style
    -- macros).  A bare @NAME@ defines @1@.
  | CppUndef String
    -- ^ @-UNAME@.
  deriving (Eq, Show)

-- | Preprocessor configuration.
data CppConfig = CppConfig
  { cppFlags :: ![CppFlag]
    -- ^ Command-line flags in order.
  , cppIncludeDirs :: ![FilePath]
    -- ^ @-I@ directories, in order.
  , cppBuiltinBlanks :: !Int
    -- ^ Calibrated @\<built-in\>@ padding run.
    -- See Note [Toolchain built-in padding].
  } deriving (Eq, Show)

-- | Default configuration: no flags, no include dirs, and the
-- qualification-fleet padding.  See Note [Toolchain built-in padding].
defaultCppConfig :: CppConfig
defaultCppConfig = CppConfig [] [] 4

-- | A fatal preprocessing failure.  Fatal means the reference tool also
-- exits nonzero on the same input (missing includes, malformed
-- directives, unterminated conditionals or comments, division by zero in
-- @#if@, arity errors, ...).  Warnings the reference tool tolerates
-- (benign redefinition, extra tokens, @#warning@) never surface here.
data CppError = CppError
  { cppErrorFile :: !FilePath
  , cppErrorLine :: !Integer
  , cppErrorMessage :: !String
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Small total utilities (no partial Prelude calls anywhere in this module).
-- ---------------------------------------------------------------------------

-- | Total map lookup on an association list.
assocLookup :: String -> [(String, a)] -> Maybe a
assocLookup key pairs = case pairs of
  [] -> Nothing
  (k, v) : rest -> if k == key then Just v else assocLookup key rest

-- | Total association-list insertion (replaces any old entry).
assocInsert :: String -> a -> [(String, a)] -> [(String, a)]
assocInsert key val pairs = case pairs of
  [] -> [(key, val)]
  (k, v) : rest ->
    if k == key then (key, val) : rest else (k, v) : assocInsert key val rest

-- | Total association-list deletion.
assocDelete :: String -> [(String, a)] -> [(String, a)]
assocDelete key pairs = case pairs of
  [] -> []
  (k, v) : rest ->
    if k == key then rest else (k, v) : assocDelete key rest

-- | Split a string on newlines.  A trailing newline yields a final empty
-- line (@\"b = 2\\n\"@ becomes @[\"b = 2\", \"\"]@), matching the
-- reference tool's blank-line accounting; no trailing newline means no
-- extra line, and empty input means no lines at all.
splitLines :: String -> [String]
splitLines "" = []
splitLines s = case break (== '\n') s of
  (line, _ : rest) -> line : splitRest rest
  (line, []) -> [line]
  where
    splitRest "" = [""]
    splitRest r = splitLines r

isSpaceTab :: Char -> Bool
isSpaceTab c = c == ' ' || c == '\t'

skipSpaces :: String -> String
skipSpaces s = case s of
  c : rest -> if isSpaceTab c then skipSpaces rest else s
  [] -> []

-- | Drop trailing carriage returns in one strict left-to-right pass
-- (linear, constant stack); the old shape reversed the line twice.
-- See Note [B3 JSTG Frontend Perf].
stripTrailingCR :: String -> String
stripTrailingCR input = go input id (0 :: Int)
  where
    go t out pending = case t of
      [] -> out []
      '\r' : rest -> go rest out (pending + 1)
      c : rest -> go rest (out . ((replicate pending '\r' ++ [c]) ++)) 0

-- | Identifier characters: letters, digits, @_@, @$@ (the reference tool
-- accepts @$@ in identifiers and macro names).
isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_' || c == '$'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '$'

-- | Parse an identifier at the head of the string.
parseName :: String -> Maybe (String, String)
parseName s = case s of
  c : rest ->
    if isIdentStart c
      then Just (c : takeIdent rest, dropIdent rest)
      else Nothing
  [] -> Nothing
  where
    takeIdent t = case t of
      d : ds -> if isIdentChar d then d : takeIdent ds else []
      [] -> []
    dropIdent t = case t of
      d : ds -> if isIdentChar d then dropIdent ds else t
      [] -> []

-- ---------------------------------------------------------------------------
-- Macros.
-- ---------------------------------------------------------------------------

-- | A macro definition.  Bodies are stored normalized: comments deleted,
-- whitespace runs collapsed to one space, edges trimmed.
data MacroDef
  = ObjectMacro !String
  | FuncMacro ![String] !Bool !String
    -- ^ Parameter names, whether @...@ variadics were present, body.
  deriving (Eq, Show)

type MacroEnv = [(String, MacroDef)]

-- | Delete @\/\* ... \*\/@ comments.  Unterminated comments are fatal,
-- matching the reference tool.  Strings and character literals shield
-- comment openers.
stripComments :: FilePath -> Integer -> String -> Either CppError String
stripComments file line = go
  where
    go s = case s of
      [] -> Right []
      '"' : _ ->
        case takeString s of
          (lit, rest) -> fmap (lit ++) (go rest)
      '\'' : _ ->
        case takeCharLitText s of
          Just (lit, rest) -> fmap (lit ++) (go rest)
          Nothing -> fmap ('\'' :) (go (drop 1 s))
      '/' : '*' : rest -> case skipComment rest of
        Nothing -> Left (CppError file line "unterminated /* comment")
        Just rest2 -> go rest2
      c : rest -> fmap (c :) (go rest)
    skipComment t = case t of
      [] -> Nothing
      '*' : '/' : rest -> Just rest
      _ : rest -> skipComment rest

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Text scanning here is input-linear: single-pass lexing with
-- difference-list (reversed) accumulation instead of left-nested
-- ('++') appends, one 'lines' split per file level instead of repeated
-- re-splits, fused call-argument lexing/splitting ('takeCallArgs',
-- the old 'splitArgs' re-scan is gone), a segment-based logical-line
-- join ('joinLogical' concatenates once per logical line instead of
-- re-copying the growing prefix per continuation), a single-pass
-- carriage-strip ('stripTrailingCR'), and a linear path fold
-- ('canonPath').  The macro environment stays an association list:
-- its size is bounded by @-D@\/@-U@\/@#define@ count, not input size,
-- so lookups are O(defines) while every input-size-dependent loop is
-- O(N) time in O(1) amortized extra space ('sortOn' is O(N log N)
-- only where sorting occurs).  Expansion output, linemarkers, and
-- every refusal are byte-identical.  The sibling B3 notes live in
-- 'NativeUnlit' (slice contract), 'HsCppCacheKey' (strict block
-- folds), 'FrontendProducer' (sort-based duplicate check),
-- 'FrontendExecBinding' (single-pass shebang scan), and
-- 'FrontendWrapperSupport'\/'FrontendLinkerSupport' (fused
-- single-pass site collection).
--
-- | Take a @\"...\"@ string literal (escapes honoured).  An unterminated
-- string runs to end of line, matching the reference tool's recovery.
-- The literal accumulates reversed and is reversed once
-- (linear; the old left-nested appends re-copied it per character).
-- See Note [B3 JSTG Frontend Perf].
takeString :: String -> (String, String)
takeString s = case s of
  '"' : rest -> case go ['"'] rest of
    (revLit, rest2) -> (reverse revLit, rest2)
  _ -> ("", s)
  where
    go acc t = case t of
      [] -> (acc, [])
      '\\' : d : ds -> go (d : '\\' : acc) ds
      '"' : ds -> ('"' : acc, ds)
      d : ds -> go (d : acc) ds

-- | Take a @\'..\'@ character literal when one opens here.  Accepts one
-- or more content characters (so @\'ab\'@ multichar constants work);
-- a lone tick (as in @f'@) is not a literal and yields 'Nothing'.
-- Reversed accumulation, reversed once (linear).
-- See Note [B3 JSTG Frontend Perf].
takeCharLitText :: String -> Maybe (String, String)
takeCharLitText s = case s of
  '\'' : rest -> case rest of
    [] -> Nothing
    _ -> case lexContent ['\''] rest of
      Just (revLit, rest2) -> Just (reverse revLit, rest2)
      Nothing -> Nothing
  _ -> Nothing
  where
    lexContent acc t = case t of
      [] -> Nothing
      '\'' : ds -> Just ('\'' : acc, ds)
      '\\' : d : ds -> lexContent (d : '\\' : acc) ds
      '\\' : [] -> Nothing
      d : ds -> lexContent (d : acc) ds

-- | Normalize a macro body: delete comments, collapse whitespace, trim.
normalizeBody :: FilePath -> Integer -> String -> Either CppError String
normalizeBody file line body = do
  stripped <- stripComments file line body
  Right (trimBody (collapseRuns stripped))
  where
    collapseRuns t = case t of
      [] -> []
      '"' : _ ->
        let (lit, rest) = takeString t
        in lit ++ collapseRuns rest
      '\'' : _ -> case takeCharLitText t of
        Just (lit, rest) -> lit ++ collapseRuns rest
        Nothing -> '\'' : collapseRuns (drop 1 t)
      c : rest ->
        if isSpaceTab c || c == '\n'
          then ' ' : collapseRuns (dropWhile isSpaceTab (dropWhile (== '\n') rest))
          else c : collapseRuns rest
    trimBody u = reverse (trimL (reverse (trimL u)))
    trimL v = case v of
      c : rest -> if isSpaceTab c then trimL rest else v
      [] -> []

-- ---------------------------------------------------------------------------
-- Macro expansion on text lines.
-- ---------------------------------------------------------------------------

-- | Where an expansion happens (for @__LINE__@\/@__FILE__@ and errors).
data LineCtx = LineCtx
  { lcFile :: !FilePath
  , lcLine :: !Integer
  } deriving (Eq, Show)

-- | Expand all macros in one raw text line while deleting @\/\* ... \*\/@
-- comments.  Call detection (the @(@ immediately after a function-like
-- name) is decided on the raw text, so @F\/\*c\*\/ (1)@ is not a call
-- (See Note [Column-zero directives]).  Unterminated comments are fatal.
-- When the @defined@ operator is enabled (@#if@\/@#elif@ lines),
-- @defined FOO@ and @defined(FOO)@ expand to @1@\/@0@ without expanding
-- @FOO@ itself.
expandLineRaw :: MacroEnv -> [String] -> LineCtx -> Bool -> String
              -> Either CppError String
expandLineRaw env painted ctx allowDefined = go
  where
    bad msg = Left (CppError (lcFile ctx) (lcLine ctx) msg)
    go t = case t of
      [] -> Right []
      '/' : '*' : rest -> case skipComment rest of
        Nothing -> bad "unterminated /* comment"
        Just rest2 -> go rest2
      '"' : _ ->
        let (lit, rest) = takeString t
        in fmap (lit ++) (go rest)
      '\'' : _ -> case takeCharLitText t of
        Just (lit, rest) -> fmap (lit ++) (go rest)
        Nothing -> fmap ('\'' :) (go (drop 1 t))
      c : rest ->
        if isIdentStart c
          then expandName (c : takeName rest) (dropName rest)
          else fmap (c :) (go rest)
      where
        takeName u = case u of
          d : ds -> if isIdentChar d then d : takeName ds else []
          [] -> []
        dropName u = case u of
          d : ds -> if isIdentChar d then dropName ds else u
          [] -> []
    skipComment u = case u of
      [] -> Nothing
      '*' : '/' : rest -> Just rest
      _ : rest -> skipComment rest
    expandName name after
      | allowDefined && name == "defined" = expandDefined after
      | name == "__LINE__" = fmap (show (lcLine ctx) ++) (go after)
      | name == "__FILE__" = fmap (show (lcFile ctx) ++) (go after)
      | name `elem` painted = fmap (name ++) (go after)
      | otherwise = case assocLookup name env of
          Nothing -> fmap (name ++) (go after)
          Just (ObjectMacro body) -> do
            -- Blue paint covers the replacement only: trailing text
            -- is a fresh invocation site, so a repeated use of the
            -- same macro on one line still expands.
            expBody <- expandLineRaw env (name : painted) ctx allowDefined
              body
            fmap (expBody ++) (go after)
          Just (FuncMacro params variadic body) -> case after of
            '(' : rest -> do
              (args, closing) <- takeCallArgs ctx rest
              let actual = if null params && args == [""] then [] else args
              if not variadic && length actual /= length params
                then bad "wrong number of arguments in macro invocation"
                else if length actual < length params
                  then bad "too few arguments provided to function-like macro invocation"
                  else do
                    bound <- mapM expandArg (bindParams params variadic actual)
                    substituted <- substBody ctx bound body
                    -- Blue paint covers the substituted body only:
                    -- the text after the call is a fresh site.
                    expSub <- expandLineRaw env (name : painted) ctx
                      allowDefined substituted
                    fmap (expSub ++) (go closing)
            _ -> fmap (name ++) (go after)
    expandArg (pname, arg) = do
      expanded <- expandLineRaw env painted ctx allowDefined arg
      Right (pname, expanded)
    bindParams params variadic args =
      zipNames params args ++ variadicBinding
      where
        zipNames [] _ = []
        zipNames _ [] = []
        zipNames (p : ps) (a : as) = (p, a) : zipNames ps as
        extra = drop (length params) args
        variadicBinding =
          if variadic then [("__VA_ARGS__", intercalate "," extra)] else []
    expandDefined after =
      let u = skipSpaces after
      in case u of
        '(' : rest ->
          let v = skipSpaces rest
          in case parseName v of
            Nothing -> bad "macro name must be an identifier"
            Just (mname, mrest) -> case skipSpaces mrest of
              ')' : closing ->
                fmap ((if isDefined mname then "1" else "0") ++) (go closing)
              _ -> bad "missing ) after defined"
        _ -> case parseName u of
          Nothing -> bad "macro name must be an identifier"
          Just (mname, mrest) ->
            fmap ((if isDefined mname then "1" else "0") ++) (go mrest)
    isDefined mname = case assocLookup mname env of
      Nothing -> False
      Just _ -> True

-- | Take a call's argument list: scan from just after the opening
-- paren, honouring strings, character literals and nesting, splitting
-- on top-level commas in the same pass, and return the split argument
-- list plus the remainder after the closing paren.  Comments are
-- deleted (matching normalization of macro bodies).  The current
-- argument accumulates reversed and completed arguments accumulate
-- reversed (linear); the old shape appended per character and then
-- re-scanned the whole inner text in 'splitArgs'.  Empty parens @()@
-- still yield one empty argument.  See Note [B3 JSTG Frontend Perf].
takeCallArgs :: LineCtx -> String -> Either CppError ([String], String)
takeCallArgs ctx = go (0 :: Int) [] []
  where
    bad msg = Left (CppError (lcFile ctx) (lcLine ctx) msg)
    go :: Int -> [String] -> String -> String -> Either CppError ([String], String)
    go depth done cur t = case t of
      [] -> bad "unterminated macro invocation"
      '/' : '*' : rest -> case skipComment rest of
        Nothing -> bad "unterminated /* comment"
        Just rest2 -> go depth done cur rest2
      '"' : _ ->
        let (lit, rest) = takeString t
        in go depth done (reverse lit ++ cur) rest
      '\'' : _ -> case takeCharLitText t of
        Just (lit, rest) -> go depth done (reverse lit ++ cur) rest
        Nothing -> go depth done ('\'' : cur) (drop 1 t)
      '(' : rest -> go (depth + 1) done ('(' : cur) rest
      ')' : rest ->
        if depth == 0
          then Right (reverse (reverse cur : done), rest)
          else go (depth - 1) done (')' : cur) rest
      ',' : rest ->
        if depth == 0
          then go depth (reverse cur : done) [] rest
          else go depth done (',' : cur) rest
      c : rest -> go depth done (c : cur) rest
    skipComment u = case u of
      [] -> Nothing
      '*' : '/' : rest -> Just rest
      _ : rest -> skipComment rest

-- | Substitute bound parameters into a function body, honouring strings
-- and character literals, with entry-spacing padding
-- (See Note [Traditional entry spacing]): a space is appended after the
-- argument when the next body character is @+ - . /@, and prepended when
-- the previous body character is @.@ or would otherwise merge with the
-- argument's first character into @\/\/@, @\/\*@, @--@ or @++@.
substBody :: LineCtx -> [(String, String)] -> String -> Either CppError String
substBody _ bound = go Nothing
  where
    go _ [] = Right []
    go prev t = case t of
      '"' : _ ->
        let (lit, rest) = takeString t
        in fmap (lit ++) (go (litLast lit prev) rest)
      '\'' : _ -> case takeCharLitText t of
        Just (lit, rest) -> fmap (lit ++) (go (litLast lit prev) rest)
        Nothing -> fmap ('\'' :) (go (Just '\'') (drop 1 t))
      c : rest ->
        if isIdentStart c
          then substName prev (c : takeName rest) (dropName rest)
          else fmap (c :) (go (Just c) rest)
      where
        takeName u = case u of
          d : ds -> if isIdentChar d then d : takeName ds else []
          [] -> []
        dropName u = case u of
          d : ds -> if isIdentChar d then dropName ds else u
          [] -> []
    litLast lit fallback = case lit of
      [] -> fallback
      _ -> Just (lastChar lit)
    lastChar s = case reverse s of
      c : _ -> c
      [] -> ' '
    substName prev name after = case assocLookup name bound of
      Nothing -> fmap (name ++) (go (Just (nameLast name)) after)
      Just arg -> do
        let leftPad = prePad prev arg
            rightPad = postPad (argLastChar arg) after
        fmap ((leftPad ++ arg ++ rightPad) ++) (go (argLast arg after) after)
      where
        nameLast n = lastChar n
        argLastChar a = case reverse a of
          c : _ -> Just c
          [] -> Nothing
        argLast a rest = case reverse a of
          c : _ -> Just c
          [] -> case rest of
            c : _ -> Just c
            [] -> Nothing
    -- A space follows the argument when the next body character is one
    -- of @+ - .@ unconditionally, or when it is @/@ and would merge
    -- with a trailing @/@ or @*@ into @\/\/@ or @\/\*@ (verified
    -- against @a/@ with @x@ versus @x/@).
    postPad trailing after = case after of
      c : _ ->
        if c == '+' || c == '-' || c == '.'
          then " "
          else if c == '/'
            then case trailing of
              Just '/' -> " "
              Just '*' -> " "
              _ -> ""
            else ""
      [] -> ""
    -- A space precedes the argument after @.@ unconditionally, or when
    -- the previous body character would merge with a leading @/@, @*@,
    -- @-@ or @+@ into @\/\/@, @\/\*@, @--@ or @++@ (verified against
    -- @\/a@, @-a@, @+a@ with merging and plain arguments).
    prePad prev arg = case (prev, arg) of
      (Just '.', _) -> " "
      (Just p, f : _) ->
        if formsMerge p f then " " else ""
      _ -> ""
    formsMerge p f = (p == '/' && (f == '/' || f == '*'))
      || (p == '-' && f == '-')
      || (p == '+' && f == '+')

-- ---------------------------------------------------------------------------
-- #if expression evaluation.
-- ---------------------------------------------------------------------------

-- | Tokens of a preprocessed @#if@ expression.  Expansion (including
-- @defined@) already happened; undefined identifiers became @0@ and
-- empty expansions are a parse error here, matching the reference tool.
data IfTok
  = TokNum !Integer
  | TokOp !String
  | TokLParen
  | TokRParen
  | TokQMark
  | TokColon
  deriving (Eq, Show)

-- | Tokenize an expanded @#if@ expression.  String literals, floating
-- point and malformed numbers are fatal, matching the reference tool.
tokenizeIf :: LineCtx -> String -> Either CppError [IfTok]
tokenizeIf ctx = go . skipSpaces
  where
    bad msg = Left (CppError (lcFile ctx) (lcLine ctx) msg)
    go t = case t of
      [] -> Right []
      '(' : rest -> fmap (TokLParen :) (go (skipSpaces rest))
      ')' : rest -> fmap (TokRParen :) (go (skipSpaces rest))
      '?' : rest -> fmap (TokQMark :) (go (skipSpaces rest))
      ':' : rest -> fmap (TokColon :) (go (skipSpaces rest))
      '"' : _ -> bad "string literal in preprocessor expression"
      '\'' : _ -> case parseCharConst t of
        Nothing -> bad "missing terminating ' character"
        Just (val, rest) -> fmap (TokNum val :) (go (skipSpaces rest))
      c : rest ->
        if isDigit c
          then do
            (val, rest2) <- parseIfNumber ctx (c : rest)
            fmap (TokNum val :) (go (skipSpaces rest2))
          else if isIdentStart c
            then fmap (TokNum 0 :) (go (skipSpaces (skipName rest)))
            else case matchOp t of
              Just (op, rest2) -> fmap (TokOp op :) (go (skipSpaces rest2))
              Nothing -> bad ("invalid token in preprocessor expression: " ++ take 1 t)
    skipName u = case u of
      d : ds -> if isIdentChar d then skipName ds else u
      [] -> []
    matchOp u = case u of
      '<' : '<' : rest -> Just ("<<", rest)
      '>' : '>' : rest -> Just (">>", rest)
      '=' : '=' : rest -> Just ("==", rest)
      '!' : '=' : rest -> Just ("!=", rest)
      '<' : '=' : rest -> Just ("<=", rest)
      '>' : '=' : rest -> Just (">=", rest)
      '&' : '&' : rest -> Just ("&&", rest)
      '|' : '|' : rest -> Just ("||", rest)
      c : rest ->
        if c == '+' || c == '-' || c == '*' || c == '/' || c == '%'
          || c == '<' || c == '>' || c == '&' || c == '|' || c == '^'
          || c == '!' || c == '~'
          then Just ([c], rest)
          else Nothing
      [] -> Nothing

-- | Parse a preprocessor integer literal (decimal, octal, @0x@ hex,
-- @0b@ binary) with @uUlL@ suffixes.  Floats are fatal.  Every refusal
-- carries the directive coordinates: a past revision reported @""@ and
-- line @0@ here, sending users to a file that does not exist.
parseIfNumber :: LineCtx -> String -> Either CppError (Integer, String)
parseIfNumber ctx s = case s of
  '0' : 'x' : rest -> hexNum rest 0 False
  '0' : 'X' : rest -> hexNum rest 0 False
  '0' : 'b' : rest -> binNum rest 0 False
  '0' : 'B' : rest -> binNum rest 0 False
  '0' : _ -> octNum s 0 False
  _ -> decNum s 0 False
  where
    bad = Left (CppError (lcFile ctx) (lcLine ctx) "invalid integer constant")
    badFloat = Left (CppError (lcFile ctx) (lcLine ctx) "floating point literal in preprocessor expression")
    octNum t acc seen = case t of
      d : ds ->
        if d >= '0' && d <= '7'
          then octNum ds (acc * 8 + toInteger (ord d - ord '0')) True
          else if d == '8' || d == '9'
            then bad
            else if d == '.' || d == 'e' || d == 'E' || d == 'p' || d == 'P'
              then badFloat
              else if seen then checkSuffix t acc else bad
      [] -> if seen then checkSuffix t acc else bad
    hexNum t acc seen = case t of
      d : ds ->
        if isHexDigit d
          then hexNum ds (acc * 16 + toInteger (hexVal d)) True
          else if d == '.' || d == 'p' || d == 'P'
            then badFloat
            else if seen then checkSuffix t acc else bad
      [] -> if seen then checkSuffix t acc else bad
    binNum t acc seen = case t of
      d : ds ->
        if d == '0' || d == '1'
          then binNum ds (acc * 2 + toInteger (ord d - ord '0')) True
          else if seen then checkSuffix t acc else bad
      [] -> if seen then checkSuffix t acc else bad
    decNum t acc seen = case t of
      d : ds ->
        if isDigit d
          then decNum ds (acc * 10 + toInteger (ord d - ord '0')) True
          else if d == '.' || d == 'e' || d == 'E' || d == 'p' || d == 'P'
            then badFloat
            else if seen then checkSuffix t acc else bad
      [] -> if seen then checkSuffix t acc else bad
    checkSuffix t acc = case stripSuffix t of
      Just rest -> Right (acc, rest)
      Nothing -> Left (CppError (lcFile ctx) (lcLine ctx) "invalid suffix on integer constant")
    stripSuffix t =
      let (uCount, lCount, rest) = countSuffix t 0 0
      in if uCount <= 1 && lCount <= 2 then Just rest else Nothing
    countSuffix :: String -> Int -> Int -> (Int, Int, String)
    countSuffix t u l = case t of
      c : rest ->
        if c == 'u' || c == 'U'
          then countSuffix rest (u + 1) l
          else if c == 'l' || c == 'L'
            then countSuffix rest u (l + 1)
            else (u, l, t)
      [] -> (u, l, [])
    isHexDigit d = isDigit d || (d >= 'a' && d <= 'f') || (d >= 'A' && d <= 'F')
    hexVal d
      | isDigit d = ord d - ord '0'
      | d >= 'a' && d <= 'f' = ord d - ord 'a' + 10
      | otherwise = ord d - ord 'A' + 10

-- | Parse a character constant starting at the opening quote.  Handles
-- simple escapes, octal (@\\0..\\777@), hex (@\\x..@), @\\u@ and @\\U@.
-- Multiple characters fold base 256 (@\'ab\'@ is @0x6162@).
parseCharConst :: String -> Maybe (Integer, String)
parseCharConst s = case s of
  '\'' : rest -> lexChars rest 0 False
  _ -> Nothing
  where
    lexChars :: String -> Integer -> Bool -> Maybe (Integer, String)
    lexChars t acc got = case t of
      [] -> Nothing
      '\'' : ds -> if got then Just (acc, ds) else Nothing
      '\\' : ds -> case lexEscape ds of
        Nothing -> Nothing
        Just (val, rest) -> lexChars rest (acc * 256 + val) True
      d : ds ->
        if d == '\n'
          then Nothing
          else lexChars ds (acc * 256 + toInteger (ord d)) True
    lexEscape :: String -> Maybe (Integer, String)
    lexEscape t = case t of
      [] -> Nothing
      'n' : ds -> Just (10, ds)
      't' : ds -> Just (9, ds)
      'r' : ds -> Just (13, ds)
      'b' : ds -> Just (8, ds)
      'f' : ds -> Just (12, ds)
      'v' : ds -> Just (11, ds)
      'a' : ds -> Just (7, ds)
      '\\' : ds -> Just (92, ds)
      '\'' : ds -> Just (39, ds)
      '"' : ds -> Just (34, ds)
      '?' : ds -> Just (63, ds)
      '0' : ds -> lexOctal ds 0 2
      '1' : ds -> lexOctal ds 1 2
      '2' : ds -> lexOctal ds 2 2
      '3' : ds -> lexOctal ds 3 2
      '4' : ds -> lexOctal ds 4 2
      '5' : ds -> lexOctal ds 5 2
      '6' : ds -> lexOctal ds 6 2
      '7' : ds -> lexOctal ds 7 2
      'x' : ds -> lexHex ds 0 False
      'u' : ds -> lexFixedHex ds 0 4
      'U' : ds -> lexFixedHex ds 0 8
      _ -> Nothing
    lexOctal :: String -> Integer -> Int -> Maybe (Integer, String)
    lexOctal t acc left = case t of
      d : ds ->
        if d >= '0' && d <= '7' && left > 0
          then lexOctal ds (acc * 8 + toInteger (ord d - ord '0')) (left - 1)
          else Just (acc, t)
      [] -> Just (acc, [])
    lexHex :: String -> Integer -> Bool -> Maybe (Integer, String)
    lexHex t acc got = case t of
      d : ds ->
        if isHexDigit d
          then lexHex ds (acc * 16 + toInteger (hexVal d)) True
          else if got then Just (acc, t) else Nothing
      [] -> if got then Just (acc, []) else Nothing
    lexFixedHex :: String -> Integer -> Int -> Maybe (Integer, String)
    lexFixedHex t acc left =
      if left == 0
        then Just (acc, t)
        else case t of
          d : ds ->
            if isHexDigit d
              then lexFixedHex ds (acc * 16 + toInteger (hexVal d)) (left - 1)
              else Nothing
          [] -> Nothing
    isHexDigit d = isDigit d || (d >= 'a' && d <= 'f') || (d >= 'A' && d <= 'F')
    hexVal d
      | isDigit d = ord d - ord '0'
      | d >= 'a' && d <= 'f' = ord d - ord 'a' + 10
      | otherwise = ord d - ord 'A' + 10

-- | Evaluate a tokenized @#if@ expression (C precedence, @?:@ included).
-- Division and remainder by zero and negative shifts are fatal.
evalIfToks :: LineCtx -> [IfTok] -> Either CppError Integer
evalIfToks ctx toks = do
  (val, rest) <- parseTernary toks
  case rest of
    [] -> Right val
    _ -> Left (CppError (lcFile ctx) (lcLine ctx) "extra tokens in #if expression")
  where
    bad msg = Left (CppError (lcFile ctx) (lcLine ctx) msg)
    parseTernary t = do
      (cond, rest) <- parseOr t
      case rest of
        TokQMark : rest2 -> do
          (yes, rest3) <- parseTernary rest2
          case rest3 of
            TokColon : rest4 -> do
              (no, rest5) <- parseTernary rest4
              Right (if cond /= 0 then yes else no, rest5)
            _ -> bad "missing : in conditional expression"
        _ -> Right (cond, rest)
    parseOr = parseBinary parseAnd ["||"]
    parseAnd = parseBinary parseBitOr ["&&"]
    parseBitOr = parseBinary parseBitXor ["|"]
    parseBitXor = parseBinary parseBitAnd ["^"]
    parseBitAnd = parseBinary parseEq ["&"]
    parseEq = parseBinary parseRel ["==", "!="]
    parseRel = parseBinary parseShift ["<=", ">=", "<", ">"]
    parseShift = parseBinary parseAdd ["<<", ">>"]
    parseAdd = parseBinary parseMul ["+", "-"]
    parseMul = parseBinary parseUnary ["*", "/", "%"]
    parseBinary sub ops t = do
      (lhs, rest) <- sub t
      loop lhs rest
      where
        loop acc u = case u of
          TokOp op : rest ->
            if op `elem` ops
              then do
                (rhs, rest2) <- sub rest
                applied <- applyOp op acc rhs
                loop applied rest2
              else Right (acc, u)
          _ -> Right (acc, u)
    applyOp op lhs rhs = case op of
      "||" -> Right (if lhs /= 0 || rhs /= 0 then 1 else 0)
      "&&" -> Right (if lhs /= 0 && rhs /= 0 then 1 else 0)
      "|" -> Right (lhs .|. rhs)
      "^" -> Right (lhs `xorInt` rhs)
      "&" -> Right (lhs .&. rhs)
      "==" -> Right (if lhs == rhs then 1 else 0)
      "!=" -> Right (if lhs /= rhs then 1 else 0)
      "<" -> Right (if lhs < rhs then 1 else 0)
      "<=" -> Right (if lhs <= rhs then 1 else 0)
      ">" -> Right (if lhs > rhs then 1 else 0)
      ">=" -> Right (if lhs >= rhs then 1 else 0)
      "<<" -> shiftL lhs rhs
      ">>" -> shiftR lhs rhs
      "+" -> Right (lhs + rhs)
      "-" -> Right (lhs - rhs)
      "*" -> Right (lhs * rhs)
      "/" ->
        if rhs == 0
          then bad "division by zero in preprocessor expression"
          else Right (lhs `quot` rhs)
      "%" ->
        if rhs == 0
          then bad "remainder by zero in preprocessor expression"
          else Right (lhs `rem` rhs)
      _ -> bad ("unknown operator: " ++ op)
    shiftL lhs rhs =
      if rhs < 0
        then bad "negative shift in preprocessor expression"
        else Right (lhs * (2 ^ rhs))
    shiftR lhs rhs =
      if rhs < 0
        then bad "negative shift in preprocessor expression"
        else Right (lhs `div` (2 ^ rhs))
    parseUnary t = case t of
      TokOp "!" : rest -> do
        (val, rest2) <- parseUnary rest
        Right (if val == 0 then 1 else 0, rest2)
      TokOp "~" : rest -> do
        (val, rest2) <- parseUnary rest
        Right (complementInt val, rest2)
      TokOp "-" : rest -> do
        (val, rest2) <- parseUnary rest
        Right (negate val, rest2)
      TokOp "+" : rest -> parseUnary rest
      TokLParen : rest -> do
        (val, rest2) <- parseTernary rest
        case rest2 of
          TokRParen : rest3 -> Right (val, rest3)
          _ -> bad "missing ) in preprocessor expression"
      TokNum val : rest -> Right (val, rest)
      _ -> bad "expected value in expression"

-- | Two's-complement infinite-precision bitwise operations on
-- 'Integer' come from "Data.Bits" and match C wraparound for @&@, @|@,
-- @^@ and @~@ (including @~0 == -1@).
xorInt :: Integer -> Integer -> Integer
xorInt = xor

complementInt :: Integer -> Integer
complementInt = complement

-- ---------------------------------------------------------------------------
-- Logical lines (backslash joins and comment continuations).
-- ---------------------------------------------------------------------------

-- | One logical line: first and last physical line numbers plus text.
-- Backslash-newline joins are deleted; comment-continuation joins keep
-- the newline (it vanishes with the comment or collapses in bodies).
data LogicalLine = LogicalLine
  { llStart :: !Int
  , llEnd :: !Int
  , llText :: !String
  } deriving (Eq, Show)

-- | Build logical lines from physical lines (already CR-stripped).
-- Segments of one logical line accumulate on a reversed spine and
-- concatenate once (linear); the old shape re-copied the growing
-- prefix per continuation.  See Note [B3 JSTG Frontend Perf].
joinLogical :: [String] -> [LogicalLine]
joinLogical phys = go 1 phys
  where
    go _ [] = []
    go n (l : ls) =
      let (revSegs, used, rest) = backslashChain [l] ls 0
          (text, used2, rest2) = comment (concat (reverse revSegs)) rest used
      in LogicalLine n (n + used2) text : go (n + used2 + 1) rest2
    -- Greedy backslash chain: every consumed line ending in an odd run
    -- of trailing backslashes loses its last one and joins the next
    -- line directly (no separator).  Only the newest segment is ever
    -- inspected: an older segment never regains a trailing backslash,
    -- so each physical line is scanned once.
    backslashChain revSegs extra used = case revSegs of
      (cur : older) -> case splitBackslash cur of
        (pre, True) -> case extra of
          [] -> (pre : older, used, [])
          nxt : rst -> backslashChain (nxt : pre : older) rst (used + 1)
        (_, False) -> (revSegs, used, extra)
      [] -> (revSegs, used, extra)
    splitBackslash l =
      let revCount = countTrail (reverse l) 0
      in if odd revCount
        then (reverse (drop 1 (reverse l)), True)
        else (l, False)
    countTrail :: String -> Int -> Int
    countTrail t c = case t of
      '\\' : ds -> countTrail ds (c + 1)
      _ -> c
    -- A line ending inside a block comment continues on the next line
    -- (the newline is kept; it vanishes with the comment).
    comment cur extra used =
      if endsInComment cur
        then case extra of
          [] -> (cur, used, [])
          nxt : rst -> comment (cur ++ "\n" ++ nxt) rst (used + 1)
        else (cur, used, extra)
    endsInComment = scan False False
      where
        scan _ _ [] = False
        scan inStr inCom t
          | inCom = case t of
              '*' : '/' : ds -> scan False False ds
              _ : ds -> scan False True ds
          | otherwise = case t of
              '"' : ds ->
                let (_, rest) = takeString ('"' : ds)
                in scan False False rest
              '\'' : ds -> case takeCharLitText ('\'' : ds) of
                Just (_, rest) -> scan False False rest
                Nothing -> scan False False ds
              '/' : '*' : ds -> scan False True ds
              _ : ds -> scan inStr False ds

-- | Drop the empty line implied by a trailing newline when the file's
-- last real line is a directive that emits no marker.  The reference
-- tool emits no output span for it (verified against
-- @clang -E -undef -traditional@ across directive kinds), while a
-- trailing newline after content, or after the marker-emitting
-- @#line@\/@#include@\/@#import@ directives, keeps its blank line.
-- See Note [Linemarker emission].
dropTrailingPhantom :: [LogicalLine] -> [LogicalLine]
dropTrailingPhantom lls = case reverse lls of
  lastLL : prevLL : rest ->
    if null (llText lastLL) && isBareDirective (llText prevLL)
      then reverse (prevLL : rest)
      else lls
  _ -> lls
  where
    isBareDirective t = case t of
      '#' : rest -> case directiveWord rest of
        ("line", _) -> False
        ("include", _) -> False
        ("import", _) -> False
        ("", _) -> False
        _ -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- Directives.
-- ---------------------------------------------------------------------------

-- | Evaluate an @#if@\/@#elif@ expression: expand (with @defined@),
-- tokenize, evaluate.  Empty expansion and evaluation failures are
-- fatal, matching the reference tool.
evalIfExpr :: MacroEnv -> LineCtx -> String -> Either CppError Bool
evalIfExpr env ctx raw = do
  expanded <- expandLineRaw env [] ctx True raw
  case skipSpaces expanded of
    [] -> Left (CppError (lcFile ctx) (lcLine ctx) "expected value in expression")
    _ -> do
      toks <- tokenizeIf ctx expanded
      val <- evalIfToks ctx toks
      Right (val /= 0)

-- ---------------------------------------------------------------------------
-- Processor state and file loop.
-- ---------------------------------------------------------------------------

-- | One conditional frame.
data CondFrame = CondFrame
  { cfOuter :: !Bool
    -- ^ Whether all enclosing frames are active.
  , cfTaken :: !Bool
    -- ^ Whether some branch of this group was taken.
  , cfSawElse :: !Bool
    -- ^ Whether @#else@ was seen.
  , cfActive :: !Bool
    -- ^ Whether this branch currently emits.
  } deriving (Eq, Show)

-- | Whole-run processor state.
data ProcState = ProcState
  { psMacros :: !MacroEnv
  , psOnce :: ![FilePath]
    -- ^ Canonical paths covered by @#pragma once@ or @#import@.
  , psSeen :: ![FilePath]
    -- ^ Canonical paths of every entered file: a repeated @#import@
    -- of an already included file is a blank span.
  , psTrail :: !Integer
    -- ^ Length of the current trailing run of collapsible blanks
    -- (directive and skipped blanks; content and markers reset it).
    -- At file end the run collapses to a single blank.
  , psPrevHash :: !Bool
    -- ^ Whether the previously emitted output line starts with @#@
    -- (a linemarker or a verbatim echo): a marker-emitting directive
    -- then skips its own blank span.
  , psRunPrevHash :: !Bool
    -- ^ Whether the output line preceding the current collapsible-blank
    -- run starts with @#@.  Set at every non-blank emission (content
    -- clears it, markers and echoes set it) and never touched by blank
    -- emissions, so a long-run flush ('flushRun') knows whether the
    -- collapsed run keeps one blank (preceded by content) or none
    -- (preceded by a marker).  See Note [Linemarker emission].
  , psStack :: ![FilePath]
    -- ^ Canonical paths of open files (cycle detection).
  , psOut :: !([String] -> [String])
    -- ^ Emitted output lines (difference list).
  , psExpectedFile :: !FilePath
  , psExpectedLine :: !Integer
  , psCurFile :: !FilePath
    -- ^ Display path of the file being processed.
  , psCurCanon :: !FilePath
    -- ^ Canonical path of the file being processed.
  , psCurLine :: !Integer
    -- ^ Coordinates of the next line (renamed by @#line@).
  }

-- | Append output lines.
emitLines :: [String] -> ProcState -> ProcState
emitLines ls st = st { psOut = psOut st . (ls ++) }

-- | Collapse a trailing run of collapsible blanks to a single blank
-- at file end.  The reference tool emits one blank line for a whole
-- trailing run of directive blanks (verified against
-- @clang -E -undef -traditional@); content blanks never collapse, so
-- only the counter decides.  See Note [Linemarker emission].
collapseTrail :: ProcState -> ProcState
collapseTrail st =
  let n = psTrail st
  in if n >= 2
    then case psOut st [] of
      out ->
        let keep = length out - fromInteger (n - 1)
        in st { psOut = (take keep out ++), psTrail = 1 }
    else st

-- | Threshold (in collapsible-blank output lines) at which the reference
-- tool collapses a blank run with a resync marker instead of passing it
-- through 1:1.  Verified against @clang -E -undef -traditional@
-- (Apple clang 21): 8 skipped lines stay verbatim, 9 collapse.
-- See Note [Linemarker emission].
resyncThreshold :: Integer
resyncThreshold = 9

-- | Flush a long collapsible-blank run before a non-blank emission.
-- When the trailing run ('psTrail') reaches 'resyncThreshold', trim the
-- already-emitted blanks down to one blank iff the line preceding the
-- run is content ('psRunPrevHash' clear), else none, and — unless the
-- upcoming emission is itself a coordinate-setting @#line@\/GNU marker
-- (which supersedes the resync) — append a @# N "file"@ resync marker
-- naming the upcoming coordinates.  Returns the state with the run
-- consumed (and 'psPrevHash' set, so the pending emission adds no
-- blank span of its own).  Short runs pass through untouched.
-- See Note [Linemarker emission].
flushRun :: Bool -> FilePath -> Integer -> ProcState -> ProcState
flushRun allowResync file line st =
  if psTrail st >= resyncThreshold
    then case psOut st [] of
      out ->
        let n = psTrail st
            keep = length out - fromInteger n
            pre = take keep out
            collapseBlank = if psRunPrevHash st then [] else [""]
            resync =
              if allowResync
                then ["# " ++ show line ++ " \"" ++ file ++ "\""]
                else []
        in st
          { psOut = ((pre ++ collapseBlank ++ resync) ++)
          , psTrail = 0
          , psPrevHash = True
          , psRunPrevHash = True
          }
    else st

-- | Whether every frame on the stack is active.
allActive :: [CondFrame] -> Bool
allActive frames = case frames of
  [] -> True
  f : rest -> cfActive f && allActive rest

-- | Consume @-D@\/@-U@ flags in order into an environment.  Bodies are
-- normalized exactly like in-file @#define@ bodies.  A bare @-DNAME@
-- defines @1@; @NAME(params)=replacement@ defines a function-like macro.
applyFlags :: FilePath -> [CppFlag] -> MacroEnv -> Either CppError MacroEnv
applyFlags file flags env = case flags of
  [] -> Right env
  CppDefine raw : rest -> do
    (name, def) <- parseDefineArg file raw
    applyFlags file rest (assocInsert name def env)
  CppUndef name : rest ->
    applyFlags file rest (assocDelete name env)

-- | Parse one @-D@ argument: @NAME@, @NAME=body@, or
-- @NAME(params)=replacement@ (for @MIN_VERSION_*@-style macros).
-- Splitting on the first @=@ is safe: parameter lists never contain it.
parseDefineArg :: FilePath -> String -> Either CppError (String, MacroDef)
parseDefineArg file raw =
  let (namePart, eqBody) = break (== '=') raw
  in case eqBody of
    [] -> case parseName namePart of
      Just (name, "") -> Right (name, ObjectMacro "1")
      _ -> Left (CppError file 0 "bad -D flag: macro name missing")
    _ : body -> parseDefine file 0 (namePart ++ " " ++ body)

-- ---------------------------------------------------------------------------
-- Directive dispatch.
-- ---------------------------------------------------------------------------

-- | Process one logical line.  Returns the updated state and frames.
-- Emitted output (blanks, content, markers) is appended to the state.
processLine
  :: CppConfig
  -> FilePath
  -> LogicalLine
  -> ProcState
  -> [CondFrame]
  -> IO (Either CppError (ProcState, [CondFrame]))
processLine config baseDir ll st frames =
  let file = psCurFile st
      ctx = LineCtx file (psCurLine st)
  in case llText ll of
    '#' : rest ->
      if active
        then processDirective config baseDir ll blanks st frames rest
        else return (processSkipped ll blanks st frames rest)
    _ ->
      if active
        then return (processContent st frames ctx (llText ll))
        else return (Right (advancePast st, frames))
  where
    active = allActive frames
    spanN = llEnd ll - llStart ll + 1
    blanks = replicate spanN ""
    advancePast st2 = (emitLines blanks st2)
      { psCurLine = psCurLine st2 + toInteger spanN
      , psExpectedLine = psExpectedLine st2 + toInteger spanN
      , psTrail = psTrail st2 + toInteger spanN
      , psPrevHash = False
      }
    processContent st2 frames2 ctx2 text = case expandLineRaw
      (psMacros st2) [] ctx2 False text of
      Left err -> Left err
      Right expanded ->
        -- A long collapsible-blank run collapses with a resync marker
        -- before content (See Note [Linemarker emission]); content then
        -- breaks the run.
        let stFlushed = flushRun True (psCurFile st2) (psCurLine st2) st2
            st3 = (emitLines ([expanded] ++ replicate (spanN - 1) "") stFlushed)
              { psCurLine = psCurLine st2 + toInteger spanN
              , psExpectedLine = psExpectedLine st2 + toInteger spanN
              , psTrail = 0
              , psPrevHash = False
              , psRunPrevHash = False
              }
        in Right (st3, frames2)

-- | Directives seen while the current group is inactive: only the
-- conditional stack moves (with @#elif@ evaluated exactly when the
-- frame's outer region is live and no branch was taken yet); every
-- other directive is a blank span.
processSkipped
  :: LogicalLine
  -> [String]
  -> ProcState
  -> [CondFrame]
  -> String
  -> Either CppError (ProcState, [CondFrame])
processSkipped ll blanks st frames rest =
  let file = psCurFile st
      line = toInteger (llStart ll)
      ctx = LineCtx file (psCurLine st)
  in case directiveWord rest of
    ("if", _) -> Right (advance st, CondFrame False False False False : frames)
    ("ifdef", _) -> Right (advance st, CondFrame False False False False : frames)
    ("ifndef", _) -> Right (advance st, CondFrame False False False False : frames)
    ("elif", expr) -> case frames of
      [] -> Left (CppError file line "#elif without #if")
      fr : rest2 ->
        if cfSawElse fr
          then Left (CppError file line "#elif after #else")
          else if cfOuter fr && not (cfTaken fr)
            then case evalIfExpr (psMacros st) ctx expr of
              Left err -> Left err
              -- A false @#elif@ takes nothing: later @#elif@ branches
              -- must still evaluate (the reference tool emits @c = 3@
              -- for @#if 0\/...\/@#elif 0\/...\/@#elif 1\/c = 3@).
              -- Recording taken unconditionally dropped those branches.
              Right cond -> Right
                ( advance st
                , CondFrame (cfOuter fr) cond False cond : rest2
                )
            else Right (advance st, frames)
    ("else", _) -> case frames of
      [] -> Left (CppError file line "#else without #if")
      fr : rest2 ->
        if cfSawElse fr
          then Left (CppError file line "#else after #else")
          else Right
            ( advance st
            , CondFrame (cfOuter fr) True True
                (cfOuter fr && not (cfTaken fr)) : rest2
            )
    ("endif", _) -> case frames of
      [] -> Left (CppError file line "#endif without #if")
      _ : rest2 -> Right (advance st, rest2)
    _ -> Right (advance st, frames)
  where
    advance st2 = (emitLines blanks st2)
      { psCurLine = psCurLine st2 + toInteger (llEnd ll - llStart ll + 1)
      , psExpectedLine = psExpectedLine st2 + toInteger (llEnd ll - llStart ll + 1)
      , psTrail = psTrail st2 + toInteger (llEnd ll - llStart ll + 1)
      , psPrevHash = False
      }

-- | Split a directive line into its word and remainder.
directiveWord :: String -> (String, String)
directiveWord rest =
  let u = skipSpaces rest
  in case parseName u of
    Just (word, after) -> (word, after)
    Nothing -> ("", u)

-- | Directives in a live region.
processDirective
  :: CppConfig
  -> FilePath
  -> LogicalLine
  -> [String]
  -> ProcState
  -> [CondFrame]
  -> String
  -> IO (Either CppError (ProcState, [CondFrame]))
processDirective config baseDir ll blanks st frames rest =
  let file = psCurFile st
      line = toInteger (llStart ll)
      ctx = LineCtx file (psCurLine st)
      spanN = llEnd ll - llStart ll + 1
      advance st2 = (emitLines blanks st2)
        { psCurLine = psCurLine st2 + toInteger spanN
        , psExpectedLine = psExpectedLine st2 + toInteger spanN
        , psTrail = psTrail st2 + toInteger spanN
        , psPrevHash = False
        }
  in case directiveWord rest of
    ("define", expr) -> case parseDefine file line expr of
      Left err -> return (Left err)
      Right (name, def) -> case assocLookup name (psMacros st) of
        Just old ->
          if old == def
            then return (Right (advance st, frames))
            else return (Right (advance st { psMacros = assocInsert name def (psMacros st) }, frames))
        Nothing ->
          return (Right (advance st { psMacros = assocInsert name def (psMacros st) }, frames))
    ("undef", expr) -> case parseName (skipSpaces expr) of
      Nothing -> return (Left (CppError file line "macro name missing"))
      Just (name, _) ->
        return (Right (advance st { psMacros = assocDelete name (psMacros st) }, frames))
    ("ifdef", expr) -> case parseName (skipSpaces expr) of
      Nothing -> return (Left (CppError file line "macro name missing"))
      Just (name, _) ->
        let cond = case assocLookup name (psMacros st) of
              Just _ -> True
              Nothing -> False
        in return (Right (advance st, CondFrame True cond False cond : frames))
    ("ifndef", expr) -> case parseName (skipSpaces expr) of
      Nothing -> return (Left (CppError file line "macro name missing"))
      Just (name, _) ->
        let cond = case assocLookup name (psMacros st) of
              Just _ -> False
              Nothing -> True
        in return (Right (advance st, CondFrame True cond False cond : frames))
    ("if", expr) -> case evalIfExpr (psMacros st) ctx expr of
      Left err -> return (Left err)
      Right cond ->
        return (Right (advance st, CondFrame True cond False cond : frames))
    ("elif", expr) -> case frames of
      [] -> return (Left (CppError file line "#elif without #if"))
      fr : rest2 ->
        if cfSawElse fr
          then return (Left (CppError file line "#elif after #else"))
          else if cfOuter fr && not (cfTaken fr)
            then case evalIfExpr (psMacros st) ctx expr of
              Left err -> return (Left err)
              -- As in the skipped region above: a false @#elif@
              -- evaluates but takes nothing, so later branches still
              -- evaluate.
              Right cond -> return (Right
                ( advance st
                , CondFrame (cfOuter fr) cond False cond : rest2
                ))
            else return (Right
              ( advance st
              , CondFrame (cfOuter fr) True (cfSawElse fr) False : rest2
              ))
    ("else", _) -> case frames of
      [] -> return (Left (CppError file line "#else without #if"))
      fr : rest2 ->
        if cfSawElse fr
          then return (Left (CppError file line "#else after #else"))
          else return (Right
            ( advance st
            , CondFrame (cfOuter fr) True True (cfOuter fr && not (cfTaken fr)) : rest2
            ))
    ("endif", _) -> case frames of
      [] -> return (Left (CppError file line "#endif without #if"))
      _ : rest2 -> return (Right (advance st, rest2))
    ("include", expr) -> doInclude config baseDir ll st frames expr False
    ("import", expr) -> doInclude config baseDir ll st frames expr True
    ("line", expr) -> case parseLineArgs (psCurFile st) line False expr of
      Left err -> return (Left err)
      Right (newLine, newFile, marker) ->
        -- A marker-emitting directive skips its own blank span when the
        -- previous output line already starts with @#@; the trailing
        -- span (if any) restarts the collapsible-blank run.  A long
        -- pending run collapses first, but the @#line@ marker itself
        -- supersedes the resync (See Note [Linemarker emission]).
        let stFlushed = flushRun False file (psCurLine st) st
            dirBlanks = if psPrevHash stFlushed then [] else replicate spanN ""
            st2 = (emitLines (dirBlanks
              ++ [marker] ++ replicate (spanN - 1) "") stFlushed)
              { psCurFile = newFile
              , psCurLine = newLine
              , psExpectedFile = newFile
              , psExpectedLine = newLine
              , psTrail = toInteger (spanN - 1)
              , psPrevHash = spanN <= 1
              , psRunPrevHash = True
              }
        in return (Right (st2, frames))
    ("error", expr) ->
      return (Left (CppError file line ("#error " ++ trimSpaces expr)))
    ("warning", _) -> return (Right (advance st, frames))
    ("pragma", expr) ->
      let st2 = case directiveWord expr of
            ("once", _) -> st { psOnce = psCurCanon st : psOnce st }
            _ -> st
      in return (Right (advance st2, frames))
    ("ident", expr) -> case skipSpaces expr of
      '"' : _ -> return (Right (advanceIdent st, frames))
      _ -> return (Left (CppError file line "invalid #ident directive"))
    ("sccs", expr) -> case takeQuoted (skipSpaces expr) of
      Just (str, _) ->
        return (Right (advanceSccs st str, frames))
      Nothing -> return (Left (CppError file line "invalid #sccs directive"))
    ("", u) ->
      if allSpaces u
        then return (Right (advance st, frames))
        else case parseLineArgs (psCurFile st) line True u of
          Left err -> return (Left err)
          Right (newLine, newFile, marker) ->
            -- A marker-emitting directive skips its own blank span when the
            -- previous output line already starts with @#@; the trailing
            -- span (if any) restarts the collapsible-blank run.  A long
            -- pending run collapses first, but the GNU marker itself
            -- supersedes the resync (See Note [Linemarker emission]).
            let stFlushed = flushRun False file (psCurLine st) st
                dirBlanks = if psPrevHash stFlushed then [] else replicate spanN ""
                st2 = (emitLines (dirBlanks
                  ++ [marker] ++ replicate (spanN - 1) "") stFlushed)
                  { psCurFile = newFile
                  , psCurLine = newLine
                  , psExpectedFile = newFile
                  , psExpectedLine = newLine
                  , psTrail = toInteger (spanN - 1)
                  , psPrevHash = spanN <= 1
                  , psRunPrevHash = True
                  }
            in return (Right (st2, frames))
    (word, _) -> return (Left (CppError file line ("invalid preprocessing directive: " ++ word)))
  where
    identSpan = llEnd ll - llStart ll + 1
    advanceIdent st2 =
      let stFlushed = flushRun True (psCurFile st2) (psCurLine st2) st2
      in (emitLines (llText ll : replicate (identSpan - 1) "") stFlushed)
        { psCurLine = psCurLine st2 + toInteger identSpan
        , psExpectedLine = psExpectedLine st2 + toInteger identSpan
        , psTrail = 0
        , psPrevHash = True
        , psRunPrevHash = True
        }
    advanceSccs st2 str =
      let stFlushed = flushRun True (psCurFile st2) (psCurLine st2) st2
      in (emitLines (("#ident " ++ str) : replicate (identSpan - 1) "") stFlushed)
        { psCurLine = psCurLine st2 + toInteger identSpan
        , psExpectedLine = psExpectedLine st2 + toInteger identSpan
        , psTrail = 0
        , psPrevHash = True
        , psRunPrevHash = True
        }
    allSpaces u = case u of
      [] -> True
      c : cs -> isSpaceTab c && allSpaces cs

-- | Parse @#line@ arguments and GNU @# N \"file\"@ markers.
-- Returns the marker text plus the newly set coordinates (the marker
-- states the following line's position, so the next line carries
-- the given number).
-- The GNU form keeps trailing flags verbatim (@# 42 \"f.hs\" 1@);
-- the @#line@ form drops them.
parseLineArgs
  :: FilePath -> Integer -> Bool -> String
  -> Either CppError (Integer, FilePath, String)
parseLineArgs curFile line isGnu rest =
  let u = skipSpaces rest
      (digits, afterDigits) = spanDigits u
  in if null digits
    then Left (CppError curFile line
      (if isGnu then "invalid preprocessing directive" else "#line directive requires a positive integer argument"))
    else do
      num <- readLineNumber curFile line digits
      let v = skipSpaces afterDigits
      case v of
        [] -> Right (num, curFile, "# " ++ digits ++ " \"" ++ curFile ++ "\"")
        '"' : _ -> case takeQuoted v of
          Nothing -> Left (CppError curFile line "missing terminating \" character")
          Just (quoted, tail_) ->
            let inner = dropQuotes quoted
            in if isGnu
              then case tail_ of
                [] -> Right (num, inner, "# " ++ digits ++ " " ++ quoted)
                c : _ ->
                  if isSpaceTab c
                    then Right (num, inner, "# " ++ digits ++ " " ++ quoted ++ tail_)
                    else Left (CppError curFile line "invalid line marker")
              else Right (num, inner, "# " ++ digits ++ " \"" ++ inner ++ "\"")
        _ ->
          if isGnu
            then Left (CppError curFile line "invalid line marker")
            else Right (num, curFile, "# " ++ digits ++ " \"" ++ curFile ++ "\"")
  where
    spanDigits t = case t of
      d : ds ->
        if isDigit d
          then let (ds2, rest2) = spanDigits ds in (d : ds2, rest2)
          else ([], t)
      [] -> ([], [])
    dropQuotes q = case q of
      '"' : ds -> case reverse ds of
        '"' : _ -> reverse (drop 1 (reverse ds))
        _ -> ds
      _ -> q

-- | Read a line number (1-based, bounded like the reference tool).
readLineNumber :: FilePath -> Integer -> String -> Either CppError Integer
readLineNumber file line digits =
  let val = foldDigits digits 0
  in if val <= 0 || val > 2147483647
    then Left (CppError file line "line number out of range")
    else Right val
  where
    foldDigits t acc = case t of
      [] -> acc
      d : ds -> foldDigits ds (acc * 10 + toInteger (ord d - ord '0'))

-- | Take a double-quoted string at the head (no escapes processed;
-- filenames never need them here).  Reversed accumulation, reversed
-- once (linear).  See Note [B3 JSTG Frontend Perf].
takeQuoted :: String -> Maybe (String, String)
takeQuoted s = case s of
  '"' : rest -> case go ['"'] rest of
    Just (revQ, rest2) -> Just (reverse revQ, rest2)
    Nothing -> Nothing
  _ -> Nothing
  where
    go acc t = case t of
      [] -> Nothing
      '"' : ds -> Just ('"' : acc, ds)
      c : ds -> go (c : acc) ds

-- | Trim spaces (used only for @#error@ messages, never compared).
trimSpaces :: String -> String
trimSpaces s = reverse (trimL (reverse (trimL s)))
  where
    trimL t = case t of
      c : rest -> if isSpaceTab c then trimL rest else t
      [] -> []

-- ---------------------------------------------------------------------------
-- Includes.
-- ---------------------------------------------------------------------------

-- | Handle @#include@\/@#import@.  The remainder is macro-expanded, then
-- must be @\"file\"@ or @<file>@.  Quoted names search the includer's
-- directory then @-I@ directories; angle names search @-I@ only.
-- @#import@ additionally marks the file once-only.  A once-covered file
-- contributes a blank span with no markers, as does a @#import@ of an
-- already included file; a file already on the open stack is an
-- include cycle.
doInclude
  :: CppConfig
  -> FilePath
  -> LogicalLine
  -> ProcState
  -> [CondFrame]
  -> String
  -> Bool
  -> IO (Either CppError (ProcState, [CondFrame]))
doInclude config baseDir ll st frames expr isImport = do
  let file = psCurFile st
      line = toInteger (llStart ll)
      ctx = LineCtx file (psCurLine st)
      spanN = llEnd ll - llStart ll + 1
      savedFile = psCurFile st
      savedCanon = psCurCanon st
      savedLine = psCurLine st
  case expandLineRaw (psMacros st) [] ctx False expr of
    Left err -> return (Left err)
    Right expanded -> case parseIncludeName file line expanded of
      Left err -> return (Left err)
      Right (isQuoted, name) -> do
        found <- resolveInclude config baseDir savedFile line name isQuoted
        case found of
          Left err -> return (Left err)
          Right (dispPath, canon) ->
            if canon `elem` psOnce st
              then return (Right (advanceBlank st, frames))
              else if isImport && canon `elem` psSeen st
                then return (Right (advanceBlank st, frames))
                else if canon `elem` psStack st
                  then return (Left (CppError file line "include cycle"))
                else do
                  bytes <- readCanonFile canon
                  case bytes of
                    Left _ ->
                      return (Left (CppError file line ("file not found: " ++ name)))
                    Right content -> do
                      -- A marker-emitting directive skips its own blank span
                      -- when the previous output line already starts with @#@;
                      -- the marker opens the first line of the entered file.
                      -- A long pending run collapses with a resync naming
                      -- the @#include@ line first (See Note [Linemarker
                      -- emission]).
                      let stFlushed = flushRun True file line st
                          dirBlanks =
                            if psPrevHash stFlushed then [] else replicate spanN ""
                          stEnter = emitLines
                            (dirBlanks
                              ++ ["# 1 \"" ++ dispPath ++ "\" 1"]) stFlushed
                          stPushed = stEnter
                            { psStack = canon : psStack st
                            , psCurFile = dispPath
                            , psCurCanon = canon
                            , psCurLine = 1
                            , psExpectedFile = dispPath
                            , psExpectedLine = 1
                            , psTrail = 0
                            , psPrevHash = True
                            , psRunPrevHash = True
                            }
                      r <- processFileLines config baseDir stPushed frames
                        (dropTrailingPhantom (joinLogical
                          (map stripTrailingCR (splitLines content))))
                      case r of
                        Left err -> return (Left err)
                        Right (stAfter, frames2) -> do
                          let retLine = savedLine + toInteger spanN
                              tailBlanks = replicate (spanN - 1) ""
                              stTrimmed = collapseTrail stAfter
                              stRet = (emitLines
                                (["# " ++ show retLine ++ " \"" ++ savedFile ++ "\" 2"]
                                  ++ tailBlanks)
                                stTrimmed)
                                { psStack = psStack st
                                , psCurFile = savedFile
                                , psCurCanon = savedCanon
                                , psCurLine = retLine
                                , psExpectedFile = savedFile
                                , psExpectedLine = retLine
                                , psTrail = toInteger (spanN - 1)
                                , psPrevHash = spanN <= 1
                                , psRunPrevHash = True
                                }
                              stMarked =
                                (if isImport
                                  then stRet { psOnce = canon : psOnce stRet }
                                  else stRet)
                                { psSeen = canon : psSeen stRet }
                          return (Right (stMarked, frames2))
  where
    advanceBlank st2 = (emitLines (replicate includeSpan "") st2)
      { psCurLine = psCurLine st2 + toInteger includeSpan
      , psExpectedLine = psExpectedLine st2 + toInteger includeSpan
      , psTrail = psTrail st2 + toInteger includeSpan
      , psPrevHash = False
      }
    includeSpan = llEnd ll - llStart ll + 1

-- | Parse an expanded @#include@ remainder into (quoted, name).
parseIncludeName :: FilePath -> Integer -> String -> Either CppError (Bool, String)
parseIncludeName file line expanded =
  case skipSpaces expanded of
    '"' : rest -> case takeQuoted ('"' : rest) of
      Just (quoted, _) -> Right (True, dropQuotes quoted)
      Nothing -> Left (CppError file line "missing terminating \" character")
    '<' : rest -> case break (== '>') rest of
      (name, '>' : _) -> Right (False, name)
      _ -> Left (CppError file line "expected > to close <FILENAME>")
    _ -> Left (CppError file line "expected \"FILENAME\" or <FILENAME>")
  where
    dropQuotes q = case q of
      '"' : ds -> case reverse ds of
        '"' : _ -> reverse (drop 1 (reverse ds))
        _ -> ds
      _ -> q

-- | Resolve an include name to (display path, canonical path).
-- The missing-file refusal carries the directive coordinates (file and
-- logical line of the @#include@), never line @0@: a past revision
-- reported @includer:0@, sending users to a line that does not exist.
-- Every other refusal on this path ('parseIncludeName', the 'readCanonFile'
-- failure, the include-cycle check) already names the directive line.
resolveInclude
  :: CppConfig -> FilePath -> FilePath -> Integer -> String -> Bool
  -> IO (Either CppError (FilePath, FilePath))
resolveInclude config baseDir includerDisp includerLine name isQuoted = do
  let dirs =
        if isQuoted
          then dirOf includerDisp : cppIncludeDirs config
          else cppIncludeDirs config
  found <- firstExisting dirs
  case found of
    Nothing ->
      return (Left (CppError includerDisp includerLine ("file not found: " ++ name)))
    Just disp -> return (Right (disp, canonPath baseDir disp))
  where
    firstExisting ds = case ds of
      [] -> return Nothing
      d : rest -> do
        let candidate = joinDir d name
        exists <- doesFileExist candidate
        if exists then return (Just candidate) else firstExisting rest

-- | Read a file strictly (forcing the bytes so IO failures surface
-- here, never as a deferred crash on lazy IO).
readCanonFile :: FilePath -> IO (Either IOException String)
readCanonFile path = do
  result <- try (readFile path) :: IO (Either IOException String)
  case result of
    Left e -> return (Left e)
    Right content -> do
      forced <- try (evaluate (length content)) :: IO (Either IOException Int)
      case forced of
        Left e2 -> return (Left e2)
        Right _ -> return (Right content)

-- ---------------------------------------------------------------------------
-- Paths.
-- ---------------------------------------------------------------------------

-- | Directory part of a display path (@\"sub\/mid.h\"@ gives @\"sub\"@,
-- @\"t1.hs\"@ gives @\".\"@, @\"\/x.h\"@ gives @\"\/\"@).
dirOf :: FilePath -> FilePath
dirOf p = case break (== '/') (reverse p) of
  (_, []) -> "."
  (_, _ : revDir) -> case reverse revDir of
    "" -> "/"
    dir -> dir

-- | Join a search directory and a file name without doubling slashes.
-- Absolute names pass through unchanged.  The join is verbatim: a
-- leading @./@ on the directory survives into the display path,
-- matching the reference tool (Apple clang 21 shows
-- @# 1 "./include/leaf.h" 1@ for a nested quote-include and
-- @# 1 "./include/angled.h" 1@ for @-I ./include@; a past @stripDots@
-- helper wrongly deleted that prefix and broke byte identity).
joinDir :: FilePath -> FilePath -> FilePath
joinDir dir name
  | take 1 name == "/" = name
  | null dir || dir == "." = "./" ++ name
  | lastIsSlash dir = dir ++ name
  | otherwise = dir ++ "/" ++ name
  where
    lastIsSlash d = case reverse d of
      '/' : _ -> True
      _ -> False

-- | Lexical canonicalization: absolutize against the base directory and
-- resolve @.@ and @..@ segments (purely textual, no filesystem access).
canonPath :: FilePath -> FilePath -> FilePath
canonPath base disp =
  let combined =
        if null disp || take 1 disp == "/"
          then disp
          else base ++ "/" ++ disp
  in "/" ++ intercalate "/" (reverse (foldSegments (splitOnSlash combined)))
  where
    splitOnSlash t =
      let (seg, rest) = break (== '/') t
      in case rest of
        [] -> [seg]
        _ : ds -> seg : splitOnSlash ds
    -- Segments accumulate reversed and reverse once (linear); the old
    -- shape appended per segment and reversed twice per @..@.
    -- See Note [B3 JSTG Frontend Perf].
    -- Total: explicit strict recursion over segments (no lazy 'foldl').
    foldSegments input = go [] input
      where
        go :: [String] -> [String] -> [String]
        go !acc [] = acc
        go !acc (s : rest) = go (step acc s) rest
    step acc s
      | s == "" || s == "." = acc
      | s == ".." = case acc of
          [] -> []
          _ : rest -> rest
      | otherwise = s : acc

-- ---------------------------------------------------------------------------
-- File loop and entry point.
-- ---------------------------------------------------------------------------

-- | Process every logical line of one file.
processFileLines
  :: CppConfig
  -> FilePath
  -> ProcState
  -> [CondFrame]
  -> [LogicalLine]
  -> IO (Either CppError (ProcState, [CondFrame]))
processFileLines config baseDir st frames lls = case lls of
  [] -> return (Right (st, frames))
  ll : rest -> do
    r <- processLine config baseDir ll st frames
    case r of
      Left err -> return (Left err)
      Right (st2, frames2) ->
        processFileLines config baseDir st2 frames2 rest

-- | Preprocess a Haskell source: returns the reference-compatible output
-- bytes, or a fatal 'CppError' when the reference tool would also exit
-- nonzero on the same input.  @displayName@ is the path as given on the
-- command line (it appears verbatim in linemarkers); includes resolve
-- relative to the process working directory.
--
-- The output always ends each emitted line (including the last) with a
-- newline, and opens with the fixed @\<built-in\>@\/@\<command line\>@
-- prologue.  See Note [Linemarker emission] and
-- See Note [Toolchain built-in padding].
cppPreprocess :: CppConfig -> FilePath -> String -> IO (Either CppError String)
cppPreprocess config displayName content = do
  baseDir <- getCurrentDirectory
  now <- getCurrentTime
  let dateStr = "\"" ++ formatTime defaultTimeLocale "%b %e %Y" now ++ "\""
      timeStr = "\"" ++ formatTime defaultTimeLocale "%H:%M:%S" now ++ "\""
      predefined =
        [ ("__STDC_HOSTED__", ObjectMacro "1")
        , ("__STDC_VERSION__", ObjectMacro "201710L")
        , ("__DATE__", ObjectMacro dateStr)
        , ("__TIME__", ObjectMacro timeStr)
        ]
  case applyFlags displayName (cppFlags config) predefined of
    Left err -> return (Left err)
    Right env -> do
      let canon = canonPath baseDir displayName
          blanks = replicate (cppBuiltinBlanks config) ""
          prologue =
            [ "# 1 \"" ++ displayName ++ "\""
            , "# 1 \"<built-in>\" 1"
            , "# 1 \"<built-in>\" 3"
            ]
            ++ blanks
            ++ [ "# 1 \"<command line>\" 1"
               , "# 1 \"<built-in>\" 2"
               , "# 1 \"" ++ displayName ++ "\" 2"
               ]
          st0 = ProcState
            { psMacros = env
            , psOnce = []
            , psSeen = []
            , psTrail = 0
            , psPrevHash = True
            , psRunPrevHash = True
            , psStack = [canon]
            , psOut = (prologue ++)
            , psExpectedFile = displayName
            , psExpectedLine = 1
            , psCurFile = displayName
            , psCurCanon = canon
            , psCurLine = 1
            }
      r <- processFileLines config baseDir st0 []
        (dropTrailingPhantom (joinLogical
          (map stripTrailingCR (splitLines content))))
      case r of
        Left err -> return (Left err)
        Right (stFinal, frames) -> case frames of
          _ : _ ->
            return (Left (CppError displayName 0 "unterminated conditional directive"))
          [] -> return (Right (unlines (psOut (collapseTrail stFinal) [])))

-- ---------------------------------------------------------------------------
-- #define parsing.
-- ---------------------------------------------------------------------------

-- | Parse a @#define@ remainder (text after the word @define@) into a
-- name and definition.  A @(@ immediately after the name introduces a
-- function-like macro (See Note [Column-zero directives]); anything else
-- is object-like with the rest of the line as its body.
parseDefine :: FilePath -> Integer -> String -> Either CppError (String, MacroDef)
parseDefine file line rest = case parseName (skipSpaces rest) of
  Nothing -> Left (CppError file line "macro name missing")
  Just (name, after) -> case after of
    '(' : paramsAndBody -> do
      (params, variadic, body) <- parseParams file line paramsAndBody
      norm <- normalizeBody file line body
      Right (name, FuncMacro params variadic norm)
    _ -> do
      norm <- normalizeBody file line after
      Right (name, ObjectMacro norm)

-- | Parse @(params) body@: parameter names, optional trailing @...@,
-- then the raw body text (still to be normalized by the caller).
parseParams :: FilePath -> Integer -> String -> Either CppError ([String], Bool, String)
parseParams file line s = go [] s
  where
    bad msg = Left (CppError file line msg)
    go acc t =
      let u = skipSpaces t
      in case u of
        [] -> bad "unterminated parameter list"
        ')' : body -> Right (reverse acc, False, body)
        '.' : '.' : '.' : rest ->
          let v = skipSpaces rest
          in case v of
            ')' : body -> Right (reverse acc, True, body)
            _ -> bad "expected ) after ..."
        _ -> case parseName u of
          Nothing -> bad "invalid parameter name"
          Just (pname, after) ->
            let v = skipSpaces after
            in case v of
              ',' : rest -> go (pname : acc) rest
              ')' : body -> Right (reverse (pname : acc), False, body)
              _ -> bad "expected , or ) in parameter list"

-- ---------------------------------------------------------------------------
