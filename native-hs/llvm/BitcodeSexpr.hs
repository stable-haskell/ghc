-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE BangPatterns #-}
-- | Canonical deterministic S-expression projection of 'LlvmModule'.
--
-- @freezeBcSexpr@ renders a module to bytes and @thawBcSexpr@ parses
-- them back. Both directions are total and lossless:
--
-- @
-- thawBcSexpr (freezeBcSexpr m) == Right m
-- freezeBcSexpr <$> thawBcSexpr (freezeBcSexpr m) == Right (freezeBcSexpr m)
-- @
--
-- Conventions mirror @DualWireCodec@: head-tagged lists, positional
-- fields, exact-arity checks, and @Left@ errors naming the offending
-- form. Nothing here depends on derived 'Show'\/'Read' instances: the
-- printer and the parser are hand-written (integers render as decimal,
-- floats and doubles as exact IEEE-754 bit patterns in decimal).
--
-- Grammar (@<str>@ is a double-quoted string, @<int>@ a decimal
-- integer, @0\/1@ a bit; strings escape @\" \\ \n \t \r@ as usual,
-- bytes as @\xNN@ and wider code points as @\uNNNNNN@):
--
-- @
-- module   ::= ( module 2 \<str\> \<str\> \<str\> \<0|1\> globals aliases funcs )
-- globals  ::= ( globals global* )
-- global   ::= ( global \<str\> linkage vis \<0|1\> type init section align unnamed attrs )
-- init     ::= ( no-init ) | ( init const )
-- section  ::= ( no-section ) | ( section \<str\> )
-- align    ::= ( no-align ) | ( align \<int\> )
-- unnamed  ::= no-unnamed | local-unnamed | global-unnamed
-- linkage  ::= external | available-externally | linkonce-any | linkonce-odr
--            | weak-any | weak-odr | appending | internal | private
--            | external-weak | common
-- vis      ::= default | hidden | protected
-- attrs    ::= ( attrs attr* )
-- attr     ::= ( nounwind ) | ( noreturn ) | ( noinline ) | ( alwaysinline )
--            | ( uwtable \<int\> ) | ( noalias ) | ( nonnull ) | ( readonly )
--            | ( readnone ) | ( writeonly ) | ( align \<int\> ) | ( immarg )
--            | ( captures-none ) | ( nofree ) | ( willreturn ) | ( speculatable )
--            | ( nosync ) | ( nocallback ) | ( zeroext ) | ( signext )
-- aliases  ::= ( aliases alias* )
-- alias    ::= ( alias \<str\> linkage vis type \<str\> unnamed )
-- funcs    ::= ( funcs func* )
-- func     ::= ( func \<str\> linkage vis cc type params attrs attrs
--                section align unnamed prefix body )
-- cc       ::= ccc | fastcc | ghccc | tailcc | ( cc \<int\> )
-- params   ::= ( params param* ) ; param ::= ( type attrs )
-- prefix   ::= ( no-prefix ) | ( prefix type const )
-- body     ::= ( decl ) | ( body block+ )
-- block    ::= ( block \<str\> inst+ )
-- type     ::= ( void ) | ( int \<int\> ) | ( float ) | ( double ) | ( ptr )
--            | ( ptr-addr \<int\> ) | ( array \<int\> type ) | ( vector \<int\> type )
--            | ( struct \<0|1\> type* ) | ( fun type ( type* ) \<0|1\> )
--            | ( label ) | ( metadata )
-- const    ::= ( const type cexpr )
-- cexpr    ::= ( int \<int\> ) | ( float \<int\> ) | ( double \<int\> )
--            | null | undef | poison | zero-init
--            | ( array const* ) | ( cstring \<str\> ) | ( data type ( \<int\>* ) )
--            | ( vector const* ) | ( struct const* ) | ( global-addr \<str\> )
--            | ( bitcast const ) | ( ptrtoint const ) | ( inttoptr const )
--            | ( trunc const ) | ( gep \<0|1\> type const ( const* ) )
--            | ( add const const ) | ( sub const const )
-- value    ::= ( arg \<int\> ) | ( tmp \<int\> ) | ( global \<str\> )
--            | const | ( const-ty type const )
-- inst     ::= ( binop binop ( flag* ) type value value )
--            | ( fneg type value ) | ( cast castop value type )
--            | ( icmp icmp type value value ) | ( fcmp fcmp type value value )
--            | ( select type value value value ) | ( alloca type value align )
--            | ( gep \<0|1\> type value ( value* ) )
--            | ( load type value align \<0|1\> )
--            | ( store value value align \<0|1\> )
--            | ( load-atomic type value \<int\> ordering scope )
--            | ( store-atomic value value \<int\> ordering scope )
--            | ( fence ordering scope )
--            | ( cmpxchg \<0|1\> value value value ordering ordering scope align )
--            | ( atomicrmw rmwop value value ordering scope \<0|1\> align )
--            | ( phi type ( ( value \<str\> )* ) )
--            | ( extractvalue value ( \<int\>* ) )
--            | ( insertvalue value value ( \<int\>* ) )
--            | ( extractelement value value )
--            | ( insertelement value value value )
--            | ( shufflevector value value value )
--            | ( call tail cc type value ( value* ) attrs )
--            | ( ret ) | ( ret type value )
--            | ( br \<str\> ) | ( condbr value \<str\> \<str\> )
--            | ( switch type value \<str\> ( ( const \<str\> )* ) )
--            | ( unreachable )
-- @
--
-- Remote build (artifacts stay outside the worktree):
--
-- @
-- GHC=\/nix\/store\/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14\/bin\/ghc
-- $GHC -O1 -Wall -Werror -outputdir \/tmp\/wt-llvm-phase-b-build \\
--   -inative-hs\/llvm -inative-hs\/llvm --make \\
--   native-hs\/llvm\/BitcodeSexpr.hs
-- @
module BitcodeSexpr
  ( freezeBcSexpr
  , thawBcSexpr
  ) where

import LlvmBitcodeAst
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Bits ((.&.), shiftR)
import Data.Char (chr, isDigit, ord)
import Data.Maybe (fromMaybe)
import Data.Word (Word32, Word64, Word8)
import GHC.Float (castDoubleToWord64, castFloatToWord32,
                  castWord32ToFloat, castWord64ToDouble)

-- | Total exact-arity destructuring (keeps decoder @do@ blocks free
-- of failable patterns, so no 'MonadFail' instance is needed).
exArity1 :: String -> [SExp] -> Either String SExp
exArity1 ctx args = case exArity ctx 1 args of
  Right [a] -> Right a
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity2 :: String -> [SExp] -> Either String (SExp, SExp)
exArity2 ctx args = case exArity ctx 2 args of
  Right [a, b] -> Right (a, b)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity3 :: String -> [SExp] -> Either String (SExp, SExp, SExp)
exArity3 ctx args = case exArity ctx 3 args of
  Right [a, b, c] -> Right (a, b, c)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity4 :: String -> [SExp] -> Either String (SExp, SExp, SExp, SExp)
exArity4 ctx args = case exArity ctx 4 args of
  Right [a, b, c, d] -> Right (a, b, c, d)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity5 :: String -> [SExp] -> Either String (SExp, SExp, SExp, SExp, SExp)
exArity5 ctx args = case exArity ctx 5 args of
  Right [a, b, c, d, e2] -> Right (a, b, c, d, e2)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity6 :: String -> [SExp] -> Either String (SExp, SExp, SExp, SExp, SExp, SExp)
exArity6 ctx args = case exArity ctx 6 args of
  Right [a, b, c, d, e2, f] -> Right (a, b, c, d, e2, f)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity7 :: String -> [SExp]
         -> Either String (SExp, SExp, SExp, SExp, SExp, SExp, SExp)
exArity7 ctx args = case exArity ctx 7 args of
  Right [a, b, c, d, e2, f, g] -> Right (a, b, c, d, e2, f, g)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

exArity8 :: String -> [SExp]
         -> Either String (SExp, SExp, SExp, SExp, SExp, SExp, SExp, SExp)
exArity8 ctx args = case exArity ctx 8 args of
  Right [a, b, c, d, e2, f, g, h] -> Right (a, b, c, d, e2, f, g, h)
  Right _ -> Left ("sexpr: impossible arity for " ++ ctx)
  Left e -> Left e

-- ---------------------------------------------------------------------------
-- * S-expression AST
-- ---------------------------------------------------------------------------

-- | Atoms are bare printable words, strings carry arbitrary text.
data SExp
  = SAtom !String
  | SInt !Integer
  | SStr !String
  | SList ![SExp]

-- ---------------------------------------------------------------------------
-- * Rendering (hand-written: no Show dependence)
-- ---------------------------------------------------------------------------

-- | Decimal rendering of an integer.
--
-- See Note [B3 LLVM Core Perf]: a 'ShowS' difference list
-- (right-nested composition, most-significant digit first) instead
-- of the left-nested @(++)@ chain, which re-walked the rendered
-- prefix per digit.
renderInt :: Integer -> String
renderInt n
  | n < 0 = '-' : renderNatS (-n) ""
  | otherwise = renderNatS n ""
  where
    renderNatS :: Integer -> ShowS
    renderNatS m rest
      | m < 10 = chr (ord '0' + fromInteger m) : rest
      | otherwise =
          renderNatS (m `div` 10)
            (chr (ord '0' + fromInteger (m `mod` 10)) : rest)

-- | One lowercase hex digit.
hexDig :: Int -> Char
hexDig d
  | d >= 0 && d <= 9 = chr (ord '0' + d)
  | d >= 10 && d <= 15 = chr (ord 'a' + d - 10)
  | otherwise = '?'

-- | Fixed-width lowercase hex.
hex2 :: Int -> String
hex2 o = [hexDig ((o `shiftR` 4) .&. 15), hexDig (o .&. 15)]

-- | Fixed-width six-digit lowercase hex.
hex6 :: Int -> String
hex6 o =
  [ hexDig ((o `shiftR` 20) .&. 15)
  , hexDig ((o `shiftR` 16) .&. 15)
  , hexDig ((o `shiftR` 12) .&. 15)
  , hexDig ((o `shiftR` 8) .&. 15)
  , hexDig ((o `shiftR` 4) .&. 15)
  , hexDig (o .&. 15)
  ]

-- | Escape one character: short escapes, printable ASCII literal,
-- bytes as @\xNN@, wider code points as @\uNNNNNN@.
escChar :: Char -> ShowS
escChar '"' = showString "\\\""
escChar '\\' = showString "\\\\"
escChar '\n' = showString "\\n"
escChar '\t' = showString "\\t"
escChar '\r' = showString "\\r"
escChar c
  | o >= 0x20 && o <= 0x7E = showChar c
  | o < 256 = showString "\\x" . showString (hex2 o)
  | otherwise = showString "\\u" . showString (hex6 o)
  where
    o = ord c

-- | Escape a whole string.
escStr :: String -> ShowS
escStr [] = id
escStr (c : cs) = escChar c . escStr cs

-- | Render one form with single-space separators and no newlines.
ren :: SExp -> ShowS
ren (SAtom a) = showString a
ren (SInt n) = showString (renderInt n)
ren (SStr s) = showChar '"' . escStr s . showChar '"'
ren (SList xs) = showChar '(' . inter xs . showChar ')'
  where
    inter :: [SExp] -> ShowS
    inter [] = id
    inter [x] = ren x
    inter (x : rest) = ren x . showChar ' ' . inter rest

-- | Encode a module to canonical S-expression bytes (pure ASCII).
freezeBcSexpr :: LlvmModule -> ByteString
freezeBcSexpr m = BS.pack (map (fromIntegral . ord) (ren (modExp m) ""))

-- ---------------------------------------------------------------------------
-- * Tokenizer and parser (hand-written: no Read dependence)
-- ---------------------------------------------------------------------------

-- | Lexical tokens.
data Tok
  = TLP
  | TRP
  | TAtom !String
  | TInt !Integer
  | TStr !String

-- | @True@ for atom characters (anything but structural delimiters).
isAtomChar :: Char -> Bool
isAtomChar c =
  c /= ' ' && c /= '\t' && c /= '\n' && c /= '\r'
  && c /= '(' && c /= ')' && c /= '"'

-- | @True@ for hexadecimal digits.
isHex :: Char -> Bool
isHex c = isDigit c
  || (c >= 'a' && c <= 'f')
  || (c >= 'A' && c <= 'F')

-- | Value of a hexadecimal digit (caller checks 'isHex').
hexVal :: Char -> Int
hexVal c
  | isDigit c = ord c - ord '0'
  | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
  | otherwise = ord c - ord 'A' + 10

-- | Lex exactly @n@ hexadecimal digits.
needHex :: Int -> String -> Either String (Int, String)
needHex n cs = go n 0 cs
  where
    go :: Int -> Int -> String -> Either String (Int, String)
    go 0 v rest = Right (v, rest)
    go _ _ [] = Left "sexpr: truncated escape"
    go k v (c : rest)
      | isHex c = go (k - 1) (v * 16 + hexVal c) rest
      | otherwise = Left "sexpr: bad hex digit"

-- | Lex a quoted string starting after the opening quote.
lexStr :: String -> Either String (String, String)
lexStr = go []
  where
    go :: String -> String -> Either String (String, String)
    go _ [] = Left "sexpr: unterminated string"
    go acc ('"' : rest) = Right (reverse acc, rest)
    go acc ('\\' : e : rest) = case e of
      '"' -> go ('"' : acc) rest
      '\\' -> go ('\\' : acc) rest
      'n' -> go ('\n' : acc) rest
      't' -> go ('\t' : acc) rest
      'r' -> go ('\r' : acc) rest
      'x' -> do
        ~(v, rest1) <- needHex 2 rest
        go (chr v : acc) rest1
      'u' -> do
        ~(v, rest1) <- needHex 6 rest
        if v <= 0x10FFFF
          then go (chr v : acc) rest1
          else Left "sexpr: code point out of range"
      _ -> Left "sexpr: bad escape"
    go _ ('\\' : []) = Left "sexpr: unterminated string"
    go acc (c : rest) = go (c : acc) rest

-- | Lex decimal digits with a running accumulator.
lexDigits :: Integer -> String -> (Integer, String)
lexDigits acc [] = (acc, [])
lexDigits acc s@(c : rest)
  | isDigit c = lexDigits (acc * 10 + toInteger (ord c - ord '0')) rest
  | otherwise = (acc, s)

-- | Lex one atom (the first character is known to qualify).
lexAtom :: String -> (String, String)
lexAtom cs = (takeWhile isAtomChar cs, dropWhile isAtomChar cs)

-- | Split input into tokens.
--
-- Note [B6 linear tokenize]: the old tokenizer mapped @(:)@ over the
-- recursive call, nesting one pending 'fmap' per token: deep inputs
-- stacked that many unevaluated appends before producing anything.
-- The accumulator version below is tail-recursive and strict in the
-- accumulator, so tokenizing is one flat left-to-right pass with a
-- single 'reverse' at the end; the token stream is byte-identical.
tokenize :: String -> Either String [Tok]
tokenize = go []
  where
    go :: [Tok] -> String -> Either String [Tok]
    go !acc [] = Right (reverse acc)
    go !acc (c : cs)
      | c == ' ' || c == '\t' || c == '\n' || c == '\r' = go acc cs
      | c == '(' = go (TLP : acc) cs
      | c == ')' = go (TRP : acc) cs
      | c == '"' = do
          ~(s, rest) <- lexStr cs
          go (TStr s : acc) rest
      | isDigit c =
          let (n, rest) = lexDigits (toInteger (ord c - ord '0')) cs
          in go (TInt n : acc) rest
      | c == '-' = case cs of
          (d : _)
            | isDigit d ->
                let (n, rest) = lexDigits (toInteger (ord d - ord '0')) (drop 1 cs)
                in go (TInt (-n) : acc) rest
            | otherwise ->
                let (a, rest) = lexAtom (c : cs)
                in go (TAtom a : acc) rest
          [] ->
            let (a, rest) = lexAtom (c : cs)
            in go (TAtom a : acc) rest
      | otherwise =
          let (a, rest) = lexAtom (c : cs)
          in go (TAtom a : acc) rest

-- | Parse one form.
parseExp :: [Tok] -> Either String (SExp, [Tok])
parseExp (TLP : ts) = do
  ~(xs, rest) <- parseList ts []
  Right (SList xs, rest)
parseExp (TRP : _) = Left "sexpr: unexpected ')'"
parseExp (TAtom a : ts) = Right (SAtom a, ts)
parseExp (TInt n : ts) = Right (SInt n, ts)
parseExp (TStr s : ts) = Right (SStr s, ts)
parseExp [] = Left "sexpr: unexpected end of input"

-- | Parse list elements up to the closing paren.
parseList :: [Tok] -> [SExp] -> Either String ([SExp], [Tok])
parseList (TRP : ts) acc = Right (reverse acc, ts)
parseList [] _ = Left "sexpr: unterminated list"
parseList ts acc = do
  ~(e, rest) <- parseExp ts
  parseList rest (e : acc)

-- | Decode canonical S-expression bytes to a module.
thawBcSexpr :: ByteString -> Either String LlvmModule
thawBcSexpr bs = do
  -- One fused validation\/conversion pass: the old form unpacked,
  -- then walked the whole spine twice more ('any' plus 'map') even
  -- for inputs rejected as non-ASCII. 'traverse' over 'Either'
  -- stops at the first bad byte instead.
  chars <- traverse byteToChar (BS.unpack bs)
  toks <- tokenize chars
  ~(e, rest) <- parseExp toks
  case rest of
    [] -> exMod e
    _ -> Left "sexpr: trailing tokens"
  where
    byteToChar :: Word8 -> Either String Char
    byteToChar w
      | w > 127 = Left "sexpr: non-ASCII input"
      | otherwise = Right (chr (fromIntegral w))

-- ---------------------------------------------------------------------------
-- * Destructuring helpers
-- ---------------------------------------------------------------------------

-- | Unwrap a list form.
exList :: String -> SExp -> Either String [SExp]
exList _ (SList xs) = Right xs
exList ctx _ = Left ("sexpr: expected list for " ++ ctx)

-- | Short-circuiting length check: 'True' exactly when the list
-- holds @n@ elements. Unlike @length xs == n@ it stops at the first
-- mismatch instead of walking an arbitrarily long spine before
-- reporting a bad arity (failing fast keeps hostile inputs linear).
hasLength :: [a] -> Int -> Bool
hasLength [] n = n == 0
hasLength (_ : xs) n
  | n <= 0 = False
  | otherwise = hasLength xs (n - 1)

-- | Short-circuiting pairwise length check with the same fail-fast
-- property as 'hasLength'.
sameLength :: [a] -> [b] -> Bool
sameLength [] [] = True
sameLength (_ : xs) (_ : ys) = sameLength xs ys
sameLength _ _ = False

-- | Check exact arity.
exArity :: String -> Int -> [SExp] -> Either String [SExp]
exArity ctx n xs
  | hasLength xs n = Right xs
  | otherwise = Left ("sexpr: bad arity for " ++ ctx)

-- | Unwrap an atom.
exAtom :: String -> SExp -> Either String String
exAtom _ (SAtom a) = Right a
exAtom ctx _ = Left ("sexpr: expected atom for " ++ ctx)

-- | Unwrap an integer.
exInt :: String -> SExp -> Either String Integer
exInt _ (SInt n) = Right n
exInt ctx _ = Left ("sexpr: expected integer for " ++ ctx)

-- | Unwrap a string.
exStr :: String -> SExp -> Either String String
exStr _ (SStr s) = Right s
exStr ctx _ = Left ("sexpr: expected string for " ++ ctx)

-- | Unwrap a @0\/1@ bit.
exBit :: String -> SExp -> Either String Bool
exBit ctx e = do
  n <- exInt ctx e
  case n of
    0 -> Right False
    1 -> Right True
    _ -> Left ("sexpr: expected 0/1 for " ++ ctx)

-- | An integer that fits an 'Int'.
exAsInt :: String -> SExp -> Either String Int
exAsInt ctx e = do
  n <- exInt ctx e
  if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
    then Right (fromIntegral n)
    else Left ("sexpr: out of range for " ++ ctx)

-- | An integer that fits a 'Word64'.
exAsWord64 :: String -> SExp -> Either String Word64
exAsWord64 ctx e = do
  n <- exInt ctx e
  if n >= 0 && n <= 18446744073709551615
    then Right (fromInteger n)
    else Left ("sexpr: out of range for " ++ ctx)

-- | Split a headed list into its head and tail.
exHead :: String -> SExp -> Either String (String, [SExp])
exHead _ (SList (SAtom h : rest)) = Right (h, rest)
exHead ctx _ = Left ("sexpr: expected headed list for " ++ ctx)

-- ---------------------------------------------------------------------------
-- * Linkage, visibility, calling conventions, attributes
-- ---------------------------------------------------------------------------

-- | 'True' rendered as @1@, 'False' as @0@.
bitExp :: Bool -> SExp
bitExp True = SInt 1
bitExp False = SInt 0

-- | Optional section\/alignment\/init\/prefix helpers.
sectionExp :: Maybe String -> SExp
sectionExp Nothing = SList [SAtom "no-section"]
sectionExp (Just s) = SList [SAtom "section", SStr s]

alignExp :: Maybe Int -> SExp
alignExp Nothing = SList [SAtom "no-align"]
alignExp (Just a) = SList [SAtom "align", SInt (toInteger a)]

linkExp :: Linkage -> SExp
linkExp LExternal = SAtom "external"
linkExp LAvailableExternally = SAtom "available-externally"
linkExp LLinkOnceAny = SAtom "linkonce-any"
linkExp LLinkOnceOdr = SAtom "linkonce-odr"
linkExp LWeakAny = SAtom "weak-any"
linkExp LWeakOdr = SAtom "weak-odr"
linkExp LAppending = SAtom "appending"
linkExp LInternal = SAtom "internal"
linkExp LPrivate = SAtom "private"
linkExp LExternalWeak = SAtom "external-weak"
linkExp LCommon = SAtom "common"

exLink :: SExp -> Either String Linkage
exLink e = do
  a <- exAtom "linkage" e
  case a of
    "external" -> Right LExternal
    "available-externally" -> Right LAvailableExternally
    "linkonce-any" -> Right LLinkOnceAny
    "linkonce-odr" -> Right LLinkOnceOdr
    "weak-any" -> Right LWeakAny
    "weak-odr" -> Right LWeakOdr
    "appending" -> Right LAppending
    "internal" -> Right LInternal
    "private" -> Right LPrivate
    "external-weak" -> Right LExternalWeak
    "common" -> Right LCommon
    _ -> Left ("sexpr: unknown linkage: " ++ a)

visExp :: Visibility -> SExp
visExp VDefault = SAtom "default"
visExp VHidden = SAtom "hidden"
visExp VProtected = SAtom "protected"

exVis :: SExp -> Either String Visibility
exVis e = do
  a <- exAtom "visibility" e
  case a of
    "default" -> Right VDefault
    "hidden" -> Right VHidden
    "protected" -> Right VProtected
    _ -> Left ("sexpr: unknown visibility: " ++ a)

unExp :: UnnamedAddr -> SExp
unExp UANone = SAtom "no-unnamed"
unExp UALocal = SAtom "local-unnamed"
unExp UAGlobal = SAtom "global-unnamed"

exUn :: SExp -> Either String UnnamedAddr
exUn e = do
  a <- exAtom "unnamed-addr" e
  case a of
    "no-unnamed" -> Right UANone
    "local-unnamed" -> Right UALocal
    "global-unnamed" -> Right UAGlobal
    _ -> Left ("sexpr: unknown unnamed-addr: " ++ a)

ccExp :: CallConv -> SExp
ccExp CCC = SAtom "ccc"
ccExp CCFast = SAtom "fastcc"
ccExp CCGhc = SAtom "ghccc"
ccExp CCTail = SAtom "tailcc"
ccExp (CCOther n) = SList [SAtom "cc", SInt (toInteger n)]

exCC :: SExp -> Either String CallConv
exCC (SAtom "ccc") = Right CCC
exCC (SAtom "fastcc") = Right CCFast
exCC (SAtom "ghccc") = Right CCGhc
exCC (SAtom "tailcc") = Right CCTail
exCC e@(SList _) = do
  ~(h, args) <- exHead "callconv" e
  case h of
    "cc" -> do
      n <- exArity1 "callconv" args
      i <- exAsInt "callconv" n
      -- Numeric conventions are target-assigned and non-negative; a
      -- negative code is malformed input, never a real convention.
      if i < 0
        then Left "sexpr: callconv out of range"
        else Right (CCOther i)
    _ -> Left ("sexpr: unknown callconv: " ++ h)
exCC _ = Left "sexpr: expected callconv"

attrExp :: LlvmAttr -> SExp
attrExp ANounwind = SList [SAtom "nounwind"]
attrExp ANoreturn = SList [SAtom "noreturn"]
attrExp ANoInline = SList [SAtom "noinline"]
attrExp AAlwaysInline = SList [SAtom "alwaysinline"]
attrExp (AUwtable v) = SList [SAtom "uwtable", SInt (toInteger v)]
attrExp ANoAlias = SList [SAtom "noalias"]
attrExp ANonNull = SList [SAtom "nonnull"]
attrExp AReadOnly = SList [SAtom "readonly"]
attrExp AReadNone = SList [SAtom "readnone"]
attrExp AWriteOnly = SList [SAtom "writeonly"]
attrExp (AAlign v) = SList [SAtom "align", SInt (toInteger v)]
attrExp AImmarg = SList [SAtom "immarg"]
attrExp ACapturesNone = SList [SAtom "captures-none"]
attrExp ANoFree = SList [SAtom "nofree"]
attrExp AWillReturn = SList [SAtom "willreturn"]
attrExp ASpeculatable = SList [SAtom "speculatable"]
attrExp ANosync = SList [SAtom "nosync"]
attrExp ANoCallback = SList [SAtom "nocallback"]
attrExp AZeroExt = SList [SAtom "zeroext"]
attrExp ASignExt = SList [SAtom "signext"]

exAttr :: SExp -> Either String LlvmAttr
exAttr e = do
  ~(h, args) <- exHead "attr" e
  case h of
    "nounwind" -> exArity "attr" 0 args >> Right ANounwind
    "noreturn" -> exArity "attr" 0 args >> Right ANoreturn
    "noinline" -> exArity "attr" 0 args >> Right ANoInline
    "alwaysinline" -> exArity "attr" 0 args >> Right AAlwaysInline
    "uwtable" -> do
      v <- exArity1 "attr" args
      AUwtable <$> exAsInt "attr" v
    "noalias" -> exArity "attr" 0 args >> Right ANoAlias
    "nonnull" -> exArity "attr" 0 args >> Right ANonNull
    "readonly" -> exArity "attr" 0 args >> Right AReadOnly
    "readnone" -> exArity "attr" 0 args >> Right AReadNone
    "writeonly" -> exArity "attr" 0 args >> Right AWriteOnly
    "align" -> do
      v <- exArity1 "attr" args
      a <- exAsInt "attr" v
      -- Attribute alignments are byte counts: non-positive values are
      -- malformed (the writer rejects them at emission).
      if a <= 0
        then Left "sexpr: attr align out of range"
        else Right (AAlign a)
    "immarg" -> exArity "attr" 0 args >> Right AImmarg
    "captures-none" -> exArity "attr" 0 args >> Right ACapturesNone
    "nofree" -> exArity "attr" 0 args >> Right ANoFree
    "willreturn" -> exArity "attr" 0 args >> Right AWillReturn
    "speculatable" -> exArity "attr" 0 args >> Right ASpeculatable
    "nosync" -> exArity "attr" 0 args >> Right ANosync
    "nocallback" -> exArity "attr" 0 args >> Right ANoCallback
    "zeroext" -> exArity "attr" 0 args >> Right AZeroExt
    "signext" -> exArity "attr" 0 args >> Right ASignExt
    _ -> Left ("sexpr: unknown attr: " ++ h)

attrsExp :: [LlvmAttr] -> SExp
attrsExp as = SList (SAtom "attrs" : map attrExp as)

exAttrs :: SExp -> Either String [LlvmAttr]
exAttrs e = do
  ~(h, args) <- exHead "attrs" e
  case h of
    "attrs" -> mapM exAttr args
    _ -> Left ("sexpr: expected attrs: " ++ h)

-- ---------------------------------------------------------------------------
-- * Types
-- ---------------------------------------------------------------------------

typeExp :: LlvmType -> SExp
typeExp TyVoid = SList [SAtom "void"]
typeExp (TyInt n) = SList [SAtom "int", SInt (toInteger n)]
typeExp TyFloat = SList [SAtom "float"]
typeExp TyDouble = SList [SAtom "double"]
typeExp TyPtr = SList [SAtom "ptr"]
typeExp (TyPtrAddr a) = SList [SAtom "ptr-addr", SInt (toInteger a)]
typeExp (TyArray n e) = SList [SAtom "array", SInt (toInteger n), typeExp e]
typeExp (TyVector n e) = SList [SAtom "vector", SInt (toInteger n), typeExp e]
typeExp (TyStruct p es) =
  SList ([SAtom "struct", bitExp p] ++ map typeExp es)
typeExp (TyFun r ps va) =
  SList [ SAtom "fun", typeExp r
        , SList (map typeExp ps), bitExp va ]
typeExp TyLabel = SList [SAtom "label"]
typeExp TyMetadata = SList [SAtom "metadata"]

exType :: SExp -> Either String LlvmType
exType e = do
  ~(h, args) <- exHead "type" e
  case h of
    "void" -> exArity "type" 0 args >> Right TyVoid
    "int" -> do
      n <- exArity1 "type" args
      i <- exAsInt "int width" n
      if i >= 1 && i <= 16777216
        then Right (TyInt i)
        else Left "sexpr: int width out of range"
    "float" -> exArity "type" 0 args >> Right TyFloat
    "double" -> exArity "type" 0 args >> Right TyDouble
    "ptr" -> exArity "type" 0 args >> Right TyPtr
    "ptr-addr" -> do
      a <- exArity1 "type" args
      TyPtrAddr <$> exAsInt "address space" a
    "array" -> do
      ~(n, t) <- exArity2 "type" args
      TyArray <$> exAsWord64 "array length" n <*> exType t
    "vector" -> do
      ~(n, t) <- exArity2 "type" args
      TyVector <$> exAsWord64 "vector length" n <*> exType t
    "struct" -> case args of
      (p : es) -> TyStruct <$> exBit "packed" p <*> mapM exType es
      [] -> Left "sexpr: bad arity for type"
    "fun" -> do
      ~(r, ps, va) <- exArity3 "type" args
      rt <- exType r
      plist <- exList "fun params" ps
      ptys <- mapM exType plist
      TyFun rt ptys <$> exBit "vararg" va
    "label" -> exArity "type" 0 args >> Right TyLabel
    "metadata" -> exArity "type" 0 args >> Right TyMetadata
    _ -> Left ("sexpr: unknown type: " ++ h)

-- ---------------------------------------------------------------------------
-- * Constants
-- ---------------------------------------------------------------------------

-- | Bottom-up type of a constant (mirror of the writer's numbering
-- rule); 'Nothing' for the null-like constants.
constTypeOfE :: LlvmConst -> Maybe LlvmType
constTypeOfE (ConstInt ty _) = Just ty
constTypeOfE (ConstFloat _) = Just TyFloat
constTypeOfE (ConstDouble _) = Just TyDouble
constTypeOfE ConstNull = Nothing
constTypeOfE ConstUndef = Nothing
constTypeOfE ConstPoison = Nothing
constTypeOfE ConstZeroInit = Nothing
constTypeOfE (ConstArray _) = Nothing
constTypeOfE (ConstCString bs) =
  Just (TyArray (fromIntegral (BS.length bs) + 1) (TyInt 8))
constTypeOfE (ConstDataArray ty _) = Just ty
constTypeOfE (ConstVector _) = Nothing
constTypeOfE (ConstStruct _) = Nothing
constTypeOfE (ConstGlobalAddr _) = Just TyPtr
constTypeOfE (ConstBitCast dt _) = Just dt
constTypeOfE (ConstPtrToInt dt _) = Just dt
constTypeOfE (ConstIntToPtr dt _) = Just dt
constTypeOfE (ConstTrunc dt _) = Just dt
constTypeOfE (ConstGep _ _ _ _) = Just TyPtr
constTypeOfE (ConstAdd a _) = constTypeOfE a
constTypeOfE (ConstSub a _) = constTypeOfE a

-- | Numbering context of a child constant: its intrinsic type, or the
-- site type for null-like children (exactly the writer's rule).
childSite :: LlvmType -> LlvmConst -> LlvmType
childSite site c = fromMaybe site (constTypeOfE c)

-- | Element type carried by an aggregate site (total fallback).
elemSite :: LlvmType -> LlvmType
elemSite (TyArray _ et) = et
elemSite (TyVector _ et) = et
elemSite _ = TyVoid

-- | A @(const type cexpr)@ form: the embedded type is the numbering
-- context (expected type, or intrinsic type where inferred).
constExp :: LlvmType -> LlvmConst -> SExp
constExp site c = SList [SAtom "const", typeExp site, cexExp site c]

-- | The constant expression proper.
cexExp :: LlvmType -> LlvmConst -> SExp
cexExp _ (ConstInt _ v) = SList [SAtom "int", SInt v]
cexExp _ (ConstFloat f) =
  SList [SAtom "float", SInt (toInteger (castFloatToWord32 f))]
cexExp _ (ConstDouble d) =
  SList [SAtom "double", SInt (toInteger (castDoubleToWord64 d))]
cexExp _ ConstNull = SAtom "null"
cexExp _ ConstUndef = SAtom "undef"
cexExp _ ConstPoison = SAtom "poison"
cexExp _ ConstZeroInit = SAtom "zero-init"
cexExp site (ConstArray cs) =
  SList (SAtom "array" : map (constExp (elemSite site)) cs)
cexExp _ (ConstCString bs) =
  SList [SAtom "cstring", SStr (map (chr . fromIntegral) (BS.unpack bs))]
cexExp _ (ConstDataArray ty vs) =
  SList [SAtom "data", typeExp ty, SList (map SInt vs)]
cexExp site (ConstVector cs) =
  SList (SAtom "vector" : map (constExp (elemSite site)) cs)
cexExp site (ConstStruct cs) = case site of
  TyStruct _ ets | sameLength ets cs ->
    SList (SAtom "struct" : zipWith constExp ets cs)
  _ -> SList (SAtom "struct" : map (constExp TyVoid) cs)
cexExp _ (ConstGlobalAddr n) = SList [SAtom "global-addr", SStr n]
cexExp site (ConstBitCast _ x) =
  SList [SAtom "bitcast", constExp (childSite site x) x]
cexExp site (ConstPtrToInt _ x) =
  SList [SAtom "ptrtoint", constExp (childSite site x) x]
cexExp site (ConstIntToPtr _ x) =
  SList [SAtom "inttoptr", constExp (childSite site x) x]
cexExp site (ConstTrunc _ x) =
  SList [SAtom "trunc", constExp (childSite site x) x]
cexExp _site (ConstGep inb st b is) =
  SList ([SAtom "gep", bitExp inb, typeExp st, constExp (childSite st b) b]
         ++ [SList (zipWith constExp (map (childSite st) is) is)])
cexExp site (ConstAdd a b) =
  SList [SAtom "add", constExp (childSite site a) a
        , constExp (childSite site b) b]
cexExp site (ConstSub a b) =
  SList [SAtom "sub", constExp (childSite site a) a
        , constExp (childSite site b) b]

-- | Decode a @(const type cexpr)@ form to its constant (the embedded
-- type is the reconstruction site).
exConstVal :: SExp -> Either String LlvmConst
exConstVal e = do
  ~(h, args) <- exHead "const" e
  case h of
    "const" -> do
      ~(tyE, cexprE) <- exArity2 "const" args
      site <- exType tyE
      exCex site cexprE
    _ -> Left ("sexpr: expected const: " ++ h)

-- | Decode a constant expression under its site type.
exCex :: LlvmType -> SExp -> Either String LlvmConst
exCex _ (SAtom "null") = Right ConstNull
exCex _ (SAtom "undef") = Right ConstUndef
exCex _ (SAtom "poison") = Right ConstPoison
exCex _ (SAtom "zero-init") = Right ConstZeroInit
exCex site e = do
  ~(h, args) <- exHead "constexpr" e
  case h of
    "int" -> do
      n <- exArity1 "constexpr" args
      v <- exInt "constexpr" n
      Right (ConstInt site v)
    "float" -> do
      b <- exArity1 "constexpr" args
      w <- exAsWord32 "float bits" b
      Right (ConstFloat (castWord32ToFloat w))
    "double" -> do
      b <- exArity1 "constexpr" args
      w <- exAsWord64 "double bits" b
      Right (ConstDouble (castWord64ToDouble w))
    "array" -> ConstArray <$> mapM exConstVal args
    "cstring" -> do
      s <- exArity1 "constexpr" args
      str <- exStr "cstring" s
      Right (ConstCString (BS.pack (map (fromIntegral . ord) str)))
    "data" -> do
      ~(tyE, intsE) <- exArity2 "constexpr" args
      ty <- exType tyE
      ints <- exList "data words" intsE >>= mapM (exInt "data word")
      Right (ConstDataArray ty ints)
    "vector" -> ConstVector <$> mapM exConstVal args
    "struct" -> ConstStruct <$> mapM exConstVal args
    "global-addr" -> do
      s <- exArity1 "constexpr" args
      ConstGlobalAddr <$> exStr "global-addr" s
    "bitcast" -> do
      c <- exArity1 "constexpr" args
      ConstBitCast site <$> exConstVal c
    "ptrtoint" -> do
      c <- exArity1 "constexpr" args
      ConstPtrToInt site <$> exConstVal c
    "inttoptr" -> do
      c <- exArity1 "constexpr" args
      ConstIntToPtr site <$> exConstVal c
    "trunc" -> do
      c <- exArity1 "constexpr" args
      ConstTrunc site <$> exConstVal c
    "gep" -> do
      ~(inbE, stE, bE, isE) <- exArity4 "constexpr" args
      inb <- exBit "gep inbounds" inbE
      st <- exType stE
      b <- exConstVal bE
      is <- exList "gep indices" isE >>= mapM exConstVal
      Right (ConstGep inb st b is)
    "add" -> do
      ~(a, b) <- exArity2 "constexpr" args
      ConstAdd <$> exConstVal a <*> exConstVal b
    "sub" -> do
      ~(a, b) <- exArity2 "constexpr" args
      ConstSub <$> exConstVal a <*> exConstVal b
    _ -> Left ("sexpr: unknown constexpr: " ++ h)

-- | A 32-bit word in decimal.
exAsWord32 :: String -> SExp -> Either String Word32
exAsWord32 ctx e = do
  n <- exInt ctx e
  if n >= 0 && n <= 4294967295
    then Right (fromInteger n)
    else Left ("sexpr: out of range for " ++ ctx)

-- ---------------------------------------------------------------------------
-- * Values
-- ---------------------------------------------------------------------------

-- | Numbering context of a value operand: the expected type, the
-- ascription, or the intrinsic type ('TyVoid' for null-like constants
-- in untyped positions, which no writer accepts).
constSite :: Maybe LlvmType -> LlvmValue -> LlvmType
constSite _ (ValConstTy t _) = t
constSite (Just t) (ValConst _) = t
constSite Nothing (ValConst c) = fromMaybe TyVoid (constTypeOfE c)
constSite _ _ = TyVoid

-- | Encode a value with its operand site.
valExp :: Maybe LlvmType -> LlvmValue -> SExp
valExp _ (ValArg i) = SList [SAtom "arg", SInt (toInteger i)]
valExp _ (ValTmp k) = SList [SAtom "tmp", SInt (toInteger k)]
valExp _ (ValGlobal n) = SList [SAtom "global", SStr n]
valExp mt (ValConst c) = constExp (constSite mt (ValConst c)) c
valExp _ (ValConstTy t c) =
  SList [SAtom "const-ty", typeExp t, constExp t c]

-- | Decode a value form.
exVal :: SExp -> Either String LlvmValue
exVal e = do
  ~(h, args) <- exHead "value" e
  case h of
    "arg" -> do
      i <- exArity1 "value" args
      n <- exAsInt "arg" i
      -- Positional indices are definition numbers: negatives name no
      -- definition and are malformed, never out-of-range-but-valid.
      if n < 0
        then Left "sexpr: arg out of range"
        else Right (ValArg n)
    "tmp" -> do
      k <- exArity1 "value" args
      n <- exAsInt "tmp" k
      if n < 0
        then Left "sexpr: tmp out of range"
        else Right (ValTmp n)
    "global" -> do
      n <- exArity1 "value" args
      ValGlobal <$> exStr "global" n
    "const" -> ValConst <$> exConstVal e
    "const-ty" -> do
      ~(tE, cE) <- exArity2 "value" args
      t <- exType tE
      ~(_, cargs) <- exHead "const" cE
      case cargs of
        [_innerTy, cexprE] -> ValConstTy t <$> exCex t cexprE
        _ -> Left "sexpr: bad arity for const"
    _ -> Left ("sexpr: unknown value: " ++ h)

-- ---------------------------------------------------------------------------
-- * Instruction enums
-- ---------------------------------------------------------------------------

binopExp :: Binop -> SExp
binopExp BAdd = SAtom "add"
binopExp BSub = SAtom "sub"
binopExp BMul = SAtom "mul"
binopExp BUDiv = SAtom "udiv"
binopExp BSDiv = SAtom "sdiv"
binopExp BURem = SAtom "urem"
binopExp BSRem = SAtom "srem"
binopExp BShl = SAtom "shl"
binopExp BLShr = SAtom "lshr"
binopExp BAShr = SAtom "ashr"
binopExp BAnd = SAtom "and"
binopExp BOr = SAtom "or"
binopExp BXor = SAtom "xor"
binopExp BFAdd = SAtom "fadd"
binopExp BFSub = SAtom "fsub"
binopExp BFMul = SAtom "fmul"
binopExp BFDiv = SAtom "fdiv"
binopExp BFRem = SAtom "frem"

exBinop :: SExp -> Either String Binop
exBinop e = do
  a <- exAtom "binop" e
  case a of
    "add" -> Right BAdd
    "sub" -> Right BSub
    "mul" -> Right BMul
    "udiv" -> Right BUDiv
    "sdiv" -> Right BSDiv
    "urem" -> Right BURem
    "srem" -> Right BSRem
    "shl" -> Right BShl
    "lshr" -> Right BLShr
    "ashr" -> Right BAShr
    "and" -> Right BAnd
    "or" -> Right BOr
    "xor" -> Right BXor
    "fadd" -> Right BFAdd
    "fsub" -> Right BFSub
    "fmul" -> Right BFMul
    "fdiv" -> Right BFDiv
    "frem" -> Right BFRem
    _ -> Left ("sexpr: unknown binop: " ++ a)

flagExp :: OverflowFlag -> SExp
flagExp NoUnsignedWrap = SAtom "nuw"
flagExp NoSignedWrap = SAtom "nsw"
flagExp Exact = SAtom "exact"

exFlag :: SExp -> Either String OverflowFlag
exFlag e = do
  a <- exAtom "flag" e
  case a of
    "nuw" -> Right NoUnsignedWrap
    "nsw" -> Right NoSignedWrap
    "exact" -> Right Exact
    _ -> Left ("sexpr: unknown flag: " ++ a)

castExp :: CastOp -> SExp
castExp CTrunc = SAtom "trunc"
castExp CZExt = SAtom "zext"
castExp CSExt = SAtom "sext"
castExp CFPTrunc = SAtom "fptrunc"
castExp CFPExt = SAtom "fpext"
castExp CFPToUI = SAtom "fptoui"
castExp CFPToSI = SAtom "fptosi"
castExp CUIToFP = SAtom "uitofp"
castExp CSIToFP = SAtom "sitofp"
castExp CPtrToInt = SAtom "ptrtoint"
castExp CIntToPtr = SAtom "inttoptr"
castExp CBitCast = SAtom "bitcast"

exCast :: SExp -> Either String CastOp
exCast e = do
  a <- exAtom "castop" e
  case a of
    "trunc" -> Right CTrunc
    "zext" -> Right CZExt
    "sext" -> Right CSExt
    "fptrunc" -> Right CFPTrunc
    "fpext" -> Right CFPExt
    "fptoui" -> Right CFPToUI
    "fptosi" -> Right CFPToSI
    "uitofp" -> Right CUIToFP
    "sitofp" -> Right CSIToFP
    "ptrtoint" -> Right CPtrToInt
    "inttoptr" -> Right CIntToPtr
    "bitcast" -> Right CBitCast
    _ -> Left ("sexpr: unknown castop: " ++ a)

icmpExp :: ICmpPred -> SExp
icmpExp ICmpEq = SAtom "eq"
icmpExp ICmpNe = SAtom "ne"
icmpExp ICmpUgt = SAtom "ugt"
icmpExp ICmpUge = SAtom "uge"
icmpExp ICmpUlt = SAtom "ult"
icmpExp ICmpUle = SAtom "ule"
icmpExp ICmpSgt = SAtom "sgt"
icmpExp ICmpSge = SAtom "sge"
icmpExp ICmpSlt = SAtom "slt"
icmpExp ICmpSle = SAtom "sle"

exICmp :: SExp -> Either String ICmpPred
exICmp e = do
  a <- exAtom "icmp" e
  case a of
    "eq" -> Right ICmpEq
    "ne" -> Right ICmpNe
    "ugt" -> Right ICmpUgt
    "uge" -> Right ICmpUge
    "ult" -> Right ICmpUlt
    "ule" -> Right ICmpUle
    "sgt" -> Right ICmpSgt
    "sge" -> Right ICmpSge
    "slt" -> Right ICmpSlt
    "sle" -> Right ICmpSle
    _ -> Left ("sexpr: unknown icmp: " ++ a)

fcmpExp :: FCmpPred -> SExp
fcmpExp FCmpFalse = SAtom "false"
fcmpExp FCmpOeq = SAtom "oeq"
fcmpExp FCmpOgt = SAtom "ogt"
fcmpExp FCmpOge = SAtom "oge"
fcmpExp FCmpOlt = SAtom "olt"
fcmpExp FCmpOle = SAtom "ole"
fcmpExp FCmpOne = SAtom "one"
fcmpExp FCmpOrd = SAtom "ord"
fcmpExp FCmpUeq = SAtom "ueq"
fcmpExp FCmpUgt = SAtom "ugt"
fcmpExp FCmpUge = SAtom "uge"
fcmpExp FCmpUlt = SAtom "ult"
fcmpExp FCmpUle = SAtom "ule"
fcmpExp FCmpUne = SAtom "une"
fcmpExp FCmpUno = SAtom "uno"
fcmpExp FCmpTrue = SAtom "true"

exFCmp :: SExp -> Either String FCmpPred
exFCmp e = do
  a <- exAtom "fcmp" e
  case a of
    "false" -> Right FCmpFalse
    "oeq" -> Right FCmpOeq
    "ogt" -> Right FCmpOgt
    "oge" -> Right FCmpOge
    "olt" -> Right FCmpOlt
    "ole" -> Right FCmpOle
    "one" -> Right FCmpOne
    "ord" -> Right FCmpOrd
    "ueq" -> Right FCmpUeq
    "ugt" -> Right FCmpUgt
    "uge" -> Right FCmpUge
    "ult" -> Right FCmpUlt
    "ule" -> Right FCmpUle
    "une" -> Right FCmpUne
    "uno" -> Right FCmpUno
    "true" -> Right FCmpTrue
    _ -> Left ("sexpr: unknown fcmp: " ++ a)

ordExp :: AtomicOrdering -> SExp
ordExp AOMonotonic = SAtom "monotonic"
ordExp AOAcquire = SAtom "acquire"
ordExp AORelease = SAtom "release"
ordExp AOAcqRel = SAtom "acqrel"
ordExp AOSeqCst = SAtom "seqcst"

exOrd :: SExp -> Either String AtomicOrdering
exOrd e = do
  a <- exAtom "ordering" e
  case a of
    "monotonic" -> Right AOMonotonic
    "acquire" -> Right AOAcquire
    "release" -> Right AORelease
    "acqrel" -> Right AOAcqRel
    "seqcst" -> Right AOSeqCst
    _ -> Left ("sexpr: unknown ordering: " ++ a)

scopeExp :: SyncScope -> SExp
scopeExp SyncSystem = SAtom "system"
scopeExp SyncSingleThread = SAtom "singlethread"

exScope :: SExp -> Either String SyncScope
exScope e = do
  a <- exAtom "scope" e
  case a of
    "system" -> Right SyncSystem
    "singlethread" -> Right SyncSingleThread
    _ -> Left ("sexpr: unknown scope: " ++ a)

rmwExp :: RMWOp -> SExp
rmwExp RMWXchg = SAtom "xchg"
rmwExp RMWAdd = SAtom "add"
rmwExp RMWSub = SAtom "sub"
rmwExp RMWAnd = SAtom "and"
rmwExp RMWNand = SAtom "nand"
rmwExp RMWOr = SAtom "or"
rmwExp RMWXor = SAtom "xor"
rmwExp RMWMax = SAtom "max"
rmwExp RMWMin = SAtom "min"
rmwExp RMWUMax = SAtom "umax"
rmwExp RMWUMin = SAtom "umin"

exRMW :: SExp -> Either String RMWOp
exRMW e = do
  a <- exAtom "rmwop" e
  case a of
    "xchg" -> Right RMWXchg
    "add" -> Right RMWAdd
    "sub" -> Right RMWSub
    "and" -> Right RMWAnd
    "nand" -> Right RMWNand
    "or" -> Right RMWOr
    "xor" -> Right RMWXor
    "max" -> Right RMWMax
    "min" -> Right RMWMin
    "umax" -> Right RMWUMax
    "umin" -> Right RMWUMin
    _ -> Left ("sexpr: unknown rmwop: " ++ a)

tailExp :: TailKind -> SExp
tailExp TailNone = SAtom "none"
tailExp TailCall = SAtom "tail"
tailExp TailMustTail = SAtom "musttail"
tailExp TailNoTail = SAtom "notail"

exTail :: SExp -> Either String TailKind
exTail e = do
  a <- exAtom "tail" e
  case a of
    "none" -> Right TailNone
    "tail" -> Right TailCall
    "musttail" -> Right TailMustTail
    "notail" -> Right TailNoTail
    _ -> Left ("sexpr: unknown tail: " ++ a)

-- ---------------------------------------------------------------------------
-- * Instructions
-- ---------------------------------------------------------------------------

-- | Operand sites mirror the writer's @typedOperands@: 'Nothing' means
-- the type is inferred from the constant itself.
instOpSites :: LlvmInst -> [(Maybe LlvmType, LlvmValue)]
instOpSites inst = case inst of
  IBinop _ _ ty a b -> [(Just ty, a), (Just ty, b)]
  IFNeg ty a -> [(Just ty, a)]
  ICast _ a _ -> [(Nothing, a)]
  ICmp _ ty a b -> [(Just ty, a), (Just ty, b)]
  FCmp _ ty a b -> [(Just ty, a), (Just ty, b)]
  ISelect ty c t e -> [(Just (TyInt 1), c), (Just ty, t), (Just ty, e)]
  IAlloca _ n _ -> [(Nothing, n)]
  IGetElementPtr _ _ b is -> (Just TyPtr, b) : [(Nothing, i) | i <- is]
  ILoad _ p _ _ -> [(Just TyPtr, p)]
  IStore v p _ _ -> [(Nothing, v), (Just TyPtr, p)]
  ILoadAtomic _ p _ _ _ -> [(Just TyPtr, p)]
  IStoreAtomic v p _ _ _ -> [(Nothing, v), (Just TyPtr, p)]
  IFence _ _ -> []
  ICmpXchg _ p c n _ _ _ _ -> [(Just TyPtr, p), (Nothing, c), (Nothing, n)]
  IAtomicRMW _ p v _ _ _ _ -> [(Just TyPtr, p), (Nothing, v)]
  IPhi ty pairs -> [(Just ty, v) | (v, _) <- pairs]
  IExtractValue a _ -> [(Nothing, a)]
  IInsertValue a v _ -> [(Nothing, a), (Nothing, v)]
  IExtractElement v i -> [(Nothing, v), (Nothing, i)]
  IInsertElement v e i -> [(Nothing, v), (Nothing, e), (Nothing, i)]
  IShuffleVector a b msk -> [(Nothing, a), (Nothing, b), (mskSite msk, msk)]
  ICall _ _ ft _ args _ ->
    zip (map Just ps ++ repeat Nothing) args
    where
      ps = case ft of
        TyFun _ params _ -> params
        _ -> []
  IRet Nothing -> []
  IRet (Just (ty, v)) -> [(Just ty, v)]
  IBr _ -> []
  ICondBr c _ _ -> [(Just (TyInt 1), c)]
  ISwitch ty c _ cases ->
    (Just ty, c) : [(Just ty, ValConst vc) | (vc, _) <- cases]
  IUnreachable -> []
  where
    mskSite :: LlvmValue -> Maybe LlvmType
    mskSite (ValConst (ConstVector cs)) =
      Just (TyVector (fromIntegral (length cs)) (TyInt 32))
    mskSite _ = Nothing

-- | Look up the site of one operand value.
siteOf :: [(Maybe LlvmType, LlvmValue)] -> LlvmValue -> Maybe LlvmType
siteOf [] _ = Nothing
siteOf ((mt, v) : rest) x
  | v == x = mt
  | otherwise = siteOf rest x

-- | Encode one operand with its site.
opExp :: [(Maybe LlvmType, LlvmValue)] -> LlvmValue -> SExp
opExp sites v = valExp (siteOf sites v) v

instExp :: LlvmInst -> SExp
instExp inst = case inst of
  IBinop op flags ty a b ->
    SList [ SAtom "binop", binopExp op, SList (map flagExp flags)
          , typeExp ty, opExp sites a, opExp sites b ]
  IFNeg ty a ->
    SList [SAtom "fneg", typeExp ty, opExp sites a]
  ICast op a dt ->
    SList [SAtom "cast", castExp op, opExp sites a, typeExp dt]
  ICmp p ty a b ->
    SList [SAtom "icmp", icmpExp p, typeExp ty, opExp sites a, opExp sites b]
  FCmp p ty a b ->
    SList [SAtom "fcmp", fcmpExp p, typeExp ty, opExp sites a, opExp sites b]
  ISelect ty c t e ->
    SList (SAtom "select" : typeExp ty : map (opExp sites) [c, t, e])
  IAlloca et n mal ->
    SList [SAtom "alloca", typeExp et, opExp sites n, alignExp mal]
  IGetElementPtr inb st b is ->
    SList [ SAtom "gep", bitExp inb, typeExp st, opExp sites b
          , SList (map (opExp sites) is) ]
  ILoad ty p mal vol ->
    SList [SAtom "load", typeExp ty, opExp sites p, alignExp mal, bitExp vol]
  IStore v p mal vol ->
    SList [SAtom "store", opExp sites v, opExp sites p
          , alignExp mal, bitExp vol]
  ILoadAtomic ty p al ao ss ->
    SList [ SAtom "load-atomic", typeExp ty, opExp sites p
          , SInt (toInteger al), ordExp ao, scopeExp ss ]
  IStoreAtomic v p al ao ss ->
    SList [ SAtom "store-atomic", opExp sites v, opExp sites p
          , SInt (toInteger al), ordExp ao, scopeExp ss ]
  IFence ao ss ->
    SList [SAtom "fence", ordExp ao, scopeExp ss]
  ICmpXchg weak p c n succO failO ss mal ->
    SList [ SAtom "cmpxchg", bitExp weak, opExp sites p, opExp sites c
          , opExp sites n, ordExp succO, ordExp failO, scopeExp ss
          , alignExp mal ]
  IAtomicRMW op p v ao ss vol mal ->
    SList [ SAtom "atomicrmw", rmwExp op, opExp sites p, opExp sites v
          , ordExp ao, scopeExp ss, bitExp vol, alignExp mal ]
  IPhi ty pairs ->
    SList [ SAtom "phi", typeExp ty
          , SList [ SList [opExp sites v, SStr b] | (v, b) <- pairs ] ]
  IExtractValue a is ->
    SList [SAtom "extractvalue", opExp sites a
          , SList (map (SInt . toInteger) is)]
  IInsertValue a v is ->
    SList [SAtom "insertvalue", opExp sites a, opExp sites v
          , SList (map (SInt . toInteger) is)]
  IExtractElement v i ->
    SList [SAtom "extractelement", opExp sites v, opExp sites i]
  IInsertElement v e i ->
    SList [ SAtom "insertelement", opExp sites v, opExp sites e
          , opExp sites i ]
  IShuffleVector a b m ->
    SList [ SAtom "shufflevector", opExp sites a, opExp sites b
          , opExp sites m ]
  ICall tk cc ft callee args attrs ->
    SList [ SAtom "call", tailExp tk, ccExp cc, typeExp ft
          , opExp sites callee
          , SList (map (opExp sites) args), attrsExp attrs ]
  IRet Nothing -> SList [SAtom "ret"]
  IRet (Just (ty, v)) -> SList [SAtom "ret", typeExp ty, opExp sites v]
  IBr b -> SList [SAtom "br", SStr b]
  ICondBr c t e ->
    SList [SAtom "condbr", opExp sites c, SStr t, SStr e]
  ISwitch ty c def cases ->
    SList [ SAtom "switch", typeExp ty, opExp sites c, SStr def
          , SList [ SList [constExp ty cc, SStr b] | (cc, b) <- cases ] ]
  IUnreachable -> SList [SAtom "unreachable"]
  where
    sites = instOpSites inst

-- | Decode one instruction form.
exInst :: SExp -> Either String LlvmInst
exInst e = do
  ~(h, args) <- exHead "inst" e
  case h of
    "binop" -> do
      ~(opE, flagsE, tyE, aE, bE) <- exArity5 "inst" args
      op <- exBinop opE
      flags <- exList "flags" flagsE >>= mapM exFlag
      ty <- exType tyE
      a <- exVal aE
      b <- exVal bE
      Right (IBinop op flags ty a b)
    "fneg" -> do
      ~(tyE, aE) <- exArity2 "inst" args
      IFNeg <$> exType tyE <*> exVal aE
    "cast" -> do
      ~(opE, aE, dtE) <- exArity3 "inst" args
      ICast <$> exCast opE <*> exVal aE <*> exType dtE
    "icmp" -> do
      ~(pE, tyE, aE, bE) <- exArity4 "inst" args
      ICmp <$> exICmp pE <*> exType tyE <*> exVal aE <*> exVal bE
    "fcmp" -> do
      ~(pE, tyE, aE, bE) <- exArity4 "inst" args
      FCmp <$> exFCmp pE <*> exType tyE <*> exVal aE <*> exVal bE
    "select" -> do
      ~(tyE, cE, tE, eE) <- exArity4 "inst" args
      ISelect <$> exType tyE <*> exVal cE <*> exVal tE <*> exVal eE
    "alloca" -> do
      ~(etE, nE, malE) <- exArity3 "inst" args
      IAlloca <$> exType etE <*> exVal nE <*> exAlign malE
    "gep" -> do
      ~(inbE, stE, bE, isE) <- exArity4 "inst" args
      inb <- exBit "gep inbounds" inbE
      st <- exType stE
      b <- exVal bE
      is <- exList "gep indices" isE >>= mapM exVal
      Right (IGetElementPtr inb st b is)
    "load" -> do
      ~(tyE, pE, malE, volE) <- exArity4 "inst" args
      ILoad <$> exType tyE <*> exVal pE <*> exAlign malE <*> exBit "volatile" volE
    "store" -> do
      ~(vE, pE, malE, volE) <- exArity4 "inst" args
      IStore <$> exVal vE <*> exVal pE <*> exAlign malE <*> exBit "volatile" volE
    "load-atomic" -> do
      ~(tyE, pE, alE, ordE, ssE) <- exArity5 "inst" args
      ILoadAtomic <$> exType tyE <*> exVal pE <*> exAsInt "align" alE
        <*> exOrd ordE <*> exScope ssE
    "store-atomic" -> do
      ~(vE, pE, alE, ordE, ssE) <- exArity5 "inst" args
      IStoreAtomic <$> exVal vE <*> exVal pE <*> exAsInt "align" alE
        <*> exOrd ordE <*> exScope ssE
    "fence" -> do
      ~(ordE, ssE) <- exArity2 "inst" args
      IFence <$> exOrd ordE <*> exScope ssE
    "cmpxchg" -> do
      ~(weakE, pE, cE, nE, succE, failE, ssE, malE) <- exArity8 "inst" args
      ICmpXchg <$> exBit "weak" weakE <*> exVal pE <*> exVal cE <*> exVal nE
        <*> exOrd succE <*> exOrd failE <*> exScope ssE <*> exAlign malE
    "atomicrmw" -> do
      ~(opE, pE, vE, ordE, ssE, volE, malE) <- exArity7 "inst" args
      IAtomicRMW <$> exRMW opE <*> exVal pE <*> exVal vE
        <*> exOrd ordE <*> exScope ssE <*> exBit "volatile" volE <*> exAlign malE
    "phi" -> do
      ~(tyE, pairsE) <- exArity2 "inst" args
      ty <- exType tyE
      pairList <- exList "phi pairs" pairsE
      pairs <- mapM exPhiPair pairList
      Right (IPhi ty pairs)
    "extractvalue" -> do
      ~(aE, isE) <- exArity2 "inst" args
      a <- exVal aE
      is <- exList "indices" isE >>= mapM (exAsInt "index")
      Right (IExtractValue a is)
    "insertvalue" -> do
      ~(aE, vE, isE) <- exArity3 "inst" args
      a <- exVal aE
      v <- exVal vE
      is <- exList "indices" isE >>= mapM (exAsInt "index")
      Right (IInsertValue a v is)
    "extractelement" -> do
      ~(vE, iE) <- exArity2 "inst" args
      IExtractElement <$> exVal vE <*> exVal iE
    "insertelement" -> do
      ~(vE, eE, iE) <- exArity3 "inst" args
      IInsertElement <$> exVal vE <*> exVal eE <*> exVal iE
    "shufflevector" -> do
      ~(aE, bE, mE) <- exArity3 "inst" args
      IShuffleVector <$> exVal aE <*> exVal bE <*> exVal mE
    "call" -> do
      ~(tkE, ccE, ftE, calleeE, argsE, attrsE) <- exArity6 "inst" args
      tk <- exTail tkE
      cc <- exCC ccE
      ft <- exType ftE
      callee <- exVal calleeE
      argList <- exList "call args" argsE
      callArgs <- mapM exVal argList
      callAttrs <- exAttrs attrsE
      Right (ICall tk cc ft callee callArgs callAttrs)
    "ret" -> case args of
      [] -> Right (IRet Nothing)
      [tyE, vE] -> do
        ty <- exType tyE
        v <- exVal vE
        Right (IRet (Just (ty, v)))
      _ -> Left "sexpr: bad arity for inst"
    "br" -> do
      bE <- exArity1 "inst" args
      IBr <$> exStr "block" bE
    "condbr" -> do
      ~(cE, tE, eE) <- exArity3 "inst" args
      ICondBr <$> exVal cE <*> exStr "block" tE <*> exStr "block" eE
    "switch" -> do
      ~(tyE, cE, defE, casesE) <- exArity4 "inst" args
      ty <- exType tyE
      c <- exVal cE
      def <- exStr "block" defE
      caseList <- exList "switch cases" casesE
      cases <- mapM exSwitchCase caseList
      Right (ISwitch ty c def cases)
    "unreachable" -> exArity "inst" 0 args >> Right IUnreachable
    _ -> Left ("sexpr: unknown inst: " ++ h)

-- | One @(value block)@ phi entry.
exPhiPair :: SExp -> Either String (LlvmValue, String)
exPhiPair e = do
  pair <- exList "phi pair" e
  case pair of
    [vE, bE] -> (,) <$> exVal vE <*> exStr "block" bE
    _ -> Left "sexpr: bad arity for phi pair"

-- | One @(const block)@ switch case.
exSwitchCase :: SExp -> Either String (LlvmConst, String)
exSwitchCase e = do
  pairs <- exList "switch case" e
  case pairs of
    [cE, bE] -> (,) <$> exConstVal cE <*> exStr "block" bE
    _ -> Left "sexpr: bad arity for switch case"

-- | An optional alignment. Non-positive byte counts are malformed
-- (the writer rejects them at emission), so they fail closed here
-- instead of round-tripping into the pipeline.
exAlign :: SExp -> Either String (Maybe Int)
exAlign e = do
  ~(h, args) <- exHead "align" e
  case h of
    "no-align" -> exArity "align" 0 args >> Right Nothing
    "align" -> do
      n <- exArity1 "align" args
      a <- exAsInt "align" n
      if a <= 0
        then Left "sexpr: align out of range"
        else Right (Just a)
    _ -> Left ("sexpr: expected align: " ++ h)

-- ---------------------------------------------------------------------------
-- * Globals, aliases, functions, modules
-- ---------------------------------------------------------------------------

globExp :: LlvmGlobal -> SExp
globExp g = SList
  [ SAtom "global", SStr (globName g), linkExp (globLinkage g)
  , visExp (globVisibility g), bitExp (globIsConst g), typeExp (globType g)
  , initExp (globInit g), sectionExp (globSection g), alignExp (globAlign g)
  , unExp (globUnnamedAddr g), attrsExp (globAttrs g)
  ]
  where
    initExp :: Maybe LlvmConst -> SExp
    initExp Nothing = SList [SAtom "no-init"]
    initExp (Just c) =
      SList [SAtom "init", constExp (fromMaybe (globType g) (constTypeOfE c)) c]

exGlob :: SExp -> Either String LlvmGlobal
exGlob e = do
  ~(h, args) <- exHead "global" e
  case h of
    "global" -> do
      parts <- exArity "global" 10 args
      case parts of
        [nE, lnkE, visE, constE, tyE, initE, secE, alE, unE, attrsE] ->
          exGlobParts nE lnkE visE constE tyE initE secE alE unE attrsE
        _ -> Left "sexpr: impossible arity for global"
    _ -> Left ("sexpr: expected global: " ++ h)

exGlobParts :: SExp -> SExp -> SExp -> SExp -> SExp -> SExp -> SExp -> SExp
            -> SExp -> SExp -> Either String LlvmGlobal
exGlobParts nE lnkE visE constE tyE initE secE alE unE attrsE = do
  name <- exStr "global" nE
  lnk <- exLink lnkE
  vis <- exVis visE
  isConst <- exBit "const" constE
  ty <- exType tyE
  initC <- exInit initE
  sec <- exSection secE
  mal <- exAlign alE
  un <- exUn unE
  attrs <- exAttrs attrsE
  Right LlvmGlobal
    { globName = name
    , globLinkage = lnk
    , globVisibility = vis
    , globIsConst = isConst
    , globType = ty
    , globInit = initC
    , globSection = sec
    , globAlign = mal
    , globUnnamedAddr = un
    , globAttrs = attrs
    }

-- | An optional initializer.
exInit :: SExp -> Either String (Maybe LlvmConst)
exInit e = do
  ~(h, args) <- exHead "init" e
  case h of
    "no-init" -> exArity "init" 0 args >> Right Nothing
    "init" -> do
      cE <- exArity1 "init" args
      Just <$> exConstVal cE
    _ -> Left ("sexpr: expected init: " ++ h)

-- | An optional section name.
exSection :: SExp -> Either String (Maybe String)
exSection e = do
  ~(h, args) <- exHead "section" e
  case h of
    "no-section" -> exArity "section" 0 args >> Right Nothing
    "section" -> do
      sE <- exArity1 "section" args
      Just <$> exStr "section" sE
    _ -> Left ("sexpr: expected section: " ++ h)

aliasExp :: LlvmAlias -> SExp
aliasExp a = SList
  [ SAtom "alias", SStr (aliasName a), linkExp (aliasLinkage a)
  , visExp (aliasVisibility a), typeExp (aliasType a)
  , SStr (aliasTarget a), unExp (aliasUnnamedAddr a)
  ]

exAlias :: SExp -> Either String LlvmAlias
exAlias e = do
  ~(h, args) <- exHead "alias" e
  case h of
    "alias" -> do
      ~(nE, lnkE, visE, tyE, targetE, unE) <- exArity6 "alias" args
      name <- exStr "alias" nE
      lnk <- exLink lnkE
      vis <- exVis visE
      ty <- exType tyE
      target <- exStr "target" targetE
      un <- exUn unE
      Right LlvmAlias
        { aliasName = name
        , aliasLinkage = lnk
        , aliasVisibility = vis
        , aliasType = ty
        , aliasTarget = target
        , aliasUnnamedAddr = un
        }
    _ -> Left ("sexpr: expected alias: " ++ h)

paramExp :: (LlvmType, [LlvmAttr]) -> SExp
paramExp (t, as) = SList [typeExp t, attrsExp as]

exParam :: SExp -> Either String (LlvmType, [LlvmAttr])
exParam e = do
  pair <- exList "param" e
  case pair of
    [tE, asE] -> (,) <$> exType tE <*> exAttrs asE
    _ -> Left "sexpr: bad arity for param"

prefixExp :: Maybe (LlvmType, LlvmConst) -> SExp
prefixExp Nothing = SList [SAtom "no-prefix"]
prefixExp (Just (t, c)) = SList [SAtom "prefix", typeExp t, constExp t c]

exPrefix :: SExp -> Either String (Maybe (LlvmType, LlvmConst))
exPrefix e = do
  ~(h, args) <- exHead "prefix" e
  case h of
    "no-prefix" -> exArity "prefix" 0 args >> Right Nothing
    "prefix" -> do
      ~(tE, cE) <- exArity2 "prefix" args
      t <- exType tE
      c <- exConstVal cE
      Right (Just (t, c))
    _ -> Left ("sexpr: expected prefix: " ++ h)

blockExp :: LlvmBlock -> SExp
blockExp (LlvmBlock n is) =
  SList (SAtom "block" : SStr n : map instExp is)

exBlock :: SExp -> Either String LlvmBlock
exBlock e = do
  ~(h, args) <- exHead "block" e
  case h of
    "block" -> case args of
      -- The grammar requires @inst+@: an instruction-less block has
      -- no terminator and is malformed, never an empty body.
      (nE : isE@(_ : _)) ->
        LlvmBlock <$> exStr "block" nE <*> mapM exInst isE
      _ -> Left "sexpr: bad arity for block"
    _ -> Left ("sexpr: expected block: " ++ h)

bodyExp :: Maybe [LlvmBlock] -> SExp
bodyExp Nothing = SList [SAtom "decl"]
bodyExp (Just blks) = SList (SAtom "body" : map blockExp blks)

exBody :: SExp -> Either String (Maybe [LlvmBlock])
exBody e = do
  ~(h, args) <- exHead "body" e
  case h of
    "decl" -> exArity "body" 0 args >> Right Nothing
    -- The grammar requires @body+@: a definition with no blocks has
    -- no entry and is malformed, never an empty function.
    "body" -> case args of
      (_ : _) -> Just <$> mapM exBlock args
      [] -> Left "sexpr: bad arity for body"
    _ -> Left ("sexpr: expected body: " ++ h)

funcExp :: LlvmFunc -> SExp
funcExp f = SList
  [ SAtom "func", SStr (funName f), linkExp (funLinkage f)
  , visExp (funVisibility f), ccExp (funCallConv f)
  , typeExp (funRetType f)
  , SList (SAtom "params" : map paramExp (funParams f))
  , attrsExp (funRetAttrs f), attrsExp (funAttrs f)
  , sectionExp (funSection f), alignExp (funAlign f)
  , unExp (funUnnamedAddr f), prefixExp (funPrefixData f)
  , bodyExp (funBody f)
  ]

exFunc :: SExp -> Either String LlvmFunc
exFunc e = do
  ~(h, args) <- exHead "func" e
  case h of
    "func" -> do
      parts <- exArity "func" 13 args
      case parts of
        [nE, lnkE, visE, ccE, retE, paramsE, retAE, fnAE, secE, alE, unE,
         prefixE, bodyE] -> do
          exFuncParts nE lnkE visE ccE retE paramsE retAE fnAE secE alE unE
            prefixE bodyE
        _ -> Left "sexpr: impossible arity for func"
    _ -> Left ("sexpr: expected func: " ++ h)

exParams :: [SExp] -> Either String [(LlvmType, [LlvmAttr])]
exParams (SAtom "params" : rest) = mapM exParam rest
exParams _ = Left "sexpr: expected params"

exFuncParts :: SExp -> SExp -> SExp -> SExp -> SExp -> SExp -> SExp -> SExp
            -> SExp -> SExp -> SExp -> SExp -> SExp -> Either String LlvmFunc
exFuncParts nE lnkE visE ccE retE paramsE retAE fnAE secE alE unE
            prefixE bodyE = do
  name <- exStr "func" nE
  lnk <- exLink lnkE
  vis <- exVis visE
  cc <- exCC ccE
  ret <- exType retE
  plist <- exList "params" paramsE >>= exParams
  retA <- exAttrs retAE
  fnA <- exAttrs fnAE
  sec <- exSection secE
  mal <- exAlign alE
  un <- exUn unE
  prefixC <- exPrefix prefixE
  bod <- exBody bodyE
  Right LlvmFunc
    { funName = name
    , funLinkage = lnk
    , funVisibility = vis
    , funCallConv = cc
    , funRetType = ret
    , funParams = plist
    , funRetAttrs = retA
    , funAttrs = fnA
    , funSection = sec
    , funAlign = mal
    , funUnnamedAddr = un
    , funPrefixData = prefixC
    , funBody = bod
    }

modExp :: LlvmModule -> SExp
modExp m = SList
  [ SAtom "module", SInt 2
  , SStr (modTriple m), SStr (modDataLayout m), SStr (modSourceFile m)
  , bitExp (modThinLtoSummary m)
  , SList (SAtom "globals" : map globExp (modGlobals m))
  , SList (SAtom "aliases" : map aliasExp (modAliases m))
  , SList (SAtom "funcs" : map funcExp (modFuncs m))
  ]

exMod :: SExp -> Either String LlvmModule
exMod e = do
  ~(h, args) <- exHead "module" e
  case h of
    "module" -> do
      ~(vE, tripleE, layoutE, sourceE, thinE, globalsE, aliasesE, funcsE)
        <- exArity8 "module" args
      v <- exInt "module version" vE
      if v /= 2
        then Left "sexpr: unsupported module version"
        else do
          triple <- exStr "triple" tripleE
          layout <- exStr "layout" layoutE
          source <- exStr "source" sourceE
          thin <- exBit "thin-lto" thinE
          globals <- exSectionList "globals" globalsE >>= mapM exGlob
          aliases <- exSectionList "aliases" aliasesE >>= mapM exAlias
          funcs <- exSectionList "funcs" funcsE >>= mapM exFunc
          Right LlvmModule
            { modTriple = triple
            , modDataLayout = layout
            , modSourceFile = source
            , modGlobals = globals
            , modAliases = aliases
            , modFuncs = funcs
            , modThinLtoSummary = thin
            }
    _ -> Left "sexpr: expected module"

-- | Unwrap a headed top-level section list.
exSectionList :: String -> SExp -> Either String [SExp]
exSectionList ctx e = do
  ~(h, args) <- exHead ctx e
  if h == ctx
    then Right args
    else Left ("sexpr: expected " ++ ctx)
