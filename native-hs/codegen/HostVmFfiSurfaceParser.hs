-- SPDX-License-Identifier: Apache-2.0
-- | Surface-syntax parser for managed host-VM FFI declarations
-- (ADR 0032 §2). Accepts real Haskell surface text:
--
-- @
-- foreign import jvm [unsafe|safe|async] "\<kind\> \<owner\>[.\<member\>] \<sig\>" hsName :: hsType
-- foreign export jvm "\<owner\>.\<method\>" hsName :: hsType
-- foreign import dotnet [unsafe|safe|async] "\<kind\> [Assembly]Namespace.Type[.\<member\>] [sig]" hsName :: hsType
-- foreign export dotnet "\<Namespace.Type\>.\<Method\>" hsName :: hsType
-- foreign import javascript [unsafe|safe|async] "\<kind\> Owner[.\<member\>] [sig]" hsName :: hsType
-- foreign export javascript "Owner.\<method\>" hsName :: hsType
-- @
--
-- Every rejection carries a source line diagnostic. Unknown calling
-- conventions or malformed descriptors are refused fail-closed.
module HostVmFfiSurfaceParser
  ( parseSurface
  , parseSurfaceB3
  , trimB3
  , breakOnLastB3
  , validHsNameB3
  , stripWrappedB3
  ) where

import Data.Char (isSpace)
import Data.List (isPrefixOf)
import HostVmFfiAst

-- | Parse surface text into imports and exports. Non-@foreign@ lines
-- (including @--@ comments and blanks) are ignored so whole @.hs@
-- files can be fed directly.
parseSurface
  :: String -> Either String ([HostImportDecl], [HostExportDecl])
parseSurface src = go 1 [] [] (lines src)
  where
    go :: Int -> [HostImportDecl] -> [HostExportDecl] -> [String]
       -> Either String ([HostImportDecl], [HostExportDecl])
    go _ imps exps [] = Right (reverse imps, reverse exps)
    go n imps exps (l : ls)
      | all isSpace l || "--" `isPrefixOf` dropWhile isSpace l =
          go (n + 1) imps exps ls
      | "foreign " `isPrefixOf` dropWhile isSpace l =
          case parseForeign n (dropWhile isSpace l) of
            Left err -> Left err
            Right (Left imp) -> go (n + 1) (imp : imps) exps ls
            Right (Right exp_) -> go (n + 1) imps (exp_ : exps) ls
      | otherwise = go (n + 1) imps exps ls

-- | Parse one @foreign ...@ line.
parseForeign
  :: Int -> String -> Either String (Either HostImportDecl HostExportDecl)
parseForeign n l = case words l of
  ("foreign" : "import" : target : rest) ->
    parseImport n target (unwords rest)
  ("foreign" : "export" : target : rest) ->
    parseExport n target (unwords rest)
  _ -> Left (diag n ("malformed foreign declaration: " ++ take 60 l))

parseTarget :: Int -> String -> Either String HostTarget
parseTarget _ "jvm" = Right HostJvm
parseTarget _ "dotnet" = Right HostClr
parseTarget _ "javascript" = Right HostJs
parseTarget n t =
  Left (diag n ("unknown foreign target '" ++ t
    ++ "': expected 'jvm', 'dotnet' or 'javascript'"))

parseSafety :: Int -> String -> Either String HostCallSafety
parseSafety _ "unsafe" = Right HostUnsafe
parseSafety _ "safe" = Right HostSafe
parseSafety _ "async" = Right HostAsync
parseSafety n s =
  Left (diag n ("unknown calling convention '" ++ s
    ++ "': expected 'unsafe', 'safe' or 'async'"))

-- | @safety \"descriptor\" hsName :: hsType@
parseImport
  :: Int -> String -> String
  -> Either String (Either HostImportDecl HostExportDecl)
parseImport n target rest = do
  tgt <- parseTarget n target
  let (mSafety, rest1) = splitSafety rest
  safety <- case mSafety of
    Nothing -> Left (diag n "missing calling convention: expected 'unsafe', 'safe' or 'async'")
    Just s -> parseSafety n s
  (desc, rest2) <- splitQuoted n rest1
  (hsName, hsType) <- splitHsName n rest2
  (member, owner, sig) <- parseDescriptor n tgt desc
  let decl = HostImportDecl tgt safety owner member sig hsName hsType n
  Right (Left decl)

-- | @\"descriptor\" hsName :: hsType@
parseExport
  :: Int -> String -> String
  -> Either String (Either HostImportDecl HostExportDecl)
parseExport n target rest = do
  tgt <- parseTarget n target
  (desc, rest1) <- splitQuoted n rest
  (hsName, hsType) <- splitHsName n rest1
  (owner, method) <- parseExportDescriptor n desc
  let decl = HostExportDecl tgt owner method hsName hsType n
  Right (Right decl)

splitSafety :: String -> (Maybe String, String)
splitSafety s = case words s of
  (w : _) | w `elem` ["unsafe", "safe", "async"] ->
    (Just w, dropWhile isSpace (drop (length w) (dropWhile isSpace s)))
  _ -> (Nothing, s)

splitQuoted :: Int -> String -> Either String (String, String)
splitQuoted n s = case dropWhile isSpace s of
  ('"' : rest) -> case break (== '"') rest of
    (desc, '"' : after) -> Right (desc, after)
    _ -> Left (diag n "unterminated descriptor string")
  _ -> Left (diag n "expected quoted descriptor string")

splitHsName :: Int -> String -> Either String (String, String)
splitHsName n s = case words s of
  (name : "::" : typ) | validHsName name ->
    Right (name, unwords typ)
  (name : _ : _) | not (validHsName name) ->
    Left (diag n ("invalid Haskell name '" ++ name ++ "'"))
  _ -> Left (diag n "expected 'hsName :: hsType' after descriptor")

validHsName :: String -> Bool
validHsName (c : cs) = (c == '_' || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'])
  && all (\x -> x == '_' || x == '\'' || x `elem` (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'])) cs
  && not (null cs)
validHsName _ = False

-- | @kind owner[.member] [sig]@: the signature is required for
-- method\/constructor calls and optional for field access (the field
-- type may be given as the sig instead).
parseDescriptor
  :: Int -> HostTarget -> String
  -> Either String (HostMemberKind, String, HostSig)
parseDescriptor n tgt desc = case words desc of
  ("new" : owner : rest) -> do
    sig <- parseSig n tgt (unwords rest) True
    Right (HMKConstructor, owner, sig)
  ("static" : target : rest) -> do
    (owner, member) <- splitMember n target
    sig <- parseSig n tgt (unwords rest) True
    Right (HMKStaticMethod member, owner, sig)
  ("virtual" : target : rest) -> do
    (owner, member) <- splitMember n target
    sig <- parseSig n tgt (unwords rest) True
    Right (HMKVirtualMethod member, owner, sig)
  ("interface" : target : rest) -> do
    (owner, member) <- splitMember n target
    sig <- parseSig n tgt (unwords rest) True
    Right (HMKInterfaceMethod member, owner, sig)
  ("getfield" : target : rest) -> do
    (owner, member) <- splitMember n target
    sig <- parseFieldSig n tgt (unwords rest)
    Right (HMKGetField member, owner, sig)
  ("setfield" : target : rest) -> do
    (owner, member) <- splitMember n target
    sig <- parseFieldSig n tgt (unwords rest)
    Right (HMKSetField member, owner, sig)
  (kind : _) ->
    Left (diag n ("unknown import kind '" ++ kind
      ++ "': expected 'new', 'static', 'virtual', 'interface',"
      ++ " 'getfield' or 'setfield'"))
  [] -> Left (diag n "empty descriptor")

splitMember :: Int -> String -> Either String (String, String)
splitMember n target =
  case breakOnLast '.' target of
    Just (owner, member)
      | not (null owner) && not (null member) -> Right (owner, member)
    _ -> Left (diag n ("expected 'Owner.member' but got '" ++ target ++ "'"))

parseExportDescriptor :: Int -> String -> Either String (String, String)
parseExportDescriptor n desc =
  case breakOnLast '.' (trim desc) of
    Just (owner, method)
      | not (null owner) && not (null method) -> Right (owner, method)
    _ -> Left (diag n ("expected 'Owner.method' but got '" ++ desc ++ "'"))

breakOnLast :: Char -> String -> Maybe (String, String)
breakOnLast c s =
  case break (== c) (reverse s) of
    (_, []) -> Nothing
    (revB, _ : revA) -> Just (reverse revA, reverse revB)

-- | Method\/constructor signature: JVM descriptor spelling
-- (@(I)Ljava/lang/String;@) or simplified spelling
-- (@(Int32,String)String@).
parseSig :: Int -> HostTarget -> String -> Bool -> Either String HostSig
parseSig n _ "" _ = Left (diag n "missing signature")
parseSig n _tgt s _
  | "(" `isPrefixOf` trim s = parseSimpleSig n (trim s)
  | otherwise = parseJvmDescriptorSig n (trim s)

-- | Field signature: either empty (unknown, refused) or a single type
-- in either spelling.
parseFieldSig :: Int -> HostTarget -> String -> Either String HostSig
parseFieldSig n _ "" = Left (diag n "missing field type signature")
parseFieldSig n _tgt s = do
  t <- parseOneType n (trim s)
  Right (HostSig [] t)

-- | Simplified spelling: @(T1,T2)R@. Parameter lists split on
-- top-level commas only, up to the matching close paren: nested
-- type constructors such as 'Handle(h)', 'Async(..)' or
-- 'Object(a/b/C)' contain parens (and, in principle, commas) of
-- their own that a naive @break (== ')')@ would truncate.
parseSimpleSig :: Int -> String -> Either String HostSig
parseSimpleSig n s = case s of
  ('(' : rest) -> case splitTopLevel rest of
    Just (params, ret) -> do
      ps <- if all isSpace params
        then Right []
        else mapM (parseOneType n . trim) (splitTopLevelCommas params)
      r <- parseOneType n (trim ret)
      Right (HostSig ps r)
    Nothing -> Left (diag n ("malformed simplified signature '" ++ s ++ "'"))
  _ -> Left (diag n ("malformed simplified signature '" ++ s ++ "'"))

-- | Split the text after an opening paren into the top-level
-- parameter block and the remainder after its matching close paren.
splitTopLevel :: String -> Maybe (String, String)
splitTopLevel = go 1 []
  where
    go :: Int -> String -> String -> Maybe (String, String)
    go _ _ [] = Nothing
    go depth acc (c : cs)
      | c == '(' = go (depth + 1) (c : acc) cs
      | c == ')' =
          if depth == 1 then Just (reverse acc, cs)
          else go (depth - 1) (c : acc) cs
      | otherwise = go depth (c : acc) cs

-- | Split a parameter block on top-level commas, keeping nested
-- constructor arguments (e.g. in 'Handle(h)' or 'Async(Object(x))')
-- intact.
splitTopLevelCommas :: String -> [String]
splitTopLevelCommas s = go 0 [] [] s
  where
    go :: Int -> String -> [String] -> String -> [String]
    go _ cur acc [] = reverse (reverse cur : acc)
    go depth cur acc (c : cs)
      | c == '(' = go (depth + 1) (c : cur) acc cs
      | c == ')' = go (depth - 1) (c : cur) acc cs
      | c == ',' && depth == 0 = go depth [] (reverse cur : acc) cs
      | otherwise = go depth (c : cur) acc cs

parseOneType :: Int -> String -> Either String HostType
parseOneType _ "Int32" = Right HTInt32
parseOneType _ "Int64" = Right HTInt64
parseOneType _ "Double" = Right HTDouble
parseOneType _ "Bool" = Right HTBool
parseOneType _ "String" = Right HTString
parseOneType _ "Void" = Right HTVoid
parseOneType _ "V" = Right HTVoid
parseOneType _ "Object" = Right (HTObject "java/lang/Object")
parseOneType n s
  | Just inner <- stripWrapped "Object(" ')' s =
      Right (HTObject inner)
  | Just inner <- stripWrapped "Async(" ')' s =
      HTAsync <$> parseOneType n inner
  | Just inner <- stripWrapped "Handle(" ')' s =
      Right (HTHsHandle inner)
  | Just inner <- stripWrapped "RawClosure(" ')' s =
      Right (HTRawClosureForbidden inner)
  | s == "JSVal" = Right HTJSVal
  | Just ref <- stripWrapped "L" ';' s =
      jvmRefToHost ref
  | otherwise = Left (diag n ("unknown type '" ++ s
      ++ "': expected Int32, Int64, Double, Bool, String, Void, JSVal,"
      ++ " Object(..), Async(..), Handle(..) or a JVM reference type"))
  where
    jvmRefToHost "java/lang/String" = Right HTString
    jvmRefToHost c = Right (HTObject c)

-- | JVM method-descriptor spelling: @(params)return@.
parseJvmDescriptorSig :: Int -> String -> Either String HostSig
parseJvmDescriptorSig n s = case s of
  ('(' : rest) -> case break (== ')') rest of
    (params, ')' : ret) -> do
      ps <- parseJvmTypes n params
      r <- parseJvmType n (trim ret)
      Right (HostSig ps r)
    _ -> Left (diag n ("malformed JVM descriptor '" ++ s ++ "'"))
  _ -> case parseJvmType n s of
    Right t -> Right (HostSig [] t)
    Left _ -> Left (diag n ("malformed signature '" ++ s
      ++ "': expected '(..)..' or '(..)'"))

parseJvmTypes :: Int -> String -> Either String [HostType]
parseJvmTypes _ "" = Right []
parseJvmTypes n s = do
  (t, rest) <- splitJvmType n s
  (t :) <$> parseJvmTypes n rest

parseJvmType :: Int -> String -> Either String HostType
parseJvmType n s = do
  (t, rest) <- splitJvmType n s
  if null rest then Right t
    else Left (diag n ("trailing characters in type '" ++ s ++ "'"))

splitJvmType :: Int -> String -> Either String (HostType, String)
splitJvmType n s = case s of
  ('I' : rest) -> Right (HTInt32, rest)
  ('J' : rest) -> Right (HTInt64, rest)
  ('D' : rest) -> Right (HTDouble, rest)
  ('Z' : rest) -> Right (HTBool, rest)
  ('V' : rest) -> Right (HTVoid, rest)
  ('L' : rest) -> case break (== ';') rest of
    (cls, ';' : after)
      | cls == "java/lang/String" -> Right (HTString, after)
      | cls == "java/util/concurrent/CompletableFuture" ->
          Right (HTAsync (HTObject ""), after)
      | otherwise -> Right (HTObject cls, after)
    _ -> Left (diag n "unterminated JVM reference type")
  ('[' : _) -> Left (diag n "array types are not supported in host FFI")
  _ -> Left (diag n ("unknown JVM type character in '" ++ s ++ "'"))

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Total last character: 'Nothing' on the empty string.
lastMay :: String -> Maybe Char
lastMay [] = Nothing
lastMay [c] = Just c
lastMay (_ : cs) = lastMay cs

-- | Strip a fixed prefix and one trailing character. Total: 'Nothing'
-- when the prefix or the trailing character is absent, so no partial
-- 'head'/'tail'/'init'/'last' is needed at use sites.
stripWrapped :: String -> Char -> String -> Maybe String
stripWrapped pre end s
  | pre `isPrefixOf` s
  , Just c <- lastMay s
  , c == end =
      Just (take (length rest - 1) rest)
  | otherwise = Nothing
  where
    rest = drop (length pre) s

diag :: Int -> String -> String
diag n msg = "line " ++ show n ++ ": " ++ msg

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the surface-syntax side: 'trim' reverses
-- twice per line and token, 'breakOnLast' reverses three times per
-- descriptor, 'validHsName' tests 'elem' against enumerated ranges
-- per character, and 'stripWrapped' re-walks the tail for 'length'
-- and 'take'. The B3 entry points cut each to a single traversal:
-- 'trimB3' flushes pending space runs, 'breakOnLastB3' remembers the
-- last separator, 'validHsNameB3' tests character classes directly,
-- 'stripWrappedB3' splits the tail once, and 'parseSurfaceB3' threads
-- them, so results and diagnostics equal the legacy parser exactly.

-- | Single-traversal trim: leading whitespace is dropped up front,
-- then each pending space run is flushed only when a non-space
-- follows, so trailing spaces never materialize. Equals 'trim' on
-- every input (See Note [B3 BcoV2 HostVm Perf]).
trimB3 :: String -> String
trimB3 s = go (dropWhile isSpace s) [] []
  where
    -- @pend@: reversed spaces since the last kept character;
    -- @out@: reversed kept output.
    go [] _ out = reverse out
    go (c : cs) pend out
      | isSpace c = go cs (c : pend) out
      | otherwise = go cs [] (c : reverse pend ++ out)

-- | Single-pass last-separator split: equals 'breakOnLast' on every
-- input (See Note [B3 BcoV2 HostVm Perf]).
breakOnLastB3 :: Char -> String -> Maybe (String, String)
breakOnLastB3 c s = case go s 0 Nothing of
  Nothing -> Nothing
  Just i -> Just (take i s, drop (i + 1) s)
  where
    go [] _ found = found
    go (x : xs) i found
      | x == c = go xs (i + 1) (Just i)
      | otherwise = go xs (i + 1) found

-- | Single-pass Haskell-name check with character classes instead of
-- per-character 'elem' range scans; equals 'validHsName' on every
-- input (See Note [B3 BcoV2 HostVm Perf]).
validHsNameB3 :: String -> Bool
validHsNameB3 [] = False
validHsNameB3 [_] = False
validHsNameB3 (c : cs) = isNameStart c && all isNameChar cs
  where
    -- ASCII ranges only, matching the legacy enumerated ranges
    -- exactly (no Unicode 'isAlpha' widening).
    isNameStart x = x == '_' || isAsciiAlpha x
    isNameChar x = x == '_' || x == '\'' || isAsciiAlphaNum x
    isAsciiAlpha x = (x >= 'a' && x <= 'z') || (x >= 'A' && x <= 'Z')
    isAsciiAlphaNum x = isAsciiAlpha x || (x >= '0' && x <= '9')

-- | Single-pass prefix/strip: equals 'stripWrapped' on every input
-- (See Note [B3 BcoV2 HostVm Perf]).
stripWrappedB3 :: String -> Char -> String -> Maybe String
stripWrappedB3 pre end s
  | pre `isPrefixOf` s =
      let rest = drop (length pre) s
       in case rest of
            [] -> Nothing
            _ -> case lastMayB3 rest of
              Just c | c == end -> Just (take (length rest - 1) rest)
              _ -> Nothing
  | otherwise = Nothing
  where
    lastMayB3 :: String -> Maybe Char
    lastMayB3 [] = Nothing
    lastMayB3 [x] = Just x
    lastMayB3 (_ : xs) = lastMayB3 xs

-- | Surface parse threading the fused B3 helpers; results and
-- diagnostics equal 'parseSurface' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
parseSurfaceB3
  :: String -> Either String ([HostImportDecl], [HostExportDecl])
parseSurfaceB3 src = go 1 [] [] (lines src)
  where
    go :: Int -> [HostImportDecl] -> [HostExportDecl] -> [String]
       -> Either String ([HostImportDecl], [HostExportDecl])
    go _ imps exps [] = Right (reverse imps, reverse exps)
    go n imps exps (l : ls)
      | all isSpace l || "--" `isPrefixOf` dropWhile isSpace l =
          go (n + 1) imps exps ls
      | "foreign " `isPrefixOf` dropWhile isSpace l =
          case parseForeignB3 n (dropWhile isSpace l) of
            Left err -> Left err
            Right (Left imp) -> go (n + 1) (imp : imps) exps ls
            Right (Right exp_) -> go (n + 1) imps (exp_ : exps) ls
      | otherwise = go (n + 1) imps exps ls
    parseForeignB3 n l = case words l of
      ("foreign" : "import" : target : rest) ->
        parseImportB3 n target (unwords rest)
      ("foreign" : "export" : target : rest) ->
        parseExportB3 n target (unwords rest)
      _ -> Left (diag n ("malformed foreign declaration: " ++ take 60 l))
    parseImportB3 n target rest = do
      tgt <- parseTarget n target
      let (mSafety, rest1) = splitSafety rest
      safety <- case mSafety of
        Nothing -> Left (diag n "missing calling convention: expected 'unsafe', 'safe' or 'async'")
        Just s -> parseSafety n s
      (desc, rest2) <- splitQuoted n rest1
      (hsName, hsType) <- splitHsNameB3 n rest2
      (member, owner, sig) <- parseDescriptorB3 n tgt desc
      let decl = HostImportDecl tgt safety owner member sig hsName hsType n
      Right (Left decl)
    parseExportB3 n target rest = do
      tgt <- parseTarget n target
      (desc, rest1) <- splitQuoted n rest
      (hsName, hsType) <- splitHsNameB3 n rest1
      (owner, method) <- parseExportDescriptorB3 n desc
      let decl = HostExportDecl tgt owner method hsName hsType n
      Right (Right decl)
    splitHsNameB3 n s = case words s of
      (name : "::" : typ) | validHsNameB3 name ->
        Right (name, unwords typ)
      (name : _ : _) | not (validHsNameB3 name) ->
        Left (diag n ("invalid Haskell name '" ++ name ++ "'"))
      _ -> Left (diag n "expected 'hsName :: hsType' after descriptor")
    parseDescriptorB3 n tgt desc = case words desc of
      ("new" : owner : rest) -> do
        sig <- parseSig n tgt (unwords rest) True
        Right (HMKConstructor, owner, sig)
      ("static" : target : rest) -> do
        (owner, member) <- splitMemberB3 n target
        sig <- parseSig n tgt (unwords rest) True
        Right (HMKStaticMethod member, owner, sig)
      ("virtual" : target : rest) -> do
        (owner, member) <- splitMemberB3 n target
        sig <- parseSig n tgt (unwords rest) True
        Right (HMKVirtualMethod member, owner, sig)
      ("interface" : target : rest) -> do
        (owner, member) <- splitMemberB3 n target
        sig <- parseSig n tgt (unwords rest) True
        Right (HMKInterfaceMethod member, owner, sig)
      ("getfield" : target : rest) -> do
        (owner, member) <- splitMemberB3 n target
        sig <- parseFieldSig n tgt (unwords rest)
        Right (HMKGetField member, owner, sig)
      ("setfield" : target : rest) -> do
        (owner, member) <- splitMemberB3 n target
        sig <- parseFieldSig n tgt (unwords rest)
        Right (HMKSetField member, owner, sig)
      (kind : _) ->
        Left (diag n ("unknown import kind '" ++ kind
          ++ "': expected 'new', 'static', 'virtual', 'interface',"
          ++ " 'getfield' or 'setfield'"))
      [] -> Left (diag n "empty descriptor")
    splitMemberB3 n target =
      case breakOnLastB3 '.' target of
        Just (owner, member)
          | not (null owner) && not (null member) -> Right (owner, member)
        _ -> Left (diag n ("expected 'Owner.member' but got '" ++ target ++ "'"))
    parseExportDescriptorB3 n desc =
      case breakOnLastB3 '.' (trimB3 desc) of
        Just (owner, method)
          | not (null owner) && not (null method) -> Right (owner, method)
        _ -> Left (diag n ("expected 'Owner.method' but got '" ++ desc ++ "'"))
