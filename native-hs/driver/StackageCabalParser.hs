-- SPDX-License-Identifier: Apache-2.0
-- | Real-world @.cabal@ parser: stanzas (@library@, sub-libraries,
-- @executable@, @test-suite@, @benchmark@, @common@, @flag@), @if\/elif\/else@
-- conditionals over @os()@\/@arch()@\/@impl()@\/@flag()@ evaluated against a
-- 'TargetProfile', and multi-value field splitting. Nesting is handled with
-- an explicit condition stack.
module StackageCabalParser
  ( CondExpr (..)
  , RawStanza (..)
  , CabalFile (..)
  , parseCabalFile
  , stanzaField
  , stanzaFieldList
  , stanzaDepNames
  , closureDepNames
  , stanzaModules
  , parseCond
  , evalCond
  , splitOnComma
  , parseVersion
  , cmpVersion
  , mergeLibraryStanzas
  , cabalBuildType
  ) where

import Data.Char (isDigit, isSpace, toLower)
import Data.List (intercalate, isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import StackageSnapshotModel (TargetProfile (..))

data CondExpr
  = CTrue
  | CFalse
  | CFlag String
  | COs String
  | CArch String
  | CImpl String String String
  | CNot CondExpr
  | CAnd CondExpr CondExpr
  | COr CondExpr CondExpr
  deriving (Eq, Show)

data RawStanza = RawStanza
  { rsKind :: String
  , rsName :: String
  , rsFields :: [(String, [String])]
  } deriving (Eq, Show)

data CabalFile = CabalFile
  { cfName :: String
  , cfVersion :: String
  , cfStanzas :: [RawStanza]
  } deriving (Eq, Show)

-- | Fetch all values of a field.
stanzaField :: RawStanza -> String -> [String]
stanzaField rs f =
  concatMap snd (filter (\(k, _) -> k == f) (rsFields rs))

-- | Comma/space split token list of a field.
stanzaFieldList :: RawStanza -> String -> [String]
stanzaFieldList rs f = concatMap splitTokens (stanzaField rs f)

splitTokens :: String -> [String]
splitTokens = filter (not . null) . concatMap (words . trim) . splitOnComma

splitOnComma :: String -> [String]
splitOnComma s = case break (== ',') s of
  (a, ',':b) -> a : splitOnComma b
  (a, _) -> [a]

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- | Dependency package names: first word of each comma-separated
-- constraint chunk (version ranges never leak operator tokens).
-- Cabal conditional keywords are never package names: an @if@\/@else@\/@elif@
-- guard landing in a @build-depends@ value (e.g. @if(@ without separating
-- space, which the stanza layer treats as a continuation) must not resolve
-- to a phantom package.
stanzaDepNames :: RawStanza -> [String]
stanzaDepNames rs =
  [ d
  | line <- stanzaField rs "build-depends"
  , c <- splitOnComma line
  , not (null (words c))
  , let d = depOfChunk c
  , not (null d)
  , not (isCondKeyword d)
  ]
  where
    depOfChunk c = case words c of
      (w:_) -> takeWhile (\c2 -> not (isSpace c2) && c2 `notElem` ("<>=!()&|" :: String)) w
      [] -> ""

-- | Closure dependency names of a package: @library@ stanza dependencies
-- first, then @test-suite@ stanza dependencies (nubbed, self excluded by
-- the caller via 'pkgLibEdges'/'pkgTestEdges'). Test dependencies of EVERY
-- closure member are followed (not just seeds), so packages whose suites
-- need HUnit, QuickCheck, tasty, Diff, ... resolve their real upstream
-- test suites topologically instead of reporting @missing-deps@.
closureDepNames :: CabalFile -> [String]
closureDepNames cf = ordNub (libDs ++ testDs)
  where
    -- Note [B3 Native Driver Boot Perf]: order-preserving dedup in
    -- one 'Set' insertion pass; the old 'nub' spelling compared
    -- every pair of dependency names (quadratic). The order and
    -- contents are unchanged.
    ordNub = go Set.empty
    go _ [] = []
    go seen (d : ds)
      | d `Set.member` seen = go seen ds
      | otherwise = d : go (Set.insert d seen) ds
    libDs =
      [ d
      | s <- cfStanzas cf
      , rsKind s == "library"
      , d <- stanzaDepNames s
      ]
    testDs =
      [ d
      | s <- cfStanzas cf
      , rsKind s == "test-suite"
      , d <- stanzaDepNames s
      ]

-- | Cabal conditional keywords (case-insensitive); never package names.
isCondKeyword :: String -> Bool
isCondKeyword w = map toLower w `elem` ["if", "else", "elif"]

-- | All Haskell modules named by a stanza.
stanzaModules :: RawStanza -> [String]
stanzaModules rs =
  stanzaFieldList rs "exposed-modules"
    ++ stanzaFieldList rs "other-modules"
    ++ stanzaFieldList rs "signatures"

-- ------------------------------------------------------- condition parsing

-- | Parse a full condition string (call form or boolean combination).
parseCond :: String -> Either String CondExpr
parseCond s =
  let toks = expandCalls (tokenize (trim s))
   in case parseOr toks of
        Just (e, []) -> Right e
        Just (_, rest) -> Left ("trailing cond tokens: " ++ unwords rest)
        Nothing -> Left ("bad condition: " ++ s)

tokenize :: String -> [String]
tokenize [] = []
tokenize (c:cs)
  | isSpace c = tokenize cs
  | c `elem` ("()!&|," :: String) = [c] : tokenize cs
  | otherwise =
      let (w, r) = span (\x -> not (isSpace x) && x `notElem` ("()!&|," :: String)) (c:cs)
       in w : tokenize r

-- | Split a glued operator+version token (@>=9.0@) into its parts.
splitOpVer :: String -> Maybe (String, String)
splitOpVer t = go [">=", "<=", "==", "/=", ">", "<", "="]
  where
    go [] = Nothing
    go (op:ops) = case splitAt (length op) t of
      (p, ver) | p == op && not (null ver) -> Just (op, ver)
      _ -> go ops

-- | Rewrite @fn ( args )@ token runs into single atoms.
expandCalls :: [String] -> [String]
expandCalls ("flag":"(":name:")":r) = ("FLAG:" ++ name) : expandCalls r
expandCalls ("os":"(":name:")":r) = ("OS:" ++ name) : expandCalls r
expandCalls ("arch":"(":name:")":r) = ("ARCH:" ++ name) : expandCalls r
expandCalls ("impl":"(":name:")":r) =
  ("IMPL:" ++ name ++ "::") : expandCalls r
expandCalls ("impl":"(":name:glued:")":r)
  | Just (op, ver) <- splitOpVer glued =
      ("IMPL:" ++ name ++ ":" ++ op ++ ":" ++ ver) : expandCalls r
expandCalls ("impl":"(":name:op:ver:")":r) =
  ("IMPL:" ++ name ++ ":" ++ op ++ ":" ++ ver) : expandCalls r
expandCalls (t:r) = t : expandCalls r
expandCalls [] = []

parseOr :: [String] -> Maybe (CondExpr, [String])
parseOr toks = do
  (a, r1) <- parseAnd toks
  case r1 of
    ("&":"&":_) -> Nothing
    ("|":"|":r2) -> fmap (\(b, r3) -> (COr a b, r3)) (parseOr r2)
    ("||":r2) -> fmap (\(b, r3) -> (COr a b, r3)) (parseOr r2)
    ("|":r2) -> fmap (\(b, r3) -> (COr a b, r3)) (parseOr r2)
    _ -> Just (a, r1)

parseAnd :: [String] -> Maybe (CondExpr, [String])
parseAnd toks = do
  (a, r1) <- parseNot toks
  case r1 of
    ("&":"&":r2) -> fmap (\(b, r3) -> (CAnd a b, r3)) (parseAnd r2)
    ("&&":r2) -> fmap (\(b, r3) -> (CAnd a b, r3)) (parseAnd r2)
    ("&":r2) -> fmap (\(b, r3) -> (CAnd a b, r3)) (parseAnd r2)
    _ -> Just (a, r1)

parseNot :: [String] -> Maybe (CondExpr, [String])
parseNot ("!":r) = fmap (\(e, r2) -> (CNot e, r2)) (parseNot r)
parseNot toks = parseAtom toks

parseAtom :: [String] -> Maybe (CondExpr, [String])
parseAtom ("(":r) = do
  (e, r1) <- parseOr r
  case r1 of
    (")":r2) -> Just (e, r2)
    _ -> Nothing
parseAtom ("true":r) = Just (CTrue, r)
parseAtom ("True":r) = Just (CTrue, r)
parseAtom ("false":r) = Just (CFalse, r)
parseAtom ("False":r) = Just (CFalse, r)
parseAtom (t:r)
  | "FLAG:" == take 5 t = Just (CFlag (drop 5 t), r)
  | "OS:" == take 3 t = Just (COs (map toLower (drop 3 t)), r)
  | "ARCH:" == take 5 t = Just (CArch (map toLower (drop 5 t)), r)
  | "IMPL:" == take 5 t =
      case splitColon (drop 5 t) of
        [comp, op, ver] -> Just (CImpl (map toLower comp) op ver, r)
        _ -> Nothing
  | otherwise = Nothing
parseAtom [] = Nothing

splitColon :: String -> [String]
splitColon s = case break (== ':') s of
  (a, ':':b) -> a : splitColon b
  (a, _) -> [a]

-- ------------------------------------------------------- condition eval

parseVersion :: String -> [Int]
parseVersion s = map readNum (splitDot s)
  where
    splitDot x = case break (== '.') x of
      (a, '.':b) -> a : splitDot b
      (a, _) -> [a]
    -- Explicit strict tail recursion: the lazy 'foldl' spelling would
    -- pile a thunk per digit instead of running in constant space.
    -- See Note [B20 Partial Function Elimination] in w245 siblings.
    readNum w = go 0 (takeWhile isDigit w)
    go :: Int -> String -> Int
    go acc [] = acc
    go acc (d : rest) =
      let acc' = acc * 10 + (fromEnum d - fromEnum '0')
       in acc' `seq` go acc' rest

cmpVersion :: String -> String -> Ordering
cmpVersion a b = compare (pad (parseVersion a)) (pad (parseVersion b))
  where
    la = length (parseVersion a)
    lb = length (parseVersion b)
    pad xs = xs ++ replicate (max la lb - length xs) 0

evalImpl :: String -> String -> String -> TargetProfile -> Bool
evalImpl comp op ver tp
  -- Bare @impl(ghc)@ (no version constraint) matches any GHC.
  | map toLower comp == "ghc" && null op && null ver = True
  | map toLower comp == "ghc" = cmpOp op (cmpVersion (tpGhcVersion tp) ver)
  | otherwise = False
  where
    cmpOp "==" = (== EQ)
    cmpOp "/=" = (/= EQ)
    cmpOp ">" = (== GT)
    cmpOp "<" = (== LT)
    cmpOp ">=" = (`elem` [GT, EQ])
    cmpOp "<=" = (`elem` [LT, EQ])
    cmpOp _ = const False

-- | Evaluate a condition against a target profile and flag settings.
evalCond :: TargetProfile -> Map.Map String Bool -> CondExpr -> Bool
evalCond _ _ CTrue = True
evalCond _ _ CFalse = False
evalCond _ flags (CFlag n) = Map.findWithDefault False (map toLower n) flags
evalCond tp _ (COs o) = normOs o == normOs (tpOS tp)
  where
    -- Cabal spells macOS @os(osx)@ (with @os(darwin)@ accepted as an
    -- alias); the campaign profile records @darwin@. Without this alias
    -- Darwin-only sources (e.g. splitmix @cbits-apple@) are silently
    -- replaced by the wrong OS branch.
    normOs x = case map toLower x of
      "darwin" -> "osx"
      "osx" -> "osx"
      "macos" -> "osx"
      y -> y
evalCond tp _ (CArch a) =
  let norm x = case map toLower x of
        "x86_64" -> "x86_64"
        "aarch64" -> "aarch64"
        y -> y
   in norm a == norm (tpArch tp)
evalCond tp _ (CImpl comp op ver) = evalImpl comp op ver tp
evalCond tp flags (CNot e) = not (evalCond tp flags e)
evalCond tp flags (CAnd a b) = evalCond tp flags a && evalCond tp flags b
evalCond tp flags (COr a b) = evalCond tp flags a || evalCond tp flags b

-- ------------------------------------------------------- file parsing

data Line
  = LStanza String String
  | LField String String
  | LIf String
  | LElif String
  | LElse
  | LBlank
  deriving (Eq, Show)

classifyLine :: String -> Line
classifyLine [] = LBlank
classifyLine raw@(c:_)
  | all isSpace raw = LBlank
  | "--" `isPrefixOf` trim raw = LBlank
  | not (isSpace c) =
      case map (map toLower) (words raw) of
        -- Named internal sublibraries keep their name (e.g.
        -- @library attoparsec-internal@): the name identifies
        -- same-package self-dependencies that the unit merge drops.
        -- See Note [Internal sublibraries share one build unit].
        ("library":_) -> LStanza "library" (secondWord raw)
        ("executable":_:_) -> LStanza "executable" (secondWord raw)
        ("test-suite":_:_) -> LStanza "test-suite" (secondWord raw)
        ("benchmark":_:_) -> LStanza "benchmark" (secondWord raw)
        ("common":_:_) -> LStanza "common" (secondWord raw)
        ("flag":_:_) -> LStanza "flag" (secondWord raw)
        ("custom-setup":_) -> LStanza "custom-setup" ""
        ("source-repository":_:_) -> LStanza "source-repository" (secondWord raw)
        _ -> case break (== ':') (trim raw) of
          (k, ':':v) | isKnownField (map toLower (trim k)) ->
            LField (map toLower (trim k)) (trim v)
          _ -> LField "" ""
  | otherwise =
      let t = trim raw
       in case words t of
            ("if":rest) -> LIf (unwords rest)
            ("elif":rest) -> LElif (unwords rest)
            ("else":_) -> LElse
            -- Cabal permits the opening paren to glue directly onto the
            -- keyword (@if(flag(x))@, @elif(os(y))@): without the cases
            -- below such a guard is misread as a continuation of the
            -- previous field, so its guarded stanza (e.g. tasty's
            -- @if(!arch(...))@\/@if(!impl(ghc >= 8.4))@ dependency guards)
            -- is ingested unconditionally, poisoning wave edges, unit
            -- @depends:@ registration and @cabal_macros.h@ tables with
            -- dependencies the selected configuration never builds
            -- against. The keyword stays lowercase-only, matching the
            -- spaced forms above; an unparseable remainder still fails
            -- closed at evaluation (@evalC@), never silently included.
            (w:rest)
              | "if(" `isPrefixOf` w ->
                  LIf (drop 2 w ++ if null rest then "" else " " ++ unwords rest)
              | "elif(" `isPrefixOf` w ->
                  LElif (drop 4 w ++ if null rest then "" else " " ++ unwords rest)
            _ -> case break (== ':') t of
              (k, ':':v) | isKnownField (map toLower (trim k)) ->
                LField (map toLower (trim k)) (trim v)
              _ -> LField "" t

-- | Second word of a line (original case), or @""@.
secondWord :: String -> String
secondWord s = case words s of
  (_:n:_) -> n
  _ -> ""

-- Note [Stanza extensions are not all active]
-- Only @default-extensions@ (and the deprecated @extensions@ alias) enable
-- language extensions for every module in a stanza. @other-extensions@ is
-- informational only upstream: Hackage uses it for feature tracking, but
-- Cabal never turns it into @-X@ flags (a module needing one must enable it
-- by pragma). Enabling all three fields globally miscompiles stanzas that
-- list several Safe-Haskell modes under @other-extensions@ (text-short
-- lists both @Trustworthy@ and @Unsafe@) with @Incompatible Safe Haskell
-- flags@. See 'StackageBuilder.stanzaExtensions', the sole consumer that
-- turns stanza fields into @-X@ flags.
--
-- | Known @.cabal@ field names. Unknown indented @k:@ lines are treated as
-- continuations of the current field (e.g. @description@ prose with colons),
-- never as new fields.
isKnownField :: String -> Bool
isKnownField k =
  k
    `elem` [ "name", "version", "cabal-version", "synopsis", "description"
           , "homepage", "bug-reports", "license", "license-file", "license-files"
           , "author", "maintainer", "copyright", "category", "stability"
           , "build-type", "tested-with", "data-files", "data-dir"
           , "extra-source-files", "extra-doc-files", "extra-tmp-files"
           , "build-depends", "build-tool-depends", "build-tools", "buildable"
           , "hs-source-dirs", "exposed-modules", "other-modules", "signatures"
           , "main-is", "type", "default-language", "default-extensions"
           , "other-extensions", "extensions", "ghc-options", "ghc-prof-options"
           , "ghc-shared-options", "cc-options", "cxx-options", "cpp-options", "ld-options", "buildable"
           , "test-module", "visibility"
           , "pkgconfig-depends", "extra-libraries", "extra-lib-dirs"
           , "include-dirs", "includes", "install-includes", "c-sources"
           , "cxx-sources", "js-sources", "asm-sources", "cmm-sources"
           , "frameworks", "extra-framework-dirs", "mixins", "reexported-modules"
           , "virtual-modules", "autogen-modules", "other-systems", "default"
           , "manual", "exposed", "code-generators", "custom-setup-file"
           , "import"
           ]

-- | Top-level @build-type:@ of a raw @.cabal@ file (@""@ when absent):
-- the package property (@Simple@\/@Configure@\/@Custom@\/...) deciding
-- whether the driver runs the package's own @configure@ script before compiling
-- (See Note [Configure packages run their own configure script] in 'StackageBuilder').
-- Only column-0 lines count: indented
-- lines are stanza fields or continuations, never package properties
-- (mirroring 'classifyLine'); the match is case-insensitive and the
-- value is trimmed.
cabalBuildType :: String -> String
cabalBuildType content = go (lines content)
  where
    go [] = ""
    go (l:ls) = case l of
      (c:_)
        | not (isSpace c)
        , let (k, rest) = break (== ':') l
        , map toLower (trim k) == "build-type"
        , not (null rest) -> trim (drop 1 rest)
      _ -> go ls

-- Note [Implicit top-level library]
-- Small\/legacy @.cabal@ files (e.g. erf-2.0.0.0) omit the @library@
-- stanza header entirely: library fields (@exposed-modules@,
-- @build-depends@, @hs-source-dirs@, ...) sit at top level next to the
-- package header. Cabal reads those as an implicit library, but without
-- synthesis the file parses to zero stanzas and the closure drops the
-- package (@no stanzas parsed@), poisoning every downstream edge
-- (hedgehog's library needs erf). Synthesis moves the non-package
-- top-level fields into a @library@ stanza; package header fields stay
-- top so name\/version lookup is unchanged. Files that already name a
-- library stanza are untouched.
--
-- | Parse a @.cabal@ file, evaluating conditionals for the target profile.
-- Flag defaults come from @flag@ stanzas (@default:@), overridable.
parseCabalFile
  :: TargetProfile
  -> Map.Map String Bool
  -> String
  -> String
  -> Either String CabalFile
parseCabalFile tp flagOverrides raw name =
  let ls = lines raw
      flagDefs = collectFlagDefaults ls
      flags = Map.union (Map.mapKeys (map toLower) flagOverrides) flagDefs
      stanzas = runLines tp flags ls
      (topFields, rest) = case stanzas of
        (RawStanza "top" "" fs : xs) -> (fs, xs)
        xs -> ([], xs)
      getF f = case [v | (k, vs) <- topFields, k == f, v <- vs] of
        (x:_) -> x
        [] -> ""
      pkgName = if null (getF "name") then name else getF "name"
      pkgVer = getF "version"
      -- The top stanza never survives into 'cfStanzas' (only its
      -- name\/version are read above); its library fields live on as the
      -- synthesized stanza below.
      (_, libFields) = splitImplicitLibrary topFields
      expanded = expandCommon rest
      -- A package's libraries (main plus named internal sublibraries)
      -- compile as ONE build unit
      -- (See Note [Internal sublibraries share one build unit]).
      merged = mergeLibraryStanzas expanded
      finalStanzas
        | any ((== "library") . rsKind) merged = merged
        | null libFields = merged
        | otherwise = merged ++ [RawStanza "library" "" libFields]
   in Right
        CabalFile
          { cfName = pkgName
          , cfVersion = pkgVer
          , cfStanzas = finalStanzas
          }

-- | Partition top-level fields into package-header fields (kept top) and
-- library fields (synthesized into an implicit @library@ stanza when the
-- file names none; See Note [Implicit top-level library]). A continuation
-- line (empty key) follows its preceding field's classification.
splitImplicitLibrary
  :: [(String, [String])]
  -> ([(String, [String])], [(String, [String])])
splitImplicitLibrary = go True
  where
    go _ [] = ([], [])
    go prevPkg ((k, vs) : fs)
      | null k =
          let (t, l) = go prevPkg fs
           in if prevPkg then ((k, vs) : t, l) else (t, (k, vs) : l)
      | k `elem` packageHeaderFields =
          let (t, l) = go True fs in ((k, vs) : t, l)
      | otherwise =
          let (t, l) = go False fs in (t, (k, vs) : l)

-- | Top-level @.cabal@ fields that describe the package itself rather than
-- its implicit library (Cabal package-description fields). Everything else
-- at top level (stanza fields such as @exposed-modules@,
-- @build-depends@, @hs-source-dirs@, plus unknown @x-@ fields) belongs to
-- the implicit library; See Note [Implicit top-level library].
packageHeaderFields :: [String]
packageHeaderFields =
  [ "name", "version", "cabal-version", "synopsis", "description"
  , "homepage", "bug-reports", "license", "license-file", "license-files"
  , "author", "maintainer", "copyright", "category", "stability"
  , "build-type", "tested-with", "data-files", "data-dir"
  , "extra-source-files", "extra-doc-files", "extra-tmp-files"
  ]

collectFlagDefaults :: [String] -> Map.Map String Bool
collectFlagDefaults = go Nothing Map.empty
  where
    go _ acc [] = acc
    go cur acc (l:ls) = case classifyLine l of
      LStanza "flag" n -> go (Just (map toLower n)) acc ls
      LStanza _ _ -> go Nothing acc ls
      LField "default" v
        | Just n <- cur ->
            go cur (Map.insert n (map toLower v `elem` ["true", "yes"]) acc) ls
      _ -> go cur acc ls

-- Inline @common@ stanza fields into using stanzas; the @common@
-- stanzas themselves are dropped (fully expanded, nothing dangles).
expandCommon :: [RawStanza] -> [RawStanza]
expandCommon sts =
  let commons = Map.fromList [(rsName s, rsFields s) | s <- sts, rsKind s == "common"]
      inline s =
        let extra = concat
              [ fs | (k, vs) <- rsFields s, k == "import"
                   , n <- vs, Just fs <- [Map.lookup n commons] ]
         in s { rsFields = filter (\(k, _) -> k /= "import") (rsFields s) ++ extra }
   in map inline [s | s <- sts, rsKind s /= "common"]

-- Note [Internal sublibraries share one build unit]
-- Real-world packages split their library across a main stanza and
-- named internal sublibraries (attoparsec-0.14.4: @library
-- attoparsec-internal@ with @hs-source-dirs: internal@ plus the main
-- @library@ depending on it). The driver builds, registers and links
-- ONE unit per package (single @name-ver@ wave package-DB entry whose
-- exposed modules resolve downstream imports), so the parsed stanza
-- list carries exactly one merged @library@ stanza: every library
-- stanza's fields concatenated in file order, with same-package
-- sublibrary names dropped from all @build-depends@ (they are
-- satisfied internally by the merged compile, and would otherwise
-- dangle as phantom external deps or self-depends in the unit
-- @depends:@ field and suite @missing-deps@ verdicts). A stanza with
-- no @hs-source-dirs@ means @["."]@ (see 'StackageBuilder' resolution),
-- so the default is materialized before concatenation: otherwise the
-- main library's modules would silently resolve under the sublibrary's
-- dirs and vanish with @missing-module-source@. Duplicate module names
-- across stanzas resolve to the first stanza's file (file order), which
-- matches separate compilation only for disjoint stanzas; upstream
-- Cabal rejects true duplicates, so this stays total. Single-library
-- packages pass through field-identical apart from dropped
-- self-references (a no-op when no sublibrary name occurs).
mergeLibraryStanzas :: [RawStanza] -> [RawStanza]
mergeLibraryStanzas sts =
  let libs = [s | s <- sts, rsKind s == "library"]
      subNames = [rsName s | s <- libs, not (null (rsName s))]
      stripped = map (stripSubDeps subNames) sts
   in case [s | s <- stripped, rsKind s == "library"] of
        [] -> stripped
        [_] -> stripped
        firstLib : otherLibs ->
          let normed = map normalizeSrcDirs (firstLib : otherLibs)
              -- Right fold over the non-empty list, total by construction.
              -- See Note [B20 Partial Function Elimination].
              merged = foldrNonEmpty combineLibs (normalizeSrcDirs firstLib) (map normalizeSrcDirs otherLibs)
           in normed `seq` case break (\s -> rsKind s == "library") stripped of
                (pre, _:post) ->
                  pre ++ [merged] ++ [s | s <- post, rsKind s /= "library"]
                _ -> stripped
  where
    foldrNonEmpty f x xs = case xs of
      [] -> x
      y : ys -> f x (foldrNonEmpty f y ys)
    normalizeSrcDirs s
      | any ((== "hs-source-dirs") . fst) (rsFields s) = s
      | otherwise = s { rsFields = ("hs-source-dirs", ["."]) : rsFields s }
    combineLibs a b =
      RawStanza "library" "" (rsFields a ++ rsFields b)

-- | Drop @build-depends@ entries naming same-package internal
-- sublibraries (case-insensitive, version-constraint aware): the merged
-- unit satisfies them internally. Other stanzas keep every remaining
-- entry verbatim (order preserved); a line left entry-less is dropped.
stripSubDeps :: [String] -> RawStanza -> RawStanza
stripSubDeps subs s
  | null subs = s
  | otherwise = s { rsFields = concatMap stripField (rsFields s) }
  where
    subSet = map (map toLower) subs
    stripField (k, vs)
      | k == "build-depends" =
          let vs' = [v' | v <- vs, let v' = dropSubEntries v, not (null (words v'))]
           in if null vs' then [] else [(k, vs')]
      | otherwise = [(k, vs)]
    dropSubEntries v =
      intercalate ", " [e | e <- splitOnComma v, not (isSubEntry e)]
    -- First word of a comma chunk minus version operators, mirroring
    -- 'stanzaDepNames' chunking; conditionals never match sub names.
    isSubEntry e = case words e of
      (w:_) -> map toLower (takeWhile isDepChar w) `elem` subSet
      [] -> False
    isDepChar c = not (isSpace c) && c `notElem` ("<>=!()&|" :: String)

data Frame = Frame
  { frTaken :: Bool
  , frActive :: Bool
  , frIndent :: Int
  } deriving (Eq, Show)

runLines :: TargetProfile -> Map.Map String Bool -> [String] -> [RawStanza]
runLines tp flags ls = reverse (finish finalCur finalAcc)
  where
    step (sCur, sAcc, sStack) l =
      let j = length (takeWhile isSpace l)
       in case classifyLine l of
            LBlank -> (sCur, sAcc, sStack)
            -- Top-level stanza headers (always column 0) unconditionally
            -- close any open conditional: @if@ scopes to the enclosing
            -- stanza, never across a stanza boundary. (Top-level
            -- @if@-wrapped whole stanzas are over-approximated as included;
            -- such files are vanishingly rare and the alternative is
            -- silently dropping real stanzas.)
            LStanza k n ->
              let acc2 = push sCur sAcc
               in (Just (RawStanza k n []), acc2, [])
            -- An @if@ without @else@ guards only its indented block:
            -- dedenting to (or past) the @if@'s own column closes every
            -- frame opened at that depth or deeper, so later sibling lines
            -- evaluate unconditionally again.
            LIf c ->
              let st1 = popTo j sStack
                  ok = active st1 && evalC c
               in (sCur, sAcc, Frame ok ok j : st1)
            LElif c ->
              case popDeeper j sStack of
                (f:fs) | frIndent f == j ->
                  let ok = active fs && not (frTaken f) && evalC c
                   in (sCur, sAcc, Frame (frTaken f || ok) ok j : fs)
                _ -> (sCur, sAcc, sStack)
            LElse ->
              case popDeeper j sStack of
                (f:fs) | frIndent f == j ->
                  let ok = active fs && not (frTaken f)
                   in (sCur, sAcc, Frame True ok j : fs)
                _ -> (sCur, sAcc, sStack)
            LField k v ->
              let st1 = popTo j sStack
               in if active st1
                    then case sCur of
                      Just rs
                        | null k -> (Just (appendCont rs v), sAcc, st1)
                        | otherwise -> (Just (addField rs k v), sAcc, st1)
                      Nothing ->
                        (Just (RawStanza "top" "" [(k, [v])]), sAcc, st1)
                    else (sCur, sAcc, st1)
    popTo jx = dropWhile (\f -> frIndent f >= jx)
    popDeeper jx = dropWhile (\f -> frIndent f > jx)
    evalC c = either (const False) (evalCond tp flags) (parseCond c)
    active st = all frActive st
    push Nothing a = a
    push (Just r) a = r : a
    -- Explicit strict tail recursion over the input lines: the lazy
    -- 'foldl' spelling would pile a thunk per line instead of running
    -- in constant space. Same visited order, same result.
    (finalCur, finalAcc, _) =
      runSteps (Just (RawStanza "top" "" []), [], []) ls
    runSteps
      :: (Maybe RawStanza, [RawStanza], [Frame])
      -> [String]
      -> (Maybe RawStanza, [RawStanza], [Frame])
    runSteps state [] = state
    runSteps (sCur, sAcc, sStack) (line : rest) =
      let (sCur', sAcc', sStack') = step (sCur, sAcc, sStack) line
       in sCur' `seq` sAcc' `seq` sStack' `seq`
            runSteps (sCur', sAcc', sStack') rest
    finish Nothing a = a
    finish (Just r) a = r : a
    addField rs k v = rs { rsFields = rsFields rs ++ [(k, [v])] }
    appendCont rs v = rs { rsFields = appendLast v (rsFields rs) }
    appendLast w [] = [("", [w])]
    appendLast w [(k, vs)] = [(k, vs ++ [w])]
    appendLast w ((k, vs):rest) = (k, vs) : appendLast w rest
