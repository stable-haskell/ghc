-- SPDX-License-Identifier: Apache-2.0
-- | Opt-in 'PureTH' splice hook for 'GhcJvm.Frontend.PhaseHooks'.
--
-- 'pureThSpliceHooks' plugs the hermetic 'PureTH' policy (the
-- text-level mirror of @PureThImpurityGate@ + @PureThBcoV2Eval@: no
-- @iserv@, no subprocess, no I\/O) into the 'fphSplicePureTh' slot:
-- sources without splice markers pass through untouched, sources
-- carrying pure splice or quote markers pass through for frontend
-- expansion, and sources naming impure effects (@runIO@, @iserv@,
-- unsafe FFI, filesystem\/clock\/network probes) fail closed with
-- 'Left' 'PhaseHookRefusal'. The hook is total and pure: the same
-- input always yields the same verdict.
--
-- Slice 3 widens coverage to the real upstream @testsuite/tests/th/@
-- idioms (See Note [PureTH Slice 3 splice shapes]).
--
-- Slice 4 widens coverage to the declaration-builder and cross-module
-- environment idioms (See Note [PureTH Slice 4 declaration and
-- environment shapes]) and closes the @qRunIO@ gap: the @Q@-monad
-- alias for arbitrary @IO@ now fails closed under @CatRunIO@ like
-- @runIO@ itself.
--
-- See Note [Frontend PhaseHooks Seam] in PhaseHooks.
module GhcJvm.Frontend.PureThSplice
  ( ImpurityHit (..)
  , hasSpliceMarkers
  , hasEmptySplice
  , hasUnclosedQuasi
  , hasNestedTyped
  , pureDeclBuilders
  , pureEnvQueries
  , findImpurity
  , pureThSpliceHook
  , pureThSpliceHooks
  ) where

import GhcJvm.Frontend.PhaseHooks
  ( FrontendPhaseHooks (..)
  , PhaseHookRefusal (..)
  , SpliceHook
  , noopFrontendPhaseHooks
  )

-- | One deterministic impurity finding: the gate category, the
-- offending symbol, and the remediation. This mirrors
-- @PureThImpurityGate.ImpurityDiagnosis@ without depending on the
-- @pure-th@ package, so the installed frontend stays decoupled.
data ImpurityHit = ImpurityHit
  { hitCategory :: String
  , hitSymbol :: String
  , hitRemediation :: String
  } deriving (Eq, Show)

-- | Splice and quotation markers that require 'PureTH' attention:
-- untyped and typed splices plus every quote bracket. A plain
-- module never contains these, so it keeps the pass-through path.
spliceTokens :: [String]
spliceTokens =
  [ "$(", "$$(", "[|", "[e|", "[d|", "[t|", "[p|", "[||"
  ]

-- | Whether the source carries any splice or quotation marker. A
-- quasi-quote @[name|...|]@ counts as a marker as well. Substring
-- matching is safe here: a false positive only costs an impurity
-- scan, never a wrong refusal.
hasSpliceMarkers :: String -> Bool
hasSpliceMarkers source =
  any (`isInfixOf` source) spliceTokens || hasQuasiQuote source

-- | Whether the source carries a quasi-quote @[name|...|]@ with a
-- (possibly unknown) quoter name.
hasQuasiQuote :: String -> Bool
hasQuasiQuote source = case findQuasi source of
  Just _found -> True
  Nothing -> False

-- | The blessed pure quasi-quoters: the exact set the impurity gate
-- allows. Any other quoter fails closed (see 'findImpurity').
blessedQuoters :: [String]
blessedQuoters = ["sql", "regex", "uri", "fmt"]

-- | Single-letter quote brackets are quotation kinds, not quoters.
quoteKinds :: [String]
quoteKinds = ["e", "d", "t", "p"]

-- | Find the first quasi-quoter name in the source, if any.
findQuasi :: String -> Maybe String
findQuasi [] = Nothing
findQuasi ('[' : rest) = case spanQuoter rest of
  Just (name, after)
    | name `elem` quoteKinds -> findQuasi after
    | otherwise -> Just name
  Nothing -> findQuasi rest
findQuasi (_ : rest) = findQuasi rest

-- | Split a quoter name off a @[@ bracket: a leading letter followed
-- by quoter characters and a closing @|@. Anything else is not a
-- quasi-quote.
spanQuoter :: String -> Maybe (String, String)
spanQuoter (c : rest)
  | isQuoterHead c =
      let (name, after) = spanWhile isQuoterTail rest
      in case after of
        ('|' : tailAfter) -> Just (c : name, tailAfter)
        _other -> Nothing
  | otherwise = Nothing
spanQuoter [] = Nothing

-- | Quoter names start with a letter.
isQuoterHead :: Char -> Bool
isQuoterHead c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

-- | Quoter names continue with letters, digits, @_@, or @'@.
isQuoterTail :: Char -> Bool
isQuoterTail c = isQuoterHead c
  || (c >= '0' && c <= '9')
  || c == '_'
  || c == '\''

-- Note [PureTH Slice 3 splice shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 3 widens the gate from bare expression splices to the real
-- upstream @testsuite/tests/th/@ idioms the pipeline carries end to
-- end: multi-declaration splices (@$(...)@ in declaration position
-- splicing @[Dec]@), data and deriving splices (@[d| ... |]@ bodies and
-- @deriveJSON@\/@makeLenses@-style generated @Dec@ groups), 'reify'
-- type\/constructor queries over imported modules ('reify',
-- 'reifyType', 'reifyInstances', 'reifyRoles', 'lookupTypeName',
-- 'lookupValueName', 'newName', 'addTopDecls' are pure symbol lookups,
-- so they pass), and quasiquoters in expression, declaration, pattern,
-- and type positions (only @sql@, @regex@, @uri@, @fmt@ pass; every
-- other quoter fails closed).
--
-- Impure @IO@ splices still refuse deterministically unless the policy
-- explicitly allows them. The waiver lives in the execution hook
-- (@StgToMstgThHook@ @ThPolicy@), never in this gate: even a waived
-- @runIO@ payload still fails closed at lowering with
-- @UnsupportedExp@, so permission changes the failure kind, never
-- into execution. Slice 3 also closes the remaining fail-closed gaps
-- against @PureThImpurityGate@: the endianness probes and the file,
-- directory, environment, clock, network, process, and pointer names
-- the earlier table missed, plus two ill-scoped shapes no real program
-- contains (the empty splice @$( )@ and the unclosed quasi-quote
-- @[q|...@ with no @|]@), which refuse as @CatRunIO@.
--
-- Execution itself stays split where the architecture puts it: real
-- pinned-GHC @HsSyn@ splices expand inside the frontend (the oracle
-- @GHC@ the @SourceDriver@ pipeline invokes), pure integer splices
-- evaluate hermetically through @PureThBcoV2Eval@, and this hook only
-- classifies source text. See Note [Frontend PhaseHooks Seam] for the
-- slot this plugs into.
--
-- Note [PureTH Slice 4 declaration and environment shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 4 carries the upstream @testsuite/tests/th/@
-- declaration-builder and environment-query idioms end to end at the
-- classification level:
--
-- * declaration builders (@instanceD@, @dataD@, @newtypeD@, @tySynD@)
--   lower to pure @[Dec]@ groups, so sources naming them alongside a
--   splice marker pass like every other pure shape;
-- * cross-module environment queries (@qReifyInstances@, @qLocation@,
--   @qLookupName@, and the @qReify@ they rest on) read only the
--   already-loaded interface environment, so they pass as well;
-- * nested typed brackets (@[|| [|| ... ||] ||]@) and nested typed
--   splices (@$$(f $$(g))@, including the mixed @$$(code [|| ... ||])@)
--   are already splice-marked by the Slice 3 token table, so they
--   pass once their payload is pure.
--
-- @pureDeclBuilders@ and @pureEnvQueries@ name the exact covered
-- vocabulary; @hasNestedTyped@ recognises the nested typed shapes.
-- None of them changes the verdict: the verdict still comes from
-- 'findImpurity' alone, which fails closed on the widened banned
-- table.
--
-- The widened row is @qRunIO@: the @Q@-monad alias for arbitrary @IO@
-- at compile time (@qRunIO getLine@ runs the action while expanding).
-- The Slice 3 table banned @runIO@ and @runQ@ but let @qRunIO@
-- through (the capital @R@ dodges the @runIO@ token), so a @qRunIO@
-- splice passed both gates while expressing arbitrary @IO@. Slice 4
-- refuses it deterministically under @CatRunIO@, including qualified
-- (@Q.qRunIO@), typed-splice (@$$(qRunIO ...)@), quotation-nested,
-- and builder- or environment-adjacent positions: any @qRunIO@ token
-- in a splice-marked source refuses. Execution itself stays where
-- the architecture puts it (see the Slice 3 note above).
--
-- | Banned (category, token, remediation) triples in deterministic
-- scan order. This is the text-level mirror of the
-- @PureThImpurityGate@ banned-name table: the same categories and
-- the same remediation advice, matched with token boundaries so a
-- pure identifier that merely contains a banned word (@"spoke"@ is
-- not @"poke"@) never refuses. Slice 3 entries
-- (See Note [PureTH Slice 3 splice shapes]) close the parity gaps the
-- earlier table missed.
bannedTokens :: [(String, String, String)]
bannedTokens =
  [ ("CatRunIO", "runIO", "runIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , ("CatRunIO", "runQ", "runQ escapes the quotation context; keep splices inside a single quotation")
  , ("CatRunIO", "qRunIO", "qRunIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , ("CatFileIO", "qAddDependentFile", "file dependencies require filesystem access; inline the content instead")
  , ("CatFileIO", "qAddTempFile", "temporary files require filesystem access; compute the content purely")
  , ("CatFileIO", "qAddForeignFilePath", "foreign file paths require filesystem access; link the object outside the splice")
  , ("CatFileIO", "qAddCorePlugin", "compiler plugins are host toolchain effects; disable plugin loading in splices")
  , ("CatFileIO", "readFile", "file reads are IO; inline the content instead")
  , ("CatFileIO", "writeFile", "file writes are IO; return the content as a quotation")
  , ("CatDirIO", "getDirectoryContents", "directory reads are IO; enumerate inputs outside the splice")
  , ("CatDirIO", "listDirectory", "directory reads are IO; enumerate inputs outside the splice")
  , ("CatDirIO", "createDirectory", "directory writes are IO; create outputs outside the splice")
  , ("CatDirIO", "getCurrentDirectory", "working-directory probes are IO; pass paths in explicitly")
  , ("CatEnvIO", "getEnv", "environment probes are IO; pass configuration in explicitly")
  , ("CatEnvIO", "lookupEnv", "environment probes are IO; pass configuration in explicitly")
  , ("CatClockIO", "getCurrentTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , ("CatClockIO", "getPOSIXTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , ("CatNetworkIO", "socket", "network access is forbidden in splices; fetch inputs before expansion")
  , ("CatNetworkIO", "getAddrInfo", "DNS lookups are IO; resolve hosts outside the splice")
  , ("CatProcessIO", "readProcess", "subprocesses are forbidden in splices; compute the value purely")
  , ("CatProcessIO", "callProcess", "subprocesses are forbidden in splices; compute the value purely")
  , ("CatProcessIO", "createProcess", "subprocesses are forbidden in splices; compute the value purely")
  , ("CatForeignPtr", "Foreign.Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , ("CatForeignPtr", "FunPtr", "function pointers are native code addresses; use pure values")
  , ("CatForeignPtr", "Addr#", "raw addresses are target-specific; use pure values")
  , ("CatStorable", "Storable", "Storable describes host memory layout; use platform-independent encodings")
  , ("CatStorable", "sizeOf", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , ("CatStorable", "peek", "memory reads are IO and layout-dependent; use pure values")
  , ("CatStorable", "poke", "memory writes are IO and layout-dependent; use pure values")
  , ("CatWordSizeProbe", "bitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , ("CatWordSizeProbe", "finiteBitSize", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , ("CatSystemInfo", "System.Info", "host toolchain probes are target-specific; write platform-independent splices")
  , ("CatSystemInfo", "compilerVersion", "toolchain probes are target-specific; pin versions outside the splice")
  , ("CatForeignImport", "foreign import", "foreign imports are host effects; express the computation in pure Haskell")
  , ("CatForeignImport", "foreign export", "foreign exports are host effects; express the computation in pure Haskell")
  , ("CatIservRpc", "iserv", "external interpreter round-trips are forbidden; evaluation stays inside BCOv2")
  , ("CatIservRpc", "dlopen", "dynamic loading is a host effect; link libraries outside the splice")
  , ("CatUnsafePerform", "unsafePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , ("CatUnsafePerform", "unsafeDupablePerformIO", "unsafe IO escapes the hermetic boundary; express the splice purely")
  , ("CatUnsafePerform", "unsafeInterleaveIO", "lazy IO escapes the hermetic boundary; express the splice purely")
  , ("CatFileIO", "appendFile", "file writes are IO; return the content as a quotation")
  , ("CatFileIO", "withFile", "file handles are IO; inline the content instead")
  , ("CatFileIO", "openFile", "file handles are IO; inline the content instead")
  , ("CatFileIO", "hGetContents", "file reads are IO; inline the content instead")
  , ("CatFileIO", "hPutStr", "file writes are IO; return the content as a quotation")
  , ("CatFileIO", "doesFileExist", "filesystem probes are IO; fix the answer at the splice site")
  , ("CatFileIO", "getFileSize", "filesystem probes are IO; fix the answer at the splice site")
  , ("CatDirIO", "doesDirectoryExist", "filesystem probes are IO; fix the answer at the splice site")
  , ("CatDirIO", "setCurrentDirectory", "working-directory effects are IO; pass paths in explicitly")
  , ("CatEnvIO", "getEnvironment", "environment probes are IO; pass configuration in explicitly")
  , ("CatEnvIO", "setEnv", "environment effects are IO; configure the build outside the splice")
  , ("CatClockIO", "getCPUTime", "clock reads are nondeterministic; fix timestamps outside the splice")
  , ("CatNetworkIO", "connect", "network access is forbidden in splices; fetch inputs before expansion")
  , ("CatNetworkIO", "simpleHttp", "network access is forbidden in splices; fetch inputs before expansion")
  , ("CatProcessIO", "readCreateProcess", "subprocesses are forbidden in splices; compute the value purely")
  , ("CatProcessIO", "getProcessID", "process probes are IO; fix the answer at the splice site")
  , ("CatForeignPtr", "Foreign.ForeignPtr", "finalizers run IO; use pure values")
  , ("CatForeignPtr", "Foreign.StablePtr", "stable pointers pin host objects; use pure values")
  , ("CatForeignPtr", "Ptr", "raw pointers cannot cross the hermetic boundary; use pure values")
  , ("CatStorable", "alignment", "host layout queries are target-specific; use fixed 64-bit abstract semantics")
  , ("CatStorable", "peekByteOff", "memory reads are IO and layout-dependent; use pure values")
  , ("CatStorable", "pokeByteOff", "memory writes are IO and layout-dependent; use pure values")
  , ("CatWordSizeProbe", "bitSizeMaybe", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , ("CatWordSizeProbe", "wordSizeAsInt", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , ("CatWordSizeProbe", "intSizeInBits", "host word-size probes are target-specific; use fixed 64-bit abstract semantics")
  , ("CatEndiannessProbe", "getSystemEndianness", "endianness probes are target-specific; use fixed little-endian abstract semantics")
  , ("CatEndiannessProbe", "targetByteOrder", "endianness probes are target-specific; use fixed little-endian abstract semantics")
  , ("CatIservRpc", "dlsym", "dynamic loading is a host effect; link libraries outside the splice")
  ]

-- | The first impurity finding in deterministic scan order, if any:
-- banned tokens first, then unknown quasi-quoters, then ill-scoped
-- splice shapes (See Note [PureTH Slice 3 splice shapes]). 'Nothing'
-- means the source is clean for hermetic splice expansion.
findImpurity :: String -> Maybe ImpurityHit
findImpurity source = case firstTokenHit bannedTokens source of
  Just hit -> Just hit
  Nothing -> case findQuasi source of
    Just name ->
      if name `elem` blessedQuoters
        then findIllScoped source
        else Just (ImpurityHit "CatRunIO" ("quasiquoter " ++ name) "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt")
    Nothing -> findIllScoped source

-- | Ill-scoped splice shapes (See Note [PureTH Slice 3 splice shapes]):
-- the empty splice and the unclosed quasi-quote. Neither occurs in a
-- real program; both fail closed as 'CatRunIO'.
findIllScoped :: String -> Maybe ImpurityHit
findIllScoped source
  | hasEmptySplice source = Just (ImpurityHit "CatRunIO" "empty splice" "empty splices carry no payload; splice a pure expression, quotation, or declaration group instead")
  | hasUnclosedQuasi source = Just (ImpurityHit "CatRunIO" "unclosed quasiquoter" "every quasi-quote needs a closing |]; close the bracket or drop the marker")
  | otherwise = Nothing

-- | Whether the source carries an empty splice (@$( )@ or @$$( )@):
-- a splice marker whose payload is only whitespace. Real splices
-- always carry a payload; the empty shape is ill-scoped.
hasEmptySplice :: String -> Bool
hasEmptySplice [] = False
hasEmptySplice ('$' : '$' : '(' : rest)
  | isEmptyParen rest = True
  | otherwise = hasEmptySplice rest
hasEmptySplice ('$' : '(' : rest)
  | isEmptyParen rest = True
  | otherwise = hasEmptySplice rest
hasEmptySplice (_ : rest) = hasEmptySplice rest

-- | Whether the payload between a splice marker and its closing
-- paren is empty.
isEmptyParen :: String -> Bool
isEmptyParen rest = case dropWhile isBlank rest of
  (')' : _) -> True
  _other -> False

-- | Blank payload characters.
isBlank :: Char -> Bool
isBlank c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

-- | Whether the source opens a quasi-quote that never closes: a
-- @[name|@, quote-kind @[e|@-style, or @[|@ opener with no later @|]@.
-- Every real quotation closes; the unclosed shape is ill-scoped.
hasUnclosedQuasi :: String -> Bool
hasUnclosedQuasi [] = False
hasUnclosedQuasi ('[' : '|' : rest)
  | hasClose rest = hasUnclosedQuasi rest
  | otherwise = True
hasUnclosedQuasi ('[' : c : rest)
  | isQuoterHead c = case spanQuoter (c : rest) of
      Just (_name, after) ->
        if hasClose after
          then hasUnclosedQuasi rest
          else True
      Nothing -> hasUnclosedQuasi rest
  | otherwise = hasUnclosedQuasi rest
hasUnclosedQuasi (_ : rest) = hasUnclosedQuasi rest

-- | Whether a closing quasi-quote bracket occurs later.
hasClose :: String -> Bool
hasClose hay = "|]" `isInfixOf` hay

-- | Declaration-builder vocabulary covered by Slice 4
-- (See Note [PureTH Slice 4 declaration and environment shapes]):
-- the upstream @testsuite/tests/th/@ builders that lower to pure
-- @[Dec]@ groups. Naming one alongside a splice marker stays pure;
-- only a banned token refuses.
pureDeclBuilders :: [String]
pureDeclBuilders = ["instanceD", "dataD", "newtypeD", "tySynD"]

-- | Cross-module environment-query vocabulary covered by Slice 4
-- (See Note [PureTH Slice 4 declaration and environment shapes]):
-- queries over the already-loaded interface environment. Pure
-- symbol lookups, so they pass; only a banned token refuses.
pureEnvQueries :: [String]
pureEnvQueries = ["qReifyInstances", "qLocation", "qLookupName", "qReify"]

-- | Whether the source nests typed quotation or typed splicing
-- (See Note [PureTH Slice 4 declaration and environment shapes]):
-- two typed brackets, two typed splices, or a mixed typed
-- bracket/splice pair. Every nested shape is still splice-marked,
-- so the verdict stays with 'findImpurity'.
hasNestedTyped :: String -> Bool
hasNestedTyped source =
  countToken "[||" source >= 2
    || countToken "$$(" source >= 2
    || ("[||" `isInfixOf` source && "$$(" `isInfixOf` source)

-- | The first banned token hit in table order, if any.
firstTokenHit :: [(String, String, String)] -> String -> Maybe ImpurityHit
firstTokenHit [] _ = Nothing
firstTokenHit ((cat, tok, remedy) : rest) source
  | tokenHit tok source = Just (ImpurityHit cat tok remedy)
  | otherwise = firstTokenHit rest source

-- | Token match with identifier boundaries: the characters around
-- the match must not be identifier characters (qualification dots
-- are allowed, so @M.runIO@ still matches @runIO@). This keeps
-- @"spoke"@ from matching @"poke"@.
tokenHit :: String -> String -> Bool
tokenHit tok source = go Nothing source
  where
    go _ [] = False
    go prev rest@(c : after)
      | tok `isPrefixOf` rest
      , boundary prev
      , boundary (endChar rest) = True
      | otherwise = go (Just c) after
    endChar rest = case drop (length tok) rest of
      (d : _) -> Just d
      [] -> Nothing
    boundary ch = case ch of
      Nothing -> True
      Just d -> not (isTokenChar d)

-- | Identifier characters for boundary purposes (dots excluded so
-- qualified names still match).
isTokenChar :: Char -> Bool
isTokenChar c =
  (c >= 'a' && c <= 'z')
    || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
    || c == '_'
    || c == '\''
    || c == '#'

-- | The 'fphSplicePureTh' plug-in point: marker-free sources pass
-- through untouched, pure splice sources pass through for frontend
-- expansion, and impure sources fail closed with an attributed
-- refusal. Never throws and never performs I\/O.
pureThSpliceHook :: SpliceHook
pureThSpliceHook modName source
  | not (hasSpliceMarkers source) = Right source
  | otherwise = case findImpurity source of
      Nothing -> Right source
      Just hit -> Left (PhaseHookRefusal "fphSplicePureTh" (renderHit modName hit))

-- | Render an impurity hit as an attributed diagnostic.
renderHit :: String -> ImpurityHit -> String
renderHit modName hit =
  "pureth: module " ++ modName
    ++ " refused [" ++ hitCategory hit ++ "] "
    ++ hitSymbol hit ++ " -- " ++ hitRemediation hit
    ++ " (no iserv)"

-- | The opt-in hook record: every slot is the identity except the
-- splice slot, so chaining it over 'noopFrontendPhaseHooks' changes
-- nothing for marker-free modules.
pureThSpliceHooks :: FrontendPhaseHooks
pureThSpliceHooks = noopFrontendPhaseHooks
  { fphSplicePureTh = pureThSpliceHook
  }

-- ---------------------------------------------------------------------------
-- Local string utilities (no extra dependencies)
-- ---------------------------------------------------------------------------

-- | Substring test.
isInfixOf :: String -> String -> Bool
isInfixOf needle hay = any (needle `isPrefixOf`) (tails hay)
  where
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

-- | Prefix test.
isPrefixOf :: String -> String -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (a : as) (b : bs) = a == b && isPrefixOf as bs

-- | Count non-overlapping occurrences of a token.
countToken :: String -> String -> Int
countToken _ [] = 0
countToken tok hay@(_ : rest)
  | tok `isPrefixOf` hay = 1 + countToken tok (drop (length tok) hay)
  | otherwise = countToken tok rest

-- | 'Prelude.span' over a predicate (renamed to dodge @-Wname-shadowing@).
spanWhile :: (Char -> Bool) -> String -> (String, String)
spanWhile _ [] = ([], [])
spanWhile p xs@(c : rest)
  | p c =
      let (name, after) = spanWhile p rest
      in (c : name, after)
  | otherwise = ([], xs)
