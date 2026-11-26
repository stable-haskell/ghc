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
-- See Note [Frontend PhaseHooks Seam] in PhaseHooks.
module GhcJvm.Frontend.PureThSplice
  ( ImpurityHit (..)
  , hasSpliceMarkers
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

-- | Banned (category, token, remediation) triples in deterministic
-- scan order. This is the text-level mirror of the
-- @PureThImpurityGate@ banned-name table: the same categories and
-- the same remediation advice, matched with token boundaries so a
-- pure identifier that merely contains a banned word (@"spoke"@ is
-- not @"poke"@) never refuses.
bannedTokens :: [(String, String, String)]
bannedTokens =
  [ ("CatRunIO", "runIO", "runIO executes arbitrary IO at compile time; express the splice as a pure expression")
  , ("CatRunIO", "runQ", "runQ escapes the quotation context; keep splices inside a single quotation")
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
  ]

-- | The first impurity finding in deterministic scan order, if any:
-- banned tokens first, then unknown quasi-quoters. 'Nothing' means
-- the source is clean for hermetic splice expansion.
findImpurity :: String -> Maybe ImpurityHit
findImpurity source = case firstTokenHit bannedTokens source of
  Just hit -> Just hit
  Nothing -> case findQuasi source of
    Just name
      | name `elem` blessedQuoters -> Nothing
      | otherwise -> Just (ImpurityHit "CatRunIO" ("quasiquoter " ++ name) "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt")
    Nothing -> Nothing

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

-- | 'Prelude.span' over a predicate (renamed to dodge @-Wname-shadowing@).
spanWhile :: (Char -> Bool) -> String -> (String, String)
spanWhile _ [] = ([], [])
spanWhile p xs@(c : rest)
  | p c =
      let (name, after) = spanWhile p rest
      in (c : name, after)
  | otherwise = ([], xs)
