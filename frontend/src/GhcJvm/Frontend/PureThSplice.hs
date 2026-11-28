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
-- Slice 5 carries @-XCPP@ through the file gate and across module
-- boundaries (See Note [PureTH Slice 5 CPP and multi-module shapes]):
-- inactive conditional groups are dropped the way the oracle drops
-- them, object-like macros expand before the scan, and sibling
-- sources ('import's, quote-'#include's) are named for the driver
-- gate to classify.
--
-- Slice 6 deepens the quasiquote and dependency coverage and threads
-- header defines across dependent modules
-- (See Note [PureTH Slice 6 quasiquote directions and header defines]):
-- the @quotePat@ direction expands blessed quasiquotes in pattern
-- position, @qAddTopDecls@ is named as the pure declaration-metadata
-- vocabulary it already is, @qAddDependentFile@ passes on in-sandbox
-- relative paths and fails closed everywhere else, and header
-- @#define@s thread into the including file's gate environment the
-- way the oracle's textual inclusion does -- so a macro-fed splice
-- is judged by what the oracle parses, including macros that arrive
-- through @#include@.
--
-- Slice 7 closes the typed-TH and finalizer gaps and names the
-- multi-unit cache key
-- (See Note [PureTH Slice 7 typed chains, fixity, and unit keys]):
-- cross-module typed quote\/splice chains (@[|| ... ||]@ exported as
-- @Code Q@ and spliced with @$$(...)@, including macro-fed payloads
-- under @-XCPP@) pass once their payload is pure, @qReifyFixity@
-- passes as the pure fixity lookup it is, @qAddModFinalizer@ fails
-- closed under @CatRunIO@ (a module finalizer schedules arbitrary
-- @Q@ after typechecking, which the oracle runs but the hermetic
-- evaluator cannot), and 'unitCacheKey' renders the deterministic
-- per-unit cache key (owning module, sorted defines, gate text).
--
-- Slice 8 names the name-hygiene vocabulary, joins backslash
-- continuations into logical lines, and decides Cabal-style
-- @MIN_VERSION_<pkg>@ conditionals over threaded @VERSION_<pkg>@
-- triples (See Note [PureTH Slice 8 name hygiene and versioned CPP]).
--
-- Slice 9 carries function-like macros, compound conditionals, and
-- staged cross-module reification
-- (See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]):
-- @#define F(x, y)@ calls expand with argument substitution in live
-- content lines and inside @#if@\/@#elif@ expressions (a malformed
-- call stays verbatim, so a bad call can never hide an effect),
-- @#if@\/@#elif@ decide compound expressions over known macros
-- (@!@, @&&@, @||@, comparisons, and arithmetic; unknown names stay
-- undecided exactly as before), and 'pureChainQueries' names the
-- @Quote@\/@Code@\/@reifyModule@ vocabulary staged splices reify
-- across dependent local modules with. Anything undecidable keeps
-- the Slice 8 reading (@#if@ inactive, @#else@ and undecidable
-- @#elif@ live), so Slice 9 only ever moves verdicts the oracle
-- itself moves.
--
-- Slice 10 carries @#error@\/@#warning@ diagnostics, variadic macros,
-- and deterministic Template Haskell AST quotation shapes
-- (See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes]):
-- an active @#error@ fails closed under @CatCppError@ while a
-- @#error@\/@#warning@ inside a skipped branch stays inert, exactly as
-- the oracle compiles them; @#define F(fmt, ...)@ calls expand with
-- the trailing arguments joined verbatim into @__VA_ARGS__@ (token
-- pasting @##@ still stays verbatim, exactly as the oracle leaves it);
-- and 'pureQuoteReify' names the @AppTypeE@\/constructor\/record\/
-- @Lift@ quotation vocabulary quotes chain with across dependent
-- local modules. 'formatPureThLog' renders the active warnings in
-- source order, so a @--pure-th-log@ consumer sees the same lines
-- for the same sources.
--
-- Slice 11 carries comment-aware scanning, real token pasting, typed
-- quotation names, and macro-bomb budgets
-- (See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets]):
-- directives and impurity tokens inside Haskell nested block comments,
-- line comments, string\/character literals, and named quasi-quote
-- bodies no longer count (the way the oracle's Haskell-aware
-- preprocessor reads them); @##@ pastes real tokens in macro bodies,
-- live content lines, and @#if@\/@#elif@ expressions while the GNU
-- comma-@##@-@__VA_ARGS__@ extension stays verbatim and a dangling
-- @##@ at either macro edge fails closed under @CatCppError@;
-- @#param@ stringifies its argument into a string literal;
-- 'pureTypedQueries' names the pure typed-quotation vocabulary
-- (@unsafeCodeCoerce@, @examineCode@, @Lift_ByteArray@); and a
-- deterministic per-line depth plus byte budget fails recursive or
-- exponential macro bombs closed under @CatCppError@ instead of
-- hanging the build.
--
-- Slice 12 carries the cached @#include@ dependency DAG, full ANSI
-- @#__VA_ARGS__@ stringification with the GNU comma-swallow
-- extension, and the pure @qReify@ descriptor whitelist
-- (See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors]):
-- quote-include names normalize lexically (@a\/..\/b.h@ unifies with
-- @b.h@) and order into a deterministic dependency list
-- ('includeDepOrder') that reports a missing edge or a dependency
-- cycle instead of silently compiling past it; the driver that owns
-- the filesystem resolves the same normalized names across the
-- relative directory and @-I@ search dirs and fails closed under
-- @CatCppError@ on a missing or cyclic quote-include; the unit cache
-- key ('unitCacheKeyIncludes') folds the transitive @#include@
-- content hashes (FNV-1a, 'fnv1aHash') into the key so a header edit
-- always splits the cache; a variadic body substitutes, stringifies
-- (@#__VA_ARGS__@, blanks tolerated), and comma-swallows
-- (@, ## __VA_ARGS__@: the comma dies with an empty trailing pack
-- and survives as @, args@ otherwise, exactly as the @clang -E@
-- oracle renders it); and 'pureReifyQueries' names the pure
-- reification descriptors (@qReify@, @reify@, @qLookupName@,
-- @reifyInstances@) over already-loaded interface metadata, while
-- @runIO@, @unsafePerformIO@, @qAddForeignFile*@, and @qRunIO@
-- aliases keep their fail-closed refusals and self-referential macro
-- bombs keep the Slice 11 budget refusal.
--
-- Slice 13 completes @#if@\/@#elif@ integer literals and expressions,
-- names the declaration-splice vocabulary, and covers the
-- @addDependentFile@ alias
-- (See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices]):
-- @0x@\/@0b@\/@0@-prefixed and suffixed (@U@\/@L@) literals decide by
-- value exactly as the clang-backed oracle values them; @&&@ with a
-- zero left side and @||@ with a nonzero left side decide without
-- evaluating the right side, so @0 && (1\/0)@ and @1 || (1\/0)@
-- select exactly as the oracle selects them; a division or remainder
-- by zero on an evaluated path fails closed under @CatCppError@;
-- @[d| ... |]@ bodies splice pure declaration groups while
-- @qNewName@\/@newName@ freshen binders ('pureDeclSplices'); and
-- @addDependentFile@ joins the banned table and the sandbox blanker,
-- so an in-sandbox relative literal passes exactly like
-- @qAddDependentFile@ while @..@ escapes and absolute paths refuse.
--
-- Slice 14 carries @#param@ stringification, POSIX\/ISO C99 blue-paint
-- self-referential macro hiding, and pure pattern splices with pure
-- @Lift@ dictionaries
-- (See Note [PureTH Slice 14 stringification, blue paint, and pattern splices]):
-- a lone @#param@ (or @#__VA_ARGS__@) renders the normalized oracle
-- spelling (blank edges stripped, interior blank runs collapsed to one
-- space, @\\@ and @"@ escaped); a sweep that reproduces an earlier
-- line state returns it instead of looping, so @#define F(x) F(x)@
-- calls and mutually recursive @#define A B@ \/ @#define B A@ uses
-- expand finitely -- byte-identical to the @clang -E@ oracle -- without
-- consuming 'maxCppExpandDepth' or 'maxCppExpandBytes', while genuine
-- fan-out (@#define BOMB BOMB BOMB@) never repeats a state and keeps
-- the Slice 11 budget refusal; closed @[p| ... |]@ pattern quotes pass
-- once their payload is pure ('hasPatSplice' recognises them,
-- 'purePatSplices' names the pure @Q Pat@ builders, and 'pureLiftDicts'
-- names the pure @Lift@ dictionary vocabulary) while @runIO@,
-- @qRunIO@, @unsafePerformIO@, @qAddForeignFile*@,
-- @qAddModFinalizer@, and @..@ dependency escapes keep their
-- fail-closed refusals.
--
-- See Note [Frontend PhaseHooks Seam] in PhaseHooks.
module GhcJvm.Frontend.PureThSplice
  ( ImpurityHit (..)
  , hasSpliceMarkers
  , hasEmptySplice
  , hasUnclosedQuasi
  , hasExecutableSplice
  , hasNestedTyped
  , pureDeclBuilders
  , pureEnvQueries
  , pureFixityQueries
  , pureNameQueries
  , pureChainQueries
  , pureQuoteReify
  , pureTypedQueries
  , pureReifyQueries
  , pureDeclSplices
  , hasPatSplice
  , purePatSplices
  , pureLiftDicts
  , stringifyGateArg
  , normalizeIncludePath
  , includeDepOrder
  , fnv1aHash
  , unitCacheKeyIncludes
  , activeQuoteIncludes
  , quoteIncludes
  , applyVaCommaSwallow
  , hasDanglingPaste
  , applyTokenPaste
  , maskHaskellLexemes
  , maskInertQuoteRegions
  , maxCppExpandDepth
  , maxCppExpandBytes
  , isVariadicParams
  , cppErrorOf
  , cppWarningsOf
  , formatPureThLog
  , pureQuasiDirections
  , pureTopDecls
  , unitCacheKey
  , unitCacheKeyEnv
  , unitCacheKeyFull
  , evalGateIf
  , evalGateIfFull
  , evalGateIfError
  , parseFuncDefine
  , headerDefinesFullOf
  , threadHeaderDefinesFull
  , expandCppForGateFull
  , findImpurityWithFullEnv
  , isSandboxedDepPath
  , stripSandboxedDeps
  , headerDefinesOf
  , threadHeaderDefines
  , expandCppForGateEnv
  , findImpurityWithEnvDefines
  , hasCppDirectives
  , hasCppPragma
  , cppFileDefines
  , expandCppForGate
  , activeIncludes
  , importsOfText
  , importedModules
  , includedFiles
  , findImpurity
  , findImpurityWithDefines
  , pureThSpliceHook
  , pureThSpliceHookWithDefines
  , pureThSpliceHooks
  ) where

import Data.Bits (complement, shiftR, xor, (.&.), (.|.))
import Data.Word (Word64)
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
-- quasi-quote @[name|...|]@ counts as a marker as well, as does a
-- single-dollar @$name@ splice (which carries no parenthesis for
-- the token table to see). Substring matching is safe here: a
-- false positive only costs an impurity scan, never a wrong
-- refusal.
hasSpliceMarkers :: String -> Bool
hasSpliceMarkers source =
  any (`isInfixOf` source) spliceTokens || hasDollarNameSplice source || hasQuasiQuote source

-- | Whether the source carries a single-dollar @$name@ splice: a
-- @$@ followed by a name-start character. @$(@, @$$(@, operator
-- sections, and a trailing @$@ never match, so only real splice
-- positions mark the unit.
hasDollarNameSplice :: String -> Bool
hasDollarNameSplice [] = False
hasDollarNameSplice [_] = False
hasDollarNameSplice ('$' : c : _)
  | isSpliceNameStart c = True
hasDollarNameSplice (_ : rest) = hasDollarNameSplice rest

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
  , ("CatRunIO", "qAddModFinalizer", "module finalizers schedule arbitrary Q after typechecking; inline the declarations instead")
  , ("CatFileIO", "qAddDependentFile", "file dependencies require filesystem access; inline the content instead")
  , ("CatFileIO", "addDependentFile", "file dependencies require filesystem access; inline the content instead")
  , ("CatFileIO", "qAddTempFile", "temporary files require filesystem access; compute the content purely")
  , ("CatFileIO", "qAddForeignFile", "foreign file entries require filesystem access; link the object outside the splice")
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
--
-- Slice 5 classifies the gate text ('expandCppForGate') when the
-- source carries column-zero directives and the raw source
-- otherwise, so directive-free verdicts stay byte-identical
-- (See Note [PureTH Slice 5 CPP and multi-module shapes]).
findImpurity :: String -> Maybe ImpurityHit
findImpurity = findImpurityWithDefines []

-- | Whether a 'qAddDependentFile' path stays inside the hermetic
-- sandbox: a non-empty relative path with no parent-directory
-- segments and no NUL bytes. Absolute paths, drive-qualified paths,
-- @..@ escapes, and the empty path fail closed.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
isSandboxedDepPath :: String -> Bool
isSandboxedDepPath p =
  not (null p) && not (any (== '\NUL') p)
    && not (isAbsoluteDep p) && not (any (== "..") (splitDepPath p))
  where
    isAbsoluteDep s = case s of
      ('/' : _) -> True
      ('\\' : _) -> True
      (c : ':' : _) -> isDriveLetter c
      _other -> False
    isDriveLetter c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    splitDepPath [] = [""]
    splitDepPath s = case break (`elem` ("/\\" :: String)) s of
      (seg, []) -> [seg]
      (seg, _ : rest) -> seg : splitDepPath rest

-- | Blank sandboxed dependency registrations (@"qAddDependentFile"
-- or the unqualified @addDependentFile@ applied to a string literal
-- that stays inside the sandbox) with spaces, preserving length so
-- neighbors cannot fuse. Anything else -- a non-literal argument,
-- an out-of-sandbox path, or a bare mention -- stays visible and
-- fails closed through the banned table. Runs on the unmasked
-- source: the Slice 11 lexeme mask blanks string quotes, so
-- stripping after expansion could never match (the Slice 6
-- regression Slice 13 repairs); the callers strip first and expand
-- over spaces.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
stripSandboxedDeps :: String -> String
stripSandboxedDeps = go Nothing
  where
    syms = ["qAddDependentFile", "addDependentFile"]
    go _ [] = []
    go prev rest@(c : after) = case matchSym rest of
      Just sym
        | boundary prev
        , boundary (endChar sym rest) ->
            case stripDepArg sym (drop (length sym) rest) of
              Just (spaces, tailAfter) -> spaces ++ go (Just ' ') tailAfter
              Nothing -> c : go (Just c) after
      _other -> c : go (Just c) after
    matchSym r = case [dep | dep <- syms, dep `isPrefixOf` r] of
      (found : _) -> Just found
      [] -> Nothing
    boundary Nothing = True
    boundary (Just d) = not (isTokenChar d)
    endChar sym rest = case drop (length sym) rest of
      (d : _) -> Just d
      [] -> Nothing
    stripDepArg sym tailAfter = case dropWhile isBlank tailAfter of
      ('"' : lit) -> case takeDepLit lit of
        Just (body, afterLit)
          | isSandboxedDepPath body ->
              let n = length sym
                    + (length tailAfter - length (dropWhile isBlank tailAfter))
                    + 1 + length body + 1
              in Just (replicate n ' ', afterLit)
        _other -> Nothing
      _other -> Nothing
    takeDepLit = lexDepLit []
    lexDepLit acc s = case s of
      [] -> Nothing
      ('\\' : d : ds) -> lexDepLit (d : '\\' : acc) ds
      ('\\' : []) -> Nothing
      ('"' : ds) -> Just (reverse acc, ds)
      (d : ds) -> lexDepLit (d : acc) ds

-- | Blank inert quotation bodies and declaration binders: quotation
-- payloads (@[| |]@, @[e| |]@, @[d| |]@, @[t| |]@, @[p| |]@,
-- @[|| ||]@) and binding occurrences can never execute at compile
-- time, so the banned-table scan only sees regions the oracle
-- actually evaluates while expanding splices (mirrors
-- @PureThQuoteMask#maskInertQuoteRegions@).
-- See Note [PureTH Slice 3 splice shapes].
maskInertQuoteRegions :: String -> String
maskInertQuoteRegions = maskDeclarationBinders . maskQuoteBodies

-- | Copy the source with bracket-kind quotation bodies blanked
-- (mirrors @maskQuoteBodies@). Nested executable splices stay
-- verbatim; an unclosed quotation stays visible (fail closed).
maskQuoteBodies :: String -> String
maskQuoteBodies [] = []
maskQuoteBodies s@('[' : after) =
  case quoteKindOpen s of
    Just (open, inner) ->
      case blankQuoteBody inner (closerFor open) of
        Just (body, rest) -> open ++ body ++ maskQuoteBodies rest
        Nothing -> s
    Nothing -> '[' : maskQuoteBodies after
maskQuoteBodies (c : rest) = c : maskQuoteBodies rest

-- | The bracket-kind quotation opener at the head (@[|@, @[e|@,
-- @[d|@, @[t|@, @[p|@, @[||@), with the remaining input (mirrors
-- @quoteKindOpenAt@). Named quasi-quoters are not bracket kinds.
quoteKindOpen :: String -> Maybe (String, String)
quoteKindOpen ('[' : '|' : '|' : after) = Just ("[||", after)
quoteKindOpen ('[' : '|' : after) = Just ("[|", after)
quoteKindOpen ('[' : k : '|' : after)
  | k == 'e' || k == 'd' || k == 't' || k == 'p' =
      Just (['[', k, '|'], after)
quoteKindOpen _other = Nothing

-- | The closer for a bracket-kind opener (mirrors the Java closer
-- selection).
closerFor :: String -> String
closerFor "[||" = "||]"
closerFor _other = "|]"

-- | Blank one quotation body up to (and past) the closer (mirrors
-- @blankQuoteBodyInto@): nested executable positions stay verbatim,
-- everything else blanks with newlines preserved. 'Nothing' when no
-- closer follows.
blankQuoteBody :: String -> String -> Maybe (String, String)
blankQuoteBody [] _closer = Nothing
blankQuoteBody s closer
  | closer `isPrefixOf` s = Just (closer, drop (length closer) s)
blankQuoteBody s@('$' : '(' : _) closer =
  spliceRest (copyBalancedSplice s) closer
blankQuoteBody s@('$' : '$' : '(' : _) closer =
  spliceRest (copyBalancedSplice s) closer
blankQuoteBody ('$' : c : rest) closer
  | isSpliceNameStart c =
      let (name, after) = span isSpliceNameChar (c : rest)
      in case blankQuoteBody after closer of
           Nothing -> Nothing
           Just (body, tailAfter) ->
             Just (('$' : name) ++ body, tailAfter)
blankQuoteBody s@('[' : _) closer =
  case quoteKindOpen s of
    Just (open, inner) ->
      case blankQuoteBody inner (closerFor open) of
        Nothing -> Nothing
        Just (body, rest) ->
          case blankQuoteBody rest closer of
            Nothing -> Nothing
            Just (outer, tailAfter) ->
              Just (open ++ body ++ outer, tailAfter)
    Nothing ->
      case namedQuoterOpen s of
        Just (open, after) ->
          case blankQuoteBody after closer of
            Nothing -> Nothing
            Just (body, tailAfter) ->
              Just (open ++ body, tailAfter)
        Nothing -> blankRest s closer
blankQuoteBody s closer = blankRest s closer

-- | Blank one body character (newline-preserving) and continue
-- (mirrors the character fallback in @blankQuoteBodyInto@).
blankRest :: String -> String -> Maybe (String, String)
blankRest [] _closer = Nothing
blankRest (c : rest) closer =
  case blankQuoteBody rest closer of
    Nothing -> Nothing
    Just (body, tailAfter) ->
      Just ((if c == '\n' then '\n' else ' ') : body, tailAfter)

-- | Continue a quotation body past a verbatim nested splice
-- (mirrors the balanced-splice branches).
spliceRest :: Maybe (String, String) -> String -> Maybe (String, String)
spliceRest Nothing _closer = Nothing
spliceRest (Just (copied, rest)) closer =
  case blankQuoteBody rest closer of
    Nothing -> Nothing
    Just (body, tailAfter) -> Just (copied ++ body, tailAfter)

-- | Copy a balanced @$(...)@ / @$$(...)@ splice at the head verbatim
-- (mirrors @copyBalancedSplice@). 'Nothing' when unbalanced.
copyBalancedSplice :: String -> Maybe (String, String)
copyBalancedSplice = go (0 :: Int) []
  where
    go _ _ [] = Nothing
    go depth acc (c : rest)
      | c == '(' = go (depth + 1) (c : acc) rest
      | c == ')' =
          if depth == 1
            then Just (reverse (c : acc), rest)
            else go (depth - 1) (c : acc) rest
      | otherwise = go depth (c : acc) rest

-- | The named quasi-quote opener at the head (@[name|@, quote kinds
-- excluded), with the remaining input (mirrors @namedQuoterOpenAt@).
namedQuoterOpen :: String -> Maybe (String, String)
namedQuoterOpen ('[' : rest) = case spanQuoter rest of
  Just (name, after)
    | name `elem` quoteKinds -> Nothing
    | otherwise -> Just ("[" ++ name ++ "|", after)
  Nothing -> Nothing
namedQuoterOpen _other = Nothing

-- | Continuation character of a single-dollar splice name: a name
-- start, a digit, or a prime (mirrors @isSpliceNameChar@ in
-- @PureThQuoteMask@).
isSpliceNameChar :: Char -> Bool
isSpliceNameChar c =
  isSpliceNameStart c || (c >= '0' && c <= '9') || c == '\''

-- | Horizontal blank characters (mirrors @isGateBlank@: newlines
-- delimit binder lines).
isGateBlank :: Char -> Bool
isGateBlank c = c == ' ' || c == '\t' || c == '\r'

-- | Blank type/class declaration binders line by line (mirrors
-- @maskDeclarationBinders@). Newlines are preserved, so inputs
-- without binders pass through byte-identical.
maskDeclarationBinders :: String -> String
maskDeclarationBinders [] = []
maskDeclarationBinders s = case break (== '\n') s of
  (line, []) -> maskBinderOnLine line
  (line, _nl : rest) ->
    maskBinderOnLine line ++ "\n" ++ maskDeclarationBinders rest

-- | Blank the declaration binder on one line, if any (mirrors
-- @maskBinderOnLine@). Only the binder on a leading @class@ /
-- @data@ / @newtype@ / @type@ (or @data family@ / @type family@)
-- declaration line blanks; @data instance@ / @type instance@ bind
-- nothing. Every use stays visible.
maskBinderOnLine :: String -> String
maskBinderOnLine line =
  let (blanks, rest) = span isGateBlank line
  in case binderKeyword rest of
       Nothing -> line
       Just (kw, afterKw) ->
         let (gap, afterGap) = span isGateBlank afterKw
             prefix = blanks ++ kw ++ gap
         in if kw == "data" || kw == "type"
              then case span isSpliceNameChar afterGap of
                     ("instance", _) -> line
                     ("family", afterFam) ->
                       let (gap2, afterGap2) = span isGateBlank afterFam
                       in blankBinder line (prefix ++ "family" ++ gap2) afterGap2
                     _other -> blankBinder line prefix afterGap
              else blankBinder line prefix afterGap

-- | Blank the binder name at the head of the remainder, preserving
-- the line prefix and suffix (mirrors the binder blanking tail).
blankBinder :: String -> String -> String -> String
blankBinder full prefix rest =
  let (name, suffix) = span isSpliceNameChar rest
  in case name of
       (c : _)
         | isSpliceNameStart c ->
             prefix ++ replicate (length name) ' ' ++ suffix
       _other -> full

-- | A declaration-binder keyword at the head, with the remaining
-- input (mirrors @binderKeywordAt@).
binderKeyword :: String -> Maybe (String, String)
binderKeyword s =
  case [kw | kw <- ["class", "data", "newtype", "type"],
             kw `isPrefixOf` s,
             binderBoundary (drop (length kw) s)] of
    (kw : _) -> Just (kw, drop (length kw) s)
    [] -> Nothing
  where
    binderBoundary [] = True
    binderBoundary (c : _) = not (isSpliceNameChar c)

-- Note [PureTH splice-scoped admission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The impurity scan used to fire on banned tokens anywhere in the
-- unit, including positions that can never execute at compile time:
-- a @runQ@ in a runtime @main@, or a quoted name inside quotation
-- data, refused the whole unit even when it carried no executable
-- splice position at all. Elaborating a quotation never runs the
-- quoted code, and runtime code runs on the target, not at compile
-- time -- so with no splice to expand, no hermetic evaluation can
-- occur and the banned table has nothing to police. The gate now
-- skips the banned-token scan for units with no executable splice
-- position ('hasExecutableSplice': @$(...)@, @$$(...)@, @$name@, or
-- a top-level @do@ declaration splice, which the oracle parses as a
-- splice). Ill-scoped shapes (the empty splice, the unclosed
-- quasi-quote) and unknown quasi-quoters keep failing closed first:
-- they are malformed or unverifiable regardless of splices, and a
-- blessed quoter executes nothing the banned table polices. The
-- verdict order is otherwise unchanged, so every previously refused
-- executable splice refuses identically.
hasExecutableSplice :: String -> Bool
hasExecutableSplice gate = hasDollarSplice gate || hasTopDo gate
  where
    hasDollarSplice [] = False
    hasDollarSplice ('$' : '(' : _) = True
    hasDollarSplice ('$' : '$' : '(' : _) = True
    hasDollarSplice ('$' : c : _)
      | isSpliceNameStart c = True
    hasDollarSplice (_ : rest) = hasDollarSplice rest
    -- A @do@ line at column zero is a declaration splice. Runtime
    -- @do@ blocks are indented or follow @=@ on the same line, and
    -- quotation bodies never start a line at column zero with @do@
    -- in real programs; a stray match only costs a scan, never a
    -- wrong admission, because the banned table still judges the
    -- executable unit.
    hasTopDo src = any isDoLine (lines src)
    isDoLine ('d' : 'o' : rest) = case rest of
      [] -> True
      (c : _) -> not (isTokenChar c)
    isDoLine _ = False

-- | First character of a single-dollar splice name.
isSpliceNameStart :: Char -> Bool
isSpliceNameStart c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_'

-- | 'findImpurity' over caller-supplied command-line defines
-- (@-DNAME@, @-DNAME=body@): predefined names decide '#ifdef' /
-- '#ifndef' exactly as the oracle's command line does. The empty
-- list is the file-local reading (command-line defines unknown).
findImpurityWithDefines :: [(String, String)] -> String -> Maybe ImpurityHit
findImpurityWithDefines predefined =
  findImpurityWithEnvDefines [(name, Just body) | (name, body) <- predefined]

-- | 'findImpurityWithDefines' over a full define environment where
-- 'Nothing' marks a function-like name (defined for conditionals,
-- never expanded): the vocabulary 'threadHeaderDefines' produces
-- when it folds @#include@d headers into the includer's environment.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
findImpurityWithEnvDefines :: [(String, Maybe String)] -> String -> Maybe ImpurityHit
findImpurityWithEnvDefines predefined source = case cppErrorOf predefined [] source of
  Just msg -> Just (cppErrorHit msg)
  -- See Note [PureTH splice-scoped admission]: units with no
  -- executable splice position skip the banned table; ill-scoped
  -- shapes and unknown quoters still fail closed below.
  Nothing -> case (if hasExecutableSplice gate then firstTokenHit bannedTokens gate else Nothing) of
    Just hit -> Just hit
    Nothing -> case findQuasi gate of
      Just name ->
        if name `elem` blessedQuoters
          then findIllScoped gate
          else Just (ImpurityHit "CatRunIO" ("quasiquoter " ++ name) "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt")
      Nothing -> findIllScoped gate
  where
    -- Always expanded under the threaded environment: the oracle
    -- applies predefined and header macros to every file, whether or
    -- not the file itself carries directives. With an empty
    -- environment this agrees with the Slice 5 file-local reading
    -- verdict-for-verdict. Sandboxed dependency registrations blank
    -- on the unmasked source first: the Slice 11 mask blanks string
    -- quotes, so stripping after expansion could never match (the
    -- Slice 6 regression Slice 13 repairs). Quotation bodies and
    -- declaration binders blank last: they can never execute at
    -- compile time, so the banned table only sees regions the oracle
    -- actually evaluates (mirrors @PureThQuoteMask#maskInertQuoteRegions@).
    -- See Note [PureTH Slice 6 quasiquote directions and header defines].
    -- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
    gate = maskInertQuoteRegions
      (expandCppForGateEnv predefined (stripSandboxedDeps source))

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

-- Note [PureTH Slice 7 typed chains, fixity, and unit keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 7 closes the three gaps Slice 6 left against the native
-- oracle @ghc@ and the upstream @testsuite/tests/th/@ corpus
-- (@TH_typed1-5@, @TH_lookupName@, @TH_finalizer@/@TH_finalizer2@,
-- @QQInQuote@) when typed Template Haskell crosses module
-- boundaries under @-XCPP@:
--
-- * Typed quote\/splice chains: a @[|| ... ||]@ quotation exported
--   as @Code Q@ from one module and spliced with @$$(...)@ in
--   another (including payloads fed by object-like @#define@ macros
--   or @#include@d headers) is already splice-marked by the Slice 3
--   token table, so it passes once its payload is pure. No new
--   detector is needed: 'hasNestedTyped' already recognises the
--   nested shapes, and the verdict still comes from 'findImpurity'
--   alone, which judges the macro-expanded gate text exactly as the
--   oracle parses it.
-- * @qReifyFixity@ is the pure fixity lookup over the already-loaded
--   interface environment (the @Quasi@ method behind @reifyFixity@),
--   so it passes like the Slice 4 environment queries;
--   'pureFixityQueries' names it. Only a banned token refuses. The
--   Slice 4 'pureEnvQueries' list itself is untouched: older slices
--   pin its exact contents.
-- * @qAddModFinalizer@ (the @Quasi@ method upstream spells with the
--   @q@ prefix since @addModFinalizer@ was retired) schedules
--   arbitrary @Q@ to run after typechecking -- an effect the oracle
--   runs but the hermetic evaluator cannot replay -- so it fails
--   closed under @CatRunIO@, exactly like @qRunIO@. The refusal is
--   intentionally conservative: the oracle compiles the shape
--   natively, and only the gate refuses.
-- * 'unitCacheKey' Family: the deterministic multi-unit splice cache
--   key renders the owning module name, the sorted define
--   environment (@-D@ flags plus threaded header defines), and the
--   gate text, separated by NUL bytes. The same triple always
--   renders the same key; different modules never share one; define
--   order never matters. Trailing newlines are stripped so editor
--   newline conventions never split the cache.
--
-- | Fixity-query vocabulary covered by Slice 7
-- (See Note [PureTH Slice 7 typed chains, fixity, and unit keys]):
-- the pure @Quasi@ fixity lookup over the loaded interface
-- environment. Naming it alongside a splice marker stays pure;
-- only a banned token refuses.
pureFixityQueries :: [String]
pureFixityQueries = ["qReifyFixity"]

-- Note [PureTH Slice 8 name hygiene and versioned CPP]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 8 closes the two gaps Slice 7 left against real Stackage 9.14
-- packages, which guard version-dependent code with Cabal-style
-- @MIN_VERSION_<pkg>@ conditionals and freshen splice binders with
-- @mkName@\/@newName@ across module boundaries:
--
-- * Name hygiene: @mkName@, @newName@, @qNewName@, @lookupTypeName@,
--   @lookupValueName@, @reifyType@ and @reifyRoles@ are pure
--   name\/interface lookups (the Slice 3 note already classifies them
--   pure); 'pureNameQueries' names the exact set so discriminators pin
--   it. Only a banned token refuses. Determinism rests on the
--   evaluator side (@PureThReify.newName@ is seeded per splice
--   occurrence, so the same @(seed, base, counter)@ always yields the
--   same 'Name'), while the hooks only classify.
-- * Backslash continuations: the oracle joins a trailing-@\\@ physical
--   line with the next line before it parses directives (see Note
--   [Column-zero directives] in @NativeHsCpp@). The gate pass now
--   joins the same way ('joinGateLines'): a multi-line object-like
--   @#define@ is judged by its joined body, so a @runIO@ split across
--   the continuation refuses exactly as the oracle compiles it, and a
--   @\\@-escaped trailing backslash never joins. 'hasCppDirectives'
--   decides over the joined lines too, so a directive can only start
--   a logical line.
-- * @#if@ matrix: 'evalGateIf' now decides what the oracle's own
--   expansion would decide from the threaded environment. @#if 1@ and
--   @#if 0@ are live and dead; a bare @#if NAME@ reads an object-like
--   @1@\/@0@ body (so @-DUSE_FOO@ and @#define HEADER_FLAG 1@ guard
--   faithfully); @#if MIN_VERSION_<pkg>(a,b,c)@ compares against the
--   threaded object-like @VERSION_<pkg>@ dotted triple whenever the
--   predicate is defined (Cabal-generated headers pair the
--   function-like predicate with the version; trailing components are
--   tolerated, so @"4.18.0.0"@ decides like @(4,18,0)@); and
--   @defined@ queries decide as before. Anything else -- an undefined
--   predicate, an unknown version, an unparseable body, a compound
--   expression -- keeps the unknown-as-0 reading the oracle gives
--   undefined names: the @#if@ group stays inactive while @#else@ and
--   undecidable @#elif@ stay live. Token pasting (@##@) needs no rule:
--   traditional mode substitutes no paste (see Note [Traditional entry
--   spacing] in @NativeHsCpp@), so the gate's verbatim bodies already
--   agree with the oracle.
--
-- | Name-hygiene vocabulary covered by Slice 8
-- (See Note [PureTH Slice 8 name hygiene and versioned CPP]):
-- the pure name constructors and cross-module name queries Stackage
-- packages freshen binders and reify declarations with. Naming one
-- alongside a splice marker stays pure; only a banned token refuses.
pureNameQueries :: [String]
pureNameQueries =
  [ "mkName"
  , "newName"
  , "qNewName"
  , "lookupTypeName"
  , "lookupValueName"
  , "reifyType"
  , "reifyRoles"
  ]

-- Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 9 closes the three gaps Slice 8 left against real Stackage 9.14
-- packages, which guard feature matrices with compound conditionals,
-- configure code with function-like macros, and reify declarations
-- across dependent local modules through staged splices:
--
-- * Function-like macros: a @#define F(x, y) body@ records its
--   parameters and body ('parseFuncDefine'); live content lines
--   expand well-formed calls with verbatim argument substitution
--   ('expandGateLine'), to a bounded fixpoint, with literals
--   shielded, identifier boundaries honoured (a tick keeps @f'@
--   distinct from @f@), and per-name blue paint so a recursive macro
--   terminates. Token pasting (@##@) still needs no rule: traditional
--   mode substitutes no paste (the oracle normalizes entry spacing
--   the same way in @NativeHsCpp@), so the substituted text already
--   agrees with the oracle. A malformed call (unterminated, arity mismatch,
--   or a @MIN_VERSION_*@ predicate, which the Slice 8 decision owns)
--   stays verbatim: the raw tokens stay visible to the banned-table
--   scan, so a bad call can only refuse, never pass. @#define@ lines
--   themselves are still emitted verbatim (the Slice 5 conservatism),
--   so an impure body refuses even when no call site names it.
-- * Compound conditionals: 'evalGateIf' keeps every Slice 8 decision
--   (@1@, @0@, bare @1@\/@0@ names, @MIN_VERSION_<pkg>@, bare
--   @defined@) and then falls back to 'evalGateCompound', which
--   expands object-like and function-like macros in the expression,
--   substitutes @defined@ queries, and evaluates @! ~ - + * \/ % +
--   - << >> < <= > >= == != & ^ | && ||@ over 'Integer's with C
--   precedence and parentheses. The evaluation decides only when
--   every identifier resolves (an object-like integer body, a
--   @defined@ query, or a number); an unknown name, a malformed
--   @defined@, an unexpandable call, a division by zero, or a parse
--   failure stays undecided ('Nothing'), keeping the Slice 8 reading
--   (the @#if@ group inactive, @#else@ and undecided @#elif@ live).
--   The gate therefore moves a verdict only where the oracle provably
--   moves it: @#if !defined(X)@ with @X@ undefined, @#if A && B@
--   with both @1@, and @#elif@ chains over known macros.
-- * Staged reification: @Quote@, @Code@, @liftCode@, @unTypeQ@,
--   @reifyModule@, and @TExp@ name the multi-stage vocabulary
--   upstream splices chain with (@Code Q@ quotes exported from one
--   local module and spliced with @$$(...)@ in the next, resolved
--   through @lookupTypeName@\/@reifyModule@): 'pureChainQueries'
--   names the exact set so discriminators pin it. Only a banned
--   token refuses; determinism and the transitive sibling walk are
--   unchanged (the driver classifies every local module in the
--   chain under its own header-threaded environment).
--
-- | Multi-stage vocabulary covered by Slice 9
-- (See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]):
-- the staged quote\/splice and module-reification names upstream
-- packages chain across dependent local modules with. Naming one
-- alongside a splice marker stays pure; only a banned token refuses.
pureChainQueries :: [String]
pureChainQueries =
  [ "Quote"
  , "Code"
  , "liftCode"
  , "unTypeQ"
  , "reifyModule"
  , "TExp"
  ]

-- Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 10 closes the three gaps Slice 9 left against real Stackage
-- 9.14 packages, which guard supported configurations with @#error@,
-- configure diagnostics with variadic macros, and quote typed AST
-- with explicit type applications and constructor\/record patterns:
--
-- * @#error@\/@#warning@: an @#error@ on a live branch fails closed
--   ('cppErrorOf' reports the first live message, and every
--   impurity query refuses it under @CatCppError@ before the banned
--   table runs), exactly as the oracle rejects the build; an
--   @#error@\/@#warning@ inside a skipped @#if 0@ or unselected
--   @#elif@ arm stays inert (the gate only records on live lines).
--   A live @#warning@ never refuses -- the oracle compiles past it
--   with a warning -- but 'cppWarningsOf' collects the live messages
--   in source order and 'formatPureThLog' renders them
--   deterministically, so a @--pure-th-log@ consumer sees identical
--   lines for identical sources.
-- * Variadic macros: @#define DBG(fmt, ...)@ records the fixed
--   parameters plus a trailing @"..."@ marker ('parseFuncDefine'
--   accepts the trailing ellipsis; a malformed list stays
--   defined-only exactly as before). Live content lines and
--   @#if@\/@#elif@ expressions expand well-formed variadic calls:
--   the fixed arguments substitute verbatim and the remaining
--   arguments join with a single comma into @__VA_ARGS__@, verbatim
--   and untrimmed, exactly as the pinned oracle's preprocessor
--   leaves them (@SHOW2(9)@ expands to @9, ## @ and @SHOW2(8, 7)@
--   to @8, ##  7@: token pasting @##@ stays verbatim, the Slice 8
--   traditional-mode rule, since the oracle emits it untouched).
--   An arity shortfall (fewer arguments than fixed parameters) or
--   an unterminated call stays verbatim, so a bad call can only
--   refuse, never pass.
-- * Quoted AST shapes: @AppTypeE@ (explicit type applications),
--   @ConE@\/@RecUpdE@, @NormalC@\/@RecC@\/@InfixC@, @FieldExp@, and
--   the @Lift@\/@DeriveLift@\/@lift@ deriving vocabulary name the
--   quotation shapes cross-module 'deriveLift'-style quotes chain
--   with (a @Lift@-derived record lifted from an imported module
--   and reified across the boundary): 'pureQuoteReify' names the
--   exact set so discriminators pin it. Only a banned token
--   refuses; host isolation is unchanged (no @iserv@, no subprocess,
--   no socket in the committed hooks).
--
-- | Quoted-AST vocabulary covered by Slice 10
-- (See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes]):
-- the type-application, constructor\/record, and @Lift@-deriving
-- quotation names cross-module quotes chain with. Naming one
-- alongside a splice marker stays pure; only a banned token refuses.
pureQuoteReify :: [String]
pureQuoteReify =
  [ "AppTypeE"
  , "ConE"
  , "RecUpdE"
  , "NormalC"
  , "RecC"
  , "InfixC"
  , "FieldExp"
  , "Lift"
  , "DeriveLift"
  , "lift"
  ]

-- Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 11 closes the four gaps Slice 10 left against real Stackage 9.14
-- packages and the upstream @testsuite/tests/th/@ corpus
-- (@Lift_ByteArray@, @T10620@, @T10697_decided_1@, @TH_overloaded_csp@,
-- @TH_overloaded_extract@), which guard configuration with pasted
-- tokens, hide decoy directives in comments, and stage typed quotes
-- across modules:
--
-- * Haskell-lexeme awareness: the oracle's preprocessor is
--   Haskell-aware (cpphs): a @#@ inside a nested @{- ... -}@ block
--   comment, a @--@ line comment, a string or character literal, or a
--   named quasi-quote body (@[quux| ... |]@) never starts a directive,
--   and neither macro names nor banned tokens inside those lexemes are
--   ever expanded or refused. 'maskHaskellLexemes' blanks those
--   lexemes (newlines preserved, so line structure never shifts;
--   quasi-quote openers @[name|@ stay visible so unknown quoters still
--   fail closed) and the gate pass decides directives over the masked
--   lines while the impurity scan runs over the masked gate text. A
--   @--@ comment needs a blank or end after the dashes, so operators
--   never hide code: under-masking only ever refuses, never passes.
-- * Token pasting (@##@) and stringification (@#x@): after argument
--   substitution an @##@ with live identifier tokens on both sides
--   pastes (surrounding blanks removed, so @run ## IO@ becomes the
--   banned @runIO@ in live lines and in @#if@\/@#elif@ expressions
--   alike). Beside a comma, a non-token (unboxed @3##@ literals and
--   operators never glue), at either content edge, or doubled, the
--   paste stays verbatim. The GNU comma-@##@-@__VA_ARGS__@ extension stays verbatim
--   (the Slice 10 probes pin that spelling), and a @##@ with no live
--   token on one side stays verbatim in content. A @#define@ body with
--   a dangling @##@ at either edge ('hasDanglingPaste') is malformed:
--   the live definition fails closed under @CatCppError@, exactly as
--   the oracle rejects it. A lone @#param@ (one @#@, directly before a
--   fixed parameter name) stringifies its argument into a string
--   literal; @##@ always wins over @#@, and a @#@ before anything else
--   stays verbatim.
-- * Typed quotations: @[|| ... ||]@, @$$(...)@, and the multi-stage
--   names they cross modules with were already splice-marked; Slice 11
--   additionally names the pure typed-quotation vocabulary
--   'pureTypedQueries' (@unsafeCodeCoerce@, @examineCode@, and the
--   @Lift_ByteArray@ instance head the upstream fixtures chain
--   with). Only a banned token refuses, so a typed splice wrapping
--   @runIO@ (even under @unsafeCodeCoerce@) still fails closed, as do
--   @unsafePerformIO@, @qAddForeignFile*@, and @qRecover@-fed @IO@.
-- * Expansion budgets: 'maxCppExpandDepth' (64 substitution sweeps)
--   and 'maxCppExpandBytes' (65536 bytes per expanded line) bound
--   every live content expansion deterministically. A recursive macro
--   (@#define BOMB BOMB@) or an exponential fan-out that neither
--   converges nor fits the budget fails closed under @CatCppError@
--   (first diagnostic wins) instead of hanging or timing out the
--   build. The bounds never move a converged small expansion, so every
--   Slice 10 verdict is unchanged.
--
-- | Typed-quotation vocabulary covered by Slice 11
-- (See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets]):
-- the pure names upstream typed quotes chain with. Naming one
-- alongside a splice marker stays pure; only a banned token refuses.
pureTypedQueries :: [String]
pureTypedQueries =
  [ "unsafeCodeCoerce"
  , "examineCode"
  , "Lift_ByteArray"
  ]

-- Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 12 closes the three gaps Slice 11 left against real Stackage 9.14
-- packages and the pinned GHC 9.14 \/ @cpphs@ oracles, which resolve
-- layered @#include@ graphs, stringify and comma-swallow variadic packs,
-- and reify declarations across dependent local modules:
--
-- * Include DAGs: quote-include names normalize lexically
--   ('normalizeIncludePath': collapsing @.@ segments, resolving @..@
--   against the prefix it can cancel, and squeezing duplicate slashes,
--   so @a\/..\/b.h@ and @b.h@ name one node) and order into a
--   deterministic dependency list ('includeDepOrder': depth-first,
--   input order; a normalized edge target with no entry reports
--   @missing include "t" (included from "s")@ and a back edge reports
--   @cyclic include "a" -> "b" -> "a"@). The pure kernel stays
--   filesystem-free (the Slice 6 split): the driver that owns the
--   filesystem resolves the same normalized names across the relative
--   directory and @-I@ search dirs and fails closed under
--   @CatCppError@ on a missing or cyclic quote-include, while angle
--   includes keep deferring to the frontend (system headers stay out
--   of the sandbox). 'activeQuoteIncludes' names the live
--   quote-spelled edges (angle edges stay in 'activeIncludes' only).
-- * Transitive content hashes: 'fnv1aHash' renders the 64-bit FNV-1a
--   digest of the UTF-8 bytes as sixteen lowercase hex digits, and
--   'unitCacheKeyIncludes' extends 'unitCacheKeyFull' with a third
--   NUL-separated section of @name=hash;@ pairs sorted by normalized
--   header name, so a transitive header edit always splits the
--   multi-unit splice cache while renames that normalize equal never
--   do.
-- * VA-ANSI rendering: a variadic body substitutes the joined trailing
--   pack for @__VA_ARGS__@ (the Slice 10 verbatim join, which already
--   agrees with the pinned oracle byte-for-byte), stringifies it after
--   @#@ ('applyVaCommaSwallow' runs first: a @, ## __VA_ARGS__@ spell
--   drops the comma, the paste, and the name with an empty pack and
--   renders @, args@ otherwise, exactly as @clang -E@ renders both;
--   blanks are tolerated around the comma, the paste, and the name),
--   and tolerates blanks between @#@ and the parameter
--   (@# __VA_ARGS__@ stringifies like @#__VA_ARGS__@). A fixed-arity
--   body mentioning @__VA_ARGS__@ still stays verbatim (it can only
--   refuse, never pass), and the pinned GHC traditional mode (which
--   substitutes but leaves @##@\/@#@ verbatim) and @cpphs@ (which
--   leaves @...@ calls verbatim) divergences stay documented in the
--   Slice 12 triad rather than moved.
-- * Reify descriptors: 'pureReifyQueries' names the pure reification
--   descriptors (@qReify@, @reify@, @qLookupName@, @reifyInstances@)
--   over already-loaded pure interface metadata (the @ModIface@ pure
--   subset: no deserialization, no filesystem, no @iserv@). Naming one
--   alongside a splice marker stays pure; only a banned token refuses,
--   so @runIO@, @unsafePerformIO@, @qAddForeignFile*@, and @qRunIO@
--   aliases fail closed exactly as before, and a self-referential
--   macro bomb keeps the Slice 11 depth\/byte budget refusal.
--
-- | Reification-descriptor vocabulary covered by Slice 12
-- (See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors]):
-- the pure @qReify@-family queries over the already-loaded interface
-- environment. Naming one alongside a splice marker stays pure; only
-- a banned token refuses.
pureReifyQueries :: [String]
pureReifyQueries =
  [ "qReify"
  , "reify"
  , "qLookupName"
  , "reifyInstances"
  ]

-- Note [PureTH Slice 13 radix literals, short-circuit, and decl splices]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 13 closes the three gaps Slice 12 left against real Stackage 9.14
-- packages and the pinned GHC 9.14 \/ clang oracles, which guard
-- configuration with prefixed and suffixed integer literals, rely on
-- short-circuit selection over failing branches, and splice declaration
-- groups with fresh names and file dependencies:
--
-- * Radix and suffix literals: @#if@ numbers now read @0x@ hexadecimal,
--   @0b@ binary, @0@ octal, and decimal cores, each with an optional
--   @U@\/@L@ suffix run (@1U@, @1L@, @1UL@, case-insensitive), valued
--   exactly as the clang-backed oracle values them (@010@ is 8,
--   @0b101@ is 5, @0xFFul@ is 255). A malformed core (@08@, a bare
--   @0x@, @0b102@) never parses, so the branch keeps the Slice 8
--   undecided reading (the @#if@ group inactive, @#else@ and undecided
--   @#elif@ live): the oracle rejects the build either way, so no
--   compiled impurity can hide behind a literal the oracle itself
--   refuses.
-- * Strict right-hand short-circuit: @&&@ with a zero left side and
--   @||@ with a nonzero left side decide without evaluating the right
--   side ('parseGateOr'\/'parseGateAnd' suppress an unevaluated
--   'GateErr' or unknown), so @0 && (1\/0)@, @1 || (1\/0)@, and the
--   @0 && UNKNOWN@ \/ @1 || UNKNOWN@ twins select exactly as the
--   oracle selects them. Unknown identifiers on an evaluated path
--   still keep the expression undecided (the Slice 8 reading), while
--   a division or remainder by zero on an evaluated path is a live
--   CPP error ('evalGateIfError' names it with the oracle's own
--   words), recorded into the gate pass ('forceCppError', outer-live
--   only so skipped branches stay inert) and refused under
--   @CatCppError@ before the banned table runs -- exactly as the
--   oracle rejects the build. A negative or gigantic shift keeps the
--   Slice 9 undecided reading instead.
-- * Declaration splices: @[d| ... |]@ bodies were already
--   splice-marked by the Slice 3 token table, so they pass once their
--   payload is pure. 'pureDeclSplices' names the declaration-splice
--   vocabulary (@qNewName@, @newName@, and the unqualified
--   @addDependentFile@ alias the sandbox blanker covers): naming one
--   alongside a splice marker stays pure, and only a banned token
--   refuses. @addDependentFile@ joins the banned table under
--   @CatFileIO@ and 'stripSandboxedDeps' blanks both spellings, so an
--   in-sandbox relative literal passes exactly like @qAddDependentFile@
--   while @..@ escapes, absolute paths, and non-literal arguments fail
--   closed through the same category.
--
-- | Declaration-splice vocabulary covered by Slice 13
-- (See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices]):
-- the fresh-name constructors upstream declaration splices freshen
-- binders with, plus the unqualified dependency alias the sandbox
-- blanker covers. @[d| ... |]@ bodies are already splice-marked by
-- the Slice 3 token table, so they pass once their payload is pure;
-- only a banned token refuses.
pureDeclSplices :: [String]
pureDeclSplices =
  [ "qNewName"
  , "newName"
  , "addDependentFile"
  ]

-- Note [PureTH Slice 14 stringification, blue paint, and pattern splices]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 14 closes the three gaps Slice 13 left against the pinned
-- @clang -E@ oracle and real Stackage 9.14 packages, which stringify
-- macro arguments, guard configuration with self-referential macros,
-- and match patterns and lift values through Template Haskell:
--
-- * Stringification: a lone @#param@ (or @#__VA_ARGS__@) renders the
--   POSIX\/ISO C99 spelling the oracle renders ('stringifyGateArg'):
--   blank edges stripped, every interior blank run collapsed to one
--   space, and every @\\@ and @"@ escaped, wrapped in double quotes.
--   @S(hello   world)@ renders @"hello world"@, @V(1,  2,   3)@
--   renders @"1, 2, 3"@, and @S("a\"b"  c)@ renders
--   @"\"a\\\"b\" c"@, each byte-identical to @clang -E@. Single-space,
--   quote-free arguments render exactly as before, so every Slice 12
--   shape is unchanged and only multi-blank, quoted, or backslashed
--   arguments move -- and only toward the oracle. A stringified
--   @runIO@ still fails closed: the quotes are not token characters,
--   so the banned-table boundary still matches inside the literal.
-- * Blue paint: the content-line fixpoint ('expandGateLine') carries
--   the already-seen line states, and a sweep that reproduces an
--   earlier state returns it instead of looping. @#define F(x) F(x)@
--   calls converge on themselves, and mutually recursive
--   @#define A B@ \/ @#define B A@ uses return the repeated state --
--   each byte-identical to what the oracle's own hidden-set rescan
--   renders (@F(1)@, @A@) -- without consuming 'maxCppExpandDepth'
--   or 'maxCppExpandBytes'. Genuine fan-out
--   (@#define BOMB BOMB BOMB@) never repeats a state, so it keeps
--   the Slice 11 budget refusal (the gate stays conservative where
--   the oracle renders). Only already-expanded macro names can ever
--   freeze: the first expansion always reveals the body text, so a
--   banned token a cycle carries stays visible to the scan.
-- * Pattern splices and Lift dictionaries: 'hasPatSplice' recognises
--   a closed @[p| ... |]@ pattern quote (already splice-marked by the
--   Slice 3 token table, so it passes once its payload is pure);
--   'purePatSplices' names the pure @Q Pat@ builder vocabulary
--   upstream pattern splices combine with (@conP@, @varP@, @tupP@,
--   @listP@, @wildP@, @litP@, @sigP@, @viewP@, @tildeP@, @bangP@);
--   and 'pureLiftDicts' names the pure @Lift@ dictionary vocabulary
--   (@Lift@, the @DeriveLift@ extension with the @DerivingLift@
--   spelling real call sites also use, and the @lift@\/@liftTyped@
--   methods). Naming one alongside a splice marker stays pure; only
--   a banned token -- @runIO@, @qRunIO@, @unsafePerformIO@,
--   @qAddForeignFile*@, @qAddModFinalizer@, or a @..@ dependency
--   escape -- refuses.
--
-- | Pattern-splice builder vocabulary covered by Slice 14
-- (See Note [PureTH Slice 14 stringification, blue paint, and pattern splices]):
-- the pure @Q Pat@ combinators upstream pattern splices build quoted
-- patterns with. Naming one alongside a splice marker stays pure;
-- only a banned token refuses.
purePatSplices :: [String]
purePatSplices =
  [ "conP"
  , "varP"
  , "tupP"
  , "listP"
  , "wildP"
  , "litP"
  , "sigP"
  , "viewP"
  , "tildeP"
  , "bangP"
  ]

-- | Lift-dictionary vocabulary covered by Slice 14
-- (See Note [PureTH Slice 14 stringification, blue paint, and pattern splices]):
-- the pure @Lift@ class, its deriving extension spelled both ways,
-- and its quotation methods. Naming one alongside a splice marker
-- stays pure; only a banned token refuses.
pureLiftDicts :: [String]
pureLiftDicts =
  [ "Lift"
  , "DeriveLift"
  , "DerivingLift"
  , "lift"
  , "liftTyped"
  ]

-- | Whether the source carries a closed @[p| ... |]@ pattern quote:
-- the @[p|@ opener with a later @|]@ closer. Already splice-marked
-- by the Slice 3 token table, so the verdict still comes from
-- 'findImpurity' alone; an unclosed @[p|@ stays ill-scoped through
-- 'hasUnclosedQuasi'. A false positive (an opener inside a lexeme the
-- mask would blank) only ever costs a scan, never a wrong refusal.
-- See Note [PureTH Slice 14 stringification, blue paint, and pattern splices].
hasPatSplice :: String -> Bool
hasPatSplice [] = False
hasPatSplice ('[' : 'p' : '|' : rest) = hasClose rest || hasPatSplice rest
hasPatSplice (_ : rest) = hasPatSplice rest

-- | Deterministic expansion bounds: substitution sweeps per live line
-- and bytes per expanded line. A bomb that neither converges nor fits
-- fails closed under @CatCppError@ instead of hanging the build.
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
maxCppExpandDepth :: Int
maxCppExpandDepth = 64

-- | Bytes per expanded live line (see 'maxCppExpandDepth').
maxCppExpandBytes :: Int
maxCppExpandBytes = 65536

-- | Whether a macro body has a dangling token-paste at either edge: a
-- @##@ with no live token on one side, which the oracle rejects.
-- Comma-@##@ spellings never count here (the GNU extension stays
-- verbatim by rule, never an error).
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
hasDanglingPaste :: String -> Bool
hasDanglingPaste body =
  startsPaste (dropWhile isBlank body)
    || startsPaste (dropWhile isBlank (reverse body))
  where
    startsPaste ('#' : '#' : _) = True
    startsPaste _other = False

-- | Apply one left-to-right token-paste sweep: every @##@ with live
-- identifier tokens on both sides pastes (surrounding blanks
-- removed, so @run ## IO@ becomes @runIO@). A @##@ beside a comma
-- (the GNU @, ## __VA_ARGS__@ extension), beside a non-token
-- (unboxed @3##@ literals and operators never glue), at either edge,
-- or doubled (@###@) stays verbatim, so a bad paste can only refuse,
-- never pass. The scan runs over the banned-table input after
-- expansion, so a pasted @runIO@ still fails closed.
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
applyTokenPaste :: String -> String
applyTokenPaste = pasteOut ""
  where
    pasteOut acc s = case s of
      [] -> reverse acc
      ('#' : '#' : rest)
        | hasHash3 rest -> pasteOut ('#' : '#' : acc) rest
        | pasteBlocked acc rest -> pasteOut ('#' : '#' : acc) rest
        | otherwise ->
            let accTrimmed = dropWhile isBlank acc
                restTrimmed = dropWhile isBlank rest
            in pasteOut accTrimmed restTrimmed
      (c : rest) -> pasteOut (c : acc) rest
    hasHash3 ('#' : _) = True
    hasHash3 _other = False
    pasteBlocked acc rest =
      leftBlocked acc || rightBlocked rest
    leftBlocked acc = case dropWhile isBlank acc of
      [] -> True
      (c : _) -> c == ',' || not (isGateIdentChar c)
    rightBlocked rest = case dropWhile isBlank rest of
      [] -> True
      (c : _) -> c == ',' || c == '#' || not (isGateIdentChar c)

-- | Blank Haskell lexemes the oracle's preprocessor never reads
-- directives or macro names from: nested @{- ... -}@ block comments,
-- @--@ line comments (a blank or end follows the dashes), string and
-- character literals, and named quasi-quote bodies. Newlines are
-- preserved so line structure never shifts; quasi-quote openers
-- (@[name|@) stay visible so unknown quoters still fail closed.
-- Anything unrecognised stays visible: under-masking only ever
-- refuses, never passes.
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
maskHaskellLexemes :: String -> String
maskHaskellLexemes = maskNormal
  where
    maskNormal s = case s of
      [] -> []
      ('{' : '-' : '#' : rest) -> '{' : '-' : '#' : maskNormal rest
      ('{' : '-' : rest) -> ' ' : ' ' : maskBlock (1 :: Int) rest
      ('-' : '-' : rest) -> case rest of
        (d : _)
          | d == ' ' || d == '\t' || d == '\n' || d == '\r' -> ' ' : ' ' : maskLine rest
        [] -> "  "
        _other -> '-' : maskNormal ('-' : rest)
      ('"' : rest) -> ' ' : maskString rest
      ('\'' : _) -> case maskCharLit s of
        Just masked -> masked
        Nothing -> '\'' : maskNormal (drop 1 s)
      ('[' : rest) -> case maskQuasiOpen rest of
        Just (opener, after) -> '[' : opener ++ maskNormal after
        Nothing -> '[' : maskNormal rest
      (c : rest) -> c : maskNormal rest
    maskLine s = case s of
      [] -> []
      ('\n' : rest) -> '\n' : maskNormal rest
      (_ : rest) -> ' ' : maskLine rest
    maskBlock _ [] = []
    maskBlock depth s = case s of
      ('\n' : rest) -> '\n' : maskBlock depth rest
      ('{' : '-' : rest) -> ' ' : ' ' : maskBlock (depth + 1) rest
      ('-' : '}' : rest)
        | depth <= 1 -> ' ' : ' ' : maskNormal rest
        | otherwise -> ' ' : ' ' : maskBlock (depth - 1) rest
      (_ : rest) -> ' ' : maskBlock depth rest
    maskString s = case s of
      [] -> []
      ('\n' : rest) -> '\n' : maskString rest
      ('\\' : '\n' : ds) -> ' ' : '\n' : maskString ds
      ('\\' : _d : ds) -> ' ' : ' ' : maskString ds
      ('\\' : []) -> " "
      ('"' : ds) -> ' ' : maskNormal ds
      (_ : ds) -> ' ' : maskString ds
    maskCharLit s = case s of
      ('\'' : rest) -> case rest of
        ('\\' : _d : ds) -> case ds of
          ('\'' : after) -> Just (' ' : ' ' : ' ' : ' ' : maskNormal after)
          _other -> Nothing
        (d : '\'' : after)
          | d /= '\n' -> Just (' ' : ' ' : ' ' : maskNormal after)
        _other -> Nothing
      _other -> Nothing
    maskQuasiOpen rest = case splitQuoter rest of
      Just (name, '|' : after)
        | not (name `elem` quoteKinds) ->
            Just (name ++ "|", maskQuasiBody after)
      _other -> Nothing
    splitQuoter t =
      let (name, after) = spanWhile isQuoterTail t
      in case name of
        (h : _)
          | isQuoterHead h -> Just (name, after)
        _other -> Nothing
    maskQuasiBody s = case s of
      [] -> []
      ('|' : ']' : rest) -> '|' : ']' : maskNormal rest
      ('\n' : rest) -> '\n' : maskQuasiBody rest
      ('\\' : '\n' : ds) -> ' ' : '\n' : maskQuasiBody ds
      ('\\' : _d : ds) -> ' ' : ' ' : maskQuasiBody ds
      (_ : ds) -> ' ' : maskQuasiBody ds

-- | Whether a function-like parameter list is variadic: the fixed
-- parameters plus a trailing @"..."@ marker, exactly as
-- 'parseFuncDefine' records @#define F(fmt, ...)@.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
isVariadicParams :: [String] -> Bool
isVariadicParams params = case reverse params of
  ("..." : _) -> True
  _other -> False

-- | Total association-list lookup (the environments are tiny
-- association lists and this file takes no extra dependencies).
lookupGateAssoc :: String -> [(String, a)] -> Maybe a
lookupGateAssoc key pairs = case pairs of
  [] -> Nothing
  ((k, v) : rest) -> if k == key then Just v else lookupGateAssoc key rest

-- | A function-like macro: parameter names and the raw body.
type FuncDef = ([String], String)

-- | A function-like macro environment: names in first-seen order.
type FuncEnv = [(String, FuncDef)]

-- | Parse a function-like @#define@ payload: the name, its parameter
-- names, and the body with blank edges trimmed (exactly as object
-- bodies trim, and as the oracle normalizes). The @(@ must
-- immediately follow the name, exactly as the oracle requires of
-- function-like invocations; parameters are comma-separated macro
-- names with an optional trailing @...@ (recorded as a @"..."@
-- marker, so @#define DBG(fmt, ...)@ parses). A malformed list --
-- including a misplaced ellipsis -- is not a call shape and stays
-- defined-only. Anything else is not a function-like definition.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
parseFuncDefine :: String -> Maybe (String, [String], String)
parseFuncDefine expr = case parseGateName (dropWhile isBlank expr) of
  Just (name, '(' : rest) -> case parseFuncParams rest of
    Just (params, body) -> Just (name, params, trimGate body)
    Nothing -> Nothing
  _other -> Nothing

-- | Parse a @(p1, p2) body@ parameter list: the names plus the raw
-- body after the closing paren. Empty lists are allowed
-- (@#define F() body@); every parameter must be a macro name. A
-- trailing ellipsis (@#define DBG(fmt, ...)@, @#define LOG(...)@)
-- records a @"..."@ marker after the fixed parameters; the expansion
-- joins the trailing arguments verbatim into @__VA_ARGS__@. Anything
-- else -- a malformed list or a misplaced ellipsis -- is not a call
-- shape and stays defined-only.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
parseFuncParams :: String -> Maybe ([String], String)
parseFuncParams s = case dropWhile isBlank s of
  (')' : body) -> Just ([], body)
  _other -> parseParamList s
  where
    parseParamList t = case dropWhile isBlank t of
      ('.' : '.' : '.' : afterDots) -> case dropWhile isBlank afterDots of
        (')' : body) -> Just (["..."], body)
        _other -> Nothing
      _other -> case parseGateName (dropWhile isBlank t) of
        Nothing -> Nothing
        Just (param, after) -> case dropWhile isBlank after of
          (',' : rest) -> case dropWhile isBlank rest of
            ('.' : '.' : '.' : afterDots) -> case dropWhile isBlank afterDots of
              (')' : body) -> Just ([param, "..."], body)
              _other -> Nothing
            _other -> case parseParamList rest of
              Just (params, body) -> Just (param : params, body)
              Nothing -> Nothing
          (')' : body) -> Just ([param], body)
          _other -> Nothing

-- | Quasiquote-direction vocabulary covered by Slice 6:
-- blessed quasiquotes expand in expression position
-- (@quoteExp@) and in pattern position (@quotePat@). Naming one
-- alongside a splice marker stays pure; only a banned token or an
-- unknown quoter refuses.
pureQuasiDirections :: [String]
pureQuasiDirections = ["quoteExp", "quotePat"]

-- | Top-level declaration vocabulary covered by Slice 6:
-- @qAddTopDecls@ is pure declaration metadata lowered
-- like any quoted declaration group. Naming it alongside a splice
-- marker stays pure; only a banned token refuses.
pureTopDecls :: [String]
pureTopDecls = ["qAddTopDecls"]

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

-- Note [PureTH Slice 5 CPP and multi-module shapes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 5 closes the two divergences Slice 4 left against the native
-- oracle @ghc@ when @-XCPP@ meets @-XTemplateHaskell@ or when a build
-- spans several modules:
--
-- * Directives are column-zero: only a @#@ that is the very first
--   character of the line starts a directive (an indented @#@ is
--   ordinary source, and a column-zero @(#@ unboxed tuple is not a
--   directive word). The gate keeps the no-CPP verdict
--   byte-identical: sources without a column-zero directive word are
--   classified exactly as before.
-- * Directive lines never carry Haskell code the oracle parses
--   (@#ifdef@, @#include@, @#line@, @#error@ and friends become blank
--   lines after preprocessing), so they are dropped from the scan --
--   except @#define@ lines, which are kept: a macro body can inject
--   any identifier into the splice stream, and keeping the definition
--   fails closed on impure bodies (including function-like bodies the
--   gate does not expand) instead of hiding them.
-- * Inactive conditional groups are dropped the way the oracle drops
--   them: @#if 0@ is inactive, @#if 1@ is active, and @#ifdef@ /
--   @#ifndef@ decide over the defined set (command-line @-D@ names
--   plus the file's own active @#define@s). An undecidable @#if@
--   expression stays active on every branch, so the gate never drops
--   code the oracle might compile: a false refusal is fixed, a false
--   pass is never introduced.
-- * Object-like macro uses in active code expand before the scan (to a
--   bounded fixpoint, string and character literals shielded), so a
--   @#define@ that feeds a splice is judged by what the oracle parses,
--   not by the macro name. Function-like bodies stay unexpanded but
--   visible (see above), which is conservative in the same direction.
-- * 'importedModules' / 'includedFiles' name the sibling sources the
--   oracle compiles as part of the build (same-directory 'import's
--   and active quote-'#include's); the driver gate classifies each
--   one, so an impure helper can no longer bypass the file gate
--   behind an innocent-looking top module.
--
-- 'findImpurity' classifies the gate text ('expandCppForGate') when
-- the source carries directives and the raw source otherwise. The
-- verdict still comes from the banned table alone. The pass-through
-- value of a passing source is always the original text.
--
-- Note [PureTH Slice 6 quasiquote directions and header defines]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Slice 6 closes the two gaps Slice 5 left against the native oracle
-- @ghc@ when quasiquotes appear in pattern position, when splices
-- register file dependencies, and when a splice-fed macro is defined
-- in a @#include@d header rather than in the including file:
--
-- * Quasiquote directions (@quoteExp@, @quotePat@): the blessed
--   quoters (@sql@, @regex@, @uri@, @fmt@) expand in both directions
--   -- expressions embed the body as a string literal argument and
--   patterns match the literal body text (see @PureThDerive@).
--   'pureQuasiDirections' names the covered directions; the verdict
--   still comes from 'findImpurity' alone, which fails closed on
--   unknown quoters.
-- * @qAddTopDecls@ is pure declaration metadata (a @[Dec]@ group the
--   frontend splices back like any quoted declaration), so it passes
--   like the Slice 4 builders; 'pureTopDecls' names it. Only a
--   banned token refuses.
-- * @qAddDependentFile@ registers a build-graph edge without
--   reading: an application to a string literal that stays inside
--   the sandbox ('isSandboxedDepPath': non-empty, relative, no @..@
--   segments, no NUL, no drive qualification) passes; every other
--   occurrence -- a non-literal argument, an absolute or escaping
--   path, or a bare mention -- stays visible to the banned table
--   and fails closed under @CatFileIO@. 'stripSandboxedDeps' blanks
--   the passing occurrences (length-preserving, so neighbors cannot
--   fuse) before the banned-table scan.
-- * Header @#define@ threading: the oracle textually includes
--   @#include@d headers before compiling, so a header-defined macro
--   decides conditionals and feeds splices in the including file.
--   'headerDefinesOf' runs the gate pass over one header under the
--   includer's environment and returns the accumulated defines;
--   'threadHeaderDefines' folds headers in inclusion order; and
--   'findImpurityWithEnvDefines' classifies the including source
--   under the threaded environment. The threaded verdict always
--   expands under the threaded environment -- even for directive-free
--   includers, because the oracle applies predefined macros to every
--   file. A pure header changes nothing; an impure macro-fed splice
--   refuses under the same category the oracle would compile.
--   File-content resolution itself (bounded, visited, depth-capped,
--   in-sandbox) lives in the driver that owns the filesystem; these
--   helpers stay pure.
--
-- | Column-zero CPP directive words: the vocabulary the oracle's
-- preprocessor honours on Haskell sources.
cppDirectiveWords :: [String]
cppDirectiveWords =
  [ "define", "undef", "ifdef", "ifndef", "if", "elif", "else", "endif"
  , "include", "import", "line", "error", "warning", "pragma"
  , "ident", "sccs", "assert", "unassert"
  ]

-- | Whether the source carries a column-zero CPP directive: a @#@
-- that is the very first character of a logical line (see
-- 'pairedLogicalLines'), followed by a known directive word. A column-zero
-- @(#@ tuple or a GNU @# 1@ linemarker is not a directive word, and
-- an indented @#@ never counts. Directives hidden inside Haskell
-- lexemes (see 'maskHaskellLexemes') never count either: the decision
-- runs over the masked logical lines.
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
hasCppDirectives :: String -> Bool
hasCppDirectives source =
  any isDirectiveLine (map snd (pairedLogicalLines (lines source)))

-- | Original and masked logical lines zipped in lockstep: the join
-- decision always follows the original line (the oracle joins
-- backslash continuations before it recognises Haskell lexemes;
-- See Note [PureTH Slice 8 name hygiene and versioned CPP]), while
-- the masked line follows along so column-zero stays aligned. The
-- join rule mirrors the oracle (see Note [Column-zero directives] in
-- @NativeHsCpp@): a trailing @\\@ run of odd length deletes one
-- backslash and joins the next line; an even run never joins; a
-- trailing continuation with no next line keeps the line minus the
-- joining backslash. Masking preserves newlines, so the physical
-- lines pair one-to-one; the join consumes the same pairs on both
-- sides, dropping the joining backslash from the masked line exactly
-- when it is visible there (a lexeme-blanked backslash stays put, so
-- masked columns never shift).
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
pairedLogicalLines :: [String] -> [(String, String)]
pairedLogicalLines physical = joinPaired (zipPad physical (lines (maskHaskellLexemes (unlines physical))))
  where
    zipPad [] [] = []
    zipPad (o : os) [] = (o, "") : zipPad os []
    zipPad [] (m : ms) = ("", m) : zipPad [] ms
    zipPad (o : os) (m : ms) = (o, m) : zipPad os ms
    joinPaired [] = []
    joinPaired ((o, m) : rest) = joinOne o m rest
    joinOne ob mb rest
      | endsJoin ob = case rest of
          [] -> [(stripLast ob, stripJoin mb)]
          ((o2, m2) : rest2) -> joinOne (stripLast ob ++ o2) (stripJoin mb ++ m2) rest2
      | otherwise = (ob, mb) : joinPaired rest
    endsJoin s = odd (countTrail (reverse s) (0 :: Int))
    countTrail t c = case t of
      ('\\' : ds) -> countTrail ds (c + 1)
      _other -> c
    stripLast s = if null s then s else reverse (drop 1 (reverse s))
    stripJoin s = case reverse s of
      ('\\' : _) -> stripLast s
      _other -> s

-- | Whether one line is a column-zero CPP directive line.
isDirectiveLine :: String -> Bool
isDirectiveLine ('#' : rest) = case directiveWordAfter rest of
  (word, _) -> word `elem` cppDirectiveWords
isDirectiveLine _ = False

-- | Split a directive word off the text after @#@: leading blanks,
-- then a macro-name-shaped word. Anything else is not a directive.
directiveWordAfter :: String -> (String, String)
directiveWordAfter rest =
  let trimmed = dropWhile isBlank rest
      (word, after) = spanWhile isGateNameChar trimmed
  in (word, after)

-- | Whether the source enables CPP through a @LANGUAGE@ pragma
-- (the upstream @{-# LANGUAGE CPP #-}@ pattern, also honoured via
-- @-XCPP@ \/ @-cpp@ on the command line, which only the driver sees).
hasCppPragma :: String -> Bool
hasCppPragma source = any pragmaEnablesCpp (lines source)
  where
    pragmaEnablesCpp ln =
      "{-#" `isInfixOf` ln
        && "LANGUAGE" `elem` words ln
        && "CPP" `elem` map stripComma (words ln)
    stripComma word = filter (/= ',') word

-- | Macro-name characters: letters, @_@, @$@ (which the oracle
-- accepts in identifiers), then digits as well. A tick is not a
-- macro-name character (it belongs to Haskell identifiers, where it
-- keeps @f'@ distinct from @f@ during expansion).
isGateNameStart :: Char -> Bool
isGateNameStart c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || c == '$'

-- | Macro-name continuation characters.
isGateNameChar :: Char -> Bool
isGateNameChar c = isGateNameStart c || (c >= '0' && c <= '9')

-- | Identifier characters for expansion: macro-name characters plus
-- a tick, so a @#define f@ never fires inside @f'@.
isGateIdentStart :: Char -> Bool
isGateIdentStart = isGateNameStart

-- | Identifier continuation characters for expansion.
isGateIdentChar :: Char -> Bool
isGateIdentChar c = isGateNameChar c || c == '\''

-- | Parse a macro name at the head of the string.
parseGateName :: String -> Maybe (String, String)
parseGateName s = case s of
  (c : rest)
    | isGateNameStart c ->
        let (name, after) = spanWhile isGateNameChar rest
        in Just (c : name, after)
  _other -> Nothing

-- | Strip a fixed prefix, if present.
stripGatePrefix :: String -> String -> Maybe String
stripGatePrefix [] ys = Just ys
stripGatePrefix _ [] = Nothing
stripGatePrefix (p : ps) (y : ys)
  | p == y = stripGatePrefix ps ys
  | otherwise = Nothing

-- | Trim blank edges.
trimGate :: String -> String
trimGate s = reverse (dropWhile isBlank (reverse (dropWhile isBlank s)))

-- | One conditional-group frame: the conjunction above the group,
-- whether a branch was taken, whether @#else@ was seen, and whether
-- the current branch is live.
data CppFrame = CppFrame
  { frameOuter :: Bool
  , frameTaken :: Bool
  , frameSawElse :: Bool
  , frameActive :: Bool
  }

-- | The gate-pass accumulator: emitted lines, collected active
-- quote- and angle-includes (the 'Bool' marks the quote spelling, so
-- the driver can fail closed on missing quote-includes while angle
-- system headers keep deferring to the frontend), first-seen define
-- order, the define environment (@Nothing@ marks a function-like
-- name: defined for conditionals, expanded only through 'accFuncs'),
-- the function-like bodies, and the conditional stack.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
data GateAccum = GateAccum
  { accOut :: [String]
  , accIncludes :: [(String, Bool)]
  , accDefineOrder :: [String]
  , accDefines :: [(String, Maybe String)]
  , accFuncs :: FuncEnv
  , accCond :: [CppFrame]
  , accCppError :: Maybe String
  , accWarnings :: [String]
  }

-- | Whether the current position is live (every enclosing branch is).
gateLive :: GateAccum -> Bool
gateLive st = all frameActive (accCond st)

-- | Replace the conditional stack, keeping every other field.
withCond :: GateAccum -> [CppFrame] -> GateAccum
withCond st frames =
  GateAccum (accOut st) (accIncludes st) (accDefineOrder st) (accDefines st) (accFuncs st) frames
    (accCppError st) (accWarnings st)

-- | Whether a name is defined (object-like, function-like, or
-- command-line predefined).
isGateDefined :: [(String, Maybe String)] -> String -> Bool
isGateDefined defs name = any (\(n, _) -> n == name) defs

-- | The object-like environment only (function-like names never expand).
objectDefines :: [(String, Maybe String)] -> [(String, String)]
objectDefines defs = case defs of
  [] -> []
  ((name, Just body) : rest) -> (name, body) : objectDefines rest
  ((_, Nothing) : rest) -> objectDefines rest

-- | Insert or replace a define, recording first-seen order. An
-- object-like body always kills a same-named function-like body
-- (and vice versa through 'insertGateFunc'), matching the oracle's
-- redefinition rule, so a stale body can never expand under a new
-- meaning.
insertGateDefine :: GateAccum -> String -> Maybe String -> GateAccum
insertGateDefine st name body =
  GateAccum
    (accOut st)
    (accIncludes st)
    (if name `elem` accDefineOrder st then accDefineOrder st else accDefineOrder st ++ [name])
    (insertAssoc name body (accDefines st))
    (filter (\(n, _) -> n /= name) (accFuncs st))
    (accCond st)
    (accCppError st)
    (accWarnings st)
  where
    insertAssoc _ _ [] = [(name, body)]
    insertAssoc key val ((k, v) : rest)
      | k == key = (key, val) : rest
      | otherwise = (k, v) : insertAssoc key val rest

-- | Insert or replace a function-like body. A malformed parameter
-- list never reaches here ('gateDirective' only calls this on a
-- successful 'parseFuncDefine').
insertGateFunc :: GateAccum -> String -> FuncDef -> GateAccum
insertGateFunc st name def =
  GateAccum
    (accOut st)
    (accIncludes st)
    (accDefineOrder st)
    (accDefines st)
    (insertFunc name def (accFuncs st))
    (accCond st)
    (accCppError st)
    (accWarnings st)
  where
    insertFunc _ _ [] = [(name, def)]
    insertFunc key val ((k, v) : rest)
      | k == key = (key, val) : rest
      | otherwise = (k, v) : insertFunc key val rest

-- | Delete a define, keeping first-seen order for reporting. A
-- function-like body dies with its name, so an @#undef@ can never
-- leave a callable ghost behind.
deleteGateDefine :: GateAccum -> String -> GateAccum
deleteGateDefine st name =
  GateAccum
    (accOut st)
    (accIncludes st)
    (accDefineOrder st)
    (filter (\(n, _) -> n /= name) (accDefines st))
    (filter (\(n, _) -> n /= name) (accFuncs st))
    (accCond st)
    (accCppError st)
    (accWarnings st)

-- | Parse a @#define@ payload: the name, and the object body unless a
-- @(@ immediately follows the name (function-like, exactly as the
-- oracle decides it).
parseGateDefine :: String -> Maybe (String, Maybe String)
parseGateDefine expr = case parseGateName (dropWhile isBlank expr) of
  Nothing -> Nothing
  Just (name, after) -> case after of
    ('(' : _) -> Just (name, Nothing)
    _other -> Just (name, Just (trimGate (dropWhile isBlank after)))

-- | Decide an @#if@ expression: @1@ is live, @0@ is dead, a bare
-- object-like @1@\/@0@ name decides over its body,
-- @MIN_VERSION_<pkg>(a,b,c)@ decides over the threaded @VERSION_<pkg>@
-- triple, and a bare @defined@ query (nothing but blanks trailing)
-- decides over the environment. Anything the Slice 8 rules leave
-- undecided falls back to 'evalGateCompound' (which decides only
-- compound expressions over fully known macros) and stays undecidable
-- ('Nothing') otherwise: the caller keeps the unknown-as-0 reading
-- (the @#if@ group stays inactive while @#else@ and undecidable
-- @#elif@ stay live).
-- See Note [PureTH Slice 8 name hygiene and versioned CPP] and
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
evalGateIf :: [(String, Maybe String)] -> String -> Maybe Bool
evalGateIf defs expr = evalGateIfFull defs [] expr

-- | 'evalGateIf' over a full environment with function-like bodies:
-- the Slice 9 decision used by the gate pass, which expands calls
-- inside @#if@\/@#elif@ expressions before deciding them.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
evalGateIfFull :: [(String, Maybe String)] -> FuncEnv -> String -> Maybe Bool
evalGateIfFull defs funcs expr =
  let s = dropWhile isBlank expr
  in if s == "1"
    then Just True
    else if s == "0"
      then Just False
      else case evalMinVersion defs s of
        Just decided -> Just decided
        Nothing -> case evalBareIf defs s of
          Just decided -> Just decided
          Nothing -> case evalGateDefined defs s of
            Just decided -> Just decided
            Nothing -> evalGateCompound defs funcs s

-- | Decide a bare @#if NAME@ over an object-like @1@\/@0@ body, the
-- way the oracle's own expansion reads it (bare @-DNAME@ flags define
-- @1@). A function-like name, any other body, or trailing tokens
-- after the name stay undecidable ('Nothing').
-- See Note [PureTH Slice 8 name hygiene and versioned CPP].
evalBareIf :: [(String, Maybe String)] -> String -> Maybe Bool
evalBareIf defs s = case parseGateName s of
  Just (name, rest)
    | all isBlank rest -> case lookupGateBody defs name of
        Just body
          | trimGate body == "1" -> Just True
          | trimGate body == "0" -> Just False
        _other -> Nothing
  _other -> Nothing

-- | Decide a @MIN_VERSION_<pkg>(a,b,c)@ query over the threaded
-- environment: the predicate name must be defined (the Cabal-style
-- header defines it function-like) and the object-like
-- @VERSION_<pkg>@ body must parse as a dotted triple. The wanted
-- triple is live exactly when it does not exceed the known version.
-- Anything else is undecidable ('Nothing').
-- See Note [PureTH Slice 8 name hygiene and versioned CPP].
evalMinVersion :: [(String, Maybe String)] -> String -> Maybe Bool
evalMinVersion defs s = case parseMinVersionCall s of
  Just (pkg, want)
    | isGateDefined defs ("MIN_VERSION_" ++ pkg) -> case lookupGateBody defs ("VERSION_" ++ pkg) of
        Just body -> case parseDottedTriple body of
          Just have -> Just (want <= have)
          Nothing -> Nothing
        Nothing -> Nothing
    | otherwise -> Nothing
  Nothing -> Nothing

-- | Parse a @MIN_VERSION_<pkg>(a,b,c)@ call: the wanted triple plus
-- the rest is returned only when nothing but blanks follow the
-- closing paren. The @(@ must immediately follow the predicate name,
-- exactly as the oracle requires of function-like invocations.
-- Triples compare as 'Integer's, so adversarial digit runs can never
-- overflow the decision.
parseMinVersionCall :: String -> Maybe (String, (Integer, Integer, Integer))
parseMinVersionCall s = case stripGatePrefix "MIN_VERSION_" s of
  Just afterPrefix -> case parseGateName afterPrefix of
    Just (pkg, '(' : rest) -> case parseTriple rest of
      Just (want, afterTriple) -> case dropWhile isBlank afterTriple of
        (')' : tailAfter)
          | all isBlank tailAfter -> Just (pkg, want)
        _other -> Nothing
      Nothing -> Nothing
    _other -> Nothing
  Nothing -> Nothing

-- | Parse a @(a, b, c)@ triple with blanks tolerated around numbers
-- and commas.
parseTriple :: String -> Maybe ((Integer, Integer, Integer), String)
parseTriple s = case parseDec (dropWhile isBlank s) of
  Just (a, r1) -> case dropWhile isBlank r1 of
    (',' : r2) -> case parseDec (dropWhile isBlank r2) of
      Just (b, r3) -> case dropWhile isBlank r3 of
        (',' : r4) -> case parseDec (dropWhile isBlank r4) of
          Just (c, r5) -> Just ((a, b, c), r5)
          Nothing -> Nothing
        _other -> Nothing
      Nothing -> Nothing
    _other -> Nothing
  Nothing -> Nothing

-- | Look up an object-like define body by name: only a @Just@ body
-- counts (a function-like name carries no version).
lookupGateBody :: [(String, Maybe String)] -> String -> Maybe String
lookupGateBody defs key = case defs of
  [] -> Nothing
  ((k, v) : rest)
    | k == key -> case v of
        Just body -> Just body
        Nothing -> Nothing
    | otherwise -> lookupGateBody rest key

-- | Parse a dotted version triple (@4.18.0.0@, quoted or bare):
-- the first three numeric components decide; trailing components
-- (the patch level) are tolerated. Anything else fails ('Nothing').
parseDottedTriple :: String -> Maybe (Integer, Integer, Integer)
parseDottedTriple body =
  let s = stripGateQuotes (trimGate body)
  in case parseDec s of
    Just (a, '.' : r1) -> case parseDec r1 of
      Just (b, '.' : r2) -> case parseDec r2 of
        Just (c, _) -> Just (a, b, c)
        Nothing -> Nothing
      _other -> Nothing
    _other -> Nothing

-- | Drop one pair of surrounding double quotes, if present.
stripGateQuotes :: String -> String
stripGateQuotes s = case s of
  ('"' : rest) -> case reverse rest of
    ('"' : revInner) -> reverse revInner
    _other -> s
  _other -> s

-- | Parse a non-negative decimal number: the value plus the rest.
-- 'Integer' values never overflow, however long the digit run.
-- Leading blanks are the caller's business.
parseDec :: String -> Maybe (Integer, String)
parseDec s = case spanWhile isDecDigit s of
  ([], _) -> Nothing
  (ds, rest) -> Just (foldl step 0 ds, rest)
  where
    step acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')

-- | Whether a character is a decimal digit.
isDecDigit :: Char -> Bool
isDecDigit c = c >= '0' && c <= '9'

-- | Decide a bare @defined@ query, if one opens here and nothing
-- but blanks trail it. A @defined@ leading a longer expression
-- (@defined(A) && B@) stays undecided here so 'evalGateCompound'
-- decides the whole expression instead of only its head.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
evalGateDefined :: [(String, Maybe String)] -> String -> Maybe Bool
evalGateDefined defs s = case stripGatePrefix "defined" s of
  Nothing -> Nothing
  Just after ->
    let u = dropWhile isBlank after
    in case u of
      ('(' : rest) -> case parseGateName (dropWhile isBlank rest) of
        Just (name, afterName) -> case dropWhile isBlank afterName of
          (')' : tailAfter)
            | all isBlank tailAfter -> Just (isGateDefined defs name)
          _other -> Nothing
        Nothing -> Nothing
      _other -> case parseGateName u of
        Just (name, rest)
          | all isBlank rest -> Just (isGateDefined defs name)
        _other -> Nothing

-- | Whether a name is a @MIN_VERSION_*@ predicate. Predicates stay
-- under the Slice 8 decision ('evalMinVersion') and are never
-- expanded inside @#if@\/@#elif@ expressions: expanding the call
-- would answer from the macro body instead of the threaded version
-- triple.
isMinVersionName :: String -> Bool
isMinVersionName name = "MIN_VERSION_" `isPrefixOf` name

-- | Decide a compound @#if@\/@#elif@ expression over known macros
-- (See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]):
-- expand object-like and function-like macros with @defined@ queries
-- decided inline (a @defined@ argument is never expanded, exactly as
-- the oracle treats it), then evaluate with C precedence. The
-- decision fires only when every identifier resolves; an unknown
-- name, a malformed @defined@, an unexpandable call, a division by
-- zero, or a parse failure stays undecided ('Nothing'), keeping the
-- Slice 8 reading.
evalGateCompound :: [(String, Maybe String)] -> FuncEnv -> String -> Maybe Bool
evalGateCompound defs funcs s = do
  expanded <- expandGateExprText defs (objectDefines defs) funcs [] s
  toks <- lexGateExpr (applyTokenPaste expanded)
  case evalGateToks toks of
    GateVal val -> return (val /= 0)
    GateUndecided -> Nothing
    GateErr _msg -> Nothing

-- | The live CPP error an @#if@\/@#elif@ expression raises, if any:
-- a division or remainder by zero on an evaluated path
-- (short-circuited paths never evaluate, so they never raise).
-- Unknown identifiers and malformed shapes yield 'Nothing' (the
-- branch keeps the undecided reading), exactly as before.
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
evalGateIfError :: [(String, Maybe String)] -> FuncEnv -> String -> Maybe String
evalGateIfError defs funcs s = do
  expanded <- expandGateExprText defs (objectDefines defs) funcs [] s
  toks <- lexGateExpr (applyTokenPaste expanded)
  case evalGateToks toks of
    GateErr msg -> return msg
    _other -> Nothing

-- | Expand macros in an @#if@\/@#elif@ expression: object-like names
-- and well-formed function-like calls (painted per name so a
-- recursive macro terminates). A @MIN_VERSION_*@ predicate stays
-- verbatim (the Slice 8 decision owns it); an unknown name stays
-- verbatim too (the lexer rejects it, so the expression stays
-- undecided). 'Nothing' means the expression is unexpandable
-- (an unterminated call or an arity mismatch): the caller keeps the
-- branch live.
expandGateExprText :: [(String, Maybe String)] -> [(String, String)] -> FuncEnv -> [String] -> String -> Maybe String
expandGateExprText defs objs funcs painted t = case t of
  [] -> Just []
  (c : rest)
    | isGateIdentStart c ->
        let (nm, after) = spanWhile isGateIdentChar rest
        in expandExprName defs objs funcs painted (c : nm) after
    | otherwise -> fmap (c :) (expandGateExprText defs objs funcs painted rest)

-- | Expand one macro name inside an expression. A @defined@ query is
-- decided inline over the full environment and its argument is never
-- expanded, exactly as the oracle treats it.
expandExprName :: [(String, Maybe String)] -> [(String, String)] -> FuncEnv -> [String] -> String -> String -> Maybe String
expandExprName defs objs funcs painted name after
  | name == "defined" = case parseDefinedArg (dropWhile isBlank after) of
      Just (val, tailAfter) ->
        fmap ((if val then "1" else "0") ++) (expandGateExprText defs objs funcs painted tailAfter)
      Nothing -> Nothing
  | name `elem` painted = keepVerbatim
  | isMinVersionName name = keepVerbatim
  | otherwise = case lookupGateAssoc name objs of
      Just body -> do
        expBody <- expandGateExprText defs objs funcs (name : painted) body
        rest <- expandGateExprText defs objs funcs painted after
        return (expBody ++ rest)
      Nothing -> case lookupGateAssoc name funcs of
        Nothing -> keepVerbatim
        Just (params, body) -> case after of
          ('(' : rest) -> case takeFuncCallArgs rest of
            Nothing -> Nothing
            Just (args, closing) ->
              case splitCallArgs params args of
                Nothing -> Nothing
                Just (fixedArgv, vaArgv) -> do
                  expFixed <- mapM (expandGateExprText defs objs funcs painted) fixedArgv
                  expVa <- mapM (expandGateExprText defs objs funcs painted) vaArgv
                  let mva = if isVariadicParams params
                        then Just (joinVaArgs expVa)
                        else Nothing
                  expSub <- expandGateExprText defs objs funcs (name : painted)
                    (substFuncArgs (zip (fixedParamsOf params) expFixed) mva body)
                  tailAfter <- expandGateExprText defs objs funcs painted closing
                  return (expSub ++ tailAfter)
          _other -> keepVerbatim
  where
    keepVerbatim = fmap (name ++) (expandGateExprText defs objs funcs painted after)
    parseDefinedArg u = case u of
      ('(' : rest2) -> case parseGateName (dropWhile isBlank rest2) of
        Just (dname, afterName) -> case dropWhile isBlank afterName of
          (')' : tailAfter) -> Just (isGateDefined defs dname, tailAfter)
          _other -> Nothing
        Nothing -> Nothing
      _other -> case parseGateName u of
        Just (dname, tailAfter) -> Just (isGateDefined defs dname, tailAfter)
        Nothing -> Nothing

-- | Take a function-like call's argument list: the text just after
-- the opening paren is scanned with nesting, strings, and character
-- literals honoured, and top-level commas split the arguments.
-- 'Nothing' means the call never closes.
takeFuncCallArgs :: String -> Maybe ([String], String)
takeFuncCallArgs t = scanArgs t (0 :: Int) "" []
  where
    scanArgs u depth cur done = case u of
      [] -> Nothing
      ('"' : _) ->
        let (lit, rest) = takeGateString u
        in scanArgs rest depth (cur ++ lit) done
      ('\'' : _) -> case takeGateCharLit u of
        Just (lit, rest) -> scanArgs rest depth (cur ++ lit) done
        Nothing -> scanArgs (drop 1 u) depth (cur ++ "'") done
      '(' : rest -> scanArgs rest (depth + 1) (cur ++ "(") done
      ')' : rest ->
        if depth == 0
          then Just (done ++ [cur], rest)
          else scanArgs rest (depth - 1) (cur ++ ")") done
      ',' : rest ->
        if depth == 0
          then scanArgs rest depth "" (done ++ [cur])
          else scanArgs rest depth (cur ++ ",") done
      (c : rest) -> scanArgs rest depth (cur ++ [c]) done

-- | Split call arguments into fixed and variadic groups: a
-- trailing @"..."@ marker binds every argument past the fixed
-- parameters; anything else demands an exact arity match. 'Nothing'
-- means the call is ill-formed (an arity shortfall or mismatch):
-- the caller keeps the text verbatim or the expression undecided,
-- so a bad call can only refuse, never pass.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
splitCallArgs :: [String] -> [String] -> Maybe ([String], [String])
splitCallArgs params args =
  let fixed = fixedParamsOf params
      argv = if null fixed && args == [""] then [] else args
  in if isVariadicParams params
    then if length argv < length fixed
      then Nothing
      else Just (take (length fixed) argv, drop (length fixed) argv)
    else if length argv == length params
      then Just (argv, [])
      else Nothing

-- | The fixed parameters of a parameter list: everything but the
-- trailing @"..."@ marker.
fixedParamsOf :: [String] -> [String]
fixedParamsOf params =
  if isVariadicParams params then take (length params - 1) params else params

-- | Join variadic arguments with a single comma, verbatim and
-- untrimmed, exactly as the oracle's preprocessor leaves them
-- (@SHOW2(8, 7)@ carries its @ 7@ spacing into the body).
joinVaArgs :: [String] -> String
joinVaArgs [] = []
joinVaArgs [x] = x
joinVaArgs (x : xs) = x ++ "," ++ joinVaArgs xs

-- | Render one stringified macro argument in the POSIX\/ISO C99
-- spelling the @clang -E@ oracle renders: blank edges stripped,
-- every interior blank run collapsed to a single space, and every
-- backslash and double quote escaped, wrapped in double quotes.
-- Single-space, quote-free arguments render exactly as before, so
-- every Slice 12 shape is unchanged.
-- See Note [PureTH Slice 14 stringification, blue paint, and pattern splices].
stringifyGateArg :: String -> String
stringifyGateArg arg = "\"" ++ escapeGateStr (collapseGateWs (trimGate arg)) ++ "\""

-- | Collapse every interior blank run to a single space. The argument
-- edges are already trimmed, so no leading or trailing space appears.
collapseGateWs :: String -> String
collapseGateWs s = case s of
  [] -> []
  (c : rest)
    | isBlank c -> case dropWhile isBlank rest of
        [] -> []
        rest2 -> ' ' : collapseGateWs rest2
    | otherwise -> c : collapseGateWs rest

-- | Escape a stringified argument body: every backslash and double
-- quote takes a backslash prefix, exactly as the oracle spells them.
escapeGateStr :: String -> String
escapeGateStr s = case s of
  [] -> []
  ('\\' : rest) -> '\\' : '\\' : escapeGateStr rest
  ('"' : rest) -> '\\' : '"' : escapeGateStr rest
  (c : rest) -> c : escapeGateStr rest

-- | Swallow one GNU @, ## __VA_ARGS__@ extension per scan position:
-- with an empty trailing pack the comma, the paste, and the name all
-- die, otherwise the paste dies and the comma survives ahead of the
-- joined pack, exactly as the @clang -E@ oracle renders both. Blanks
-- are tolerated around the comma, the paste, and the name; strings
-- and character literals are shielded. A fixed-arity body
-- ('Nothing') stays verbatim, so a bad call can only refuse, never
-- pass.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
applyVaCommaSwallow :: Maybe String -> String -> String
applyVaCommaSwallow Nothing body = body
applyVaCommaSwallow (Just va) body = go body
  where
    go s = case s of
      [] -> []
      ('"' : _) ->
        let (lit, rest) = takeGateString s
        in lit ++ go rest
      ('\'' : _) -> case takeGateCharLit s of
        Just (lit, rest) -> lit ++ go rest
        Nothing -> '\'' : go (drop 1 s)
      (',' : rest) -> case swallowComma rest of
        Just (rendered, after) -> rendered ++ go after
        Nothing -> ',' : go rest
      (c : rest) -> c : go rest
    swallowComma rest = case dropWhile isBlank rest of
      ('#' : '#' : afterHashes) -> case parseGateName (dropWhile isBlank afterHashes) of
        Just (nm, after)
          | nm == "__VA_ARGS__" ->
              if all isBlank va then Just ([], after) else Just ("," ++ va, after)
        _other -> Nothing
      _other -> Nothing

-- | Substitute bound parameters into a function body: parameter
-- names match on identifier boundaries (literals shielded, so a
-- tick keeps @f'@ distinct from @f@). A lone @#param@ stringifies
-- its argument into a string literal (blanks tolerated between @#@
-- and the name, so @# __VA_ARGS__@ stringifies like
-- @#__VA_ARGS__@); @##@ pastes after substitution
-- ('applyTokenPaste'), so @CAT(run, IO)@ becomes @runIO@ exactly as
-- the oracle pastes it. A variadic call additionally substitutes the
-- joined trailing arguments for @__VA_ARGS__@ after
-- 'applyVaCommaSwallow' settles the GNU comma extension; a fixed
-- body mentioning @__VA_ARGS__@ stays verbatim, so it can only
-- refuse, never pass.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
substFuncArgs :: [(String, String)] -> Maybe String -> String -> String
substFuncArgs bound mva t = applyTokenPaste (substRaw (applyVaCommaSwallow mva t))
  where
    substRaw s = case s of
      [] -> []
      ('"' : _) ->
        let (lit, rest) = takeGateString s
        in lit ++ substRaw rest
      ('\'' : _) -> case takeGateCharLit s of
        Just (lit, rest) -> lit ++ substRaw rest
        Nothing -> '\'' : substRaw (drop 1 s)
      ('#' : rest) -> case rest of
        ('#' : '#' : _) -> '#' : substRaw rest
        ('#' : _) -> '#' : '#' : substRaw (drop 1 rest)
        _other -> case parseGateName (dropWhile isBlank rest) of
          Just (nm, after) -> case lookupGateAssoc nm bound of
            Just arg -> stringifyGateArg arg ++ substRaw after
            Nothing
              | nm == "__VA_ARGS__" -> case mva of
                  Just vaArg -> stringifyGateArg vaArg ++ substRaw after
                  Nothing -> '#' : substRaw rest
              | otherwise -> '#' : substRaw rest
          Nothing -> '#' : substRaw rest
      (c : rest)
        | isGateIdentStart c ->
            let (nm, after) = spanWhile isGateIdentChar rest
                full = c : nm
            in case lookupGateAssoc full bound of
              Just arg -> arg ++ substRaw after
              Nothing
                | full == "__VA_ARGS__" -> case mva of
                    Just va -> va ++ substRaw after
                    Nothing -> full ++ substRaw after
                | otherwise -> full ++ substRaw after
        | otherwise -> c : substRaw rest

-- | Tokens of a compound @#if@ expression: numbers, C operators,
-- and parentheses. Unknown identifiers lex as 'GTokUnknown' so the
-- short-circuit levels ('parseGateOr', 'parseGateAnd') can suppress
-- an unevaluated right side exactly as the oracle does; anything
-- else but numbers, blanks, parentheses, and C operators fails
-- ('Nothing'): strings, character constants, ternaries, and trailing
-- punctuation all keep the branch live.
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
data GateTok
  = GTokNum Integer
  | GTokUnknown String
  | GTokOp String
  | GTokLParen
  | GTokRParen
  deriving (Eq, Show)

-- | The outcome of evaluating one @#if@ expression: a value, an
-- undecided shape (an unknown identifier on an evaluated path, a
-- malformed shape, or a shift the evaluator refuses to
-- materialise), or a live CPP error (a division or remainder by
-- zero on an evaluated path). Short-circuit levels suppress the
-- right-side outcome when the left side already decides; every
-- other level propagates errors over undecided over values.
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
data GateOutcome
  = GateVal Integer
  | GateUndecided
  | GateErr String
  deriving (Eq, Show)

-- | Tokenize a compound expression. Anything but numbers, blanks,
-- parentheses, identifiers, and C operators fails ('Nothing'):
-- strings, character constants, ternaries, and trailing
-- punctuation all keep the branch live.
lexGateExpr :: String -> Maybe [GateTok]
lexGateExpr t = case dropWhile isBlank t of
  [] -> Just []
  ('(' : rest) -> fmap (GTokLParen :) (lexGateExpr rest)
  (')' : rest) -> fmap (GTokRParen :) (lexGateExpr rest)
  (c : rest)
    | isDecDigit c -> case parseGateNumber (c : rest) of
        Just (val, tailAfter) -> fmap (GTokNum val :) (lexGateExpr tailAfter)
        Nothing -> Nothing
    | isGateIdentStart c ->
        let (nm, tailAfter) = spanWhile isGateIdentChar rest
        in fmap (GTokUnknown (c : nm) :) (lexGateExpr tailAfter)
    | otherwise -> case matchGateOp (c : rest) of
        Just (op, tailAfter) -> fmap (GTokOp op :) (lexGateExpr tailAfter)
        Nothing -> Nothing

-- | Parse a non-negative number: decimal, @0x@ hexadecimal, @0b@
-- binary, or @0@ octal, each with an optional @U@\/@L@ suffix run
-- (@1U@, @0xFFul@), valued exactly as the oracle values them.
-- At least one core digit must follow a prefix; an octal core stops
-- at @8@\/@9@ and a suffix glued to an identifier character fails
-- ('Nothing', so the branch keeps the undecided reading the oracle's
-- own rejection makes safe).
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
parseGateNumber :: String -> Maybe (Integer, String)
parseGateNumber s = case s of
  ('0' : 'x' : rest) -> radixDigits 16 isHexGateDigit rest
  ('0' : 'X' : rest) -> radixDigits 16 isHexGateDigit rest
  ('0' : 'b' : rest) -> radixDigits 2 isBinGateDigit rest
  ('0' : 'B' : rest) -> radixDigits 2 isBinGateDigit rest
  ('0' : rest) -> octOrZero rest
  _other -> decDigits s
  where
    decDigits t = case spanWhile isDecDigit t of
      ([], _) -> Nothing
      (ds, tailAfter) -> suffixGate (foldl step 0 ds) tailAfter
    radixDigits base isDigit t = case spanWhile isDigit t of
      ([], _) -> Nothing
      (ds, tailAfter) -> suffixGate (foldl (radixStep base) 0 ds) tailAfter
    octOrZero t = case t of
      (c : _)
        | isDecDigit c -> case spanWhile isOctGateDigit t of
            (ds, tailAfter)
              | not (null ds) -> case tailAfter of
                  (d : _)
                    | isDecDigit d -> Nothing
                  _tailDigits -> suffixGate (foldl octStep 0 ds) tailAfter
              | otherwise -> Nothing
        | otherwise -> suffixGate 0 t
      [] -> suffixGate 0 []
    suffixGate val t =
      let (_, tailAfter) = spanWhile isGateSuffix t
      in case tailAfter of
        (c : _)
          | isGateIdentChar c -> Nothing
        _tailSuffix -> Just (val, tailAfter)
    step acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')
    radixStep base acc c = acc * base + toInteger (gateDigitVal c)
    octStep acc c = acc * 8 + toInteger (fromEnum c - fromEnum '0')
    gateDigitVal c
      | isDecDigit c = fromEnum c - fromEnum '0'
      | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
      | otherwise = fromEnum c - fromEnum 'A' + 10

-- | Whether a character is a hexadecimal digit.
isHexGateDigit :: Char -> Bool
isHexGateDigit c =
  isDecDigit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

-- | Whether a character is an octal digit.
isOctGateDigit :: Char -> Bool
isOctGateDigit c = c >= '0' && c <= '7'

-- | Whether a character is a binary digit.
isBinGateDigit :: Char -> Bool
isBinGateDigit c = c == '0' || c == '1'

-- | Whether a character continues an integer suffix run (@U@\/@L@,
-- case-insensitive, exactly as the oracle spells them).
isGateSuffix :: Char -> Bool
isGateSuffix c = c == 'u' || c == 'U' || c == 'l' || c == 'L'

-- | Match a C operator at the head: two-character operators first.
matchGateOp :: String -> Maybe (String, String)
matchGateOp u = case u of
  ('<' : '<' : rest) -> Just ("<<", rest)
  ('>' : '>' : rest) -> Just (">>", rest)
  ('=' : '=' : rest) -> Just ("==", rest)
  ('!' : '=' : rest) -> Just ("!=", rest)
  ('<' : '=' : rest) -> Just ("<=", rest)
  ('>' : '=' : rest) -> Just (">=", rest)
  ('&' : '&' : rest) -> Just ("&&", rest)
  ('|' : '|' : rest) -> Just ("||", rest)
  (c : rest)
    | c `elem` ("+-*/%<>&|^!~" :: String) -> Just ([c], rest)
    | otherwise -> Nothing
  [] -> Nothing

-- | Evaluate a tokenized @#if@ expression with C precedence
-- (@||@ lowest, unary highest, parentheses override) and strict
-- right-hand short-circuiting: @&&@ with a zero left side and @||@
-- with a nonzero left side decide without evaluating the right
-- side, exactly as the oracle does. Division or remainder by zero
-- on an evaluated path is a live CPP error ('GateErr'); a negative
-- or gigantic shift (which would hang the evaluator materialising
-- @2 ^ rhs@) stays undecided instead. Trailing tokens keep the
-- outcome undecided, unless a 'GateErr' already fired.
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
evalGateToks :: [GateTok] -> GateOutcome
evalGateToks toks = case parseGateOr toks of
  Just (out, []) -> out
  Just (GateErr msg, _) -> GateErr msg
  Just (_, _) -> GateUndecided
  Nothing -> GateUndecided

-- | One left-associative binary level over the next-higher level.
-- Errors propagate over undecided over values, so a division by
-- zero anywhere on an evaluated path stays a live CPP error.
parseGateBinary :: ([GateTok] -> Maybe (GateOutcome, [GateTok])) -> [String]
                -> [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateBinary sub ops toks = case sub toks of
  Just (lhs, rest) -> loopGate lhs rest
    where
      loopGate acc u = case u of
        (GTokOp op : tailAfter)
          | op `elem` ops -> case sub tailAfter of
              Just (rhs, rest2) -> loopGate (combineGateOp op acc rhs) rest2
              Nothing -> Nothing
          | otherwise -> Just (acc, u)
        _other -> Just (acc, u)
  Nothing -> Nothing

-- | Combine one binary operator over two outcomes: an error on
-- either side stays an error, an undecided side without an error
-- stays undecided, and two values apply the operator. Division and
-- remainder by zero on two values raise the live CPP error with the
-- oracle's own words.
combineGateOp :: String -> GateOutcome -> GateOutcome -> GateOutcome
combineGateOp op lhs rhs = case (lhs, rhs) of
  (GateErr msg, _) -> GateErr msg
  (_, GateErr msg) -> GateErr msg
  (GateUndecided, _) -> GateUndecided
  (_, GateUndecided) -> GateUndecided
  (GateVal a, GateVal b) -> applyGateVal op a b

-- | Apply one binary operator to two values. Shifts and division
-- mirror the oracle: truncating division, floor right shifts, and
-- no materialised gigantic shifts (those stay undecided).
applyGateVal :: String -> Integer -> Integer -> GateOutcome
applyGateVal op lhs rhs = case op of
  "||" -> GateVal (if lhs /= 0 || rhs /= 0 then 1 else 0)
  "&&" -> GateVal (if lhs /= 0 && rhs /= 0 then 1 else 0)
  "|" -> GateVal (lhs .|. rhs)
  "^" -> GateVal (lhs `xor` rhs)
  "&" -> GateVal (lhs .&. rhs)
  "==" -> GateVal (if lhs == rhs then 1 else 0)
  "!=" -> GateVal (if lhs /= rhs then 1 else 0)
  "<" -> GateVal (if lhs < rhs then 1 else 0)
  "<=" -> GateVal (if lhs <= rhs then 1 else 0)
  ">" -> GateVal (if lhs > rhs then 1 else 0)
  ">=" -> GateVal (if lhs >= rhs then 1 else 0)
  "<<" -> shiftGate lhs rhs True
  ">>" -> shiftGate lhs rhs False
  "+" -> GateVal (lhs + rhs)
  "-" -> GateVal (lhs - rhs)
  "*" -> GateVal (lhs * rhs)
  "/" -> if rhs == 0
    then GateErr "division by zero in preprocessor expression"
    else GateVal (lhs `quot` rhs)
  "%" -> if rhs == 0
    then GateErr "remainder by zero in preprocessor expression"
    else GateVal (lhs `rem` rhs)
  _other -> GateUndecided

-- | Shift with the oracle's failure modes: a negative or gigantic
-- shift (which would hang the evaluator materialising @2 ^ rhs@)
-- stays undecided instead. Right shifts floor like the oracle's
-- @div@.
shiftGate :: Integer -> Integer -> Bool -> GateOutcome
shiftGate lhs rhs isLeft
  | rhs < 0 || rhs > 1024 = GateUndecided
  | isLeft = GateVal (lhs * (2 ^ rhs))
  | otherwise = GateVal (lhs `div` (2 ^ rhs))

-- | Expression precedence levels, lowest (@||@) first: each level
-- is left-associative over the next-higher level, and parentheses,
-- numbers, unknowns, or a unary operator bottom out in
-- 'parseGateUnary'. The @||@ and @&&@ levels short-circuit on a
-- deciding left side; every other level combines strictly.
parseGateOr :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateOr toks = case parseGateAnd toks of
  Just (lhs, rest) -> loopOr lhs rest
    where
      loopOr acc u = case u of
        (GTokOp "||" : tailAfter) -> case parseGateAnd tailAfter of
          Just (rhs, rest2) -> loopOr (orOutcome acc rhs) rest2
          Nothing -> Nothing
        (GTokOp _otherOp : _) -> Just (acc, u)
        _tailOther -> Just (acc, u)
      orOutcome left right = case left of
        GateErr msg -> GateErr msg
        GateVal v
          | v /= 0 -> GateVal 1
          | otherwise -> right
        GateUndecided -> GateUndecided
  Nothing -> Nothing

-- | @&&@ binds tighter than @||@: a zero left side decides without
-- evaluating the right side, exactly as the oracle does.
parseGateAnd :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateAnd toks = case parseGateBitOr toks of
  Just (lhs, rest) -> loopAnd lhs rest
    where
      loopAnd acc u = case u of
        (GTokOp "&&" : tailAfter) -> case parseGateBitOr tailAfter of
          Just (rhs, rest2) -> loopAnd (andOutcome acc rhs) rest2
          Nothing -> Nothing
        (GTokOp _otherOp : _) -> Just (acc, u)
        _tailOther -> Just (acc, u)
      andOutcome left right = case left of
        GateErr msg -> GateErr msg
        GateVal v
          | v == 0 -> GateVal 0
          | otherwise -> right
        GateUndecided -> GateUndecided
  Nothing -> Nothing

-- | @|@ binds tighter than @&&@.
parseGateBitOr :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateBitOr = parseGateBinary parseGateBitXor ["|"]

-- | @^@ binds tighter than @|@.
parseGateBitXor :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateBitXor = parseGateBinary parseGateBitAnd ["^"]

-- | @&@ binds tighter than @^@.
parseGateBitAnd :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateBitAnd = parseGateBinary parseGateEq ["&"]

-- | @==@ and @!=@ bind tighter than @&@.
parseGateEq :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateEq = parseGateBinary parseGateRel ["==", "!="]

-- | Comparisons bind tighter than equality.
parseGateRel :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateRel = parseGateBinary parseGateShift ["<=", ">=", "<", ">"]

-- | Shifts bind tighter than comparisons.
parseGateShift :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateShift = parseGateBinary parseGateAdd ["<<", ">>"]

-- | Addition binds tighter than shifts.
parseGateAdd :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateAdd = parseGateBinary parseGateMul ["+", "-"]

-- | Multiplication binds tighter than addition.
parseGateMul :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateMul = parseGateBinary parseGateUnary ["*", "/", "%"]

-- | Unary operators, parentheses, numbers, and unknowns. An
-- unknown identifier on an evaluated path keeps the outcome
-- undecided; operators propagate errors and undecided through.
parseGateUnary :: [GateTok] -> Maybe (GateOutcome, [GateTok])
parseGateUnary toks = case toks of
  (GTokOp "!" : rest) -> case parseGateUnary rest of
    Just (GateVal val, rest2) -> Just (if val == 0 then GateVal 1 else GateVal 0, rest2)
    Just (other, rest2) -> Just (other, rest2)
    Nothing -> Nothing
  (GTokOp "~" : rest) -> case parseGateUnary rest of
    Just (GateVal val, rest2) -> Just (GateVal (complement val), rest2)
    Just (other, rest2) -> Just (other, rest2)
    Nothing -> Nothing
  (GTokOp "-" : rest) -> case parseGateUnary rest of
    Just (GateVal val, rest2) -> Just (GateVal (negate val), rest2)
    Just (other, rest2) -> Just (other, rest2)
    Nothing -> Nothing
  (GTokOp "+" : rest) -> parseGateUnary rest
  (GTokLParen : rest) -> case parseGateOr rest of
    Just (val, GTokRParen : rest2) -> Just (val, rest2)
    _other -> Nothing
  (GTokNum val : rest) -> Just (GateVal val, rest)
  (GTokUnknown _name : rest) -> Just (GateUndecided, rest)
  _other -> Nothing

-- | Push a conditional frame: a decided-true branch is live and
-- taken; a decided-false branch under a live outer is dead; an
-- undecidable or malformed condition stays live on every branch
-- (taken stays clear so @#else@ stays live too).
pushGate :: GateAccum -> Maybe Bool -> GateAccum
pushGate st cond =
  let outer = gateLive st
      live = outer && cond == Just True
      taken = cond == Just True
  in withCond st (CppFrame outer taken False live : accCond st)

-- | The single gate pass: directive-aware filtering with macro
-- expansion on live content lines (see Note [PureTH Slice 5 CPP and
-- multi-module shapes]). Total: malformed directives are dropped
-- without failing, so the frontend still owns the genuine error.
runGatePass :: [(String, String)] -> String -> GateAccum
runGatePass predefined source =
  runGatePassEnv [(name, Just body) | (name, body) <- predefined] source

-- | 'runGatePass' over a full define environment where 'Nothing'
-- marks a function-like name (defined for conditionals, expanded
-- only through the threaded 'accFuncs' bodies): the vocabulary
-- headers thread into the includer.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
-- Backslash continuations join into logical lines first
-- (See Note [PureTH Slice 8 name hygiene and versioned CPP]).
runGatePassEnv :: [(String, Maybe String)] -> String -> GateAccum
runGatePassEnv predefined source = runGatePassFull predefined [] source

-- | 'runGatePassEnv' over a full environment with function-like
-- bodies: headers and command-line threading feed both tables.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
runGatePassFull :: [(String, Maybe String)] -> FuncEnv -> String -> GateAccum
runGatePassFull predefined funcs source = foldLines initial (pairedLogicalLines (lines source))
  where
    initial = GateAccum [] [] [] predefined funcs [] Nothing []
    foldLines st [] = st
    foldLines st (pair : rest) = foldLines (gateLine st pair) rest

-- | Classify one line: directives drive the conditional stack and
-- the define environment; live content lines expand and emit. The
-- directive decision runs over the masked line (see
-- 'maskHaskellLexemes'), while directive payloads that name files
-- are parsed from the original line, whose quotes the mask blanks.
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
gateLine :: GateAccum -> (String, String) -> GateAccum
gateLine st (origLn, maskedLn) = case maskedLn of
  ('#' : after) -> case directiveWordAfter after of
    (word, expr)
      | word `elem` cppDirectiveWords -> gateDirective st origLn maskedLn word expr
      | otherwise -> gateContent st maskedLn origLn
  _other -> gateContent st maskedLn origLn

-- | Emit a content line when live, expanding object-like macros,
-- well-formed function-like calls, and token pastes, within the
-- deterministic depth and byte budget. A bomb that neither converges
-- nor fits the budget records the first diagnostic under
-- @CatCppError@ instead of hanging the build; a sweep that
-- reproduces an earlier line state returns it instead of looping, so
-- self-referential and mutually recursive macros expand finitely
-- without consuming the budgets. Structure comes from the masked
-- line (so lexeme-hidden macros never fire) while call arguments are
-- read off the length-aligned original line (so stringified string
-- literals substitute raw, exactly as the oracle spells them).
-- (See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
-- See Note [PureTH Slice 14 stringification, blue paint, and pattern splices]).
gateContent :: GateAccum -> String -> String -> GateAccum
gateContent st maskedLn origLn
  | gateLive st =
      case expandGateLine (objectDefines (accDefines st)) (accFuncs st) maskedLn origLn of
        (Nothing, expanded) ->
          GateAccum
            (expanded : accOut st)
            (accIncludes st)
            (accDefineOrder st)
            (accDefines st)
            (accFuncs st)
            (accCond st)
            (accCppError st)
            (accWarnings st)
        (Just msg, expanded) ->
          recordCppError
            (GateAccum
              (expanded : accOut st)
              (accIncludes st)
              (accDefineOrder st)
              (accDefines st)
              (accFuncs st)
              (accCond st)
              (accCppError st)
              (accWarnings st))
            msg
  | otherwise = st

-- | Handle one known directive (the line is dropped from the scan,
-- except @#define@ lines, which stay visible so impure macro bodies
-- fail closed even when the gate does not expand them). A
-- function-like body is recorded for expansion only when its
-- parameter list parses; anything else stays defined-only, exactly
-- as the Slice 8 gate classified it.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
gateDirective :: GateAccum -> String -> String -> String -> String -> GateAccum
gateDirective st origLn maskedLn word expr = case word of
  "define" ->
    if gateLive st
      then case parseGateDefine expr of
        Nothing -> GateAccum (maskedLn : accOut st) (accIncludes st) (accDefineOrder st) (accDefines st) (accFuncs st) (accCond st) (accCppError st) (accWarnings st)
        Just (name, body) ->
          let st2 = insertGateDefine st name body
              st3 = case parseFuncDefine expr of
                Just (fname, params, fbody)
                  | fname == name -> insertGateFunc st2 fname (params, fbody)
                _other -> st2
              bodyText = case parseFuncDefine expr of
                Just (fname, _params, fbody)
                  | fname == name -> fbody
                _other -> case body of
                  Just objectBody -> objectBody
                  Nothing -> ""
              st4 = GateAccum (maskedLn : accOut st3) (accIncludes st3) (accDefineOrder st3) (accDefines st3) (accFuncs st3) (accCond st3) (accCppError st3) (accWarnings st3)
          in if hasDanglingPaste bodyText
            then recordCppError st4 ("dangling ## in macro " ++ name)
            else st4
      else st
  "undef" ->
    if gateLive st
      then case parseGateName (dropWhile isBlank expr) of
        Just (name, _) -> deleteGateDefine st name
        Nothing -> st
      else st
  "ifdef" -> case parseGateName (dropWhile isBlank expr) of
    Just (name, _) -> pushGate st (Just (isGateDefined (accDefines st) name))
    Nothing -> pushGate st Nothing
  "ifndef" -> case parseGateName (dropWhile isBlank expr) of
    Just (name, _) -> pushGate st (Just (not (isGateDefined (accDefines st) name)))
    Nothing -> pushGate st Nothing
  "if" ->
    let wasLive = gateLive st
        st1 = pushGate st (evalGateIfFull (accDefines st) (accFuncs st) expr)
    in case (wasLive, evalGateIfError (accDefines st) (accFuncs st) expr) of
      (True, Just msg) -> forceCppError st1 msg
      _other -> st1
  "elif" -> elifGate st expr
  "else" -> elseGate st
  "endif" -> withCond st (drop 1 (accCond st))
  "include" -> includeGate st (includeExprOf origLn)
  "import" -> includeGate st (includeExprOf origLn)
  "error" -> recordCppError st (trimGate expr)
  "warning" -> recordCppWarning st (trimGate expr)
  _other -> st
  where
    includeExprOf orig = case orig of
      ('#' : after) -> case directiveWordAfter after of
        (_word, origExpr) -> origExpr
      _other -> expr

-- | Record a live CPP error on liveness the caller already
-- checked (an @#if@ div-zero fires on the outer liveness, not the
-- pushed branch liveness, which the error itself turns dead; a
-- skipped branch stays inert, exactly as the oracle ignores it).
-- The first live message wins, so the refusal names the diagnostic
-- the oracle itself reports first.
-- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
forceCppError :: GateAccum -> String -> GateAccum
forceCppError st msg = case accCppError st of
  Just _old -> st
  Nothing ->
    GateAccum (accOut st) (accIncludes st) (accDefineOrder st) (accDefines st)
      (accFuncs st) (accCond st) (Just msg) (accWarnings st)

-- | Record a live @#error@ message: only live lines record (an
-- @#error@ inside a skipped branch stays inert, exactly as the
-- oracle ignores it), and the first live message wins, so the
-- refusal names the diagnostic the oracle itself reports first.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
recordCppError :: GateAccum -> String -> GateAccum
recordCppError st msg
  | not (gateLive st) = st
  | otherwise = case accCppError st of
      Just _old -> st
      Nothing ->
        GateAccum (accOut st) (accIncludes st) (accDefineOrder st) (accDefines st)
          (accFuncs st) (accCond st) (Just msg) (accWarnings st)

-- | Record a live @#warning@ message: only live lines record, and
-- messages accumulate in source order so 'formatPureThLog' renders
-- deterministically. A warning never refuses -- the oracle compiles
-- past it -- it is only observed.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
recordCppWarning :: GateAccum -> String -> GateAccum
recordCppWarning st msg
  | not (gateLive st) = st
  | otherwise =
      GateAccum (accOut st) (accIncludes st) (accDefineOrder st) (accDefines st)
        (accFuncs st) (accCond st) (accCppError st) (msg : accWarnings st)

-- | An @#elif@: decided under a live, untaken, @#else@-free frame;
-- undecidable keeps the branch live without taking it.
elifGate :: GateAccum -> String -> GateAccum
elifGate st expr = case accCond st of
  [] -> st
  (fr : rest)
    | frameSawElse fr -> st
    | not (frameOuter fr) -> st
    | frameTaken fr ->
        withCond st (CppFrame (frameOuter fr) True (frameSawElse fr) False : rest)
    | otherwise -> case evalGateIfFull (accDefines st) (accFuncs st) expr of
        Just True ->
          withCond st (CppFrame (frameOuter fr) True (frameSawElse fr) (frameOuter fr) : rest)
        Just False ->
          withCond st (CppFrame (frameOuter fr) False (frameSawElse fr) False : rest)
        Nothing ->
          let st1 = withCond st (CppFrame (frameOuter fr) False (frameSawElse fr) (frameOuter fr) : rest)
          in case evalGateIfError (accDefines st) (accFuncs st) expr of
            Just msg -> forceCppError st1 msg
            Nothing -> st1

-- | An @#else@: live exactly when the outer is live and nothing was taken.
elseGate :: GateAccum -> GateAccum
elseGate st = case accCond st of
  [] -> st
  (fr : rest)
    | frameSawElse fr -> st
    | otherwise ->
        let live = frameOuter fr && not (frameTaken fr)
        in withCond st (CppFrame (frameOuter fr) True True live : rest)

-- | Collect an active quote- or angle-include for the driver to classify.
-- The quote spelling is recorded alongside the name, so the driver
-- can resolve quote-includes across the relative directory and @-I@
-- search dirs while angle system headers keep deferring to the
-- frontend.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
includeGate :: GateAccum -> String -> GateAccum
includeGate st expr = case parseGateInclude expr of
  Just name
    | gateLive st ->
        GateAccum (accOut st) ((name, isQuoteInclude expr) : accIncludes st) (accDefineOrder st) (accDefines st) (accFuncs st) (accCond st) (accCppError st) (accWarnings st)
  _other -> st

-- | Whether an include payload uses the quote spelling (@\"...\"@):
-- only quote-includes resolve inside the sandbox search dirs.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
isQuoteInclude :: String -> Bool
isQuoteInclude expr = case dropWhile isBlank expr of
  ('"' : _) -> True
  _other -> False

-- | Parse an include payload: @"..."@ or @<...>@.
parseGateInclude :: String -> Maybe String
parseGateInclude expr = case dropWhile isBlank expr of
  ('"' : rest) -> case break (== '"') rest of
    (name, _ : _) -> Just name
    _other -> Nothing
  ('<' : rest) -> case break (== '>') rest of
    (name, _ : _) -> Just name
    _other -> Nothing
  _other -> Nothing

-- | The gate text: live content lines with macros expanded, joined
-- back for the banned-table scan.
expandCppForGate :: [(String, String)] -> String -> String
expandCppForGate predefined source =
  unlines (reverse (accOut (runGatePass predefined source)))

-- | 'expandCppForGate' over a full define environment.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
expandCppForGateEnv :: [(String, Maybe String)] -> String -> String
expandCppForGateEnv predefined source =
  unlines (reverse (accOut (runGatePassEnv predefined source)))

-- | The defines one header contributes under the includer's
-- environment: the accumulated environment after the gate pass,
-- which already folds the header's own @#define@\/@#undef@ and
-- conditional decisions over the incoming defines. The driver feeds
-- header contents in inclusion order (bounded, visited,
-- depth-capped); this helper stays pure.
-- See Note [PureTH Slice 6 quasiquote directions and header defines].
headerDefinesOf :: [(String, Maybe String)] -> String -> [(String, Maybe String)]
headerDefinesOf env content = accDefines (runGatePassEnv env content)

-- | Fold header contents (in inclusion order) into one threaded
-- environment, starting from the command-line predefined defines.
threadHeaderDefines :: [(String, Maybe String)] -> [String] -> [(String, Maybe String)]
threadHeaderDefines env [] = env
threadHeaderDefines env (content : rest) =
  threadHeaderDefines (headerDefinesOf env content) rest

-- | The defines and function-like bodies one header contributes
-- under the includer's environment: the accumulated tables after
-- the gate pass, which already folds the header's own @#define@,
-- @#undef@, and conditional decisions over the incoming defines.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
headerDefinesFullOf :: [(String, Maybe String)] -> FuncEnv -> String
                    -> ([(String, Maybe String)], FuncEnv)
headerDefinesFullOf env funcs content =
  let final = runGatePassFull env funcs content
  in (accDefines final, accFuncs final)

-- | Fold header contents (in inclusion order) into one threaded
-- environment with function-like bodies, starting from the
-- command-line predefined defines.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
threadHeaderDefinesFull :: [(String, Maybe String)] -> FuncEnv -> [String]
                        -> ([(String, Maybe String)], FuncEnv)
threadHeaderDefinesFull env funcs [] = (env, funcs)
threadHeaderDefinesFull env funcs (content : rest) =
  let (env2, funcs2) = headerDefinesFullOf env funcs content
  in threadHeaderDefinesFull env2 funcs2 rest

-- | 'expandCppForGateEnv' over a full environment with function-like
-- bodies: a macro-fed splice is judged by what the oracle parses,
-- including calls whose bodies arrive through @#include@d headers.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
expandCppForGateFull :: [(String, Maybe String)] -> FuncEnv -> String -> String
expandCppForGateFull predefined funcs source =
  unlines (reverse (accOut (runGatePassFull predefined funcs source)))

-- | 'findImpurityWithEnvDefines' over a full environment with
-- function-like bodies.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
findImpurityWithFullEnv :: [(String, Maybe String)] -> FuncEnv -> String -> Maybe ImpurityHit
findImpurityWithFullEnv predefined funcs source = case cppErrorOf predefined funcs source of
  Just msg -> Just (cppErrorHit msg)
  -- See Note [PureTH splice-scoped admission]: units with no
  -- executable splice position skip the banned table; ill-scoped
  -- shapes and unknown quoters still fail closed below.
  Nothing -> case (if hasExecutableSplice gate then firstTokenHit bannedTokens gate else Nothing) of
    Just hit -> Just hit
    Nothing -> case findQuasi gate of
      Just name ->
        if name `elem` blessedQuoters
          then findIllScoped gate
          else Just (ImpurityHit "CatRunIO" ("quasiquoter " ++ name) "unknown quasi-quoters may run arbitrary IO at compile time; use one of sql, regex, uri, fmt")
      Nothing -> findIllScoped gate
  where
    -- Sandboxed dependency registrations blank on the unmasked source
    -- first (the Slice 11 mask blanks string quotes, so stripping
    -- after expansion could never match).
    -- See Note [PureTH Slice 13 radix literals, short-circuit, and decl splices].
    gate = expandCppForGateFull predefined funcs (stripSandboxedDeps source)

-- | The refusal for a live CPP diagnostic: a live @#error@, a
-- malformed dangling @##@ paste, or a macro-expansion budget breach.
-- The oracle rejects the build in each case, so the gate fails closed
-- under @CatCppError@ before the banned table runs. A skipped
-- @#error@ never reaches here (only live lines record).
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
cppErrorHit :: String -> ImpurityHit
cppErrorHit msg = ImpurityHit "CatCppError" "error"
  ("live CPP stops the build (" ++ msg ++ "); select a supported configuration or remove the directive instead")

-- | The first live @#error@ message under a full environment with
-- function-like bodies, if any. Skipped branches contribute
-- nothing, exactly as the oracle ignores them.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
cppErrorOf :: [(String, Maybe String)] -> FuncEnv -> String -> Maybe String
cppErrorOf env funcs source = accCppError (runGatePassFull env funcs source)

-- | The live @#warning@ messages under a full environment with
-- function-like bodies, in source order. A warning never refuses;
-- it is only observed, deterministically.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
cppWarningsOf :: [(String, Maybe String)] -> FuncEnv -> String -> [String]
cppWarningsOf env funcs source = reverse (accWarnings (runGatePassFull env funcs source))

-- | Render the deterministic @--pure-th-log@ lines for one module:
-- one line per live warning, in source order. The same module,
-- environment, and source always render the same lines.
-- See Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes].
formatPureThLog :: String -> [String] -> [String]
formatPureThLog modName warnings =
  ["pure-th-log " ++ modName ++ " warning: " ++ w | w <- warnings]

-- | 'unitCacheKeyEnv' over a full environment with function-like
-- bodies: object-like pairs render @name=body;@ and function-like
-- pairs render @name(p1,p2)=body;@, sorted by name, so flag order
-- and header threading order never split the cache.
-- See Note [PureTH Slice 7 typed chains, fixity, and unit keys] and
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
unitCacheKeyFull :: String -> [(String, Maybe String)] -> FuncEnv -> String -> String
unitCacheKeyFull modName env funcs source =
  modName ++ "\NUL" ++ renderKeyDefinesFull env funcs ++ "\NUL"
    ++ stripKeyNewlines (expandCppForGateFull env funcs source)

-- | Render a full define environment for the cache key.
renderKeyDefinesFull :: [(String, Maybe String)] -> FuncEnv -> String
renderKeyDefinesFull env funcs = concatMap renderOne (sortPairsFull allPairs)
  where
    allPairs =
      [(name, name ++ "=" ++ body ++ ";") | (name, Just body) <- env]
        ++ [(name, name ++ "(" ++ joinParams params ++ ")=" ++ fbody ++ ";")
             | (name, (params, fbody)) <- funcs]
    renderOne (_, rendered) = rendered
    joinParams [] = []
    joinParams [p] = p
    joinParams (p : ps) = p ++ "," ++ joinParams ps

-- | Sort key pairs by name (insertion sort: the environment is tiny
-- and this file takes no extra dependencies).
sortPairsFull :: [(String, String)] -> [(String, String)]
sortPairsFull = foldr insertByName []
  where
    insertByName x [] = [x]
    insertByName x (y : ys)
      | fst x <= fst y = x : y : ys
      | otherwise = y : insertByName x ys

-- | The deterministic multi-unit splice cache key over
-- command-line defines (@-DNAME@, @-DNAME=body@): the owning module
-- name, the sorted define environment, and the gate text, separated
-- by NUL bytes with trailing newlines stripped.
-- See Note [PureTH Slice 7 typed chains, fixity, and unit keys].
unitCacheKey :: String -> [(String, String)] -> String -> String
unitCacheKey modName predefined source =
  unitCacheKeyEnv modName [(name, Just body) | (name, body) <- predefined] source

-- | 'unitCacheKey' over a full define environment where 'Nothing'
-- marks a function-like name: the vocabulary 'threadHeaderDefines'
-- produces. Sorting by name keeps @-D@ order out of the key.
-- See Note [PureTH Slice 7 typed chains, fixity, and unit keys].
unitCacheKeyEnv :: String -> [(String, Maybe String)] -> String -> String
unitCacheKeyEnv modName env source =
  modName ++ "\NUL" ++ renderKeyDefines env ++ "\NUL" ++ stripKeyNewlines (expandCppForGateEnv env source)

-- | Render a define environment for the cache key: @name=body;@
-- pairs sorted by name (function-like names render @name=<fn>;@),
-- so flag order never splits the cache.
renderKeyDefines :: [(String, Maybe String)] -> String
renderKeyDefines env = concatMap renderOne (sortKeyDefines env)
  where
    renderOne (name, Nothing) = name ++ "=<fn>;"
    renderOne (name, Just body) = name ++ "=" ++ body ++ ";"

-- | Sort a define environment by name (insertion sort: the
-- environment is tiny and this file takes no extra dependencies).
sortKeyDefines :: [(String, Maybe String)] -> [(String, Maybe String)]
sortKeyDefines = foldr insertByName []
  where
    insertByName x [] = [x]
    insertByName x (y : ys)
      | fst x <= fst y = x : y : ys
      | otherwise = y : insertByName x ys

-- | Strip trailing newlines so editor newline conventions never
-- split the cache.
stripKeyNewlines :: String -> String
stripKeyNewlines s = reverse (dropWhile (== '\n') (reverse s))

-- | Active includes in source order (quote and angle alike; the
-- driver resolves them against the source parent and @-I@ dirs).
activeIncludes :: [(String, String)] -> String -> [String]
activeIncludes predefined source =
  map fst (reverse (accIncludes (runGatePass predefined source)))

-- | Quote- and angle-includes active under the file-local defines.
includedFiles :: String -> [String]
includedFiles = activeIncludes []

-- | Active quote-spelled includes in source order: the edges the
-- driver resolves across the relative directory and @-I@ search
-- dirs. Angle system headers stay out (see 'activeIncludes').
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
activeQuoteIncludes :: [(String, String)] -> String -> [String]
activeQuoteIncludes predefined source =
  [name | (name, True) <- reverse (accIncludes (runGatePass predefined source))]

-- | Quote-spelled includes active under the file-local defines.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
quoteIncludes :: String -> [String]
quoteIncludes = activeQuoteIncludes []

-- | Lexically normalize an include name: collapse @.@ segments,
-- resolve @..@ against the nearest cancellable prefix (a leading
-- @..@ that would escape the root stays put, so normalization can
-- never name a parent it was not given), squeeze duplicate slashes,
-- and drop a trailing slash. Absolute and relative spellings stay in
-- their own lane, so @a\/..\/b.h@ and @b.h@ name one node.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
normalizeIncludePath :: String -> String
normalizeIncludePath p =
  let absolute = case p of
        ('/' : _) -> True
        _other -> False
      segs = splitSlashes p
      norm = foldSegs [] segs
  in renderNorm absolute norm
  where
    splitSlashes s = case s of
      [] -> []
      _other -> case break (== '/') s of
        (seg, []) -> [seg]
        (seg, _ : rest) -> seg : splitSlashes rest
    foldSegs acc rest = case rest of
      [] -> reverse acc
      (seg : segs)
        | seg == "" || seg == "." -> foldSegs acc segs
        | seg == ".." -> case acc of
            (top : popped)
              | top /= ".." -> foldSegs popped segs
            _other -> foldSegs (".." : acc) segs
        | otherwise -> foldSegs (seg : acc) segs
    renderNorm isAbs normSegs = case (isAbs, normSegs) of
      (True, []) -> "/"
      (True, _other) -> "/" ++ joinSlashes normSegs
      (False, []) -> ""
      (False, _other) -> joinSlashes normSegs
    joinSlashes [] = []
    joinSlashes [seg] = seg
    joinSlashes (seg : segs) = seg ++ "/" ++ joinSlashes segs

-- | Order an include graph deterministically: depth-first from the
-- roots in input order, dependencies before dependents. Every name
-- normalizes through 'normalizeIncludePath' first, so spellings that
-- name one file visit once. A normalized edge target with no entry
-- reports @missing include \"t\" (included from \"s\")@; a back edge
-- reports @cyclic include \"a\" -> \"b\" -> \"a\"@. The filesystem
-- layer feeds this kernel after resolving names; the kernel itself
-- stays pure.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
includeDepOrder :: [(String, [String])] -> Either String [String]
includeDepOrder graph =
  let norm = [(normalizeIncludePath k, map normalizeIncludePath vs) | (k, vs) <- graph]
  in visitRoots norm [] (map fst norm)
  where
    visitRoots _ order [] = Right (reverse order)
    visitRoots g order (n : rest)
      | n `elem` order = visitRoots g order rest
      | otherwise = case visitNode g [] order n of
          Left err -> Left err
          Right order2 -> visitRoots g order2 rest
    visitNode g path order n = case lookupGateAssoc n g of
      Nothing -> case reverse path of
        [] -> Right (n : order)
        (parent : _) -> Left ("missing include \"" ++ n ++ "\" (included from \"" ++ parent ++ "\")")
      Just deps
        | n `elem` order -> Right order
        | n `elem` path -> Left ("cyclic include " ++ renderCycle (dropWhile (/= n) path ++ [n]))
        | otherwise -> case visitDeps g (path ++ [n]) order deps of
            Left err -> Left err
            Right order2 -> Right (n : order2)
    visitDeps _ _ order [] = Right order
    visitDeps g path order (d : ds) = case visitNode g path order d of
      Left err -> Left err
      Right order2 -> visitDeps g path order2 ds
    renderCycle [] = []
    renderCycle [n] = "\"" ++ n ++ "\""
    renderCycle (n : ns) = "\"" ++ n ++ "\" -> " ++ renderCycle ns

-- | The 64-bit FNV-1a digest of the UTF-8 bytes as sixteen lowercase
-- hex digits: the content hash 'unitCacheKeyIncludes' folds into the
-- multi-unit splice cache key.
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
fnv1aHash :: String -> String
fnv1aHash s = renderHex16 (foldBytes 14695981039346656037 (concatMap utf8Bytes s))
  where
    foldBytes :: Word64 -> [Int] -> Word64
    foldBytes acc [] = acc
    foldBytes acc (b : bs) = foldBytes ((acc `xorByte` b) * 1099511628211) bs
    xorByte :: Word64 -> Int -> Word64
    xorByte acc b = acc `xor` fromIntegral b
    utf8Bytes :: Char -> [Int]
    utf8Bytes c =
      let o = fromEnum c
      in if o < 0x80 then [o]
         else if o < 0x800 then [0xC0 + o `div` 64, 0x80 + (o `mod` 64)]
         else if o < 0x10000 then [0xE0 + o `div` 4096, 0x80 + ((o `div` 64) `mod` 64), 0x80 + (o `mod` 64)]
         else [0xF0 + o `div` 262144, 0x80 + ((o `div` 4096) `mod` 64), 0x80 + ((o `div` 64) `mod` 64), 0x80 + (o `mod` 64)]
    renderHex16 :: Word64 -> String
    renderHex16 w = [hexDigit ((w `shiftR` (4 * k)) `mod` 16) | k <- [15, 14 .. 0]]
    hexDigit :: Word64 -> Char
    hexDigit d = case d of
      0 -> '0'
      1 -> '1'
      2 -> '2'
      3 -> '3'
      4 -> '4'
      5 -> '5'
      6 -> '6'
      7 -> '7'
      8 -> '8'
      9 -> '9'
      10 -> 'a'
      11 -> 'b'
      12 -> 'c'
      13 -> 'd'
      14 -> 'e'
      _other -> 'f'

-- | 'unitCacheKeyFull' over transitive @#include@ contents: the owning
-- module name, the sorted define environment, the @name=hash;@ pairs
-- of the transitive headers sorted by normalized name, and the gate
-- text, separated by NUL bytes with trailing newlines stripped. A
-- header edit always splits the cache; a rename that normalizes
-- equal never does.
-- See Note [PureTH Slice 7 typed chains, fixity, and unit keys] and
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification] and
-- See Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors].
unitCacheKeyIncludes :: String -> [(String, Maybe String)] -> FuncEnv -> [(String, String)] -> String -> String
unitCacheKeyIncludes modName env funcs headers source =
  modName ++ "\NUL" ++ renderKeyDefinesFull env funcs ++ "\NUL"
    ++ renderIncludeHashes headers ++ "\NUL"
    ++ stripKeyNewlines (expandCppForGateFull env funcs source)
  where
    renderIncludeHashes hs = concatMap renderOne (sortPairsFull numbered)
      where
        numbered =
          [(normalizeIncludePath name, normalizeIncludePath name ++ "=" ++ fnv1aHash content ++ ";")
           | (name, content) <- hs]
    renderOne (_, rendered) = rendered

-- | File-local defines in first-seen order (object-like and
-- function-like alike): the vocabulary a @#define@-fed splice may use.
cppFileDefines :: String -> [String]
cppFileDefines source =
  let final = runGatePass [] source
      live = map fst (accDefines final)
  in filter (`elem` live) (accDefineOrder final)

-- | Take a @"..."@ literal (escapes honoured; an unterminated
-- string runs to end of line).
takeGateString :: String -> (String, String)
takeGateString s = case s of
  ('"' : rest) -> goGateString "\"" rest
  _other -> ("", s)
  where
    goGateString acc t = case t of
      [] -> (acc, [])
      ('\\' : d : ds) -> goGateString (acc ++ ['\\', d]) ds
      ('\\' : []) -> (acc ++ "\\", [])
      ('"' : ds) -> (acc ++ "\"", ds)
      (d : ds) -> goGateString (acc ++ [d]) ds

-- | Take a @'..'@ character literal when one opens here; a lone
-- tick (as in @f'@) is not a literal and yields 'Nothing'.
takeGateCharLit :: String -> Maybe (String, String)
takeGateCharLit s = case s of
  ('\'' : rest) -> case rest of
    [] -> Nothing
    _other -> lexGateChar "'" rest
  _other -> Nothing
  where
    lexGateChar acc t = case t of
      [] -> Nothing
      ('\'' : ds) -> Just (acc ++ "'", ds)
      ('\\' : d : ds) -> lexGateChar (acc ++ ['\\', d]) ds
      ('\\' : []) -> Nothing
      (d : ds) -> lexGateChar (acc ++ [d]) ds

-- | Expand object-like macros and well-formed function-like calls
-- on one line (literals shielded) to a bounded fixpoint within
-- the deterministic depth and byte budget, so a recursive or
-- exponential macro bomb fails closed under @CatCppError@ (see
-- 'gateContent') instead of hanging the build. A @MIN_VERSION_*@
-- call expands like any other call in content lines (the Slice 8
-- decision owns only @#if@\/@#elif@ predicates); anything malformed
-- (an unterminated call or an arity mismatch) stays verbatim, so it
-- can only refuse, never pass. The second component is the expanded
-- line (truncated to 'maxCppExpandBytes' on a budget breach); the
-- first component names the breach, if any.
-- See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification].
-- See Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets].
expandGateLine :: [(String, String)] -> FuncEnv -> String -> String -> (Maybe String, String)
expandGateLine defs funcs maskedLn origLn = expandFix maxCppExpandDepth [maskedLn] maskedLn origLn
  where
    expandFix :: Int -> [String] -> String -> String -> (Maybe String, String)
    expandFix n seen cur curOrig
      | length cur > maxCppExpandBytes =
          ( Just ("macro expansion exceeds " ++ show maxCppExpandBytes ++ " bytes")
          , take maxCppExpandBytes cur
          )
      | n <= 0 = (Just "macro expansion exceeds recursion depth", cur)
      | otherwise =
          let nxt = applyTokenPaste (expandOnce cur curOrig)
          in if nxt == cur
            then (Nothing, cur)
            else if nxt `elem` seen
              then (Nothing, nxt)
              else expandFix (n - 1) (nxt : seen) nxt nxt
    expandOnce :: String -> String -> String
    expandOnce masked orig = expandPaired (zipMasked masked origSrc)
      where
        origSrc
          | length orig == length masked = orig
          | otherwise = masked
        zipMasked [] [] = []
        zipMasked (m : ms) (o : os) = (m, o) : zipMasked ms os
        zipMasked _ _ = []
        spanMasked :: [(Char, Char)] -> ([Char], [(Char, Char)])
        spanMasked [] = ([], [])
        spanMasked pairs@((m, _) : rest)
          | isGateIdentChar m =
              let (nm, after) = spanMasked rest in (m : nm, after)
          | otherwise = ([], pairs)
        expandPaired pairs = case pairs of
          [] -> []
          ((mc, _oc) : rest)
            | mc == '"' ->
                let full = map fst pairs
                    (lit, _) = takeGateString full
                in lit ++ expandPaired (drop (length lit) pairs)
            | mc == '\'' -> case takeGateCharLit (map fst pairs) of
                Just (lit, _) -> lit ++ expandPaired (drop (length lit) pairs)
                Nothing -> '\'' : expandPaired rest
            | isGateIdentStart mc ->
                let (nmTail, after) = spanMasked rest
                    name = mc : nmTail
                    maskedAfter = map fst after
                    origAfter = map snd after
                in expandContentName name maskedAfter origAfter after
            | otherwise -> mc : expandPaired rest
        expandContentName name maskedAfter origAfter afterPairs =
          case lookup name defs of
            Just body -> body ++ expandPaired afterPairs
            Nothing -> case lookupGateAssoc name funcs of
              Nothing -> name ++ expandPaired afterPairs
              Just (params, body) -> case (maskedAfter, origAfter) of
                (('(' : maskedRest), ('(' : origRest)) ->
                  case takeFuncCallArgs maskedRest of
                    Just (_, maskedClosing) -> case takeFuncCallArgs origRest of
                      Just (rawArgs, _) ->
                        case splitCallArgs params rawArgs of
                          Nothing -> name ++ expandPaired afterPairs
                          Just (fixedArgv, vaArgv) ->
                            let mva = if isVariadicParams params
                                  then Just (joinVaArgs vaArgv)
                                  else Nothing
                                consumed = 1 + length maskedRest - length maskedClosing
                            in substFuncArgs (zip (fixedParamsOf params) fixedArgv) mva body
                              ++ expandPaired (drop consumed afterPairs)
                      Nothing -> name ++ expandPaired afterPairs
                    Nothing -> name ++ expandPaired afterPairs
                _other -> name ++ expandPaired afterPairs

-- | Cut a @--@ line comment, respecting string and character
-- literals (a commented-out @import@ names nothing).
stripGateComment :: String -> String
stripGateComment = strip
  where
    strip s = case s of
      [] -> []
      ('"' : _) ->
        let (lit, rest) = takeGateString s
        in lit ++ strip rest
      ('\'' : _) -> case takeGateCharLit s of
        Just (lit, rest) -> lit ++ strip rest
        Nothing -> '\'' : strip (drop 1 s)
      ('-' : '-' : _) -> []
      (c : rest) -> c : strip rest

-- | Whether a word is a Haskell module name (capitalised, dotted).
isModuleName :: String -> Bool
isModuleName s = case s of
  (c : rest) -> c >= 'A' && c <= 'Z' && all isModChar rest
  [] -> False
  where
    isModChar d = isGateNameChar d || d == '.' || d == '\''

-- | 'import' declarations of already gate-filtered text, in source
-- order: @import [qualified] [safe] [{-# SOURCE #-}] Mod.Name@.
importsOfText :: String -> [String]
importsOfText text = concatMap importOfLine (lines text)
  where
    importOfLine ln = case words (stripGateComment ln) of
      ("import" : rest) -> case dropImportQual rest of
        (modName : _) | isModuleName modName -> [modName]
        _other -> []
      _other -> []
    dropImportQual ("qualified" : xs) = dropImportSafe xs
    dropImportQual xs = dropImportSafe xs
    dropImportSafe ("safe" : xs) = dropImportSource xs
    dropImportSafe xs = dropImportSource xs
    dropImportSource ("{-#" : "SOURCE" : "#-}" : xs) = xs
    dropImportSource xs = xs

-- | 'import's of the source after file-local gate filtering.
importedModules :: String -> [String]
importedModules source = importsOfText (expandCppForGate [] source)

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
--
-- Slice 5 keeps the pass-through value byte-identical: a passing
-- source is returned unchanged (the gate text is classification-only,
-- never a rewrite).
-- (See Note [PureTH Slice 5 CPP and multi-module shapes]).
pureThSpliceHook :: SpliceHook
pureThSpliceHook = pureThSpliceHookWithDefines []

-- | 'pureThSpliceHook' over caller-supplied command-line defines
-- (See 'findImpurityWithDefines').
pureThSpliceHookWithDefines :: [(String, String)] -> SpliceHook
pureThSpliceHookWithDefines predefined modName source
  | not (hasSpliceMarkers source) = Right source
  | otherwise = case findImpurityWithDefines predefined source of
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
