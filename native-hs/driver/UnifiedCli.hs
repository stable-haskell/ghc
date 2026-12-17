-- SPDX-License-Identifier: Apache-2.0
-- | Unified @ghc@ dispatch library: one in-process entrypoint for the
-- compiler pipeline and the resident daemon surfaces.
--
-- Daemon-shaped argv ('GHC.Driver.Daemon.classifyDaemonArgs') serves
-- the matching surface in-process through the linked daemon
-- implementation -- never by spawning an external @ghcd@ binary and
-- never through a Python subprocess. Any other argv shape is a
-- compiler invocation owned by the in-process compile pipeline.
-- See Note [Unified GHC dispatch].
module UnifiedCli
  ( unifiedVersion
  , unifiedUsage
  , UnifiedCmd (..)
  , classifyUnifiedArgs
  , CompilerJob (..)
  , daemonTokens
  , hasDaemonToken
  , classifyUnifiedEither
  , compilerJobOf
  , UnifiedDriverAction (..)
  , routeUnifiedDriver
  , driverRefusal
  , UnifiedDriverPlan (..)
  , planUnifiedDriver
  , planUnifiedLegs
  , renderDriverPlan
  , renderServeMode
  , validateCompileTarget
  ) where

import GHC.Driver.Daemon
  ( DaemonMode (..)
  , classifyDaemonArgs
  , daemonUsage
  , ghcdVersion
  )
import UnifiedBackend
  ( UnifiedBackend
  , backendFlag
  , btObjectFormat
  , describeBackendTarget
  , selectBackend
  , validateBackendSelection
  )

-- Note [Unified GHC dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The unified @ghc@ binary folds the @ghcd@ daemon split in-process
-- (INV-COMP-007 Phase A): @ghc --lsp@, @--dap@, @--mcp [--seed FILE]...@,
-- @--version@, @--health@ and @--self-check@ classify to 'RunDaemon'
-- and are served by the same linked implementation as the legacy
-- @ghcd@ spellings, so CLI/LSP/DAP/MCP protocol parity holds by
-- construction (one classifier, one set of identity strings; see
-- Note [Unified daemon dispatch] in 'GHC.Driver.Daemon').
--
-- Everything else classifies to 'RunCompiler' and stays inside the
-- unified process: the dispatch layer performs no process spawn at
-- all (no @System.Process@, no Python interpreter), so the external
-- @ghcd@ binary split and the Python subprocess dependency are
-- eliminated structurally, not by convention. A bare @--daemon@
-- supervisor token is refused by both spellings today (it classifies
-- to neither a daemon mode nor a valid compile) pending the Phase-B
-- supervised resident; see Note [Unified daemon dispatch].
--
-- Callers render refusals ('Left') to stderr and exit nonzero without
-- starting any surface or compilation.
--
-- Phase A2 adds a fail-closed strict layer on top of the lenient
-- legacy fold without changing it: 'classifyUnifiedEither' maps
-- daemon shapes to 'Right (RunDaemon _)' and clean compiler argv to
-- 'Right (RunCompiler argv)' like the legacy
-- 'classifyUnifiedArgs', but argv carrying any daemon-only token
-- without matching a daemon shape (combined modes like @--lsp --dap@,
-- a daemon flag beside compiler operands, a bare or dangling
-- @--seed@, a bare @--daemon@) answers 'Left unifiedUsage', and
-- compiler argv carrying two distinct backend stubs (see Note
-- [Unified backend stubs] in 'UnifiedBackend') answers 'Left' naming
-- both spellings. 'compilerJobOf' resolves the same compiler argv to
-- a 'CompilerJob' carrying the selected backend alongside the raw
-- argv for the in-process compile pipeline. The legacy
-- 'classifyUnifiedArgs' keeps its total passthrough shape (every
-- non-daemon argv, including a bare @--daemon@ token and unknown
-- flags the compiler owns, answers 'RunCompiler') so the Phase-A
-- contract and its triad keep holding; new unified-@ghc@ entrypoints
-- use the strict layer. Both layers perform no spawn and read no
-- files; selection is pure and total.

-- | Version line: the single source is the daemon contract, so
-- @ghc --version@ and @ghcd --version@ print identical bytes.
unifiedVersion :: String
unifiedVersion = ghcdVersion

-- | Usage line: the single source is the daemon contract. Compiler
-- operands are owned by the compile pipeline; this line covers the
-- daemon fold that this module classifies.
unifiedUsage :: String
unifiedUsage = daemonUsage

-- | Classified unified invocation: 'RunDaemon' is served in-process
-- by the linked daemon implementation; 'RunCompiler' carries the raw
-- argv for the in-process compile pipeline.
-- See Note [Unified GHC dispatch].
data UnifiedCmd
  = RunDaemon DaemonMode
  | RunCompiler [String]
  deriving (Eq, Show)

-- | Classify raw unified-@ghc@ argv. Daemon-shaped argv answers
-- 'RunDaemon'; anything else (including a bare @--daemon@ token and
-- unknown flags, which are the compiler's to refuse with its own
-- diagnostic) answers 'RunCompiler' with the argv untouched.
-- Total: no shape throws and no refusal exits here; the compiler
-- pipeline owns its own diagnostics.
-- See Note [Unified GHC dispatch].
classifyUnifiedArgs :: [String] -> UnifiedCmd
classifyUnifiedArgs args = case classifyDaemonArgs args of
  Right mode -> RunDaemon mode
  Left _notDaemon -> RunCompiler args

-- | Classified compilation: the selected backend plus the untouched
-- argv (backend flags included) for the compile pipeline.
-- See Note [Unified GHC dispatch].
data CompilerJob = CompilerJob
  { cjBackend :: !UnifiedBackend
  , cjArgv :: ![String]
  } deriving (Eq, Show)

-- | Every token that only ever belongs to a daemon shape. Any argv
-- that carries one without matching a daemon shape is a mixed mode,
-- never a compilation.
-- See Note [Unified GHC dispatch].
daemonTokens :: [String]
daemonTokens =
  ["--daemon", "--lsp", "--dap", "--mcp", "--version", "--health", "--self-check", "--seed"]

-- | True when argv carries any daemon-only token. The scan is a
-- strict 'Data.List.foldl'' (qualified spelling, so GHC 9.8.4 and
-- 9.14 agree).
-- See Note [Unified GHC dispatch].
hasDaemonToken :: [String] -> Bool
hasDaemonToken = goToken False
  where
    goToken :: Bool -> [String] -> Bool
    goToken found [] = found
    -- Tokens after the @--@ end-of-options marker are operands,
    -- never daemon-mode tokens.
    goToken found ("--" : _rest) = found
    goToken found (token : rest) =
      let found' = found || token `elem` daemonTokens
      in found' `seq` goToken found' rest

-- | Strict fail-closed classification for unified-@ghc@ entrypoints.
-- Daemon-shaped argv answers 'Right (RunDaemon mode)'; clean
-- compiler argv answers 'Right (RunCompiler argv)' with the argv
-- untouched; mixed shapes answer 'Left unifiedUsage' and compiler
-- argv with two distinct backend stubs answers 'Left' naming both
-- spellings. Total: no shape throws and no refusal exits here.
-- See Note [Unified GHC dispatch].
classifyUnifiedEither :: [String] -> Either String UnifiedCmd
classifyUnifiedEither args = case classifyDaemonArgs args of
  Right mode -> Right (RunDaemon mode)
  Left _notDaemon
    | hasDaemonToken args -> Left unifiedUsage
    | otherwise -> case selectBackend args of
        Left conflict -> Left conflict
        Right _backend -> Right (RunCompiler args)

-- | Resolve compiler argv to the selected backend plus the untouched
-- argv for the in-process compile pipeline. Daemon-shaped argv is the
-- caller's to route to 'RunDaemon' first; this function only resolves
-- the backend selection. 'validateCompileTarget' wraps this resolver
-- with the strict classifier and the capability edge.
-- See Note [Unified GHC dispatch].
-- See Note [W199 Unified CLI Hardening].
compilerJobOf :: [String] -> Either String CompilerJob
compilerJobOf args = case selectBackend args of
  Left conflict -> Left conflict
  Right backend -> Right (CompilerJob backend args)

-- Note [Unified backend handoff]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Phase-B2 driver handoff routes every unified-@ghc@ invocation
-- through one pure function, 'routeUnifiedDriver', so the two
-- compiler entrypoints (@driver/Main.hs@, @native-cli/JarMain.hs@)
-- and the strict classifier agree by construction instead of each
-- matching flag spellings ad hoc:
--
-- * daemon-shaped argv answers 'ServeDaemon' (served in-process by
--   the linked daemon implementation, never by spawning @ghcd@);
-- * compiler argv answers 'RunCompilerJob' carrying the 'CompilerJob'
--   resolved by 'compilerJobOf' (single backend selection plus the
--   untouched argv for the in-process compile pipeline; leg lowering
--   itself arrives with the backend pipeline);
-- * mixed shapes (a daemon-only token without a daemon shape, a bare
--   @--daemon@ supervisor token pending the Phase-B supervised
--   resident, or two distinct backend spellings) answer
--   'RefuseDriver' carrying the refusal text ('unifiedUsage' for
--   mixed modes, the 'selectBackend' conflict naming both spellings).
--
-- The handoff performs no process spawn and reads no files; entry
-- points render a 'RefuseDriver' refusal to stderr and exit nonzero
-- without starting any surface or compilation. 'routeUnifiedDriver'
-- agrees with 'classifyUnifiedEither' on every argv: 'ServeDaemon'
-- and 'RunCompilerJob' where the classifier answers 'Right', and a
-- 'RefuseDriver' carrying the same 'Left' text where it refuses.
-- Entry points that cannot reach the daemon contract
-- (@native-cli/JarMain.hs@ is built without the @ghcd@ include)
-- resolve the same registry through 'selectBackend' over their
-- forwarded compiler words; the spellings and conflict diagnostic
-- stay identical because there is exactly one registry.
--
-- Inspect a leg through 'describeBackendTarget' /
-- 'backendCapabilities' ('UnifiedBackend') instead of matching flag
-- spellings: every surface then names the same flag, object format,
-- and capability set.

-- | Classified unified-driver invocation for entrypoints: serve the
-- daemon mode in-process, compile the resolved job in-process, or
-- refuse fail-closed with the carried diagnostic.
-- See Note [Unified backend handoff].
data UnifiedDriverAction
  = ServeDaemon DaemonMode
  | RunCompilerJob CompilerJob
  | RefuseDriver String
  deriving (Eq, Show)

-- | Route raw unified-@ghc@ argv to the driver action entrypoints
-- serve. Daemon-shaped argv answers 'ServeDaemon'; clean compiler
-- argv answers 'RunCompilerJob' with the job resolved by
-- 'compilerJobOf'; mixed shapes and backend conflicts answer
-- 'RefuseDriver' with the same text 'classifyUnifiedEither' carries.
-- Total: no shape throws and no refusal exits here; the caller
-- renders refusals to stderr and exits nonzero.
-- See Note [Unified backend handoff].
routeUnifiedDriver :: [String] -> UnifiedDriverAction
routeUnifiedDriver args = case classifyDaemonArgs args of
  Right mode -> ServeDaemon mode
  Left _notDaemon
    | hasDaemonToken args -> RefuseDriver unifiedUsage
    | otherwise -> case compilerJobOf args of
        Left conflict -> RefuseDriver conflict
        Right job -> RunCompilerJob job

-- | The refusal text of a routed action: 'Just' the diagnostic for
-- 'RefuseDriver', 'Nothing' for actions entrypoints serve.
-- Total: no shape throws.
-- See Note [Unified backend handoff].
driverRefusal :: UnifiedDriverAction -> Maybe String
driverRefusal action = case action of
  RefuseDriver refusal -> Just refusal
  ServeDaemon _mode -> Nothing
  RunCompilerJob _job -> Nothing

-- Note [Unified driver end-to-end]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B3 connects 'routeUnifiedDriver' end to end inside
-- 'native-hs/driver/' without touching 'native-hs/ghcd/',
-- 'native-hs/codegen/' or 'native-hs/native-cli/': the plan layer
-- below is the only additional step between routing and serving.
--
-- * 'planUnifiedDriver' folds every argv through 'routeUnifiedDriver'
--   and then validates compiler jobs through
--   'UnifiedBackend.validateBackendSelection': daemon shapes answer
--   'Right (PlanServeDaemon mode)' (served in-process by the linked
--   daemon implementation, never through an external binary),
--   clean compiler argv answers 'Right (PlanCompileJob job)'
--   carrying the resolved job, and mixed shapes, backend conflicts,
--   and capability violations ('-fno-code' beside an explicitly
--   selected emission leg) answer 'Left' with the refusal text.
-- * 'renderDriverPlan' renders one deterministic line per plan from
--   the shared registry only ('backendFlag',
--   'describeBackendTarget'): entrypoints log the plan and serve it
--   without matching flag spellings ad hoc.
-- * Agreement: a 'Right' plan implies the same 'routeUnifiedDriver'
--   payload ('PlanServeDaemon' the same mode, 'PlanCompileJob' the
--   same job); a 'Left' plan carries either the routing refusal or
--   the capability diagnostic. The legacy 'classifyUnifiedArgs' fold
--   and 'routeUnifiedDriver' keep their Phase-A/B2 contracts
--   byte-for-byte; only the new plan layer can refuse
--   @-fno-code@-with-explicit-leg shapes that routing accepts.
--
-- The layer performs no process delegation and reads no files:
-- selection, validation, and rendering stay pure and total.

-- | Classified unified-driver execution plan: the executable reading
-- of a routed action. 'PlanServeDaemon' is served in-process by the
-- linked daemon implementation; 'PlanCompileJob' is compiled
-- in-process through the resolved backend leg. Refusals carry no
-- plan: 'planUnifiedDriver' answers 'Left' with the diagnostic and
-- the caller renders it to stderr and exits nonzero.
-- See Note [Unified driver end-to-end].
data UnifiedDriverPlan
  = PlanServeDaemon DaemonMode
  | PlanCompileJob CompilerJob
  deriving (Eq, Show)

-- | Route raw unified-@ghc@ argv to its execution plan. Daemon-shaped
-- argv answers 'Right (PlanServeDaemon mode)'; clean compiler argv
-- answers 'Right (PlanCompileJob job)' with the job resolved by
-- 'compilerJobOf' and validated by 'validateBackendSelection';
-- mixed shapes, backend conflicts, and capability violations answer
-- 'Left' with the refusal text. Total: no shape throws and no
-- refusal exits here; the caller renders refusals to stderr and
-- exits nonzero. Bundle legs are planned one by one through this
-- function. See Note [Unified driver leg plans].
-- See Note [Unified driver end-to-end].
planUnifiedDriver :: [String] -> Either String UnifiedDriverPlan
planUnifiedDriver args = case routeUnifiedDriver args of
  ServeDaemon mode -> Right (PlanServeDaemon mode)
  RefuseDriver refusal -> Left refusal
  RunCompilerJob job -> case validateBackendSelection (cjBackend job) (cjArgv job) of
    Left refusal -> Left refusal
    Right _resolved -> Right (PlanCompileJob job)

-- Note [Unified driver leg plans]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @--and@ bundle is a list of ordinary compiler argvs (one per leg).
-- 'planUnifiedLegs' plans every leg through 'planUnifiedDriver', so a
-- leg is accepted or refused exactly as the single-leg path would, and
-- adds only the bundle-level rules: at least one leg, no empty leg
-- (dropping it would silently build fewer targets than asked), and no
-- daemon leg (a daemon surface has nothing to compile or cache). The
-- first refusing leg decides the diagnostic, in leg order. The
-- separator itself is split elsewhere; this layer sees legs only.
-- Pure and total: no process delegation and no file reads.

-- | Plan every leg of a bundle. See Note [Unified driver leg plans].
planUnifiedLegs :: [[String]] -> Either String [UnifiedDriverPlan]
planUnifiedLegs [] = Left "bundle: no legs"
planUnifiedLegs legs = traverse one legs
  where
    one :: [String] -> Either String UnifiedDriverPlan
    one [] = Left "bundle: empty leg"
    one leg = case planUnifiedDriver leg of
      Left refusal -> Left refusal
      Right (PlanServeDaemon _mode) -> Left "bundle: daemon leg in bundle"
      Right plan -> Right plan

-- | Render one deterministic plan line from the shared registry:
-- the daemon mode token for serve plans, the selected flag and its
-- object format for compile plans. Total: every plan answers.
-- See Note [Unified driver end-to-end].
renderDriverPlan :: UnifiedDriverPlan -> String
renderDriverPlan plan = case plan of
  PlanServeDaemon mode -> "serve " ++ renderServeMode mode ++ " in-process"
  PlanCompileJob job ->
    "compile " ++ backendFlag (cjBackend job)
      ++ " (" ++ btObjectFormat (describeBackendTarget (cjBackend job)) ++ ")"

-- Note [W199 Unified CLI Hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B1 gives compiler argv one fail-closed target entry point:
-- 'validateCompileTarget' classifies argv strictly (daemon surfaces
-- and mixed shapes refuse there), resolves the surviving compiler
-- argv through 'compilerJobOf', and then enforces the capability
-- edge through 'validateBackendSelection', so backend conflicts,
-- @-fno-code@-with-explicit-leg shapes, and invalid targets all
-- refuse with the canonical diagnostic instead of reaching a leg.
-- Total: no shape throws and no refusal exits here; the caller
-- renders refusals to stderr and exits nonzero.

-- | Resolve compiler argv to its backend leg fail-closed: daemon
-- surfaces refuse (they are served, never compiled), mixed shapes
-- refuse with the classifier diagnostic, backend conflicts name
-- both spellings, and @-fno-code@ beside an explicitly selected leg
-- refuses on the capability edge. Total.
-- See Note [W199 Unified CLI Hardening].
validateCompileTarget :: [String] -> Either String UnifiedBackend
validateCompileTarget args = case classifyUnifiedEither args of
  Left refusal -> Left refusal
  Right (RunDaemon _mode) ->
    Left
      "target: daemon surface is not a compilation target (refusing rather than lowering a surface)"
  Right (RunCompiler argv) -> case compilerJobOf argv of
    Left conflict -> Left conflict
    Right job -> validateBackendSelection (cjBackend job) (cjArgv job)

-- | Daemon mode token for plan rendering: the mode flag, with
-- @--seed@ pairs preserved in order for @--mcp@. Total: every mode
-- answers.
-- See Note [Unified driver end-to-end].
renderServeMode :: DaemonMode -> String
renderServeMode mode = case mode of
  DaemonLsp -> "lsp"
  DaemonDap -> "dap"
  DaemonMcp [] -> "mcp"
  DaemonMcp seeds -> "mcp --seed " ++ unwords seeds
  DaemonVersion -> "version"
  DaemonHealth -> "health"
  DaemonSelfCheck -> "self-check"
