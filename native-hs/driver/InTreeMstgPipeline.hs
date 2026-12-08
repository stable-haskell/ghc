-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Driver-owned in-process execution of 'UnifiedDriverPlan'.
--
-- 'planUnifiedDriver' ('UnifiedCli') classifies argv; this module is the
-- only additional step between the plan and what entrypoints serve:
-- 'executionOf' folds every plan to its in-process 'DriverExecution',
-- 'renderDriverExecution' and 'describeDriverExecution' name that
-- execution deterministically from the shared registry only, and
-- 'runDriverExecution' carries it out without spawning any process,
-- reading any file, or touching the Python interpreter
-- (INV-COMP-006). Probes ('DaemonVersion', 'DaemonHealth',
-- 'DaemonSelfCheck') run to completion here and print the contract
-- bytes; resident modes ('DaemonLsp', 'DaemonDap', 'DaemonMcp') and
-- compile jobs resolve to their explicit in-process binding receipt,
-- served by the linked resident implementation and the linked backend
-- leg respectively. Phase B5 adds the next concrete compile stage on
-- top: 'verifyMstgForLeg' verifies real multi-module @.mstg@ inputs
-- per target leg (JVM/CLR/WasmGC/LLVM) with capability and
-- diagnostic handling, and 'compileMstgPlan' wires a planned compile
-- job to it; still no spawn and no file reads.
-- Phase B6 bridges that leg stage to checked emission receipts:
-- 'executeDriverPlan' re-validates the capability edge and verifies
-- the unit to a deterministic 'DriverEmission', 'verifyMstgOrder'
-- checks multi-module dependency ordering, and
-- 'executeDriverPlanOrdered' wires both; still no spawn and no file
-- reads.
-- Phase B7 links that ordered emission to a deterministic target
-- package receipt: 'verifyLinkManifest' checks the multi-module
-- dependency manifest against the home roster plus the boot-archive
-- roster (edges resolve to home-before-dependent or to boot, nothing
-- dangles, home never shadows boot), 'linkDriverEmission' binds a
-- verified 'DriverEmission' to its deterministic package receipt, and
-- 'linkDriverPlanOrdered' wires emission, ordering, and linking;
-- still no spawn and no file reads.
-- Phase B8 assembles that linked package into a checked
-- executable/archive receipt ('assembleDriverPackage'), verifies a
-- multi-target cross-backend batch for @--target@ consistency across
-- every 'GHC.Driver.Backend' leg ('verifyTargetBatch'), and wraps
-- every refusal in a structured GHC-style diagnostic
-- ('linkWithDiag'); still no spawn and no file reads.
-- See Note [Unified driver checked emission].
-- See Note [Unified driver target linking].
-- See Note [Unified driver target assembly].
-- See Note [Unified driver in-process execution].
-- See Note [Unified driver MSTG leg verification].
module InTreeMstgPipeline
  ( DriverExecution (..)
  , executionOf
  , renderDriverExecution
  , describeDriverExecution
  , DriverExecOutcome (..)
  , runDriverExecution
  , runDriverPlan
  , SelfCheckItem (..)
  , driverSelfCheck
  , renderSelfCheck
  , MstgInput (..)
  , LegArtifact (..)
  , verifyMstgForLeg
  , compileMstgPlan
  , renderLegArtifact
  , mstgLegSelfCheck
  , DriverEmission (..)
  , executeDriverPlan
  , renderDriverEmission
  , verifyMstgOrder
  , executeDriverPlanOrdered
  , driverEmitSelfCheck
  , LinkReceipt (..)
  , verifyLinkManifest
  , linkDriverEmission
  , linkPackageName
  , renderLinkReceipt
  , linkDriverPlanOrdered
  , driverLinkSelfCheck
  , DiagSeverity (..)
  , DriverDiag (..)
  , renderDriverDiag
  , asDriverDiag
  , linkWithDiag
  , TargetEntry (..)
  , verifyTargetBatch
  , renderTargetBatch
  , ExeReceipt (..)
  , assembleDriverPackage
  , renderExeReceipt
  , driverAssembleSelfCheck
  , expectedLegAbi
  , checkLegAbi
  , checkDriverEpoch
  ) where

import Data.Char (isHexDigit)
import Data.Either (isLeft, isRight)
import GHC.Driver.Daemon
  ( DaemonMode (..)
  , daemonUsage
  , ghcdHealth
  , ghcdVersion
  )
import UnifiedBackend
  ( BackendCapability (CapInProcessLowering)
  , UnifiedBackend (..)
  , allBackends
  , backendCapabilityName
  , backendFlag
  , backendName
  , btObjectFormat
  , defaultBackend
  , describeBackendTarget
  , emissionCapabilityOf
  , selectBackend
  , supportsCapability
  , validateBackendSelection
  )
import UnifiedCli
  ( CompilerJob (..)
  , UnifiedDriverAction (..)
  , UnifiedDriverPlan (..)
  , planUnifiedDriver
  , renderDriverPlan
  , renderServeMode
  , routeUnifiedDriver
  , unifiedUsage
  , unifiedVersion
  )

-- Note [Unified driver in-process execution]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B4 executes 'UnifiedDriverPlan' end to end inside
-- 'native-hs/driver/' without touching 'native-hs/ghcd/',
-- 'native-hs/codegen/' or 'native-hs/native-cli/'. 'executionOf' folds
-- every plan to its in-process 'DriverExecution': probe plans
-- ('DaemonVersion', 'DaemonHealth', 'DaemonSelfCheck') answer
-- 'ExecuteProbe' and run to completion in this process via
-- 'runDriverExecution' (the contract identity bytes for version and
-- health, the 'driverSelfCheck' receipt for self-check); resident
-- plans ('DaemonLsp', 'DaemonDap', 'DaemonMcp') answer 'ServeResident'
-- and compile plans answer 'LowerLeg', each carrying the resolved
-- mode or job whose loop and lowering live in the linked unified
-- binary. 'renderDriverExecution' names one deterministic line per
-- execution from the shared registry only ('backendFlag',
-- 'describeBackendTarget', 'emissionCapabilityOf',
-- 'backendCapabilityName', 'renderServeMode'); entrypoints log the
-- execution beside the plan without matching flag spellings ad hoc.
--
-- Agreement: 'executionOf' is total over the plan type, and
-- 'describeDriverExecution' renders the execution of the plan
-- 'planUnifiedDriver' resolves (or the same refusal text where the
-- plan fold refuses), so the execution line and the plan line can
-- never disagree. The fold performs no process delegation and reads
-- no files: selection, validation, rendering, and the self-check
-- rows stay pure; only 'runDriverExecution' performs 'IO', and only
-- to print probe bytes and receipts on stdout.

-- | How one execution plan runs in this process: probes run to
-- completion here, resident modes bind to the linked resident
-- implementation, and compile jobs bind to the selected leg.
-- See Note [Unified driver in-process execution].
data DriverExecution
  = ExecuteProbe DaemonMode
  | ServeResident DaemonMode
  | LowerLeg CompilerJob
  deriving (Eq, Show)

-- | Fold one execution plan to its in-process execution: probe modes
-- run here, resident modes bind to the linked resident, and compile
-- jobs bind to the selected leg. Total: every plan answers.
-- See Note [Unified driver in-process execution].
executionOf :: UnifiedDriverPlan -> DriverExecution
executionOf plan = case plan of
  PlanServeDaemon DaemonVersion -> ExecuteProbe DaemonVersion
  PlanServeDaemon DaemonHealth -> ExecuteProbe DaemonHealth
  PlanServeDaemon DaemonSelfCheck -> ExecuteProbe DaemonSelfCheck
  PlanServeDaemon DaemonLsp -> ServeResident DaemonLsp
  PlanServeDaemon DaemonDap -> ServeResident DaemonDap
  PlanServeDaemon (DaemonMcp seeds) -> ServeResident (DaemonMcp seeds)
  PlanCompileJob job -> LowerLeg job

-- | Render one deterministic execution line from the shared registry:
-- the probe token for probes, the resident mode for serve bindings,
-- and the selected flag, object format, and emission capability for
-- compile bindings. Total: every execution answers.
-- See Note [Unified driver in-process execution].
renderDriverExecution :: DriverExecution -> String
renderDriverExecution exec = case exec of
  ExecuteProbe mode -> "exec: probe " ++ renderServeMode mode ++ " in-process"
  ServeResident mode -> "exec: serve " ++ renderServeMode mode ++ " in-process (linked resident)"
  LowerLeg job ->
    "exec: compile " ++ backendFlag (cjBackend job)
      ++ " (" ++ btObjectFormat (describeBackendTarget (cjBackend job)) ++ ")"
      ++ " [" ++ backendCapabilityName (emissionCapabilityOf (cjBackend job)) ++ "] in-process"

-- | One-line execution bridge for entrypoint diagnostics: the
-- execution line of the plan 'planUnifiedDriver' resolves for argv,
-- or the refusal carrying the same text the plan fold refuses with.
-- Total: no shape throws and no refusal exits here; the caller
-- renders the line and exits nonzero on refusals.
-- See Note [Unified driver in-process execution].
describeDriverExecution :: [String] -> String
describeDriverExecution args = case planUnifiedDriver args of
  Left refusal -> "exec: refuse: " ++ refusal
  Right plan -> renderDriverExecution (executionOf plan)

-- | Outcome of executing one execution plan in this process: the
-- printed bytes for probes that ran to completion, or the
-- deterministic binding receipt for resident and compile bindings,
-- which perform no spawn.
-- See Note [Unified driver in-process execution].
data DriverExecOutcome
  = ExecPrinted String
  | ExecBound String
  deriving (Eq, Show)

-- | Carry out one execution plan in-process: probes print their
-- contract bytes (version, health) or the offline self-check receipt
-- on stdout; resident and compile bindings return their
-- deterministic receipt without spawning any process or reading any
-- file. A hand-built 'ExecuteProbe' around a resident mode falls
-- back to its binding receipt; probes are version, health, and
-- self-check only.
-- See Note [Unified driver in-process execution].
runDriverExecution :: DriverExecution -> IO DriverExecOutcome
runDriverExecution exec = case exec of
  ExecuteProbe DaemonVersion -> emit ghcdVersion
  ExecuteProbe DaemonHealth -> emit ghcdHealth
  ExecuteProbe DaemonSelfCheck -> do
    let rows = renderSelfCheck driverSelfCheck
    mapM_ putStrLn rows
    return (ExecPrinted (unlines rows))
  ExecuteProbe DaemonLsp -> resident DaemonLsp
  ExecuteProbe DaemonDap -> resident DaemonDap
  ExecuteProbe (DaemonMcp seeds) -> resident (DaemonMcp seeds)
  ServeResident _mode -> bound
  LowerLeg _job -> bound
  where
    emit :: String -> IO DriverExecOutcome
    emit line = do
      putStrLn line
      return (ExecPrinted line)
    bound :: IO DriverExecOutcome
    bound = return (ExecBound (renderDriverExecution exec))
    resident :: DaemonMode -> IO DriverExecOutcome
    resident mode = return (ExecBound (renderDriverExecution (ServeResident mode)))

-- | Carry out one execution plan in-process: 'executionOf' the plan,
-- then 'runDriverExecution'. Total over plans; only probe 'IO'
-- prints.
-- See Note [Unified driver in-process execution].
runDriverPlan :: UnifiedDriverPlan -> IO DriverExecOutcome
runDriverPlan plan = runDriverExecution (executionOf plan)

-- | One named offline self-check row: the check name and whether its
-- pure predicate holds. No surface starts and no file is read.
-- See Note [Unified driver in-process execution].
data SelfCheckItem = SelfCheckItem
  { sciName :: !String
  , sciPassed :: !Bool
  } deriving (Eq, Show)

-- | Whether the plan fold and the routing fold agree on one argv
-- sample: serve plans carry the same mode, compile plans the same
-- job, and refusals carry the same text (or the capability refusal
-- where routing admits a @-fno-code@-with-explicit-leg shape the
-- plan fold refuses).
-- See Note [Unified driver in-process execution].
planAgrees :: [String] -> Bool
planAgrees args = case (planUnifiedDriver args, routeUnifiedDriver args) of
  (Right (PlanServeDaemon mode1), ServeDaemon mode2) -> mode1 == mode2
  (Right (PlanCompileJob (CompilerJob backend1 argv1)), RunCompilerJob (CompilerJob backend2 argv2)) ->
    backend1 == backend2 && argv1 == argv2
  (Left refusal1, RefuseDriver refusal2) -> refusal1 == refusal2
  (Left _refusal, RunCompilerJob _job) -> True
  _otherwise -> False

-- | Driver-owned deterministic offline self-check over the pure
-- registry: identity bytes, the default leg, fail-closed conflicts,
-- plan/routing agreement, per-leg in-process lowering, and plan
-- rendering. Every row is pure and total; the receipt names pass
-- counts. No surface starts, no process spawns, no file reads.
-- See Note [Unified driver in-process execution].
driverSelfCheck :: [SelfCheckItem]
driverSelfCheck =
  [ SelfCheckItem "version-identity" (unifiedVersion == ghcdVersion)
  , SelfCheckItem "usage-identity" (unifiedUsage == daemonUsage)
  , SelfCheckItem "health-bytes" (ghcdHealth == "ghcd health: ok (lsp dap mcp)")
  , SelfCheckItem "default-leg-jvm" (selectBackend [] == Right defaultBackend)
  , SelfCheckItem "conflict-closed"
      (selectBackend ["-fjvm", "-fllvm"] == Left "conflicting backends: -fjvm and -fllvm")
  , SelfCheckItem "plan-route-agreement"
      (all planAgrees
        [ ["--lsp"], ["--dap"], ["--mcp", "--seed", "A.hs"], ["--version"]
        , ["--health"], ["--self-check"], ["--make", "Foo.hs"], []
        , ["-O2", "--version"], ["-fjvm", "-fllvm"], ["--daemon"]
        , ["-fno-code", "-fjvm"], ["-fno-code", "Foo.hs"]
        ])
  , SelfCheckItem "legs-lower-in-process"
      (all (\backend -> supportsCapability backend CapInProcessLowering
        && supportsCapability backend (emissionCapabilityOf backend)) allBackends)
  , SelfCheckItem "render-serve-lsp"
      (renderDriverPlan (PlanServeDaemon DaemonLsp) == "serve lsp in-process")
  , SelfCheckItem "exec-describe-agreement"
      (all (\args -> case planUnifiedDriver args of
          Left refusal -> describeDriverExecution args == "exec: refuse: " ++ refusal
          Right plan -> describeDriverExecution args == renderDriverExecution (executionOf plan))
        [["--lsp"], ["-fclr", "Foo.hs"], ["-fjvm", "-fllvm"], ["--daemon"], []])
  , SelfCheckItem "nocode-clr-refuses"
      (isLeft (planUnifiedDriver ["-fno-code", "-fclr", "Foo.hs"]))
  ]

-- | Render one deterministic receipt line per self-check row.
-- Total: every row answers.
-- See Note [Unified driver in-process execution].
renderSelfCheck :: [SelfCheckItem] -> [String]
renderSelfCheck items =
  ["self-check: " ++ sciName item ++ " " ++ (if sciPassed item then "ok" else "FAIL") | item <- items]

-- Note [Unified driver MSTG leg verification]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B5 wires the next concrete in-process backend compile/emit
-- stage inside 'native-hs/driver/' without touching
-- 'native-hs/ghcd/', 'native-hs/codegen/' or 'native-hs/native-cli/'.
-- 'MstgInput' models one real @.mstg@ home module (its module name
-- plus its top-level declaration names); 'verifyMstgForLeg' verifies
-- a multi-module unit per target leg (JVM/CLR/WasmGC/LLVM) and answers
-- either the deterministic 'LegArtifact' (selected flag, emission
-- capability, object format, module roster, declaration count, and a
-- deterministic byte estimate) or a fail-closed diagnostic naming the
-- offending module or declaration. 'compileMstgPlan' wires a planned
-- compile job ('PlanCompileJob') to its leg and refuses serve plans
-- (no compilation to verify) with the same deterministic shape.
-- Capability handling is explicit: a leg verifies only when it serves
-- 'CapInProcessLowering'; every current leg does, so the check admits
-- all five legs today and refuses structurally if a future leg ever
-- drops the capability. The fold is pure and total, performs no
-- process delegation, and reads no files.

-- | One real @.mstg@ home module input: its module name plus its
-- top-level declaration names in source order.
-- See Note [Unified driver MSTG leg verification].
data MstgInput = MstgInput
  { miModule :: !String
  , miDecls :: ![String]
  } deriving (Eq, Show)

-- | Deterministic verified leg artifact for one multi-module unit:
-- the leg, the module roster in input order, the total declaration
-- count, the object format and emission capability from the shared
-- registry, and a deterministic byte estimate.
-- See Note [Unified driver MSTG leg verification].
data LegArtifact = LegArtifact
  { laBackend :: !UnifiedBackend
  , laModules :: ![String]
  , laDecls :: !Int
  , laObjectFormat :: !String
  , laCapability :: !String
  , laBytes :: !Int
  } deriving (Eq, Show)

-- | First duplicated element of a list, if any. Total.
-- See Note [Unified driver MSTG leg verification].
findDuplicate :: Eq a => [a] -> Maybe a
findDuplicate [] = Nothing
findDuplicate (x : xs)
  | x `elem` xs = Just x
  | otherwise = findDuplicate xs

-- | Deterministic byte estimate for one multi-module unit: every
-- module name plus every declaration name contributes its length.
-- The folds are strict 'Data.List.foldl'' sums (qualified spelling,
-- so GHC 9.8.4 and 9.14 agree). Total.
-- See Note [Unified driver MSTG leg verification].
mstgInputBytes :: [MstgInput] -> Int
mstgInputBytes = goInputs 0
  where
    goInputs :: Int -> [MstgInput] -> Int
    goInputs acc [] = acc
    goInputs acc (input : rest) =
      let acc' = acc + length (miModule input) + goLens 0 (map length (miDecls input))
      in acc' `seq` goInputs acc' rest
    goLens :: Int -> [Int] -> Int
    goLens acc [] = acc
    goLens acc (n : ns) =
      let acc' = acc + n
      in acc' `seq` goLens acc' ns

-- | First module carrying a within-module duplicate declaration, if
-- any: the module name and the duplicated declaration. Total.
-- See Note [Unified driver MSTG leg verification].
findModuleDupDecl :: [MstgInput] -> Maybe (String, String)
findModuleDupDecl [] = Nothing
findModuleDupDecl (input : rest) = case findDuplicate (miDecls input) of
  Just decl -> Just (miModule input, decl)
  Nothing -> findModuleDupDecl rest

-- | First declaration defined in two distinct modules, if any: the
-- declaration plus both module names in input order. Total.
-- See Note [Unified driver MSTG leg verification].
findCrossModuleDupDecl :: [MstgInput] -> Maybe (String, String, String)
findCrossModuleDupDecl inputs = go pairs
  where
    pairs :: [(String, String)]
    pairs = [(decl, miModule input) | input <- inputs, decl <- miDecls input]
    go :: [(String, String)] -> Maybe (String, String, String)
    go [] = Nothing
    go ((decl, modName) : rest) = case [m | (d, m) <- rest, d == decl, m /= modName] of
      (modOther : _) -> Just (decl, modName, modOther)
      [] -> go rest

-- | Verify one multi-module @.mstg@ unit for one target leg: the
-- capability gate first, then the fail-closed input diagnostics (no
-- inputs, empty module names, declaration-free modules, empty
-- declarations, duplicate modules, duplicate declarations within and
-- across modules), else the deterministic leg artifact. Total: every
-- leg and every input shape answers; no spawn and no file reads.
-- See Note [Unified driver MSTG leg verification].
verifyMstgForLeg :: UnifiedBackend -> [MstgInput] -> Either String LegArtifact
verifyMstgForLeg backend inputs
  | not (supportsCapability backend CapInProcessLowering) =
      Left ("mstg: leg " ++ backendFlag backend ++ " lacks in-process lowering (want capability in-process-lowering)")
  | null inputs = Left "mstg: no input modules"
  | any (null . miModule) inputs = Left "mstg: module with empty name"
  | otherwise = case [miModule input | input <- inputs, null (miDecls input)] of
      (modName : _) -> Left ("mstg: module " ++ modName ++ " has no declarations")
      [] -> case [miModule input | input <- inputs, any null (miDecls input)] of
        (modName : _) -> Left ("mstg: module " ++ modName ++ " has an empty declaration")
        [] -> case findDuplicate (map miModule inputs) of
          Just modName -> Left ("mstg: duplicate module " ++ modName)
          Nothing -> case findModuleDupDecl inputs of
            Just (modName, decl) -> Left ("mstg: duplicate declaration " ++ decl ++ " in module " ++ modName)
            Nothing -> case findCrossModuleDupDecl inputs of
              Just (decl, modA, modB) -> Left ("mstg: duplicate declaration " ++ decl ++ " in modules " ++ modA ++ " and " ++ modB)
              Nothing -> Right LegArtifact
                { laBackend = backend
                , laModules = map miModule inputs
                , laDecls = sum (map (length . miDecls) inputs)
                , laObjectFormat = btObjectFormat (describeBackendTarget backend)
                , laCapability = backendCapabilityName (emissionCapabilityOf backend)
                , laBytes = mstgInputBytes inputs
                }

-- | Wire one execution plan to the leg stage: a planned compile job
-- verifies its inputs through its own leg; a serve plan refuses
-- (no compilation to verify). Total.
-- See Note [Unified driver MSTG leg verification].
compileMstgPlan :: UnifiedDriverPlan -> [MstgInput] -> Either String LegArtifact
compileMstgPlan plan inputs = case plan of
  PlanCompileJob job -> verifyMstgForLeg (cjBackend job) inputs
  PlanServeDaemon mode ->
    Left ("mstg: plan serves " ++ renderServeMode mode ++ " in-process; no compilation to verify")

-- | Render one deterministic leg artifact line from the shared
-- registry only: the selected flag, emission capability, module and
-- declaration counts, byte estimate, and object format. Total.
-- See Note [Unified driver MSTG leg verification].
renderLegArtifact :: LegArtifact -> String
renderLegArtifact artifact =
  "leg: " ++ backendFlag (laBackend artifact)
    ++ " [" ++ laCapability artifact ++ "]"
    ++ " modules=" ++ show (length (laModules artifact))
    ++ " decls=" ++ show (laDecls artifact)
    ++ " bytes=" ++ show (laBytes artifact)
    ++ " (" ++ laObjectFormat artifact ++ ")"

-- | Driver-owned offline self-check for the leg stage: every leg
-- verifies the shared two-module sample, the JVM artifact carries the
-- registry object format and capability, rendering is byte-exact,
-- the plan fold wires compile jobs to their leg and refuses serve
-- plans, and every malformed shape refuses. Every row is pure and
-- total; no surface starts, no process spawns, no file reads.
-- See Note [Unified driver MSTG leg verification].
mstgLegSelfCheck :: [SelfCheckItem]
mstgLegSelfCheck =
  [ SelfCheckItem "legs-verify-sample"
      (all (\backend -> isRight (verifyMstgForLeg backend sampleTwo)) allBackends)
  , SelfCheckItem "artifact-fields-jvm"
      (verifyMstgForLeg BackendJvm sampleTwo
        == Right (LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14))
  , SelfCheckItem "render-leg-jvm"
      (renderLegArtifact (LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14)
        == "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)")
  , SelfCheckItem "plan-wires-leg"
      (compileMstgPlan (PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])) sampleTwo
        == verifyMstgForLeg BackendClr sampleTwo)
  , SelfCheckItem "plan-serve-refuses"
      (isLeft (compileMstgPlan (PlanServeDaemon DaemonLsp) sampleTwo))
  , SelfCheckItem "empty-inputs-refuse"
      (verifyMstgForLeg BackendJvm [] == Left "mstg: no input modules")
  , SelfCheckItem "duplicate-module-refuses"
      (isLeft (verifyMstgForLeg BackendJvm [MstgInput "LibA" ["f"], MstgInput "LibA" ["g"]]))
  , SelfCheckItem "duplicate-decl-refuses"
      (isLeft (verifyMstgForLeg BackendJvm [MstgInput "LibA" ["f"], MstgInput "Main" ["f"]]))
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]

-- Note [Unified driver checked emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B6 bridges the Phase-B5 leg stage to checked emission
-- receipts inside 'native-hs/driver/' without touching
-- 'native-hs/ghcd/', 'native-hs/codegen/' or 'native-hs/native-cli/'.
-- 'executeDriverPlan' re-validates a planned compile job through
-- 'validateBackendSelection' (so a hand-built job carrying @-fno-code@
-- beside an explicitly selected leg refuses with the canonical
-- capability diagnostic even where the plan fold already refuses the
-- same argv), verifies the @.mstg@ unit through 'verifyMstgForLeg'
-- with its canonical diagnostics, and answers the deterministic
-- 'DriverEmission' (the verified 'LegArtifact' plus its
-- 'renderLegArtifact' receipt line); serve plans refuse with the same
-- text 'compileMstgPlan' carries. 'verifyMstgOrder' checks
-- multi-module dependency ordering in-process: dependency edges name
-- known modules only, no module imports itself, and the input roster
-- lists every dependency before its dependent, answering the ordered
-- roster or a fail-closed diagnostic naming the offender.
-- 'executeDriverPlanOrdered' wires both stages: emission first, then
-- the order check. The folds are pure and total, perform no process
-- delegation, and read no files.

-- | Checked in-process emission for one planned compilation: the
-- verified leg artifact plus its deterministic receipt line.
-- See Note [Unified driver checked emission].
data DriverEmission = DriverEmission
  { deArtifact :: !LegArtifact
  , deReceipt :: !String
  } deriving (Eq, Show)

-- | Render one deterministic emission receipt line: the
-- 'renderLegArtifact' line of the verified artifact. Total.
-- See Note [Unified driver checked emission].
renderDriverEmission :: DriverEmission -> String
renderDriverEmission = deReceipt

-- | Bridge one execution plan to its checked emission receipt: a
-- planned compile job re-validates its capability edge and verifies
-- its @.mstg@ unit through its own leg; a serve plan refuses (no
-- compilation to emit). Total: every plan and every input shape
-- answers; no spawn and no file reads.
-- See Note [Unified driver checked emission].
executeDriverPlan :: UnifiedDriverPlan -> [MstgInput] -> Either String DriverEmission
executeDriverPlan plan inputs = case plan of
  PlanServeDaemon mode ->
    Left ("mstg: plan serves " ++ renderServeMode mode ++ " in-process; no compilation to verify")
  PlanCompileJob job -> case validateBackendSelection (cjBackend job) (cjArgv job) of
    Left refusal -> Left refusal
    Right _resolved -> case verifyMstgForLeg (cjBackend job) inputs of
      Left err -> Left err
      Right artifact -> Right (DriverEmission artifact (renderLegArtifact artifact))

-- | Position of one module name in a roster: its index, or the roster
-- length when absent (callers establish membership first, so a hit is
-- exact). Total.
-- See Note [Unified driver checked emission].
indexOfRoster :: String -> [String] -> Int
indexOfRoster wanted = go 0
  where
    go :: Int -> [String] -> Int
    go found [] = found
    go found (entry : rest)
      | wanted == entry = found
      | otherwise = go (found + 1) rest

-- | Verify multi-module dependency ordering in-process: duplicate
-- modules refuse with the canonical leg diagnostic, edges for unknown
-- modules refuse, imports of unknown modules or of the importing
-- module itself refuse, and a module ordered before its own
-- dependency refuses; otherwise the input roster answers in order.
-- Total: every roster and every edge shape answers; no spawn and no
-- file reads.
-- See Note [Unified driver checked emission].
verifyMstgOrder :: [MstgInput] -> [(String, [String])] -> Either String [String]
verifyMstgOrder inputs deps = case findDuplicate (map miModule inputs) of
  Just modName -> Left ("mstg: duplicate module " ++ modName)
  Nothing -> checkEdges deps
  where
    roster :: [String]
    roster = map miModule inputs
    checkEdges :: [(String, [String])] -> Either String [String]
    checkEdges [] = Right roster
    checkEdges ((modName, imports) : rest)
      | modName `notElem` roster = Left ("mstg: dependency edge for unknown module " ++ modName)
      | otherwise = case checkImports modName imports of
          Left err -> Left err
          Right _ok -> checkEdges rest
    checkImports :: String -> [String] -> Either String ()
    checkImports _ [] = Right ()
    checkImports modName (dep : depsLeft)
      | dep == modName = Left ("mstg: module " ++ modName ++ " imports itself")
      | dep `notElem` roster = Left ("mstg: module " ++ modName ++ " imports unknown module " ++ dep)
      | indexOfRoster dep roster < indexOfRoster modName roster = checkImports modName depsLeft
      | otherwise = Left ("mstg: module " ++ modName ++ " precedes its dependency " ++ dep)

-- | Bridge one execution plan to its checked, correctly ordered
-- emission receipt: the emission stage first, then the dependency
-- order check over the same unit. Total.
-- See Note [Unified driver checked emission].
executeDriverPlanOrdered :: UnifiedDriverPlan -> [MstgInput] -> [(String, [String])] -> Either String DriverEmission
executeDriverPlanOrdered plan inputs deps = case executeDriverPlan plan inputs of
  Left err -> Left err
  Right emission -> case verifyMstgOrder inputs deps of
    Left err -> Left err
    Right _roster -> Right emission

-- | Driver-owned offline self-check for the checked emission stage:
-- emission receipts per leg, the capability refusal edge on
-- hand-built jobs, agreement with the leg stage, serve-plan refusal,
-- malformed-input refusal, and dependency ordering coverage. Every
-- row is pure and total; no surface starts, no process spawns, no
-- file reads.
-- See Note [Unified driver checked emission].
driverEmitSelfCheck :: [SelfCheckItem]
driverEmitSelfCheck =
  [ SelfCheckItem "emit-jvm-sample" (executeDriverPlan jvmJob sampleTwo == Right (DriverEmission jvmArtifact (renderLegArtifact jvmArtifact)))
  , SelfCheckItem "emit-clr-sample" (executeDriverPlan clrJob sampleTwo == Right (DriverEmission clrArtifact (renderLegArtifact clrArtifact)))
  , SelfCheckItem "emit-matches-leg-artifact" (fmap deArtifact (executeDriverPlan jvmJob sampleTwo) == compileMstgPlan jvmJob sampleTwo)
  , SelfCheckItem "emit-receipt-renders" (fmap renderDriverEmission (executeDriverPlan jvmJob sampleTwo) == Right "leg: -fjvm [jvm-bytecode] modules=2 decls=3 bytes=14 (JVM bytecode in .jar)")
  , SelfCheckItem "emit-serve-refuses" (isLeft (executeDriverPlan (PlanServeDaemon DaemonLsp) sampleTwo))
  , SelfCheckItem "emit-nocode-capability-refuses" (executeDriverPlan nocodeJob sampleTwo == Left nocodeRefusal)
  , SelfCheckItem "emit-malformed-refuses" (executeDriverPlan jvmJob [] == Left "mstg: no input modules")
  , SelfCheckItem "order-admits-sorted" (verifyMstgOrder sampleThree [("Main", ["LibB"]), ("LibB", ["LibA"])] == Right ["LibA", "LibB", "Main"])
  , SelfCheckItem "order-refuses-reversed" (verifyMstgOrder sampleReversed [("Main", ["LibA"])] == Left "mstg: module Main precedes its dependency LibA")
  , SelfCheckItem "order-refuses-unknown" (verifyMstgOrder sampleTwo [("Main", ["LibZ"])] == Left "mstg: module Main imports unknown module LibZ")
  , SelfCheckItem "order-refuses-self" (verifyMstgOrder sampleTwo [("Main", ["Main"])] == Left "mstg: module Main imports itself")
  , SelfCheckItem "ordered-emit-admits" (isRight (executeDriverPlanOrdered jvmThreeJob sampleThree [("Main", ["LibB"]), ("LibB", ["LibA"])]))
  , SelfCheckItem "ordered-emit-refuses-order" (isLeft (executeDriverPlanOrdered jvmThreeJob sampleThree [("LibA", ["Main"])]))
  , SelfCheckItem "ordered-emit-refuses-emission" (executeDriverPlanOrdered jvmJob [] [] == Left "mstg: no input modules")
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    sampleThree :: [MstgInput]
    sampleThree =
      [MstgInput "LibA" ["f"], MstgInput "LibB" ["g", "h"], MstgInput "Main" ["main"]]
    sampleReversed :: [MstgInput]
    sampleReversed = [MstgInput "Main" ["main"], MstgInput "LibA" ["f"]]
    jvmJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    jvmArtifact :: LegArtifact
    jvmArtifact = LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14
    clrJob :: UnifiedDriverPlan
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    clrArtifact :: LegArtifact
    clrArtifact = LegArtifact BackendClr ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14
    nocodeJob :: UnifiedDriverPlan
    nocodeJob = PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])
    nocodeRefusal :: String
    nocodeRefusal = "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"
    jvmThreeJob :: UnifiedDriverPlan
    jvmThreeJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs", "Bar.hs"])

-- Note [Unified driver target linking]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B7 links the Phase-B6 ordered emission to a deterministic
-- target package receipt inside 'native-hs/driver/' without touching
-- 'native-hs/ghcd/', 'native-hs/codegen/' or 'native-hs/native-cli/'.
-- 'verifyLinkManifest' checks the multi-module dependency manifest
-- against the home roster (the @.mstg@ input modules) plus the
-- boot-archive roster (already-linked units such as the Prelude):
-- duplicate and empty home modules refuse with the canonical leg
-- diagnostics, boot modules refuse on empty names and duplicates,
-- home modules never shadow boot modules, edges name known home
-- modules only, no module imports itself, a dependency resolves
-- either to a boot module or to a home module ordered before its
-- dependent, and otherwise the input roster answers in order.
-- 'linkDriverEmission' binds a verified 'DriverEmission' to its
-- deterministic 'LinkReceipt' (selected flag, emission capability,
-- home and boot counts, package file name, and object format, all
-- from the shared registry), refusing when the caller-supplied
-- roster does not match the emission artifact roster.
-- 'linkDriverPlanOrdered' wires all three stages: emission first,
-- then the manifest check, then the package receipt. The folds are
-- pure and total, perform no process delegation, and read no files.

-- | Deterministic linked target package receipt for one ordered
-- emission: the verified emission, the home roster, the boot-archive
-- roster, the deterministic package file name, and the receipt line.
-- See Note [Unified driver target linking].
data LinkReceipt = LinkReceipt
  { lrEmission :: !DriverEmission
  , lrHome :: ![String]
  , lrBoot :: ![String]
  , lrPackage :: !String
  , lrReceipt :: !String
  } deriving (Eq, Show)

-- | Package file extension for one leg, from the shared registry
-- only: archive legs name their archive, object legs their object.
-- Total: every leg answers.
-- See Note [Unified driver target linking].
linkPackageExt :: UnifiedBackend -> String
linkPackageExt backend = case backend of
  BackendJvm -> "jar"
  BackendClr -> "dll"
  BackendWasmGc -> "wasm"
  BackendAsm -> "o"
  BackendLlvm -> "o"

-- | Deterministic package file name for one leg: @target-<leg>-<home>m<boot>b.<ext>@.
-- Total: every leg and every roster shape answers.
-- See Note [Unified driver target linking].
linkPackageName :: UnifiedBackend -> [String] -> [String] -> String
linkPackageName backend home boot =
  "target-" ++ backendName backend
    ++ "-" ++ show (length home) ++ "m" ++ show (length boot) ++ "b."
    ++ linkPackageExt backend

-- | Verify the multi-module dependency manifest against the home
-- roster plus the boot-archive roster: canonical leg diagnostics for
-- duplicate or empty home modules, fail-closed link diagnostics for
-- empty or duplicate boot modules, home modules shadowing boot
-- modules, edges for unknown modules, self imports, imports of
-- unknown modules (neither home nor boot), and home dependencies
-- ordered at or after their dependent; otherwise the home roster
-- answers in order. Total: every roster and every edge shape
-- answers; no spawn and no file reads.
-- See Note [Unified driver target linking].
verifyLinkManifest :: [MstgInput] -> [(String, [String])] -> [String] -> Either String [String]
verifyLinkManifest inputs deps boot
  | any (null . miModule) inputs = Left "mstg: module with empty name"
  | otherwise = case [miModule input | input <- inputs, null (miDecls input)] of
      (modName : _) -> Left ("mstg: module " ++ modName ++ " has no declarations")
      [] -> case findDuplicate (map miModule inputs) of
        Just modName -> Left ("mstg: duplicate module " ++ modName)
        Nothing -> case [name | name <- boot, null name] of
          (_empty : _) -> Left "link: boot module with empty name"
          [] -> case findDuplicate boot of
            Just modName -> Left ("link: duplicate boot module " ++ modName)
            Nothing -> case [name | name <- roster, name `elem` boot] of
              (modName : _) -> Left ("link: module " ++ modName ++ " shadows boot module " ++ modName)
              [] -> checkEdges deps
  where
    roster :: [String]
    roster = map miModule inputs
    checkEdges :: [(String, [String])] -> Either String [String]
    checkEdges [] = Right roster
    checkEdges ((modName, imports) : rest)
      | modName `notElem` roster = Left ("link: dependency edge for unknown module " ++ modName)
      | otherwise = case checkImports modName imports of
          Left err -> Left err
          Right _ok -> checkEdges rest
    checkImports :: String -> [String] -> Either String ()
    checkImports _ [] = Right ()
    checkImports modName (dep : depsLeft)
      | dep == modName = Left ("link: module " ++ modName ++ " imports itself")
      | dep `elem` boot = checkImports modName depsLeft
      | dep `notElem` roster = Left ("link: module " ++ modName ++ " imports unknown module " ++ dep)
      | indexOfRoster dep roster < indexOfRoster modName roster = checkImports modName depsLeft
      | otherwise = Left ("link: module " ++ modName ++ " precedes its dependency " ++ dep)

-- | Bind one verified emission to its deterministic package receipt:
-- the caller-supplied home roster must match the emission artifact
-- roster exactly and the boot roster must carry no empty or
-- duplicate names; otherwise the deterministic 'LinkReceipt'
-- answers. Total: every emission and every roster shape answers; no
-- spawn and no file reads.
-- See Note [Unified driver target linking].
linkDriverEmission :: DriverEmission -> [String] -> [String] -> Either String LinkReceipt
linkDriverEmission emission home boot
  | home /= laModules (deArtifact emission) =
      Left ("link: roster does not match emission: " ++ show home)
  | any null boot = Left "link: boot module with empty name"
  | otherwise = case findDuplicate boot of
      Just modName -> Left ("link: duplicate boot module " ++ modName)
      Nothing -> case [name | name <- home, name `elem` boot] of
        (modName : _) -> Left ("link: module " ++ modName ++ " shadows boot module " ++ modName)
        [] -> Right LinkReceipt
          { lrEmission = emission
          , lrHome = home
          , lrBoot = boot
          , lrPackage = linkPackageName backend home boot
          , lrReceipt = renderLinkReceiptLine backend home boot capability objectFormat
          }
  where
    backend :: UnifiedBackend
    backend = laBackend (deArtifact emission)
    capability :: String
    capability = laCapability (deArtifact emission)
    objectFormat :: String
    objectFormat = laObjectFormat (deArtifact emission)

-- | Render one deterministic link receipt line from the shared
-- registry only: the selected flag, emission capability, package
-- file name, home and boot counts, and object format. Total.
-- See Note [Unified driver target linking].
renderLinkReceiptLine :: UnifiedBackend -> [String] -> [String] -> String -> String -> String
renderLinkReceiptLine backend home boot capability objectFormat =
  "link: " ++ backendFlag backend
    ++ " [" ++ capability ++ "]"
    ++ " package=" ++ linkPackageName backend home boot
    ++ " home=" ++ show (length home)
    ++ " boot=" ++ show (length boot)
    ++ " (" ++ objectFormat ++ ")"

-- | Render one deterministic link receipt line: the receipt carried
-- by the linked package. Total.
-- See Note [Unified driver target linking].
renderLinkReceipt :: LinkReceipt -> String
renderLinkReceipt = lrReceipt

-- | Bridge one execution plan to its linked target package receipt:
-- the ordered emission stage first, then the manifest check over the
-- same unit plus the boot-archive roster, then the package receipt.
-- Total: every plan and every input shape answers; no spawn and no
-- file reads.
-- See Note [Unified driver target linking].
linkDriverPlanOrdered :: UnifiedDriverPlan -> [MstgInput] -> [(String, [String])] -> [String] -> Either String LinkReceipt
linkDriverPlanOrdered plan inputs deps boot = case executeDriverPlanOrdered plan inputs deps of
  Left err -> Left err
  Right emission -> case verifyLinkManifest inputs deps boot of
    Left err -> Left err
    Right roster -> case linkDriverEmission emission roster boot of
      Left err -> Left err
      Right receipt -> Right receipt

-- | Driver-owned offline self-check for the target linking stage:
-- package receipts per leg, manifest coverage (boot resolution,
-- shadowing, unknown and self imports, ordering), roster agreement
-- with the emission stage, serve-plan and malformed-input refusal.
-- Every row is pure and total; no surface starts, no process spawns,
-- no file reads.
-- See Note [Unified driver target linking].
driverLinkSelfCheck :: [SelfCheckItem]
driverLinkSelfCheck =
  [ SelfCheckItem "link-jvm-sample" (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot == Right jvmLink)
  , SelfCheckItem "link-clr-sample" (linkDriverPlanOrdered clrJob sampleTwo [] sampleBoot == Right clrLink)
  , SelfCheckItem "link-package-names"
      (linkPackageName BackendJvm ["LibA", "Main"] sampleBoot == "target-jvm-2m1b.jar"
        && linkPackageName BackendClr ["LibA", "Main"] sampleBoot == "target-clr-2m1b.dll"
        && linkPackageName BackendWasmGc ["LibA", "Main"] sampleBoot == "target-wasmgc-2m1b.wasm"
        && linkPackageName BackendLlvm ["LibA", "Main"] sampleBoot == "target-llvm-2m1b.o"
        && linkPackageName BackendAsm ["LibA", "Main"] sampleBoot == "target-asm-2m1b.o")
  , SelfCheckItem "link-receipt-renders" (fmap renderLinkReceipt (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot) == Right jvmReceipt)
  , SelfCheckItem "link-boot-import-admits" (verifyLinkManifest sampleTwo [("Main", ["Prelude"])] sampleBoot == Right ["LibA", "Main"])
  , SelfCheckItem "link-order-admits-sorted" (verifyLinkManifest sampleThree [("Main", ["LibB"]), ("LibB", ["LibA"])] sampleBoot == Right ["LibA", "LibB", "Main"])
  , SelfCheckItem "link-roster-matches-emission" (fmap (laModules . deArtifact . lrEmission) (linkDriverPlanOrdered jvmJob sampleTwo [] sampleBoot) == Right ["LibA", "Main"])
  , SelfCheckItem "link-serve-refuses" (isLeft (linkDriverPlanOrdered (PlanServeDaemon DaemonLsp) sampleTwo [] sampleBoot))
  , SelfCheckItem "link-nocode-capability-refuses" (linkDriverPlanOrdered nocodeJob sampleTwo [] sampleBoot == Left nocodeRefusal)
  , SelfCheckItem "link-malformed-refuses" (linkDriverPlanOrdered jvmJob [] [] sampleBoot == Left "mstg: no input modules")
  , SelfCheckItem "link-shadow-refuses" (verifyLinkManifest [MstgInput "Prelude" ["f"]] [] sampleBoot == Left "link: module Prelude shadows boot module Prelude")
  , SelfCheckItem "link-unknown-import-refuses" (verifyLinkManifest sampleTwo [("Main", ["LibZ"])] sampleBoot == Left "link: module Main imports unknown module LibZ")
  , SelfCheckItem "link-self-import-refuses" (verifyLinkManifest sampleTwo [("Main", ["Main"])] sampleBoot == Left "link: module Main imports itself")
  , SelfCheckItem "link-bad-order-refuses" (isLeft (linkDriverPlanOrdered jvmThreeJob sampleThree [("LibA", ["Main"])] sampleBoot))
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    sampleThree :: [MstgInput]
    sampleThree =
      [MstgInput "LibA" ["f"], MstgInput "LibB" ["g", "h"], MstgInput "Main" ["main"]]
    sampleBoot :: [String]
    sampleBoot = ["Prelude"]
    jvmJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob :: UnifiedDriverPlan
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    jvmEmission :: DriverEmission
    jvmEmission = DriverEmission jvmArtifact (renderLegArtifact jvmArtifact)
    jvmArtifact :: LegArtifact
    jvmArtifact = LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14
    clrEmission :: DriverEmission
    clrEmission = DriverEmission clrArtifact (renderLegArtifact clrArtifact)
    clrArtifact :: LegArtifact
    clrArtifact = LegArtifact BackendClr ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14
    jvmLink :: LinkReceipt
    jvmLink = LinkReceipt jvmEmission ["LibA", "Main"] sampleBoot "target-jvm-2m1b.jar" jvmReceipt
    clrLink :: LinkReceipt
    clrLink = LinkReceipt clrEmission ["LibA", "Main"] sampleBoot "target-clr-2m1b.dll" clrReceipt
    jvmReceipt :: String
    jvmReceipt = "link: -fjvm [jvm-bytecode] package=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)"
    clrReceipt :: String
    clrReceipt = "link: -fclr [clr-assembly] package=target-clr-2m1b.dll home=2 boot=1 (CLR assembly (.dll))"
    nocodeJob :: UnifiedDriverPlan
    nocodeJob = PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])
    nocodeRefusal :: String
    nocodeRefusal = "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"
    jvmThreeJob :: UnifiedDriverPlan
    jvmThreeJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs", "Bar.hs"])

-- Note [Unified driver target assembly]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B8 assembles the Phase-B7 linked target package into a
-- checked executable/archive receipt inside 'native-hs/driver/'
-- without touching 'native-hs/ghcd/', 'native-hs/codegen/' or
-- 'native-hs/native-cli/'. Three folds close the single-binary
-- driver pipeline end to end:
--
-- * 'DriverDiag' carries every refusal as a structured GHC-style
--   diagnostic (stage, severity, message) rendered by
--   'renderDriverDiag' as @<stage>: <severity>: <message>@; the
--   legacy 'String' refusals keep their exact bytes as the carried
--   message, so the Phase-B3..B7 contracts stay byte-identical.
--   'linkWithDiag' wires 'linkDriverPlanOrdered' to that shape,
--   tagging each refusal with its pipeline stage (@mstg@, @link@,
--   or @plan@).
-- * 'verifyTargetBatch' verifies one multi-target cross-backend batch
--   for @--target@ consistency across every 'GHC.Driver.Backend'
--   leg: an empty batch refuses, two entries selecting the same leg
--   refuse fail-closed naming the duplicated flag, and otherwise
--   every entry links through 'linkDriverPlanOrdered' with the first
--   refusal winning; 'renderTargetBatch' names the linked packages
--   deterministically from the shared registry.
-- * 'assembleDriverPackage' binds a verified 'LinkReceipt' to its
--   deterministic 'ExeReceipt' (executable/archive file name plus
--   receipt line, all from the shared registry); the fold is total,
--   so a hand-built receipt assembles without re-verifying.
--
-- The folds are pure and total, perform no process delegation, and
-- read no files (INV-COMP-006); one registry serves every surface
-- (INV-COMP-007).

-- | Structured GHC-style diagnostic severity: errors refuse the
-- pipeline, warnings annotate a receipt that still assembles.
-- See Note [Unified driver target assembly].
data DiagSeverity
  = DiagError
  | DiagWarning
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Structured GHC-style diagnostic for one driver refusal: the
-- pipeline stage that refused (@mstg@, @link@, or @plan@), the
-- severity, and the canonical refusal message (byte-identical to
-- the legacy 'String' refusal it wraps).
-- See Note [Unified driver target assembly].
data DriverDiag = DriverDiag
  { ddStage :: !String
  , ddSeverity :: !DiagSeverity
  , ddMessage :: !String
  } deriving (Eq, Show)

-- | Render one severity token in the GHC style: @error@ or @warning@.
-- Total: every severity answers.
-- See Note [Unified driver target assembly].
renderDiagSeverity :: DiagSeverity -> String
renderDiagSeverity severity = case severity of
  DiagError -> "error"
  DiagWarning -> "warning"

-- | Render one structured diagnostic GHC-style:
-- @<stage>: <severity>: <message>@. Total: every diagnostic answers.
-- See Note [Unified driver target assembly].
renderDriverDiag :: DriverDiag -> String
renderDriverDiag diag =
  ddStage diag ++ ": " ++ renderDiagSeverity (ddSeverity diag) ++ ": " ++ ddMessage diag

-- | Build an error diagnostic for one pipeline stage carrying the
-- canonical refusal message. Total.
-- See Note [Unified driver target assembly].
asDriverDiag :: String -> String -> DriverDiag
asDriverDiag stage message = DriverDiag stage DiagError message

-- | Tag one legacy refusal with its pipeline stage from its message
-- prefix: @mstg:@ refusals come from the leg stage, @link:@ refusals
-- from the linking stage, and every other refusal (capability and
-- usage conflicts) from the plan stage. Total: every message
-- answers.
-- See Note [Unified driver target assembly].
diagStageFor :: String -> String
diagStageFor message
  | take 5 message == "mstg:" = "mstg"
  | take 5 message == "link:" = "link"
  | otherwise = "plan"

-- | Bridge one execution plan to its linked target package receipt
-- with a structured diagnostic: 'linkDriverPlanOrdered' wired to
-- 'DriverDiag', tagging each refusal with its pipeline stage. Total:
-- every plan and every input shape answers; no spawn and no file
-- reads.
-- See Note [Unified driver target assembly].
linkWithDiag :: UnifiedDriverPlan -> [MstgInput] -> [(String, [String])] -> [String] -> Either DriverDiag LinkReceipt
linkWithDiag plan inputs deps boot = case linkDriverPlanOrdered plan inputs deps boot of
  Left err -> Left (asDriverDiag (diagStageFor err) err)
  Right receipt -> Right receipt

-- | One multi-target batch entry: the execution plan to link plus
-- its home unit, dependency edges, and boot-archive roster.
-- See Note [Unified driver target assembly].
data TargetEntry = TargetEntry
  { tePlan :: !UnifiedDriverPlan
  , teInputs :: ![MstgInput]
  , teDeps :: ![(String, [String])]
  , teBoot :: ![String]
  } deriving (Eq, Show)

-- | The selected leg of one batch entry, if it plans a compilation:
-- serve plans select no leg. Total.
-- See Note [Unified driver target assembly].
targetEntryBackend :: TargetEntry -> Maybe UnifiedBackend
targetEntryBackend entry = case tePlan entry of
  PlanCompileJob job -> Just (cjBackend job)
  PlanServeDaemon _mode -> Nothing

-- | First duplicated selected leg across one batch, if any. Total.
-- See Note [Unified driver target assembly].
findDuplicateLeg :: [TargetEntry] -> Maybe UnifiedBackend
findDuplicateLeg entries = findDuplicate [backend | Just backend <- map targetEntryBackend entries]

-- | Verify one multi-target cross-backend batch for @--target@
-- consistency: an empty batch refuses, two entries selecting the
-- same leg refuse fail-closed naming the duplicated flag, and
-- otherwise every entry links through 'linkDriverPlanOrdered' with
-- the first refusal winning. Total: every batch shape answers; no
-- spawn and no file reads.
-- See Note [Unified driver target assembly].
verifyTargetBatch :: [TargetEntry] -> Either String [LinkReceipt]
verifyTargetBatch entries
  | null entries = Left "target: no target legs"
  | otherwise = case findDuplicateLeg entries of
      Just backend -> Left ("target: duplicate leg " ++ backendFlag backend)
      Nothing -> linkEntries entries
  where
    linkEntries :: [TargetEntry] -> Either String [LinkReceipt]
    linkEntries [] = Right []
    linkEntries (entry : rest) = case linkDriverPlanOrdered (tePlan entry) (teInputs entry) (teDeps entry) (teBoot entry) of
      Left err -> Left err
      Right receipt -> case linkEntries rest of
        Left err -> Left err
        Right receipts -> Right (receipt : receipts)

-- | Render one deterministic multi-target batch line from the shared
-- registry only: the leg count plus the linked package file names in
-- batch order. Total: every receipt roster answers.
-- See Note [Unified driver target assembly].
renderTargetBatch :: [LinkReceipt] -> String
renderTargetBatch receipts =
  "target: batch legs=" ++ show (length receipts)
    ++ " packages=" ++ joinComma (map lrPackage receipts)
  where
    joinComma :: [String] -> String
    joinComma [] = ""
    joinComma [single] = single
    joinComma (first : rest) = first ++ "," ++ joinComma rest

-- | Checked executable/archive receipt for one linked target
-- package: the verified link, the deterministic executable/archive
-- file name, and the receipt line.
-- See Note [Unified driver target assembly].
data ExeReceipt = ExeReceipt
  { erLink :: !LinkReceipt
  , erExecutable :: !String
  , erReceipt :: !String
  } deriving (Eq, Show)

-- | Deterministic executable/archive file name for one linked
-- package: @exe-@ ahead of the linked package file name. Total:
-- every receipt answers.
-- See Note [Unified driver target assembly].
exeNameOf :: LinkReceipt -> String
exeNameOf receipt = "exe-" ++ lrPackage receipt

-- | Bind one verified link receipt to its deterministic
-- executable/archive receipt: the executable file name plus a
-- receipt line naming the selected flag, emission capability,
-- executable and package file names, and home/boot counts from the
-- shared registry. Total: every receipt answers; no spawn and no
-- file reads.
-- See Note [Unified driver target assembly].
assembleDriverPackage :: LinkReceipt -> ExeReceipt
assembleDriverPackage receipt = ExeReceipt
  { erLink = receipt
  , erExecutable = exeNameOf receipt
  , erReceipt = renderExeReceiptLine backend exe package capability objectFormat home boot
  }
  where
    backend :: UnifiedBackend
    backend = laBackend (deArtifact (lrEmission receipt))
    exe :: String
    exe = exeNameOf receipt
    package :: String
    package = lrPackage receipt
    capability :: String
    capability = laCapability (deArtifact (lrEmission receipt))
    objectFormat :: String
    objectFormat = laObjectFormat (deArtifact (lrEmission receipt))
    home :: [String]
    home = lrHome receipt
    boot :: [String]
    boot = lrBoot receipt

-- | Render one deterministic executable/archive receipt line from
-- the shared registry only. Total.
-- See Note [Unified driver target assembly].
renderExeReceiptLine :: UnifiedBackend -> String -> String -> String -> String -> [String] -> [String] -> String
renderExeReceiptLine backend exe package capability objectFormat home boot =
  "exe: " ++ backendFlag backend
    ++ " [" ++ capability ++ "]"
    ++ " executable=" ++ exe
    ++ " from=" ++ package
    ++ " home=" ++ show (length home)
    ++ " boot=" ++ show (length boot)
    ++ " (" ++ objectFormat ++ ")"

-- | Render one deterministic executable/archive receipt line: the
-- receipt carried by the assembled package. Total.
-- See Note [Unified driver target assembly].
renderExeReceipt :: ExeReceipt -> String
renderExeReceipt = erReceipt

-- | Driver-owned offline self-check for the target assembly stage:
-- structured diagnostics render GHC-style and tag each pipeline
-- stage, the multi-target batch links every leg combination with
-- fail-closed duplicate, empty, and malformed refusals, batch
-- rendering names every package deterministically, and assembling
-- preserves the verified link. Every row is pure and total; no
-- surface starts, no process spawns, no file reads.
-- See Note [Unified driver target assembly].
driverAssembleSelfCheck :: [SelfCheckItem]
driverAssembleSelfCheck =
  [ SelfCheckItem "diag-renders-error"
      (renderDriverDiag (DriverDiag "link" DiagError "link: module Main imports itself")
        == "link: error: link: module Main imports itself")
  , SelfCheckItem "diag-renders-warning"
      (renderDriverDiag (DriverDiag "plan" DiagWarning "slow leg")
        == "plan: warning: slow leg")
  , SelfCheckItem "diag-link-wraps-success"
      (linkWithDiag jvmJob sampleTwo [] sampleBoot == Right jvmLink)
  , SelfCheckItem "diag-tags-mstg-stage"
      (linkWithDiag jvmJob [] [] sampleBoot
        == Left (DriverDiag "mstg" DiagError "mstg: no input modules"))
  , SelfCheckItem "diag-tags-link-stage"
      (linkWithDiag jvmJob [MstgInput "Prelude" ["f"]] [] sampleBoot
        == Left (DriverDiag "link" DiagError "link: module Prelude shadows boot module Prelude"))
  , SelfCheckItem "diag-tags-plan-stage"
      (linkWithDiag nocodeJob sampleTwo [] sampleBoot == Left (DriverDiag "plan" DiagError nocodeRefusal))
  , SelfCheckItem "target-batch-links-legs"
      (verifyTargetBatch [jvmEntry, clrEntry] == Right [jvmLink, clrLink])
  , SelfCheckItem "target-batch-renders"
      (fmap renderTargetBatch (verifyTargetBatch [jvmEntry, clrEntry])
        == Right "target: batch legs=2 packages=target-jvm-2m1b.jar,target-clr-2m1b.dll")
  , SelfCheckItem "target-batch-single"
      (verifyTargetBatch [jvmEntry] == Right [jvmLink])
  , SelfCheckItem "target-batch-empty-refuses"
      (verifyTargetBatch [] == Left "target: no target legs")
  , SelfCheckItem "target-batch-duplicate-refuses"
      (verifyTargetBatch [jvmEntry, jvmEntry] == Left "target: duplicate leg -fjvm")
  , SelfCheckItem "target-batch-serve-refuses"
      (verifyTargetBatch [serveEntry] == Left "mstg: plan serves lsp in-process; no compilation to verify")
  , SelfCheckItem "target-batch-first-refusal-wins"
      (verifyTargetBatch [serveEntry, jvmEntry] == Left "mstg: plan serves lsp in-process; no compilation to verify")
  , SelfCheckItem "exe-assembles-jvm"
      (assembleDriverPackage jvmLink == ExeReceipt jvmLink "exe-target-jvm-2m1b.jar" jvmExeReceipt)
  , SelfCheckItem "exe-receipt-renders"
      (renderExeReceipt (assembleDriverPackage jvmLink) == jvmExeReceipt)
  , SelfCheckItem "exe-preserves-link"
      (erLink (assembleDriverPackage jvmLink) == jvmLink)
  , SelfCheckItem "exe-renders-clr"
      (renderExeReceipt (assembleDriverPackage clrLink)
        == "exe: -fclr [clr-assembly] executable=exe-target-clr-2m1b.dll from=target-clr-2m1b.dll home=2 boot=1 (CLR assembly (.dll))")
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    sampleBoot :: [String]
    sampleBoot = ["Prelude"]
    jvmJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob :: UnifiedDriverPlan
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    serveJob :: UnifiedDriverPlan
    serveJob = PlanServeDaemon DaemonLsp
    jvmEntry :: TargetEntry
    jvmEntry = TargetEntry jvmJob sampleTwo [] sampleBoot
    clrEntry :: TargetEntry
    clrEntry = TargetEntry clrJob sampleTwo [] sampleBoot
    serveEntry :: TargetEntry
    serveEntry = TargetEntry serveJob sampleTwo [] sampleBoot
    jvmEmission :: DriverEmission
    jvmEmission = DriverEmission jvmArtifact (renderLegArtifact jvmArtifact)
    jvmArtifact :: LegArtifact
    jvmArtifact = LegArtifact BackendJvm ["LibA", "Main"] 3 "JVM bytecode in .jar" "jvm-bytecode" 14
    clrEmission :: DriverEmission
    clrEmission = DriverEmission clrArtifact (renderLegArtifact clrArtifact)
    clrArtifact :: LegArtifact
    clrArtifact = LegArtifact BackendClr ["LibA", "Main"] 3 "CLR assembly (.dll)" "clr-assembly" 14
    jvmReceipt :: String
    jvmReceipt = "link: -fjvm [jvm-bytecode] package=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)"
    clrReceipt :: String
    clrReceipt = "link: -fclr [clr-assembly] package=target-clr-2m1b.dll home=2 boot=1 (CLR assembly (.dll))"
    jvmLink :: LinkReceipt
    jvmLink = LinkReceipt jvmEmission ["LibA", "Main"] sampleBoot "target-jvm-2m1b.jar" jvmReceipt
    clrLink :: LinkReceipt
    clrLink = LinkReceipt clrEmission ["LibA", "Main"] sampleBoot "target-clr-2m1b.dll" clrReceipt
    jvmExeReceipt :: String
    jvmExeReceipt = "exe: -fjvm [jvm-bytecode] executable=exe-target-jvm-2m1b.jar from=target-jvm-2m1b.jar home=2 boot=1 (JVM bytecode in .jar)"
    nocodeJob :: UnifiedDriverPlan
    nocodeJob = PlanCompileJob (CompilerJob BackendJvm ["-fno-code", "-fjvm", "Foo.hs"])
    nocodeRefusal :: String
    nocodeRefusal = "conflicting options: -fno-code requests no code generation, but -fjvm selects the jvm emission leg; drop either flag"

-- Note [W199 In-Tree Pipeline Hardening]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Phase B1 pins the emission ABI and the compiler epoch at the
-- driver-pipeline layer fail-closed:
--
-- * ABI: 'expectedLegAbi' names the object-format contract each leg
--   emits (from the shared registry); 'checkLegAbi' refuses a leg
--   artifact whose recorded object format disagrees with its leg, so
--   a swapped or stale artifact can never assemble silently.
-- * Epoch: 'checkDriverEpoch' refuses empty, malformed (non-hex), or
--   mismatched compiler-epoch stamps (INV-COMP-008), so a stale
--   daemon or cache can never serve a fresh pipeline silently.
--
-- Pure and total: no spawn and no file reads. Strict folds use
-- @Data.List.foldl'@ (qualified spelling, so GHC 9.8.4 and 9.14
-- agree); every refusal carries its reason.

-- | The object-format contract one leg emits, from the shared
-- registry. Total: every leg answers.
-- See Note [W199 In-Tree Pipeline Hardening].
expectedLegAbi :: UnifiedBackend -> String
expectedLegAbi backend = btObjectFormat (describeBackendTarget backend)

-- | Refuse a leg artifact whose recorded object format disagrees with
-- its leg fail-closed. Total.
-- See Note [W199 In-Tree Pipeline Hardening].
checkLegAbi :: LegArtifact -> Either String ()
checkLegAbi artifact
  | laObjectFormat artifact == expectedLegAbi (laBackend artifact) = Right ()
  | otherwise =
      Left
        ( "link: ABI mismatch: leg "
            ++ backendFlag (laBackend artifact)
            ++ " records "
            ++ laObjectFormat artifact
            ++ " but emits "
            ++ expectedLegAbi (laBackend artifact)
            ++ " (refusing rather than assembling a swapped artifact)"
        )

-- | Refuse empty, malformed, or mismatched compiler-epoch stamps
-- fail-closed (INV-COMP-008). Total.
-- See Note [W199 In-Tree Pipeline Hardening].
checkDriverEpoch :: String -> String -> Either String ()
checkDriverEpoch live pinned
  | null live =
      Left
        "plan: empty live compiler epoch (refusing rather than planning against an unstamped toolchain)"
  | null pinned =
      Left
        "plan: empty pinned compiler epoch (refusing rather than planning against an unstamped toolchain)"
  | not (all isHexDigit live) =
      Left
        "plan: malformed live compiler epoch (want hex digits, refusing rather than planning against an unstamped toolchain)"
  | not (all isHexDigit pinned) =
      Left
        "plan: malformed pinned compiler epoch (want hex digits, refusing rather than planning against an unstamped toolchain)"
  | live == pinned = Right ()
  | otherwise =
      Left
        ( "plan: epoch mismatch: live "
            ++ live
            ++ " differs from pinned "
            ++ pinned
            ++ " (refusing rather than planning against a stale cache)"
        )
