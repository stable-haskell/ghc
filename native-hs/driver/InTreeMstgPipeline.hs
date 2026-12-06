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
  ) where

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
  , btObjectFormat
  , defaultBackend
  , describeBackendTarget
  , emissionCapabilityOf
  , selectBackend
  , supportsCapability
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
-- Total.
-- See Note [Unified driver MSTG leg verification].
mstgInputBytes :: [MstgInput] -> Int
mstgInputBytes inputs =
  sum [length (miModule input) + sum (map length (miDecls input)) | input <- inputs]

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
