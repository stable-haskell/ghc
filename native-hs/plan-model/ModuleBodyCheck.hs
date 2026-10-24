-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the additive body/block contract: canonical
-- round-trips, strict decode refusals, and validation agreement against
-- the shapes observed in the qualified @Main.jstg.json@ capture
-- (reentrant @+#@ worker, updatable CAF case allocating @I#@).
-- No fixture or JVM execution.
module Main (main) where

import Control.Monad (unless)
import Data.List (isPrefixOf)
import qualified LinkMetadata as LM
import ModuleBody
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , WorkerIdent (..)
  , exactReserved
  , planGate
  )

main :: IO ()
main = do
  reentrantRoundTrip
  cafRoundTrip
  refusalRows
  validationRows
  putStrLn "ModuleBodyCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

unit :: String
unit = "main"

modul :: String
modul = "Main"

owner :: String
owner = "hs/" ++ unit ++ "/" ++ modul

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

calleeIdent :: LM.Identity
calleeIdent = LM.Identity "binding" unit modul "rawCallee" "v" Nothing Nothing

callerIdent :: LM.Identity
callerIdent = LM.Identity "binding" unit modul "rawCaller" "v" Nothing Nothing

satIdent :: LM.Identity
satIdent = LM.Identity "binding" unit modul "main_sat" "v" (Just 0) Nothing

intHash :: LM.Identity
intHash = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

intCtor :: LM.Constructor
intCtor = LM.Constructor intHash 1 ["int"]

-- | Minimal flow-valid plan for one block: entry label with the
-- reserved slots initialized, one int constant, terminal return.
miniPlan :: WorkerIdent -> MethodRef -> Plan
miniPlan worker method =
  Plan worker method docHash srcHash
    exactReserved [] [OLabel "b0" [0, 1], OLdcInt 2, OIReturn]
    (Admission worker docHash srcHash planGate)

calleeWorker :: WorkerIdent
calleeWorker = WorkerIdent unit modul "rawCallee" "v"

satWorker :: WorkerIdent
satWorker = WorkerIdent unit modul "main_sat" "v"

-- | The observed reentrant @rawCallee@ shape: one entry block with a
-- @+#@ primop call site over two ints.
calleeContract :: BodyContract
calleeContract = BodyContract
  calleeIdent
  Reentrant
  "dont-care"
  []
  "b0"
  [ BodyBlock "b0" EntryBlock
      (miniPlan calleeWorker (MethodRef owner "b0"))
      [CallSite (CallPrimop "+#") 2 ["int", "int"] ["int"]]
      []
  ]
  docHash
  srcHash

-- | The observed updatable @main_sat@ shape: an entry block applying
-- @rawCaller@ plus a resume block allocating @I#@.
satContract :: BodyContract
satContract = BodyContract
  satIdent
  Updatable
  "caf"
  []
  "b0"
  [ BodyBlock "b0" EntryBlock
      (miniPlan satWorker (MethodRef owner "b0"))
      [CallSite (CallBinding callerIdent) 2 ["int", "int"] ["int"]]
      []
  , BodyBlock "b1" ResumeBlock
      (miniPlan satWorker (MethodRef owner "b1"))
      []
      [ConUse intHash 1 ["int"]]
  ]
  docHash
  srcHash

pools :: ([LM.Identity], [LM.Identity], [LM.Constructor])
pools = ([calleeIdent, callerIdent, satIdent], [], [intCtor])

reentrantRoundTrip :: IO ()
reentrantRoundTrip = do
  let text = encodeBodyContract calleeContract
  case parseBodyContract text of
    Left why -> ioError (userError ("callee contract refused: " ++ why))
    Right back -> do
      assert "callee contract round-trips" (back == calleeContract)
      assert "callee contract re-encodes byte-identically" (encodeBodyContract back == text)
      let (provided, imports, ctors) = pools
      assert "callee contract validates" (validateBodyContract provided imports ctors back == Right ())

cafRoundTrip :: IO ()
cafRoundTrip = do
  let text = encodeBodyContract satContract
  case parseBodyContract text of
    Left why -> ioError (userError ("sat contract refused: " ++ why))
    Right back -> do
      assert "sat contract round-trips" (back == satContract)
      assert "sat contract re-encodes byte-identically" (encodeBodyContract back == text)
      let (provided, imports, ctors) = pools
      assert "sat contract validates" (validateBodyContract provided imports ctors back == Right ())

refusalRows :: IO ()
refusalRows = do
  let text = encodeBodyContract calleeContract
  assert "bad schema refuses" (isLeft (parseBodyContract (swap "\"body_schema\":1" "\"body_schema\":2" text)))
  assert "bad profile refuses" (isLeft (parseBodyContract (swap "mplan-body-v1" "mplan-body-v2" text)))
  assert "bad update refuses" (isLeft (parseBodyContract (swap "\"update\":\"reentrant\"" "\"update\":\"once\"" text)))
  assert "bad role refuses" (isLeft (parseBodyContract (swap "\"role\":\"entry\"" "\"role\":\"jump\"" text)))
  assert "bad call kind refuses" (isLeft (parseBodyContract (swap "\"kind\":\"primop\"" "\"kind\":\"foreign\"" text)))
  assert "extra key refuses" (isLeft (parseBodyContract (swap "\"profile\":" "\"zzz\":1,\"profile\":" text)))
  assert "missing key refuses"
    (isLeft (parseBodyContract (swap (",\"source_sha256\":\"" ++ replicate 64 'b' ++ "\",\"update\":\"reentrant\"") (",\"source_sha256\":\"" ++ replicate 64 'b' ++ "\"") text)))
  assert "empty primop refuses" (isLeft (parseBodyContract (swap "\"primop\":\"+#\"" "\"primop\":\"\"" text)))
  assert "negative tag refuses"
    (isLeft (parseBodyContract (swap "\"con_uses\":[]" "\"con_uses\":[{\"con\":{\"entity\":\"constructor\",\"module\":\"GHC.Internal.Types\",\"name\":\"I#\",\"ns\":\"d\",\"unit\":\"ghc-internal\"},\"field_reps\":[\"int\"],\"tag\":-1}]" text)))

unknownIdent :: LM.Identity
unknownIdent = LM.Identity "binding" unit modul "missing" "v" Nothing Nothing

duplicateBlocks :: [BodyBlock]
duplicateBlocks =
  [ BodyBlock "b0" EntryBlock
      (miniPlan calleeWorker (MethodRef owner "b0"))
      [CallSite (CallPrimop "+#") 2 ["int", "int"] ["int"]]
      []
  , BodyBlock "b0" SharedBlock
      (miniPlan calleeWorker (MethodRef owner "b1"))
      [] []
  ]

validationRows :: IO ()
validationRows = do
  let (provided, imports, ctors) = pools
  assert "unresolved binding refuses"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcBinding = unknownIdent })))
  assert "worker disagreement refuses"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcBlocks = [BodyBlock "b0" EntryBlock
        (miniPlan satWorker (MethodRef owner "b0"))
        [CallSite (CallPrimop "+#") 2 ["int", "int"] ["int"]] []] })))
  assert "hash mismatch refuses"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcDocHash = replicate 64 'c' })))
  assert "unknown entry refuses"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcEntry = "b9" })))
  assert "duplicate labels refuse"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcBlocks = duplicateBlocks })))
  assert "unresolved call binding refuses"
    (isLeft (validateBodyContract provided imports ctors
      (satContract { bcBlocks = [BodyBlock "b0" EntryBlock
        (miniPlan satWorker (MethodRef owner "b0"))
        [CallSite (CallBinding unknownIdent) 0 [] []] []] })))
  assert "constructor tag mismatch refuses"
    (isLeft (validateBodyContract provided imports ctors
      (satContract { bcBlocks = [BodyBlock "b0" EntryBlock
        (miniPlan satWorker (MethodRef owner "b0")) []
        [ConUse intHash 7 ["int"]]] })))
  assert "empty blocks refuse"
    (isLeft (validateBodyContract provided imports ctors
      (calleeContract { bcBlocks = [] })))

-- | Single textual substitution; the test inputs are fixed strings, so
-- a missing needle is a test bug, not a refusal case.
swap :: String -> String -> String -> String
swap _ _ [] = []
swap needle replacement hay@(c : cs)
  | needle `isPrefixOf` hay = replacement ++ drop (length needle) hay
  | otherwise = c : swap needle replacement hay
