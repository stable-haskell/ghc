#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC verifier/pipeline hardening (w189-09).

Defect (owned files ``native-hs/wasmgc/WasmGcVerifier.hs``,
``native-hs/wasmgc/WasmGcPipeline.hs``,
``native-hs/wasmgc/WasmGcBinaryWriter.hs``): the static verifier
accepted ill-typed ``br_on_cast`` targets -- any operand regardless
of the source bound (``popRefOp ... (const True)``) and any
target/source heap pair regardless of narrowing -- and the pipeline
splitter reported a truncated section header with a bare codec error.
Concretely, ``br_on_cast`` with an ``i31`` operand against a struct
source bound, or with a target that does not narrow the source
(concrete siblings ``$Cat`` vs ``$Dog``, or abstract ``any`` against
``nofunc``), verified clean, and a section id with no length byte
surfaced a bare ``leb128`` refusal instead of a framing diagnostic.

Fix (See Note [Br_on_cast narrows its source bound] in
``WasmGcVerifier`` and See Note [Truncated section framing fails
closed] in ``WasmGcPipeline``): the checker now requires the target
to narrow the source (``refSub cx rt2 rt1``, the reference-type
analogue of ``checkBrOnCastEdge``) and the popped operand to fit the
source bound; the splitter names a missing section length
(``e2e-pipeline: truncated section length``). The writer needs no
functional change: all four emitters (``writeWasmEither``,
``writeWasmCompact``, ``writeWasmCompactB9``, ``writeWasmBuilderB3``)
are pinned byte-identical and every emission re-verifies. Any ``.hs``
change calling ``foldl'`` uses ``import qualified Data.List
(foldl')`` + ``Data.List.foldl'`` so GHC 9.8.4 and 9.14 compile
``-Werror`` clean.

Triad (INV-QUAL-007):

* regression: the exact newly-rejected shapes fail before the fix
  (operand outside the source bound, concrete and abstract
  target-not-below-source edges, ill-typed bytes that cannot smuggle
  past re-verification, truncated section lengths, the full prefix
  sweep, and the shortened code body) and pass after;
* positive (+): the canonical dispatch shape (probe-shaped
  ``any``-to-``$Dog`` narrowing plus tag read), the equality edge,
  the struct family (plain/packed get, mutable set), all four
  emitters byte-identical with agreeing AST/bytes summaries, header
  and section-prefix modules, splitter/link-unit/tail-census/linked
  re-verification;
* negative (-): out-of-range struct type/field indices, plain access
  of packed fields, immutable sets, unknown/arity-mismatched
  ``br_on_cast`` labels, and every truncated/corrupt framing shape
  fail closed with the documented prefixes.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC`` and
# ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

# Second compiler for the dual-GHC cleanliness leg: the pinned 9.14
# oracle when it is materialized, else the leg skips.
GHC914_DEFAULT = PINNED_GHC_DEFAULT

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w189-09 probe: WasmGC verifier/pipeline hardening triad legs.
--
-- Exercises the hardened 'WasmGcVerifier' @br_on_cast@ rules (operand
-- must fit the source bound, target must narrow the source -- See
-- Note [Br_on_cast narrows its source bound]), the pinned
-- @struct.get@ target checks, the four deterministic emitters, and
-- the fail-closed truncated-section framing of 'WasmGcPipeline'
-- (See Note [Truncated section framing fails closed]).
module Main (main) where

import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.Word (Word8)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import WasmGcAst
import WasmGcBinaryWriter
  ( writeWasm
  , writeWasmBuilderB3
  , writeWasmCompact
  , writeWasmCompactB9
  , writeWasmEither
  )
import qualified WasmGcLeb128 as L
import WasmGcLinkSection (LinkUnit (..))
import WasmGcPipeline
  ( censusTailCalls
  , censusTailCallsB3
  , linkE2eBinary
  , linkUnitOf
  , requireMainExport
  , splitE2eSections
  , verifyLinkedBinary
  )
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Shared type environment (flat indices are fixed below)
-- ---------------------------------------------------------------------------

-- | @0@: wide base struct with one immutable @i32@ field.
animalSub :: SubType
animalSub = SubType True [] (CT_Struct [FieldType False (ST_Val VT_I32)])

-- | @1@: struct extending @0@ with a second immutable @i32@ field.
dogSub :: SubType
dogSub =
  SubType
    True
    [0]
    (CT_Struct [FieldType False (ST_Val VT_I32), FieldType False (ST_Val VT_I32)])

-- | @2@: struct extending @0@ with no extra fields.
catSub :: SubType
catSub = SubType True [0] (CT_Struct [FieldType False (ST_Val VT_I32)])

-- | @0@ of the packing module: struct with one packed @i8@ field.
packSub :: SubType
packSub = SubType True [] (CT_Struct [FieldType False ST_Pack8])

-- | Mutable single-field struct for the @struct.set@ positive leg.
mutSub :: SubType
mutSub = SubType True [] (CT_Struct [FieldType True (ST_Val VT_I32)])

-- | @[] -> []@ function type.
voidSub :: SubType
voidSub = SubType True [] (CT_Func (FuncType [] []))

-- | Nullable reference to the given heap type.
rtNull :: HeapType -> RefType
rtNull = RefType True

-- | Canonical four-type environment: animal(0), dog(1), cat(2), void(3).
goodTypes :: [RecGroup]
goodTypes =
  [RecGroup [animalSub], RecGroup [dogSub], RecGroup [catSub], RecGroup [voidSub]]

-- ---------------------------------------------------------------------------
-- Modules under test
-- ---------------------------------------------------------------------------

-- | The canonical dispatch shape: allocate a @$Dog@, test it with a
-- @br_on_cast@ narrowing @any@ to @$Dog@ inside an @i32@ block, then
-- read the tag word off the fallthrough reference.
bodyGood :: [Instr]
bodyGood =
  [ I_I32Const 7,
    I_I32Const 8,
    I_StructNew 1,
    I_Block
      (BT_Val VT_I32)
      [ I_BrOnCast 0 (rtNull HT_Any) (rtNull (HT_Var 1)),
        I_I32Const 5
      ],
    I_Drop,
    I_StructGet 1 0,
    I_Drop
  ]

-- | Valid dispatch module: start plus @main@ export, no imports.
goodMod :: WasmModule
goodMod =
  WasmModule
    { wmTypes = goodTypes,
      wmImports = [],
      wmFuncs = [WasmFunc 3 [] bodyGood "main"],
      wmGlobals = [],
      wmExports = [ExpFunc "main" 0],
      wmStart = Just 0,
      wmElems = [],
      wmMems = []
    }

-- | Ill-typed operand: an @i31@ reference tested against an @$Animal@
-- source bound. The edge (@$Dog@ below @$Animal@) is valid, isolating
-- the new operand rule.
bodyBadOperand :: [Instr]
bodyBadOperand =
  [ I_I32Const 9,
    I_RefI31,
    I_Block
      (BT_Val VT_I32)
      [ I_BrOnCast 0 (rtNull (HT_Var 0)) (rtNull (HT_Var 1)),
        I_I32Const 5
      ],
    I_Drop,
    I_Drop
  ]

-- | Ill-typed edge (concrete): target @$Cat@ is not below source
-- @$Dog@ (sibling subtypes). The operand fits the source bound,
-- isolating the new narrowing rule.
bodyBadEdge :: [Instr]
bodyBadEdge =
  [ I_I32Const 7,
    I_I32Const 8,
    I_StructNew 1,
    I_Block
      (BT_Val VT_I32)
      [ I_BrOnCast 0 (rtNull (HT_Var 1)) (rtNull (HT_Var 2)),
        I_I32Const 5
      ],
    I_Drop,
    I_Drop
  ]

-- | Ill-typed edge (abstract): target @any@ is not below source
-- @nofunc@ (disjoint hierarchies).
bodyBadEdgeAbs :: [Instr]
bodyBadEdgeAbs =
  [ I_I32Const 7,
    I_I32Const 8,
    I_StructNew 1,
    I_Block
      (BT_Val VT_I32)
      [ I_BrOnCast 0 (rtNull HT_NoFunc) (rtNull HT_Any),
        I_I32Const 5
      ],
    I_Drop,
    I_Drop
  ]

-- | Equality edge: target equals source (allowed: the target lists
-- the source trivially).
bodyEqEdge :: [Instr]
bodyEqEdge =
  [ I_I32Const 7,
    I_I32Const 8,
    I_StructNew 1,
    I_Block
      (BT_Val VT_I32)
      [ I_BrOnCast 0 (rtNull (HT_Var 1)) (rtNull (HT_Var 1)),
        I_I32Const 5
      ],
    I_Drop,
    I_StructGet 1 0,
    I_Drop
  ]

-- | Struct-family coverage: plain get, packed @get_s@\/@get_u@, and a
-- mutable set, all on valid targets (the nullable fallthrough shape
-- stays accepted by design).
bodyStructFam :: [Instr]
bodyStructFam =
  [ I_I32Const 1,
    I_I32Const 2,
    I_StructNew 1,
    I_StructGet 1 0,
    I_Drop,
    I_RefNull (HT_Var 2),
    I_StructGetS 2 0,
    I_Drop,
    I_RefNull (HT_Var 2),
    I_StructGetU 2 0,
    I_Drop,
    I_I32Const 3,
    I_StructNew 3,
    I_I32Const 9,
    I_StructSet 3 0
  ]

-- | Struct-family module: animal(0), dog(1), pack(2), mut(3), void(4).
structFamMod :: WasmModule
structFamMod =
  WasmModule
    { wmTypes =
        [ RecGroup [animalSub],
          RecGroup [dogSub],
          RecGroup [packSub],
          RecGroup [mutSub],
          RecGroup [voidSub]
        ],
      wmImports = [],
      wmFuncs = [WasmFunc 4 [] bodyStructFam "main"],
      wmGlobals = [],
      wmExports = [ExpFunc "main" 0],
      wmStart = Just 0,
      wmElems = [],
      wmMems = []
    }

-- | Wrap one body in the canonical single-function module.
mkMod :: [Instr] -> WasmModule
mkMod body =
  WasmModule
    { wmTypes = goodTypes,
      wmImports = [],
      wmFuncs = [WasmFunc 3 [] body "main"],
      wmGlobals = [],
      wmExports = [ExpFunc "main" 0],
      wmStart = Just 0,
      wmElems = [],
      wmMems = []
    }

-- ---------------------------------------------------------------------------
-- Small helpers
-- ---------------------------------------------------------------------------

-- | True when the outcome is a refusal mentioning the fragment.
refusesWith :: Either String a -> String -> Bool
refusesWith (Left err) frag = frag `isInfixOf` err
refusesWith (Right _) _ = False

-- | The emitted bytes of a module, failing the leg on emission error.
emitEither :: WasmModule -> Either String ByteString
emitEither = writeWasmEither

-- | Byte length of one framed section: id byte, LEB length, payload.
sectionFrameLen :: ByteString -> Int
sectionFrameLen payload = 1 + L.lebByteLengthU32 (fromIntegral (BS.length payload)) + BS.length payload

-- | Cumulative section-end offsets (after the 8-byte header) from a
-- 'splitE2eSections' listing.
sectionEnds :: [(Word8, ByteString)] -> [Int]
sectionEnds = go 8
  where
    go :: Int -> [(Word8, ByteString)] -> [Int]
    go off [] = [off]
    go off ((_, payload) : rest) = off : go (off + sectionFrameLen payload) rest

-- | Print one leg result.
check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

-- ---------------------------------------------------------------------------
-- Leg runners
-- ---------------------------------------------------------------------------

-- | AST-level legs (no bytes involved).
astLegs :: IO [Bool]
astLegs =
  sequence
    [ check "regression/br_on_cast-operand-must-fit-source"
        (refusesWith (verifyWasmModule (mkMod bodyBadOperand)) "br_on_cast: reference type mismatch"),
      check "regression/br_on_cast-target-narrows-source"
        (refusesWith (verifyWasmModule (mkMod bodyBadEdge)) "br_on_cast target is not a subtype of source"),
      check "regression/br_on_cast-target-narrows-source-abstract"
        (refusesWith (verifyWasmModule (mkMod bodyBadEdgeAbs)) "br_on_cast target is not a subtype of source"),
      check "positive/good-dispatch-verifies"
        (case verifyWasmModule goodMod of
          Right s -> sumTypeCount s == 4 && sumFuncCount s == 1
          Left _ -> False),
      check "positive/equality-edge-verifies"
        (case verifyWasmModule (mkMod bodyEqEdge) of
          Right _ -> True
          Left _ -> False),
      check "positive/struct-family-verifies"
        (case verifyWasmModule structFamMod of
          Right _ -> True
          Left _ -> False),
      check "negative/struct_get-type-index-out-of-range"
        (refusesWith
          (verifyWasmModule (mkMod [I_RefNull (HT_Var 1), I_StructGet 99 0, I_Drop]))
          "struct.get: type index out of range"),
      check "negative/struct_get-field-index-out-of-range"
        (refusesWith
          (verifyWasmModule (mkMod [I_RefNull (HT_Var 1), I_StructGet 1 7, I_Drop]))
          "struct.get: field index out of range"),
      check "negative/struct_get-plain-of-packed"
        (refusesWith
          (verifyWasmModule
            (WasmModule
              { wmTypes = [RecGroup [packSub], RecGroup [voidSub]],
                wmImports = [],
                wmFuncs = [WasmFunc 1 [] [I_RefNull (HT_Var 0), I_StructGet 0 0, I_Drop] "main"],
                wmGlobals = [],
                wmExports = [ExpFunc "main" 0],
                wmStart = Just 0,
                wmElems = [],
                wmMems = []
              }))
          "struct.get of packed field"),
      check "negative/struct_set-immutable-field"
        (refusesWith
          (verifyWasmModule
            (mkMod [I_I32Const 1, I_I32Const 2, I_StructNew 1, I_I32Const 9, I_StructSet 1 0]))
          "struct.set of immutable field"),
      check "negative/br_on_cast-unknown-label"
        (refusesWith
          (verifyWasmModule
            (mkMod [I_I32Const 7, I_I32Const 8, I_StructNew 1, I_BrOnCast 7 (rtNull HT_Any) (rtNull (HT_Var 1))]))
          "unknown label"),
      check "negative/br_on_cast-label-arity"
        (refusesWith
          (verifyWasmModule
            (mkMod
              [ I_I32Const 7,
                I_I32Const 8,
                I_StructNew 1,
                I_Block BT_Empty [I_BrOnCast 0 (rtNull HT_Any) (rtNull (HT_Var 1)), I_I32Const 5],
                I_Drop
              ]))
          "br_on_cast label must have arity 1")
    ]

-- | Emission, agreement, and pipeline legs over 'goodMod'.
pipeLegs :: ByteString -> IO [Bool]
pipeLegs goodBytes = do
  let eA = writeWasmEither goodMod
      eB = writeWasmCompact goodMod
      eC = writeWasmCompactB9 goodMod
      eD = writeWasmBuilderB3 goodMod
      agree = case (eA, eB, eC, eD) of
        (Right a, Right b, Right c, Right d) -> a == b && b == c && c == d && a == goodBytes
        _ -> False
  sequence
    [ check "positive/emitters-agree-byte-identical" agree,
      check "positive/ast-and-bytes-summaries-agree"
        (case (verifyWasmModule goodMod, verifyWasmGcBytes goodBytes) of
          (Right sA, Right sB) ->
            sumTypeCount sA == sumTypeCount sB && sumFuncCount sA == sumFuncCount sB
          _ -> False),
      check "positive/splitter-frames-six-sections"
        (case splitE2eSections goodBytes of
          Right secs -> map fst secs == [1, 3, 7, 8, 10, 0]
          Left _ -> False),
      check "positive/link-unit-bounds"
        (case linkUnitOf goodMod goodBytes of
          Right unit -> luFuncCount unit == 1 && luCodeSize unit > 0
          Left _ -> False),
      check "positive/main-export-required"
        (requireMainExport goodMod == Right 0),
      check "positive/tail-census-stock-and-b3-agree"
        (censusTailCalls goodMod == (0, 0) && censusTailCallsB3 goodMod == (0, 0)),
      check "positive/linked-bytes-reverify"
        (case linkE2eBinary goodMod of
          Right linked -> case verifyLinkedBinary linked of
            Right _ -> True
            Left _ -> False
          Left _ -> False),
      check "regression/ill-typed-bytes-cannot-smuggle-operand"
        (case emitEither (mkMod bodyBadOperand) of
          Right bs -> refusesWith (verifyWasmGcBytes bs) "br_on_cast: reference type mismatch"
          Left _ -> False),
      check "regression/ill-typed-bytes-cannot-smuggle-edge"
        (case emitEither (mkMod bodyBadEdge) of
          Right bs -> refusesWith (verifyWasmGcBytes bs) "br_on_cast target is not a subtype of source"
          Left _ -> False)
    ]

-- | Byte-truncation legs over the good emission.
truncLegs :: ByteString -> IO [Bool]
truncLegs goodBytes = do
  let n = BS.length goodBytes
      cut k = BS.take k goodBytes
      ends = case splitE2eSections goodBytes of
        Right secs -> sectionEnds secs
        Left _ -> []
      -- Exact section-end offsets strictly inside the byte string.
      innerEnds = [e | e <- ends, e > 8, e < n]
      -- Every prefix that is NOT a clean section end (and not the
      -- header-only or full module) must fail closed.
      sweepLens = [k | k <- [0 .. n], k /= 8, k /= n, not (k `elem` innerEnds)]
      sweepOk = all (\k -> case verifyWasmGcBytes (cut k) of
        Left _ -> True
        Right _ -> False) sweepLens
  sequence
    [ check "regression/empty-input-refused"
        (refusesWith (verifyWasmGcBytes BS.empty) "input shorter than header"),
      check "negative/truncated-magic-refused"
        (refusesWith (verifyWasmGcBytes (cut 4)) "input shorter than header"),
      check "negative/truncated-header-refused"
        (refusesWith (verifyWasmGcBytes (cut 7)) "input shorter than header"),
      check "positive/header-only-module-verifies"
        (case verifyWasmGcBytes (cut 8) of
          Right _ -> True
          Left _ -> False),
      check "negative/bad-magic-refused"
        (refusesWith (verifyWasmGcBytes (BS.cons 0x01 (BS.drop 1 goodBytes))) "bad magic"),
      check "negative/bad-version-refused"
        (refusesWith (verifyWasmGcBytes (BS.take 4 goodBytes <> BS.pack [0x02, 0x00, 0x00, 0x00] <> BS.drop 8 goodBytes)) "bad version"),
      check "regression/truncated-section-length-refused"
        (refusesWith (verifyWasmGcBytes (cut 9)) "truncated u32"),
      check "regression/splitter-names-truncated-length"
        (refusesWith (splitE2eSections (cut 9)) "e2e-pipeline: truncated section length"),
      check "negative/truncated-length-leb-refused"
        (refusesWith (verifyWasmGcBytes (BS.take 8 goodBytes <> BS.pack [1, 0x80])) "truncated u32"),
      check "negative/section-length-exceeds-input"
        (refusesWith (verifyWasmGcBytes (cut 10)) "section length exceeds input"),
      check "negative/section-payload-overrun-refused"
        (refusesWith (verifyWasmGcBytes (BS.take 9 goodBytes <> BS.pack [64, 1, 2, 3])) "section length exceeds input"),
      check "negative/splitter-payload-overrun-refused"
        (refusesWith (splitE2eSections (BS.take 9 goodBytes <> BS.pack [64, 1, 2, 3])) "e2e-pipeline: section payload overrun"),
      check "negative/function-without-code-refused"
        (case innerEnds of
          (_ : funcEnd : _) -> refusesWith (verifyWasmGcBytes (cut funcEnd)) "function section without code section"
          _ -> False),
      check "positive/type-prefix-verifies"
        (case innerEnds of
          (typeEnd : _) -> case verifyWasmGcBytes (cut typeEnd) of
            Right _ -> True
            Left _ -> False
          _ -> False),
      check "positive/code-prefix-verifies"
        (case ends of
          (_ : _ : _ : _ : _ : codeEnd : _) -> case verifyWasmGcBytes (cut codeEnd) of
            Right _ -> True
            Left _ -> False
          _ -> False),
      check "regression/prefix-sweep-all-truncated-fail-closed" sweepOk
    ]

-- | Shorten the code section by one byte (framing stays consistent)
-- and show the splitter still frames it while the byte verifier
-- refuses the short body.
codeSurgeryLeg :: ByteString -> IO Bool
codeSurgeryLeg goodBytes =
  case splitE2eSections goodBytes of
    Right secs -> case secs of
      ((1, typeSec) : (3, funcSec) : (7, expSec) : (8, startSec) : (10, codeSec) : rest) ->
        let pre = BS.take 8 goodBytes
            frame sid payload = BS.pack [sid] <> BS.pack (L.encodeU32 (fromIntegral (BS.length payload))) <> payload
            pre4 = pre <> frame 1 typeSec <> frame 3 funcSec <> frame 7 expSec <> frame 8 startSec
            shortCode = BS.take (BS.length codeSec - 1) codeSec
            restBytes = mconcat [BS.pack [sid] <> BS.pack (L.encodeU32 (fromIntegral (BS.length p))) <> p | (sid, p) <- rest]
            doctored = pre4 <> frame 10 shortCode <> restBytes
         in check "regression/short-code-body-splitter-frames-verifier-refuses"
            (case splitE2eSections doctored of
              Right _ -> refusesWith (verifyWasmGcBytes doctored) "verify-wasmgc: "
              Left _ -> False)
      _ -> check "regression/short-code-body-splitter-frames-verifier-refuses" False
    Left _ -> check "regression/short-code-body-splitter-frames-verifier-refuses" False

-- ---------------------------------------------------------------------------
-- Entry points
-- ---------------------------------------------------------------------------

-- | Full suite: AST legs, pipe legs, truncation legs, then write the
-- good emission for the file-level matrix.
suite :: IO ()
suite = do
  a <- astLegs
  let goodBytes = writeWasm goodMod
  b <- pipeLegs goodBytes
  c <- truncLegs goodBytes
  d <- codeSurgeryLeg goodBytes
  mOut <- lookupEnv "W189_WASM_OUT"
  let outPath = case mOut of
        Just p -> p
        Nothing -> "/tmp/w189-good.wasm"
  BS.writeFile outPath goodBytes
  putStrLn ("bytes " ++ outPath ++ " " ++ show (BS.length goodBytes))
  if and (a ++ b ++ c ++ [d])
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w189 verifier hardening"
      exitFailure

-- | Verify one file's bytes.
doVerify :: FilePath -> IO ()
doVerify path = do
  bs <- BS.readFile path
  case verifyWasmGcBytes bs of
    Right s ->
      putStrLn ("VERIFY-OK types=" ++ show (sumTypeCount s) ++ " funcs=" ++ show (sumFuncCount s))
    Left err -> putStrLn ("VERIFY-FAIL " ++ err)

-- | Split one file's bytes.
doSplit :: FilePath -> IO ()
doSplit path = do
  bs <- BS.readFile path
  case splitE2eSections bs of
    Right secs -> putStrLn ("SPLIT-OK " ++ show (length secs))
    Left err -> putStrLn ("SPLIT-FAIL " ++ err)

-- | Dispatch.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> suite
    ["--verify", path] -> doVerify path
    ["--split", path] -> doSplit path
    _ -> do
      hPutStrLn stderr "usage: probe [--verify FILE | --split FILE]"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/br_on_cast-operand-must-fit-source",
    "PASS regression/br_on_cast-target-narrows-source",
    "PASS regression/br_on_cast-target-narrows-source-abstract",
    "PASS regression/ill-typed-bytes-cannot-smuggle-operand",
    "PASS regression/ill-typed-bytes-cannot-smuggle-edge",
    "PASS regression/empty-input-refused",
    "PASS regression/truncated-section-length-refused",
    "PASS regression/splitter-names-truncated-length",
    "PASS regression/prefix-sweep-all-truncated-fail-closed",
    "PASS regression/short-code-body-splitter-frames-verifier-refuses",
)

POSITIVE_LINES = (
    "PASS positive/good-dispatch-verifies",
    "PASS positive/equality-edge-verifies",
    "PASS positive/struct-family-verifies",
    "PASS positive/emitters-agree-byte-identical",
    "PASS positive/ast-and-bytes-summaries-agree",
    "PASS positive/splitter-frames-six-sections",
    "PASS positive/link-unit-bounds",
    "PASS positive/main-export-required",
    "PASS positive/tail-census-stock-and-b3-agree",
    "PASS positive/linked-bytes-reverify",
    "PASS positive/header-only-module-verifies",
    "PASS positive/type-prefix-verifies",
    "PASS positive/code-prefix-verifies",
)

NEGATIVE_LINES = (
    "PASS negative/struct_get-type-index-out-of-range",
    "PASS negative/struct_get-field-index-out-of-range",
    "PASS negative/struct_get-plain-of-packed",
    "PASS negative/struct_set-immutable-field",
    "PASS negative/br_on_cast-unknown-label",
    "PASS negative/br_on_cast-label-arity",
    "PASS negative/truncated-magic-refused",
    "PASS negative/truncated-header-refused",
    "PASS negative/bad-magic-refused",
    "PASS negative/bad-version-refused",
    "PASS negative/truncated-length-leb-refused",
    "PASS negative/section-length-exceeds-input",
    "PASS negative/section-payload-overrun-refused",
    "PASS negative/splitter-payload-overrun-refused",
    "PASS negative/function-without-code-refused",
)

# Strict per-module GHC flags: the probe and every owned module it
# pulls in must compile clean.
GHC_FLAGS = (
    "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
    "-hide-all-packages",
    "-package", "base", "-package", "bytestring",
    "-package", "containers",
    "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
)


def _ghc() -> str | None:
    """Resolve the primary GHC, or None (real legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _ghc914() -> str | None:
    """Resolve the pinned 9.14 oracle GHC, or None (leg skips)."""
    cand = os.environ.get("PINNED_GHC_914", GHC914_DEFAULT)
    if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
        # The primary GHC already covers 9.14 when it *is* 9.14; the
        # second build is only interesting for a different compiler.
        primary = _ghc()
        if primary and Path(primary).resolve() == Path(cand).resolve():
            return None
        return cand
    return None


def _build_probe(ghc: str, tmp: Path, tag: str) -> tuple[Path, subprocess.CompletedProcess[str]]:
    """Write the probe and build it ``-Wall -Werror`` clean."""
    src = tmp / f"MbW189VerifierProbe{tag}.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / f"obj{tag}"
    objdir.mkdir()
    binary = tmp / f"probe{tag}"
    build = subprocess.run(
        [ghc, *GHC_FLAGS, str(src), "-outputdir", str(objdir),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return binary, build


def _run_probe(binary: Path, tmp: Path, tag: str) -> tuple[subprocess.CompletedProcess[str], Path]:
    env = dict(os.environ)
    wasm_out = tmp / f"w189-good{tag}.wasm"
    env["W189_WASM_OUT"] = str(wasm_out)
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        env=env,
    )
    return run, wasm_out


def _probe_file(binary: Path, mode: str, path: Path) -> str:
    run = subprocess.run(
        [str(binary), mode, str(path)], capture_output=True, text=True,
        timeout=120,
    )
    assert run.returncode == 0, f"probe {mode} crashed on {path.name}"
    return (run.stdout + run.stderr).strip()


class MbW189WasmGcVerifierTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe, cls.probe_build = _build_probe(ghc, tmp, "")
        cls.probe914_build = None
        if cls.probe_build.returncode != 0:
            cls.probe_run = cls.probe_build
            cls.probe_out = (cls.probe_build.stdout
                             + cls.probe_build.stderr)
            cls.wasm_path = tmp / "w189-good-missing.wasm"
            return
        cls.probe_run, cls.wasm_path = _run_probe(cls.probe, tmp, "")
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        ghc914 = _ghc914()
        if ghc914 is None:
            return
        _probe914, cls.probe914_build = _build_probe(ghc914, tmp, "-914")

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression: the exact newly-rejected shapes -------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed (hardened modules not -Wall -Werror "
            f"clean):\n{self.probe_build.stderr[-4000:]}")

    def test_probe_builds_914_clean(self) -> None:
        if self.probe914_build is None:
            self.skipTest("no second GHC 9.14 oracle available")
        assert self.probe914_build is not None
        self.assertEqual(
            self.probe914_build.returncode, 0,
            msg="probe build failed with GHC 9.14 "
            f"(foldl' import form?):\n{self.probe914_build.stderr[-4000:]}")

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg=f"probe failed:\n{self.probe_out[-4000:]}")

    def test_regression_legs(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- positive (+) --------------------------------------------------

    def test_positive_legs(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- negative (-) --------------------------------------------------

    def test_negative_legs(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    # -- emitted bytes validate through the file path ------------------

    def test_bytes_emitted(self) -> None:
        self.assertTrue(
            self.wasm_path.is_file(), msg="probe did not emit good bytes")
        self.assertGreater(self.wasm_path.stat().st_size, 8)
        self.assertTrue(
            any(line.startswith("bytes ") for line in
                self.probe_out.splitlines()),
            msg="probe did not report its emission")

    def test_file_matrix_good(self) -> None:
        out = _probe_file(self.probe, "--verify", self.wasm_path)
        self.assertIn("VERIFY-OK types=4 funcs=1", out)
        self.assertIn("SPLIT-OK 6",
                      _probe_file(self.probe, "--split", self.wasm_path))

    def test_file_matrix_truncated(self) -> None:
        good = self.wasm_path.read_bytes()
        tmp = self.wasm_path.parent
        cases = {
            "empty": (b"", "VERIFY-FAIL", "SPLIT-FAIL"),
            "trunc7": (good[:7], "VERIFY-FAIL", "SPLIT-FAIL"),
            "sidonly": (good[:9], "VERIFY-FAIL truncated",
                        "SPLIT-FAIL e2e-pipeline: truncated section length"),
            "fullminus1": (good[:-1], "VERIFY-FAIL", "SPLIT-FAIL"),
            "badmagic": (b"\x01" + good[1:], "VERIFY-FAIL bad magic",
                         "SPLIT-FAIL e2e-pipeline: bad magic"),
        }
        for name, (blob, verify_frag, split_frag) in cases.items():
            with self.subTest(case=name):
                path = tmp / f"w189-{name}.wasm"
                path.write_bytes(blob)
                verify_out = _probe_file(self.probe, "--verify", path)
                self.assertIn("VERIFY-FAIL", verify_out)
                for frag in verify_frag.split()[1:]:
                    self.assertIn(frag, verify_out)
                split_out = _probe_file(self.probe, "--split", path)
                self.assertIn("SPLIT-FAIL", split_out)
                for frag in split_frag.split()[1:]:
                    self.assertIn(frag, split_out)


if __name__ == "__main__":
    unittest.main()

