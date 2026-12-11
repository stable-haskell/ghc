-- SPDX-License-Identifier: Apache-2.0
-- | GOAL 0037 CLR bounds triad (w283-s9b): verified CIL/PE emission
-- for canonical MSTG -- unboxed Int32/Word32 primops, terminal
-- @tail. call@, deterministic bytes, and fail-closed PE/CLI table
-- bounds refusal on malformed/oversized input.
--
-- * @+@: tail-call assembly verifies twice byte-identically;
--   MSTG @uncheckedShiftRAInt32#@ / @addWord32#@ modules emit
--   bounds-clean DLLs.
-- * @-@: a 65536-parameter method (Param sequence is @u16@),
--   row counts past 0xFFFFFF, bad MZ/PE/truncated headers refuse.
-- * regression: the 65536-param method used to emit with a wrapped
--   Param sequence number instead of refusing.
module Main (main) where

import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Bits (xor)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import CilAst
  ( CallSite (..), CilAssembly (..), CilInstr (..), CilMethod (..)
  , CilType (..), CilTypeDef (..), CilTypeRef (..), sysObject, version0000 )
import CilDllWriter (checkTableRowBound, writeDll)
import ClrFromMstg (emitClrDll, evalEmittedDll, validateEmittedDllBounds)
import MstgAst
  ( MstgBinder (..), MstgBind (..), MstgExpr (..), MstgIdent (..), MstgItem (..)
  , MstgLit (..), MstgModule (..), MstgOp (..), MstgArg (..), MstgRep (..), MstgRhs (..) )
import PeCliVerifier (verifyDll)

report :: IORef Int -> String -> Bool -> IO ()
report ref name ok = do
  putStrLn ("W283S9B " ++ name ++ " " ++ (if ok then "PASS" else "FAIL"))
  modifyIORef' ref (\n -> if ok then n else n + 1)

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

refusedWith :: String -> Either String a -> Bool
refusedWith needle (Left why) = needle `isInfixOf` why
refusedWith _ (Right _) = False

plain :: String -> CilType -> [(String, CilType)] -> [CilInstr] -> CilMethod
plain n r ps b = CilMethod n r ps True True False True [] Nothing b Nothing False

selfRef :: CilTypeRef
selfRef = CilTypeRef Nothing "W283S9B" "Loop"

leafSite :: CallSite
leafSite = CallSite selfRef "Leaf" False [] TInt32 []

tailAsm :: CilAssembly
tailAsm = CilAssembly "W283S9B" version0000
  [ CilTypeDef "W283S9B" "Loop" True True False sysObject []
      [ plain "Leaf" TInt32 [] [ILdcI4 7, IRet]
      , plain "Loop" TInt32 [] [ITail (ICall leafSite), IRet]
      ] ] Nothing

wideAsm :: CilAssembly
wideAsm = CilAssembly "W283S9B" version0000
  [ CilTypeDef "W283S9B" "Wide" True True False sysObject []
      [ plain "Wide" TInt32
          [("p" ++ show i, TInt32) | i <- [1 .. 65536 :: Int]]
          [ILdcI4 0, IRet] ] ] Nothing

ident :: String -> MstgIdent
ident n = MstgIdent (Just "test") (Just "Bounds") "v" n Nothing Nothing

primModule :: String -> String -> MstgModule
primModule name op = MstgModule "test" "Bounds" "jvm25" "2.2-draft"
  [] [] [] [] []
  [ MBindGroup True
      [ MstgBind (MstgBinder (ident name) [MstgRep "int32"] (Just True))
          (MClosure "reentrant" "current" [] []
            (MOp (MPrimOp op)
              [MLitArg (NumberLit "int" "-16"), MLitArg (NumberLit "int" "2")]
              [MstgRep "int32"] Nothing)
            (Just [MstgRep "int32"]) Nothing) ] ]

patch :: BS.ByteString -> Int -> BS.ByteString
patch bs i = BS.pack [if j == i then BS.index bs i `xor` 0xFF else b
  | (j, b) <- zip [0 ..] (BS.unpack bs)]

main :: IO ()
main = do
  ref <- newIORef (0 :: Int)
  -- (+) verified deterministic tail-call emission, twice identical.
  let dll1 = writeDll tailAsm
  report ref "plus-tailcall-verify" $
    case dll1 of
      Right dll -> isRight (verifyDll dll) && writeDll tailAsm == dll1
      Left _ -> False
  -- (+) unboxed Int32/Word32 primops through the MSTG resume door.
  mapM_ (\op -> report ref ("plus-primop-" ++ op) $
    case emitClrDll (primModule "entry" op) of
      Right dll -> isRight (validateEmittedDllBounds dll)
      Left _ -> False)
    ["uncheckedShiftRAInt32#", "addWord32#"]
  -- (-) Param u16 sequence bound: 65536 params must refuse.
  report ref "minus-param-bound" $ refusedWith "param" (writeDll wideAsm)
  -- (-) CLI tilde row-count bound (0xFFFFFF), unit form.
  report ref "minus-row-bound" $
    refusedWith "row" (checkTableRowBound "MethodDef" 0x1000000)
      && isRight (checkTableRowBound "MethodDef" 0xFFFFFF)
  -- (-) malformed PE/CLI headers refuse at the bounds gate.
  case dll1 of
    Right dll -> do
      report ref "minus-bad-mz" $
        refusedWith "MZ" (validateEmittedDllBounds (patch dll 0))
      report ref "minus-truncated" $
        isRight (validateEmittedDllBounds (BS.take 16 dll)) == False
      report ref "minus-eval-bad-header" $
        case evalEmittedDll (patch dll 0) "Leaf" [] of
          Left _ -> True
          Right _ -> False
    Left _ -> report ref "minus-bad-mz" False
  failures <- readIORef ref
  putStrLn ("W283S9B failures=" ++ show failures)
  when (failures > 0) exitFailure
