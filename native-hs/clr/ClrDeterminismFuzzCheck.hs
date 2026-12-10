-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Determinism and corrupt-MSTG refusal check for the CLR resume
-- door ('ClrFromMstg.resumableDllFromBytes' over 'CilDllWriter').
--
-- Legs (each prints @W272S7B <name> PASS|FAIL@; nonzero exit on any
-- failure):
--
-- * positive: one hand-built MSTG module resumes from canonical
--   @.bmstg@, @.mstg@ text, and auto-sniffed bytes to the same
--   verified @.dll@, twice per format; 'writeDll' and
--   'writeDllAnyCpu' on one hand-built assembly are likewise
--   byte-identical across calls.
-- * regression: truncations, trailing bytes, format swaps, empty
--   and garbage inputs refuse with @Left@ (never an exception).
-- * negative fuzz: every single-byte @xor 0xFF@ mutation of both
--   canonical forms either refuses or yields a @verifyDll@-clean
--   DLL; an escaping exception is a failure, never a crash.
--
-- The two output arguments also let a caller compare DLL bytes
-- across processes: @main DLL BMSTG MSTG@ writes the deterministic
-- DLL plus the canonical frozen forms of the fixture module.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll, writeDllAnyCpu)
import ClrFromMstg (ClrIrFormat (..), resumableDllFromBytes)
import MstgAst
  ( MstgBinder (..)
  , MstgBind (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRep (..)
  , MstgRhs (..)
  )
import MstgCodec (freezeBinary, freezeText)
import PeCliVerifier (verifyDll)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W272S7B " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 180 detail)

-- | Fixture identity in the fixture module.
gIdent :: String -> MstgIdent
gIdent n = MstgIdent (Just "test") (Just "Det") "v" n Nothing Nothing

intRep :: MstgRep
intRep = MstgRep "int"

-- | One export: @entry = 42@ as a nullary @Int#@ closure, the
-- smallest module the MSTG -> JSTG -> CIL lowering accepts.
fixtureModule :: MstgModule
fixtureModule = MstgModule "test" "Det" "jvm25" "2.2-draft" [] [] [] [] []
  [ MBindGroup True
      [ MstgBind (MstgBinder (gIdent "entry") [intRep] (Just True))
          (MClosure "reentrant" "current" [] []
            (MLit (NumberLit "int" "42")) (Just [intRep]) Nothing)
      ]
  ]

-- | Hand-built assembly for the raw writer determinism legs.
handAsm :: CilAssembly
handAsm = CilAssembly "W272S7BDet" version0000
  [ CilTypeDef "W272S7B" "Det" True True False sysObject []
      [ CilMethod "Answer" TInt32 [] True True False True [] Nothing
          [ILdcI4 42, IRet] Nothing False
      ]
  ] Nothing

-- | Resume bytes exception-safely: an escaping exception becomes a
-- distinct @Left@ marker the caller counts as failure for valid
-- inputs and as a crash (also failure) for corrupt ones.
resume :: ClrIrFormat -> BS.ByteString -> IO (Either String BS.ByteString)
resume fmt bytes = do
  outcome <- try (resumableDllFromBytes fmt bytes)
  case outcome of
    Left err -> pure (Left ("EXCEPTION: " ++ show (err :: SomeException)))
    Right res -> case res of
      Right dll -> do
        _ <- evaluate (BS.length dll)
        pure (Right dll)
      Left why -> pure (Left why)

expectRefused :: IORef Int -> String -> ClrIrFormat -> BS.ByteString -> IO ()
expectRefused ref name fmt bytes = do
  res <- resume fmt bytes
  case res of
    Left why -> report ref name (take 11 why /= "EXCEPTION: ") ("got=" ++ take 120 why)
    Right _ -> report ref name False "unexpected success"

isRight :: Either String BS.ByteString -> Bool
isRight (Right _) = True
isRight (Left _) = False

-- | Patch one byte of a canonical form.
patchByte :: BS.ByteString -> Int -> Word8 -> BS.ByteString
patchByte bs i v =
  BS.pack [if j == i then v else b | (j, b) <- zip [0 ..] (BS.unpack bs)]

-- | Fuzz one canonical form: every single-byte corruption must
-- refuse, or (when the mutation lands in inert content and still
-- re-freezes canonically) produce a verifier-clean DLL. An
-- exception at any offset is a failure.
fuzzForm :: IORef Int -> String -> ClrIrFormat -> BS.ByteString -> IO ()
fuzzForm ref name fmt bytes = do
  let offsets = [0 .. BS.length bytes - 1]
  outcomes <- mapM (\i -> resume fmt (patchByte bytes i
    (BS.index bytes i `xor` 0xFF))) offsets
  let isBad res = case res of
        Left why -> take 11 why == "EXCEPTION: "
        Right dll -> case verifyDll dll of
          Left _ -> True
          Right _ -> False
      bad = [(i, r) | (i, r) <- zip offsets outcomes, isBad r]
  report ref name (null bad)
    ("offsets=" ++ show (length offsets) ++ " bad=" ++ show (take 5 bad))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  args <- getArgs
  (dllOut, bmstgOut, mstgOut) <- case args of
    [d, b, m] -> pure (d, b, m)
    _ -> do
      hPutStrLn stderr "usage: ClrDeterminismFuzzCheck DLL BMSTG MSTG"
      exitFailure
  let binBytes = freezeBinary fixtureModule
      txtBytes = freezeText fixtureModule
  BS.writeFile bmstgOut binBytes
  BS.writeFile mstgOut txtBytes
  -- Positive: deterministic, verified, format-independent DLLs.
  bin1 <- resume FmtBmstg binBytes
  bin2 <- resume FmtBmstg binBytes
  txt1 <- resume FmtMstg txtBytes
  auto1 <- resume FmtAuto binBytes
  auto2 <- resume FmtAuto txtBytes
  mapM_ (\(nm, r) -> case r of
    Left why -> report ref nm False why
    Right _ -> report ref nm True "resumed") $
    [("p-bin-resume", bin1), ("p-txt-resume", txt1), ("p-auto-bin", auto1)
    , ("p-auto-txt", auto2)]
  report ref "p-determinism-bin" (bin1 == bin2 && isRight bin1)
    ("equal=" ++ show (bin1 == bin2))
  report ref "p-determinism-formats"
    (bin1 == txt1 && bin1 == auto1 && bin1 == auto2)
    ("bin=txt=auto: " ++ show (bin1 == txt1 && bin1 == auto1))
  case bin1 of
    Left why -> report ref "p-verify-dll" False why
    Right dll -> do
      BS.writeFile dllOut dll
      report ref "p-verify-dll"
        (either (const False) (const True) (verifyDll dll))
        ("len=" ++ show (BS.length dll))
  let pe64a = writeDll handAsm
      pe64b = writeDll handAsm
      anyA = writeDllAnyCpu handAsm
      anyB = writeDllAnyCpu handAsm
  report ref "p-determinism-writedll" (pe64a == pe64b && isRight pe64a) "pe64 twice"
  report ref "p-determinism-anycpu" (anyA == anyB && isRight anyA) "anycpu twice"
  -- Regression: structural corruption refuses before any DLL.
  mapM_ (\n -> expectRefused ref ("r-trunc-bin-" ++ show n) FmtBmstg
    (BS.take n binBytes)) [0, 1, 4, 5, 6, 10, BS.length binBytes `div` 2]
  mapM_ (\n -> expectRefused ref ("r-trunc-txt-" ++ show n) FmtMstg
    (BS.take n txtBytes)) [0, 1, 10, BS.length txtBytes `div` 2]
  expectRefused ref "r-trailing-bin" FmtBmstg (binBytes `BS.append` BS.pack [0])
  expectRefused ref "r-trailing-txt" FmtMstg (txtBytes `BS.append` BS.pack [32])
  expectRefused ref "r-swap-bin-as-txt" FmtMstg binBytes
  expectRefused ref "r-swap-txt-as-bin" FmtBmstg txtBytes
  expectRefused ref "r-empty-auto" FmtAuto BS.empty
  expectRefused ref "r-empty-bin" FmtBmstg BS.empty
  expectRefused ref "r-garbage-auto" FmtAuto (BS.pack [0xFF, 0, 1, 2, 3, 4, 5])
  expectRefused ref "r-garbage-txt" FmtMstg (BS.pack [0xFF, 0, 1, 2, 3])
  -- Negative fuzz: every single-byte mutation, both forms.
  fuzzForm ref "n-fuzz-bin" FmtBmstg binBytes
  fuzzForm ref "n-fuzz-txt" FmtMstg txtBytes
  fails <- readIORef ref
  putStrLn ("W272S7B SUMMARY failures=" ++ show fails)
  when (fails /= 0) $ do
    hPutStrLn stderr "ClrDeterminismFuzzCheck: FAILURES"
    exitFailure
