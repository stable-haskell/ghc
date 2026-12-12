-- SPDX-License-Identifier: Apache-2.0
-- | Triad for captured case-binder reps in 'JvmProductionLower'
-- (slot fficaps), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: an @addr@ case binder (@p_stat@ \/ @pctxt@ \/
--   @pdigest@ in the pinned corpus) captured by a saturation
--   closure was resynthesized as @lifted@, so the inner
--   @__hscore_fstat@ \/ @__hsbase_MD5Final@ refused as an
--   unsupported foreign signature despite an exact 'RtsCall' row.
-- * Positive: the same shapes now emit the exact RTS owner,
--   method, and descriptor.
-- * Negative: claiming @lifted@ for the captured case binder
--   still refuses fail-closed (no signature broadening).
-- Standalone (not run this wave): ghc --make -inative-hs/mstg
-- -inative-hs/driver -inative-hs/jstg JvmProductionFficapsCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "main"; moduleName = "FficapsCheck"

top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

soloCon, voidGlobal :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

wwId, aId, pId, satId, dsId, tagId, ctxId, digId :: MstgIdent
wwId = loc "ww" 0; aId = loc "a" 1; pId = loc "p_stat" 4
satId = loc "$wsat" 5; dsId = loc "ds4" 8; tagId = loc "tag" 2
ctxId = loc "pctxt" 4; digId = loc "pdigest" 6

b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing

voidArg :: MstgArg
voidArg = MVarArg voidGlobal

ffiMod :: [MstgBinder] -> MstgExpr -> String -> MstgModule
ffiMod entryArgs body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep res]) Nothing)

-- Saturation closure capturing the case binder(s); its body is the
-- foreign call under test, staged as a multi-result case.
satBind :: [MstgIdent] -> MstgExpr -> String -> MstgBind
satBind frees body res = MstgBind (b "$wsat" ["lifted"] 5)
  (MClosure "reentrant" "current" frees [b "void" [] 7] body
    (Just [MstgRep res]) Nothing)

addrCase :: MstgIdent -> MstgBinder -> MstgExpr -> MstgExpr
addrCase scrut binder body = MCase (MVar scrut) binder
  (MPrimAlt (MstgRep "addr")) [MstgAlt MDefaultAlt [] body]

fstatBody :: MstgExpr
fstatBody = MCase
  (MOp (MForeignStatic "ccall" "unsafe" "__hscore_fstat" True)
    [MVarArg wwId, MVarArg pId, voidArg] [MstgRep "int32"] Nothing)
  (b "wild2" ["int32"] 9) (MMultiAlt 1)
  [MstgAlt (MDataAlt soloCon) [b "ds4" ["int32"] 8] (MVar dsId)]

fstatMod :: String -> MstgModule
fstatMod pRep = ffiMod [b "ww" ["int32"] 0, b "a" ["addr"] 1]
  (addrCase aId (b "p_stat" [pRep] 4)
    (MLet False [satBind [wwId, pId] fstatBody "int32"] (MVar satId)))
  "lifted"

md5Body :: MstgExpr
md5Body = MCase
  (MOp (MForeignStatic "ccall" "unsafe" "__hsbase_MD5Final" True)
    [MVarArg digId, MVarArg ctxId, voidArg] [] Nothing)
  (b "wild" [] 10) (MMultiAlt 0)
  [MstgAlt (MDataAlt soloCon { miName = "(##)" }) [] (MVar tagId)]

md5Mod :: String -> MstgModule
md5Mod digRep = ffiMod
  [b "a1" ["addr"] 1, b "a2" ["addr"] 3, b "tag" ["lifted"] 2]
  (addrCase (loc "a1" 1) (b "pctxt" ["addr"] 4)
    (addrCase (loc "a2" 3) (b "pdigest" [digRep] 6)
      (MLet False [satBind [ctxId, digId, tagId] md5Body "lifted"]
        (MVar satId))))
  "lifted"

runMod :: MstgModule -> Either String ProductionProgram
runMod moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectCall :: String -> MstgModule -> String -> String -> String -> IO ()
expectCall label moduled owner meth desc = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog
                        && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth
      ++ " " ++ desc))

expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case runMod moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

main :: IO ()
main = do
  -- (+) regression/positive: captured addr case binder, fstat.
  expectCall "fstat-captured-addr" (fstatMod "addr")
    "ghcjvm/rts/PosixTermOps" "fstat" "(JLghcjvm/rts/Addr;)I"
  -- (+) captured addr case binders, MD5Final (state-only result).
  expectCall "md5final-captured-addr" (md5Mod "addr")
    "ghcjvm/rts/FingerprintMd5" "finish" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)V"
  -- (-) a lifted-claimed case binder keeps refusing: the foreign
  -- signature is not broadened to accept it.
  expectLeft "fstat-lifted-binder" (fstatMod "lifted")
  expectLeft "md5final-lifted-binder" (md5Mod "lifted")
  putStrLn "JvmProductionFficapsCheck: ok"
