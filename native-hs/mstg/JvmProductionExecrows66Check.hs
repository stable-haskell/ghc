-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned unix exec legs (slot execrows66):
-- @ccall unsafe execv/execvp [addr,addr,State#] -> [int32]@ lowered
-- to @PosixExecOps.execv/execvp (Addr,Addr)I@ and
-- @ccall unsafe execve [addr,addr,addr,State#] -> [int32]@ lowered
-- to @PosixExecOps.execve (Addr,Addr,Addr)I@, through production
-- lowering (rows in the already-wired 'foreignUnixExec' table).
--
-- Regression: bare @execv@/@execvp@/@execve@ were refused as
-- unsupported foreign calls. Positive: addr variables and null
-- address literals emit each exact RTS leg. Negative: @safe@ and
-- @capi@ twins, swapped/ short arity, wrong result rep, non-token
-- state, a lifted lane, and prefix sibling labels all refuse.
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
unitName = "main"; moduleName = "Execrows66Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
rwA :: MstgArg
rwA = MVarArg rwId
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
addrB :: String -> Integer -> MstgBinder
addrB n o = b n ["addr"] o
fileB, argvB, envB :: MstgBinder
fileB = addrB "file" 0; argvB = addrB "argv" 1; envB = addrB "env" 2
stB :: MstgBinder
stB = b "st" ["int32"] 3
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
args2, args3 :: [MstgArg]
args2 = [va "file" 0, va "argv" 1, rwA]
args3 = [va "file" 0, va "argv" 1, va "env" 2, rwA]
formals2, formals3 :: [MstgBinder]
formals2 = [fileB, argvB]; formals3 = [fileB, argvB, envB]
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label as resReps fs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) as
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] fs op
        (Just [MstgRep entryRes]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
desc2, desc3 :: String -> [String]
desc2 meth = ["ghcjvm/rts/PosixExecOps", meth, "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
desc3 meth = ["ghcjvm/rts/PosixExecOps", meth, "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
nullFile, nullArgv, nullEnv :: [MstgArg]
nullFile = MLitArg NullAddrLit : va "argv" 1 : [rwA]
nullArgv = [va "file" 0, MLitArg NullAddrLit, rwA]
nullEnv = [va "file" 0, va "argv" 1, MLitArg NullAddrLit, rwA]
main :: IO ()
main = do
  -- (+) regression/positive: each pinned shape emits its exact leg,
  -- and the pre-existing __hsunix_execvpe row stays intact.
  expectCall "execv-vars"
    (mkMod "ccall" "unsafe" "execv" args2 ["int32"] formals2) (desc2 "execv")
  expectCall "execvp-vars"
    (mkMod "ccall" "unsafe" "execvp" args2 ["int32"] formals2) (desc2 "execvp")
  expectCall "execve-vars"
    (mkMod "ccall" "unsafe" "execve" args3 ["int32"] formals3) (desc3 "execve")
  expectCall "execvpe-vars"
    (mkMod "ccall" "unsafe" "__hsunix_execvpe" args3 ["int32"] formals3) (desc3 "execvpe")
  -- (+) null address literals on addr lanes of each new leg.
  expectCall "execv-null-argv"
    (mkMod "ccall" "unsafe" "execv" nullArgv ["int32"] formals2) (desc2 "execv")
  expectCall "execvp-null-file"
    (mkMod "ccall" "unsafe" "execvp" nullFile ["int32"] formals2) (desc2 "execvp")
  expectCall "execve-null-env"
    (mkMod "ccall" "unsafe" "execve" nullEnv ["int32"] formals3) (desc3 "execve")
  -- (-) safe and capi twins of every new label.
  mapM_ (\lab -> expectLeft ("safe-" ++ lab)
    (mkMod "ccall" "safe" lab args2 ["int32"] formals2)) ["execv", "execvp"]
  expectLeft "safe-execve"
    (mkMod "ccall" "safe" "execve" args3 ["int32"] formals3)
  expectLeft "capi-execv"
    (mkMod "capi" "unsafe" "execv" args2 ["int32"] formals2)
  expectLeft "capi-execve"
    (mkMod "capi" "unsafe" "execve" args3 ["int32"] formals3)
  -- (-) swapped arity between the 2- and 3-operand legs, and the
  -- 3-operand __hsunix_execvpe shape under a bare execvp label.
  expectLeft "execv-3arity"
    (mkMod "ccall" "unsafe" "execv" args3 ["int32"] formals3)
  expectLeft "execvp-3arity"
    (mkMod "ccall" "unsafe" "execvp" args3 ["int32"] formals3)
  expectLeft "execve-2arity"
    (mkMod "ccall" "unsafe" "execve" args2 ["int32"] formals2)
  -- (-) wrong result rep, short arity (missing state token),
  -- non-token state, and a lifted carrier on an addr lane.
  mapM_ (\lab -> expectLeft ("rep64-" ++ lab)
    (mkMod "ccall" "unsafe" lab args2 ["int64"] formals2)) ["execv", "execvp"]
  expectLeft "rep64-execve"
    (mkMod "ccall" "unsafe" "execve" args3 ["int64"] formals3)
  expectLeft "short-arity"
    (mkMod "ccall" "unsafe" "execv" (take 2 args2) ["int32"] formals2)
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" "execvp"
      [va "file" 0, va "argv" 1, va "st" 3] ["int32"] (formals2 ++ [stB]))
  expectLeft "lifted-file"
    (mkMod "ccall" "unsafe" "execve" args3 ["int32"]
      [b "file" ["lifted"] 0, argvB, envB])
  -- (-) prefix sibling labels must not match the new bare rows.
  expectLeft "hsunix-execve"
    (mkMod "ccall" "unsafe" "__hsunix_execve" args3 ["int32"] formals3)
  expectLeft "plain-execvpe"
    (mkMod "ccall" "unsafe" "execvpe" args3 ["int32"] formals3)
  expectLeft "hsunix-execv"
    (mkMod "ccall" "unsafe" "__hsunix_execv" args2 ["int32"] formals2)
  putStrLn "JvmProductionExecrows66Check: ok"
