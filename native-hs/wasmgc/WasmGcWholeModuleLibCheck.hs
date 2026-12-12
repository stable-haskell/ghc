-- SPDX-License-Identifier: Apache-2.0
-- | Whole-module WasmGC library triad for the pinned @-O0@ shape of
-- @module Lib where answer x = x + 1@: string-segment metadata tops
-- (@$trModule1@\/@$trModule3@) feeding @MConRhs@ data tops
-- (@$trModule2@\/@$trModule4@\/@$trModule@) beside the user closure
-- calling the external boxed-@Int@ @Num@ operator
-- (@GHC.Internal.Num.+ $fNumInt@). Pre-fix, whole-module mode kept
-- every collected top and refused with
-- @global data used as a value: main.Lib.$trModule1@. The fix roots
-- whole-module reachability at callable tops (See Note
-- [Whole-module WasmGC roots are callable tops] in
-- @MstgToWasmGc@): the genuine @answer@ export lowers through the
-- boxed-@Num@ lane and verifiable bytes; a callable top that does
-- reference a string segment still refuses fail-closed.
-- Build (pinned GHC):
--   ghc --make -O1 -threaded -hide-all-packages
--     -package base -package bytestring -package containers
--     -package directory -package filepath -package process
--     -inative-hs/wasmgc -inative-hs/mstg -inative-hs/jstg
--     -main-is Main native-hs/wasmgc/WasmGcWholeModuleLibCheck.hs
module Main (main) where

import Control.Monad (unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import System.Directory (findExecutable, getTemporaryDirectory)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hSetBuffering, stderr, stdout, BufferMode (..))
import System.Process (readProcessWithExitCode)

import MstgAst
import MstgToWasmGc (compileWholeModule)
import WasmGcAst (Instr (..), WasmExport (..), WasmFunc (..), WasmModule (..))
import WasmGcBinaryWriter (writeWasm)
import WasmGcVerifier (verifyWasmGcBytes)

newtype Tally = Tally Int
check :: IORef Tally -> String -> Bool -> IO ()
check ref name ok = do
  unless ok $ modifyIORef' ref (\(Tally n) -> Tally (n + 1))
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
expectRefusal :: IORef Tally -> String -> String -> Either String a -> IO ()
expectRefusal ref name needle result = case result of
  Left err -> check ref (name ++ " (refusal: " ++ err ++ ")") (needle `isInfixOf` err)
  Right _ -> check ref (name ++ " (unexpectedly accepted)") False

-- Producer-faithful pinned -O0 vocabulary (exact GHC identities).
ghcI :: String -> String -> String -> MstgIdent
ghcI mod_ ns name = MstgIdent (Just "ghc-internal") (Just mod_) ns name Nothing Nothing
libI :: String -> MstgIdent
libI name = MstgIdent (Just "main") (Just "Lib") "v" name Nothing Nothing
libO :: String -> MstgIdent
libO name = MstgIdent (Just "main") (Just "Lib") "v" name Nothing (Just 0)
liftedR, addrR, intR :: MstgRep
liftedR = MstgRep "lifted"
addrR = MstgRep "addr"
intR = MstgRep "int"
iC, moduleC, trNameSC, trNameDC :: MstgIdent
iC = ghcI "GHC.Internal.Types" "d" "I#"
moduleC = ghcI "GHC.Internal.Types" "d" "Module"
trNameSC = ghcI "GHC.Internal.Types" "d" "TrNameS"
trNameDC = ghcI "GHC.Internal.Types" "d" "TrNameD"
intT, moduleT, trNameT :: MstgIdent
intT = ghcI "GHC.Internal.Types" "t" "Int"
moduleT = ghcI "GHC.Internal.Types" "t" "Module"
trNameT = ghcI "GHC.Internal.Types" "t" "TrName"
numPlus, numDict :: MstgIdent
numPlus = ghcI "GHC.Internal.Num" "v" "+"
numDict = ghcI "GHC.Internal.Num" "v" "$fNumInt"
xB, satB :: MstgBinder
xB = MstgBinder (localIdent "x" 0) [liftedR] Nothing
satB = MstgBinder (localIdent "answer_sat" 0) [liftedR] Nothing
answerBody :: MstgExpr
answerBody =
  MLet False [MstgBind satB (MConRhs "current" iC [MLitArg (NumberLit "int" "1")] Nothing)]
    (MApp numPlus [MVarArg numDict, MVarArg (binderIdent xB), MVarArg (binderIdent satB)])
libModule :: MstgExpr -> MstgModule
libModule body = libModuleExtra body []
libModuleExtra :: MstgExpr -> [MstgItem] -> MstgModule
libModuleExtra body extraItems =
  MstgModule "main" "Lib" "wasmgc" "2.2-draft" [] []
    [ MstgDataCon iC intT 1 1 (FieldReps [intR])
    , MstgDataCon moduleC moduleT 1 2 (FieldReps [liftedR, liftedR])
    , MstgDataCon trNameSC trNameT 1 1 (FieldReps [addrR]) ]
    [ MstgTyCon intT [(iC, 1)], MstgTyCon moduleT [(moduleC, 1)]
    , MstgTyCon trNameT [(trNameSC, 1), (trNameDC, 2)] ]
    [ MstgExternal numDict 0 "absent" "other" (Just [liftedR]) Nothing
    , MstgExternal numPlus 1 "absent" "class-op" (Just [liftedR]) Nothing ]
    $ [ MStringItem (MstgBinder (libO "$trModule3") [addrR] (Just True)) "4c6962"
    , MStringItem (MstgBinder (libO "$trModule1") [addrR] (Just True)) "6d61696e"
    , MBindGroup False [MstgBind (MstgBinder (libO "$trModule2") [liftedR] (Just True))
        (MConRhs "dont-care" trNameSC [MVarArg (libO "$trModule1")] Nothing)]
    , MBindGroup False [MstgBind (MstgBinder (libO "$trModule4") [liftedR] (Just True))
        (MConRhs "dont-care" trNameSC [MVarArg (libO "$trModule3")] Nothing)]
    , MBindGroup False [MstgBind (MstgBinder (libI "$trModule") [liftedR] (Just True))
        (MConRhs "dont-care" moduleC [MVarArg (libO "$trModule2"), MVarArg (libO "$trModule4")] Nothing)]
    ]
    ++ extraItems
    ++ [ MBindGroup False [MstgBind (MstgBinder (libI "answer") [liftedR] (Just True))
        (MClosure "reentrant" "dont-care" [] [xB] body (Just [liftedR]) Nothing)] ]

exportNames :: WasmModule -> [String]
exportNames wm = [name | ExpFunc name _ <- wmExports wm]
answerHasAdd :: WasmModule -> Bool
answerHasAdd wm = any (any isAdd) (map wfBody (wmFuncs wm))
  where isAdd I_I64Add = True; isAdd _ = False

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  ref <- newIORef (Tally 0)
  let mm = libModule answerBody
      compiled = compileWholeModule wasmGcProfile mm
  -- Regression (exact pre-fix failure): pinned -O0 Lib shape compiles whole.
  case compiled of
    Left err -> check ref ("regression whole-module Lib compiles: " ++ err) False
    Right wm -> do
      let bytes = writeWasm wm
      check ref "regression genuine answer export" ("answer" `elem` exportNames wm)
      check ref "regression no fabricated main export" ("main" `notElem` exportNames wm)
      check ref "regression metadata tops not exported"
        (all (`notElem` exportNames wm) ["$trModule", "$trModule1", "$trModule2", "$trModule3", "$trModule4"])
      check ref "regression answer lowers Num.+ to i64 add (genuine body)" (answerHasAdd wm)
      case verifyWasmGcBytes bytes of
        Left err -> check ref ("regression internal verifier: " ++ err) False
        Right _summary -> check ref "regression internal verifier accepts bytes" True
      check ref "regression deterministic recompile"
        (compileWholeModule wasmGcProfile mm == Right wm)
      -- External verifier: wasmtime compile when available (SKIP otherwise).
      mWasmtime <- findExecutable "wasmtime"
      case mWasmtime of
        Nothing -> putStrLn "INFO external/wasmtime: SKIP (not on PATH)"
        Just exe -> do
          tmp <- getTemporaryDirectory
          let path = tmp </> "wasm-gc-whole-module-lib.wasm"
          BS.writeFile path bytes
          (rc, out, err) <- readProcessWithExitCode exe ["compile", path] ""
          check ref ("external wasmtime compile accepts bytes: " ++ out ++ err) (rc == ExitSuccess)
  -- Positive (+): a data top reachable from the callable root is kept/exported.
  let seed = libI "seed"
      posBody = MApp numPlus [MVarArg numDict, MVarArg (binderIdent xB), MVarArg seed]
      seedItem = MBindGroup False [MstgBind (MstgBinder seed [liftedR] (Just True))
        (MConRhs "dont-care" iC [MLitArg (NumberLit "int" "41")] Nothing)]
  case compileWholeModule wasmGcProfile (libModuleExtra posBody [seedItem]) of
    Left err -> check ref ("positive whole-module compiles: " ++ err) False
    Right wm -> do
      check ref "positive answer exported" ("answer" `elem` exportNames wm)
      check ref "positive reachable data top exported" ("seed" `elem` exportNames wm)
  -- Negative (-): callable root referencing the string segment refuses closed.
  let negBody = MCon trNameSC [MVarArg (libO "$trModule1")]
  expectRefusal ref "negative string segment as value from callable root"
    "global data used as a value" (compileWholeModule wasmGcProfile (libModule negBody))
  Tally fails <- readIORef ref
  when (fails > 0) $ do putStrLn (show fails ++ " FAILURES"); exitFailure
  putStrLn "ALL PASS"
  exitSuccess
