-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for reference-lane literal arguments in
-- 'JvmProductionLower' (slot nonnumref, Goal 0037), through the
-- public emitter only ('lowerProductionArchive' over a one-bind
-- closure whose body is one constructor application). No helper
-- exports are used.
--
-- Evidence (pinned corpus @demo-bootlib\/docs@, result25):
-- (R) three @non-numeric reference argument@ failures --
-- @LabelLit \\\"free\\\" \\\"function\\\"@ as the @addr@ argument of
-- @$winsertCFinalizer@ in @GHC.Internal.Conc.Signal.$wrunHandlersPtr@,
-- @LabelLit \\\"libdwPoolRelease\\\"\/\\\"backtraceFree\\\" \\\"function\\\"@
-- in @GHC.Internal.ExecutionStack.Internal.collectStackTrace1@, and
-- @RubbishLit [\\\"unlifted\\\"]@ fields of @EventManager@ rebuilt in
-- @GHC.Internal.Event.Manager.$wstep@ -- all refused in 'lowerRArg'.
-- (+) each shape now emits on the reference lane: pinned labels
-- through their exact RTS address calls (named in the class
-- bytes), single-rep reference rubbish as the lane zero.
-- (-) data or unpinned labels, zero\/multi\/word-lane rubbish in a
-- reference field, and string\/float-bits literals in an @addr@
-- field all still fail closed: no native address is constructed
-- and no word zero is widened into a reference.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionNonnumrefCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "ghc-internal"
modName = "NonnumrefCheck"

top :: String -> String -> MstgIdent
top ns n = MstgIdent (Just unitName) (Just modName) ns n Nothing Nothing

mkA, mkU, mkL, mkB :: MstgIdent
mkA = top "d" "MkA"; mkU = top "d" "MkU"
mkL = top "d" "MkL"; mkB = top "d" "MkB"

con :: MstgIdent -> String -> Integer -> String -> MstgDataCon
con c t tag rep = MstgDataCon c (top "t" t) tag 1 (FieldReps [MstgRep rep])

cons :: [MstgDataCon]
cons = [ con mkA "TA" 1 "addr", con mkU "TU" 2 "unlifted"
       , con mkL "TL" 3 "lifted", con mkB "TB" 4 "boxed" ]

mkMod :: MstgIdent -> MstgArg -> MstgModule
mkMod c arg = MstgModule
  { mstgUnit = unitName, mstgName = modName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = cons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind
      (MstgBinder (top "v" "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] [MstgBinder (MstgIdent Nothing Nothing "v" "i" Nothing (Just 1)) [MstgRep "int"] Nothing] (MCon c [arg])
        (Just [MstgRep "lifted"]) Nothing)

run :: MstgIdent -> MstgArg -> Either String ProductionProgram
run c arg = case lowerProductionArchive [mkMod c arg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram modName classes)

bytesOf :: ProductionProgram -> String
bytesOf prog = map (toEnum . fromIntegral)
  (concatMap (BS.unpack . snd) (prodClasses prog))

has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = needle `isInfixOf` bytesOf prog
has _ (Left _) = False

lit :: MstgLit -> MstgArg
lit = MLitArg

rub :: [String] -> MstgArg
rub reps = MLitArg (RubbishLit (map MstgRep reps))

checks :: [(String, Bool)]
checks =
  [ -- (R)\/(+) pinned function labels: exact RTS address calls.
    ("R-label-free", isR (run mkA (lit (LabelLit "free" "function"))))
  , ("+label-free-call", has "finalizerFreeAddress" (run mkA (lit (LabelLit "free" "function"))))
  , ("R-label-libdw", isR (run mkA (lit (LabelLit "libdwPoolRelease" "function"))))
  , ("+label-libdw-call", has "poolReleaseAddress" (run mkA (lit (LabelLit "libdwPoolRelease" "function"))))
  , ("R-label-backtrace", isR (run mkA (lit (LabelLit "backtraceFree" "function"))))
  , ("+label-backtrace-call", has "backtraceFreeAddress" (run mkA (lit (LabelLit "backtraceFree" "function"))))
  , ("+label-free-lifted-field", isR (run mkL (lit (LabelLit "free" "function"))))
    -- (R)\/(+) single reference-rep rubbish: the lane zero.
  , ("R-rubbish-unlifted", isR (run mkU (rub ["unlifted"])))
  , ("+rubbish-lifted", isR (run mkL (rub ["lifted"])))
  , ("+rubbish-addr", isR (run mkA (rub ["addr"])))
  , ("+rubbish-boxed", isR (run mkB (rub ["boxed"])))
    -- (-) only pinned function labels admit, only as functions.
  , ("-label-free-data", isL (run mkA (lit (LabelLit "free" "data"))))
  , ("-label-libdw-data", isL (run mkA (lit (LabelLit "libdwPoolRelease" "data"))))
  , ("-label-unpinned", isL (run mkA (lit (LabelLit "main" "function"))))
  , ("-label-empty-name", isL (run mkA (lit (LabelLit "" "function"))))
  , ("-label-empty-what", isL (run mkA (lit (LabelLit "free" ""))))
    -- (-) rubbish outside the single reference-rep row fails closed.
  , ("-rubbish-empty", isL (run mkU (rub [])))
  , ("-rubbish-two-reps", isL (run mkU (rub ["unlifted", "unlifted"])))
  , ("-rubbish-int-ref", isL (run mkU (rub ["int"])))
  , ("-rubbish-word-ref", isL (run mkL (rub ["word"])))
  , ("-rubbish-float-ref", isL (run mkA (rub ["float"])))
  , ("-rubbish-double-ref", isL (run mkA (rub ["double"])))
    -- (-) unchanged refusals on this lane.
  , ("-string-addr", isL (run mkA (lit (StringLit "00"))))
  , ("-floatbits-addr", isL (run mkA (lit (FloatBits "3f800000"))))
  ]
  where
    isR (Right _) = True
    isR (Left _) = False
    isL (Left _) = True
    isL (Right _) = False

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn "JvmProductionNonnumrefCheck: ok"
