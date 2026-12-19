-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the rep-poly identity lane transfer in
-- 'JvmProductionLower' (RepPolyWrappedVar2), through the public
-- 'lowerProductionProgram' output only:
-- (R) @foo = unsafeCoerce# \@IntRep \@AddrRep@ inlines to the
-- identity @\v -> v@ with @v :: TYPE IntRep@ and result
-- @TYPE AddrRep@; the tail @MVar v@ was refused as
-- "variable lane mismatch v" although GHC's code generator never
-- compares the lanes (one machine register natively).
-- (+) proved 64-bit machine-word formal -> @addr@ result delivers
-- @Addr.pure@ bits and @addr@ formal -> proved 64-bit word result
-- delivers the @Addr.token@ field, the exact bit-preserving
-- transfers @int2Addr#@\/@addr2Int#@ already emit; same-lane
-- identities keep their ordinary delivery (no @Addr@ transfer).
-- (-) narrow integer and FP formals\/results (@int32@, @word16@,
-- @float@, @double@), word <-> @lifted@, a cross-lane field or
-- unbound variable returned across the pair, and a two-lane
-- @addr@ result all keep the lane-mismatch refusal: only the
-- body-root direct formal at a proved 64-bit word rep transfers.
-- An unbound variable at an @addr@ (reference-lane) result never
-- reaches the word-position "unbound variable" refusal: 'lowerVarTail'
-- at 'ResR' delegates to 'lowerRArg', whose callee resolution refuses
-- earlier as "unknown callee u" (the exact discriminant asserted for
-- that construction below); the genuine "unbound variable u"
-- assertion is retained on the word-result unbound construction,
-- which reaches that refusal directly.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg -inative-hs/codegen JvmProductionReppolyCheck.hs
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  (ProductionLink (..), ProductionProgram (..), lowerProductionProgram)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
u :: String
u = "tu"
top :: String -> String -> String -> MstgIdent
top m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
binder :: String -> String -> String -> [String] -> MstgBinder
binder m ns n reps = MstgBinder (top m ns n) (map MstgRep reps) Nothing
fun :: String -> String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun m n args body res = MstgBind (binder m "v" n [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)
mkMod :: String -> String -> [MstgItem] -> MstgModule
mkMod m fieldRep items = MstgModule
  { mstgUnit = u, mstgName = m, mstgTarget = "jvm25", mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top m "d" "MkT") (top m "t" "T") 1 1
      (FieldReps [MstgRep fieldRep])]
  , mstgTyCons = [], mstgExternals = [], mstgItems = items }
mainBind :: String -> MstgBind
mainBind m = fun m "main" [binder m "v" "x" ["int"]]
  (MVar (top m "v" "x")) ["int"]
link1 :: MstgModule -> Either String ProductionLink
link1 mm = lowerProductionProgram [mm] (mstgName mm ++ ".main")
resOf :: MstgModule -> Maybe BS.ByteString
resOf mm = case link1 mm of
  Left _ -> Nothing
  Right l -> Just (BS.concat (map snd (prodClasses (plProgram l))))
hasL :: Either [Char] b -> String -> Bool
hasL (Left why) n = n `isInfixOf` why
hasL (Right _) _ = False
hasB :: MstgModule -> String -> Bool
hasB mm s = case resOf mm of
  Just b -> BS.pack ([0, fromIntegral (length s)] ++ map (fromIntegral . ord) s)
    `BS.isInfixOf` b
  Nothing -> False
okB :: MstgModule -> Bool
okB mm = resOf mm /= Nothing
-- | Diagnostic for a failed probe: the production refusal text, or
-- the unexpected 'Right' link shape when a negative unexpectedly
-- links (or a positive links without its required marker).
diagMod :: MstgModule -> String
diagMod mm = case link1 mm of
  Left why -> "Left: " ++ why
  Right l -> "Right: unexpected link (" ++ show (length classes)
    ++ " classes, " ++ show totalBytes ++ " bytes)"
    where classes = prodClasses (plProgram l)
          totalBytes = sum (map (BS.length . snd) classes)
-- | One-formal identity: @\v (formalRep) -> v@ at @resReps@.
idMod :: String -> String -> [String] -> MstgModule
idMod m formalRep resReps = mkMod m "word" [MBindGroup False
  [ fun m "foo" [binder m "v" "v" [formalRep]]
      (MVar (top m "v" "v")) resReps
  , mainBind m ]]
-- | Cross-lane field (not a direct formal) returned at @resReps@.
fieldMod :: String -> String -> [String] -> MstgModule
fieldMod m fieldRep resReps = mkMod m fieldRep [MBindGroup False
  [ fun m "foo" [binder m "v" "a" ["lifted"]]
      (MCase (MVar (top m "v" "a")) (binder m "v" "scr" ["lifted"]) MPolyAlt
        [MstgAlt (MDataAlt (top m "d" "MkT")) [binder m "v" "f" [fieldRep]]
          (MVar (top m "v" "f"))])
      resReps
  , mainBind m ]]
-- (R/+) the exact RepPolyWrappedVar2 shape: \v (int) -> addr.
mW2A, mI64A, mWd64, mA2W, mA2Wd64, mSame :: MstgModule
mW2A = idMod "R2" "int" ["addr"]
mI64A = idMod "R9" "int64" ["addr"]
mWd64 = idMod "R4" "word64" ["addr"]
mA2W = idMod "R3" "addr" ["int"]
mA2Wd64 = idMod "R10" "addr" ["word64"]
mSame = idMod "R11" "int" ["int"]
-- (-) FP and narrow-integer words are not proved 64-bit words.
mF32A, mDBLA, mN32A, mW16A, mA2F, mA2N :: MstgModule
mF32A = idMod "R12" "float" ["addr"]
mDBLA = idMod "R13" "double" ["addr"]
mN32A = idMod "R14" "int32" ["addr"]
mW16A = idMod "R15" "word16" ["addr"]
mA2F = idMod "R16" "addr" ["float"]
mA2N = idMod "R17" "addr" ["int32"]
-- (-) word <-> lifted, two-lane addr result, unbound variable.
mW2L, mL2W, mTup, mUnb, mUnbW :: MstgModule
mW2L = idMod "R5" "int" ["lifted"]
mL2W = idMod "R6" "lifted" ["int"]
mTup = idMod "R18" "int" ["addr", "addr"]
mUnb = mkMod "R8" "word" [MBindGroup False
  [ fun "R8" "foo" [binder "R8" "v" "v" ["int"]]
      (MVar (top "R8" "v" "u")) ["addr"]
  , mainBind "R8" ]]
-- (-) genuine unbound variable at a word result: reaches the
-- "unbound variable u" refusal in 'lowerVarTail' directly.
mUnbW = mkMod "R20" "word" [MBindGroup False
  [ fun "R20" "foo" [binder "R20" "v" "v" ["int"]]
      (MVar (top "R20" "v" "u")) ["int"]
  , mainBind "R20" ]]
-- (-) cross-lane fields returned across the pair.
mFieldW, mFieldA :: MstgModule
mFieldW = fieldMod "R7" "word" ["addr"]
mFieldA = fieldMod "R19" "addr" ["int"]
checks :: [(String, Bool, String)]
checks =
  [ ("R-int2addr-identity", okB mW2A && hasB mW2A "ghcjvm/rts/Addr"
      && hasB mW2A "(J)Lghcjvm/rts/Addr;", diagMod mW2A)
  , ("+int64-formal-addr-result", okB mI64A && hasB mI64A "pure", diagMod mI64A)
  , ("+word64-formal-addr-result", okB mWd64 && hasB mWd64 "pure", diagMod mWd64)
  , ("+addr2int-identity", okB mA2W && hasB mA2W "token", diagMod mA2W)
  , ("+addr2word64-identity", okB mA2Wd64 && hasB mA2Wd64 "token", diagMod mA2Wd64)
  , ("+same-lane-int-unchanged", okB mSame
      && not (hasB mSame "(J)Lghcjvm/rts/Addr;"), diagMod mSame)
  , ("-float2addr-refused", hasL (link1 mF32A) "variable lane mismatch", diagMod mF32A)
  , ("-double2addr-refused", hasL (link1 mDBLA) "variable lane mismatch", diagMod mDBLA)
  , ("-int32-formal-addr-refused", hasL (link1 mN32A) "variable lane mismatch", diagMod mN32A)
  , ("-word16-formal-addr-refused", hasL (link1 mW16A) "variable lane mismatch", diagMod mW16A)
  , ("-addr2float-refused", hasL (link1 mA2F) "variable lane mismatch", diagMod mA2F)
  , ("-addr2int32-refused", hasL (link1 mA2N) "variable lane mismatch", diagMod mA2N)
  , ("-word2lifted-refused", hasL (link1 mW2L) "variable lane mismatch", diagMod mW2L)
  , ("-lifted2word-refused", hasL (link1 mL2W) "variable lane mismatch", diagMod mL2W)
  , ("-two-lane-addr-refused", hasL (link1 mTup) "variable lane mismatch", diagMod mTup)
  , ("-unbound-var-addr-refused", hasL (link1 mUnb) "unknown callee u", diagMod mUnb)
  , ("-unbound-var-word-refused", hasL (link1 mUnbW) "unbound variable u", diagMod mUnbW)
  , ("-wordfield-addr-refused", hasL (link1 mFieldW) "variable lane mismatch", diagMod mFieldW)
  , ("-addrfield-int-refused", hasL (link1 mFieldA) "variable lane mismatch", diagMod mFieldA)
  ]
main :: IO ()
main = do
  let fails = [(n, d) | (n, ok, d) <- checks, not ok]
  mapM_ (\(n, d) -> hPutStrLn stderr ("FAIL " ++ n ++ ": " ++ d)) fails
  unless (null fails) exitFailure
  putStrLn ("JvmProductionReppolyCheck ok=" ++ show (length checks))
