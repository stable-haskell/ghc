-- SPDX-License-Identifier: Apache-2.0
-- | Triad for unix user/group safe rows (slot dbhs61): capi safe
-- getpwnam_r/getpwuid_r/getgrnam_r/getgrgid_r (User+ByteString
-- labels) and ccall safe getpwent/endpwent/setpwent/getgrent/
-- endgrent/setgrent to PosixUserDbOps *Safe legs via production.
-- Regression: pinned rows refused. Positive: each exact label emits
-- its leg. Negative: twins, wrong reps/arity/state/lanes refuse.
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
unitName = "main"; moduleName = "Userdb61Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
ids :: [MstgIdent]
ids = [loc "a0" 0, loc "a1" 1, loc "a2" 2, loc "a3" 3, loc "a4" 4]
aArgs :: [MstgArg]
aArgs = map v ids
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (if null formals then [b "state" ["void"] 0] else formals) op
        (Just (map MstgRep resReps)) Nothing)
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
wrap :: String -> String -> String -> String
wrap n modPath mac = "ghczuwrapperZC" ++ n ++ "ZCunixzm2zi8zi8zi0ZCSystemziPosixzi"
  ++ modPath ++ "ZC" ++ takeWhile (/= '_') mac ++ "zur"
userMod, bsMod :: String
userMod = "User"; bsMod = "UserziByteString"
-- (wrapper index, libc symbol, Java method, first lane)
rRows :: [(String, String, String, String)]
rRows =
  [ ("0", "getpwnam_r", "getpwnam_rSafe", "addr")
  , ("1", "getpwuid_r", "getpwuid_rSafe", "word32")
  , ("2", "getgrnam_r", "getgrnam_rSafe", "addr")
  , ("3", "getgrgid_r", "getgrgid_rSafe", "word32") ]
rDesc :: Bool -> String
rDesc addrFirst = "(Lghcjvm/rts/Fiber;"
  ++ (if addrFirst then "Lghcjvm/rts/Addr;" else "J")
  ++ "Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;JLghcjvm/rts/Addr;)I"
rFormals :: String -> [MstgBinder]
rFormals firstRep = [b "a0" [firstRep] 0, b "a1" ["addr"] 1
  , b "a2" ["addr"] 2, b "a3" ["word64"] 3, b "a4" ["addr"] 4]
rArgs :: [MstgArg]
rArgs = aArgs ++ [rwA]
entRows :: [(String, String, [String])]
entRows = [ ("getpwent", "getpwentSafe", ["addr"])
  , ("setpwent", "setpwentSafe", []), ("endpwent", "endpwentSafe", [])
  , ("getgrent", "getgrentSafe", ["addr"])
  , ("setgrent", "setgrentSafe", []), ("endgrent", "endgrentSafe", []) ]
main :: IO ()
main = do
  -- (+) regression/positive: every *_r wrapper, both label forms.
  mapM_ (\(n, mac, meth, firstRep) -> mapM_ (\mp -> expectCall (mp ++ mac)
    (mkMod "capi" "safe" (wrap n mp mac) rArgs ["int32"] (rFormals firstRep))
    ["ghcjvm/rts/PosixUserDbOps", meth, rDesc (firstRep == "addr")])
    [userMod, bsMod]) rRows
  -- (+) literal uid lane.
  expectCall "literal-uid"
    (mkMod "capi" "safe" (wrap "1" userMod "getpwuid_r")
      [lit "word32" "501", v (loc "a1" 1), v (loc "a2" 2), v (loc "a3" 3)
      , v (loc "a4" 4), rwA] ["int32"] (rFormals "word32"))
    ["PosixUserDbOps", "getpwuid_rSafe"]
  -- (+) ccall enumeration rows.
  mapM_ (\(label, meth, res) -> expectCall label
    (mkMod "ccall" "safe" label [rwA] res [])
    ["ghcjvm/rts/PosixUserDbOps", meth, "(Lghcjvm/rts/Fiber;)I"]) entRows
  -- (-) unsafe and ccall twins of a *_r row; capi twin of getpwent.
  expectLeft "unsafe-twin"
    (mkMod "capi" "unsafe" (wrap "0" userMod "getpwnam_r") rArgs ["int32"]
      (rFormals "addr"))
  expectLeft "ccall-twin"
    (mkMod "ccall" "safe" (wrap "0" userMod "getpwnam_r") rArgs ["int32"] (rFormals "addr"))
  expectLeft "capi-getpwent"
    (mkMod "capi" "safe" "getpwent" [rwA] ["addr"] [])
  -- (-) wrong result reps.
  expectLeft "wrong-r-result"
    (mkMod "capi" "safe" (wrap "1" bsMod "getpwuid_r") rArgs ["int64"] (rFormals "word32"))
  expectLeft "wrong-getpwent-result"
    (mkMod "ccall" "safe" "getpwent" [rwA] [] [])
  expectLeft "wrong-setpwent-result"
    (mkMod "ccall" "safe" "setpwent" [rwA] ["addr"] [])
  -- (-) short arity and non-token state.
  expectLeft "short-arity"
    (mkMod "capi" "safe" (wrap "2" userMod "getgrnam_r") aArgs ["int32"] (rFormals "addr"))
  expectLeft "nontoken-state"
    (mkMod "capi" "safe" (wrap "3" userMod "getgrgid_r")
      (aArgs ++ [v (loc "a0" 0)]) ["int32"] (rFormals "word32"))
  expectLeft "ent-extra-arg"
    (mkMod "ccall" "safe" "endgrent" [rwA, rwA] [] [])
  -- (-) wrong first/buflen lanes: word64 gid, int32 buflen.
  expectLeft "word64-gid"
    (mkMod "capi" "safe" (wrap "3" bsMod "getgrgid_r") rArgs ["int32"]
      (b "a0" ["word64"] 0 : drop 1 (rFormals "word32")))
  expectLeft "int32-buflen"
    (mkMod "capi" "safe" (wrap "0" bsMod "getpwnam_r") rArgs ["int32"]
      [b "a0" ["addr"] 0, b "a1" ["addr"] 1, b "a2" ["addr"] 2
      , b "a3" ["int32"] 3, b "a4" ["addr"] 4])
  putStrLn "JvmProductionUserdb61Check: ok"
