-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for modified-UTF-8 string constants in
-- 'JvmProductionLower' (upstream T1103):
-- (R) a non-ASCII string constant (slice-1 entry name; archive CAF
-- key carrying a Japanese binder name) was refused as
-- "non-ASCII pool string";
-- (+) BMP (2- and 3-byte), supplementary (CESU-8 surrogate pair),
-- and NUL string constants emit the exact JVMS 4.4.7 bytes, and a
-- constant at exactly 65535 encoded bytes lowers;
-- (-) constants over 65535 encoded bytes (counted in MUTF-8 bytes,
-- not characters: 21844 BMP chars and 10923 astral chars are both
-- over) fail closed. Class/field/method/descriptor names keep the
-- ASCII name lane. Standalone:
-- ghc --make -XTupleSections -inative-hs/{mstg,driver,jstg,ghcd,plan,codegen,native-cli}
--     native-hs/mstg/JvmProductionMutf210Check.hs
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import qualified JvmClosureLower as Closure (checkUtf8Limit)
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionModule, lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName :: String
unitName = "mutf210"

topFor :: String -> String -> String -> MstgIdent
topFor m ns n = MstgIdent (Just unitName) (Just m) ns n Nothing Nothing

topB :: String -> String -> [String] -> MstgBinder
topB m n reps = MstgBinder (topFor m "v" n) (map MstgRep reps) Nothing

mkMod :: String -> [MstgItem] -> MstgModule
mkMod m items = MstgModule
  { mstgUnit = unitName, mstgName = m, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = items }

-- Slice-1 lane: the entry string "@<module>.main@" rides OLdcString.
slice1 :: String -> Either String ProductionProgram
slice1 modName = lowerProductionModule
  (mkMod modName [MBindGroup False
    [ MstgBind (MstgBinder (topFor modName "v" "entry") [MstgRep "lifted"] (Just False))
        (MThunk (MLit (NumberLit "int" "0"))) ]])
  "entry"

cafModName :: String
cafModName = "MutfCaf"

cafName :: String
cafName = ['\x3066', '\x3059', '\x3068'] ++ "3"

fun :: String -> [MstgBinder] -> MstgExpr -> [String] -> MstgBind
fun n args body res = MstgBind (topB cafModName n [])
  (MClosure "reentrant" "" [] args body (Just (map MstgRep res)) Nothing)

cafMkT :: MstgIdent
cafMkT = topFor cafModName "d" "MkT"

-- Archive lane: the Japanese-named CAF is referenced from the entry,
-- so its registry key (a CPushString constant) carries the raw name.
cafMod :: MstgModule
cafMod = MstgModule
  { mstgUnit = unitName, mstgName = cafModName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon cafMkT (topFor cafModName "t" "T") 1 1
                      (FieldReps [MstgRep "word"])]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [workerBind, cafBind, entryBind]] }
  where
    workerBind = fun "worker" [topB cafModName "y" ["int"]]
      (MVar (topFor cafModName "v" "y")) ["int"]
    cafBind = MstgBind (topB cafModName cafName ["lifted"])
      (MClosure "updatable" "caf" [] [] (MVar (topFor cafModName "v" "worker"))
        (Just [MstgRep "lifted"]) Nothing)
    entryBind = fun "entry" [topB cafModName "x" ["int"]] entryBody ["int"]
    entryBody = MCase (MApp (topFor cafModName "v" cafName)
        [MVarArg (topFor cafModName "v" "x")])
      (topB cafModName "scr" ["lifted"]) MPolyAlt
      [MstgAlt (MDataAlt cafMkT) [topB cafModName "f" ["word"]]
         (MVar (topFor cafModName "v" "f"))]

archiveCaf :: Either String ProductionProgram
archiveCaf = case lowerProductionArchive [cafMod] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram cafModName classes)

allBytes :: Either String ProductionProgram -> Either String [Word8]
allBytes outcome = fmap (concatMap (BS.unpack . snd) . prodClasses) outcome

hasBytes :: [Word8] -> Either String ProductionProgram -> Bool
hasBytes needle outcome = case allBytes outcome of
  Right bytes -> needle `isInfixOf` bytes
  Left _ -> False

isRight :: Either String a -> Bool
isRight (Right _) = True
isRight (Left _) = False

bad :: String -> Either String a -> Bool
bad needle (Left why) = needle `isInfixOf` why
bad _ (Right _) = False

-- Hand-computed JVMS 4.4.7 encodings (independent oracle).
teBytes, suBytes, toBytes :: [Word8]
teBytes = [227, 129, 166]   -- U+3066
suBytes = [227, 129, 153]   -- U+3059
toBytes = [227, 129, 168]   -- U+3068
hitoBytes, genBytes, mushiBytes :: [Word8]
hitoBytes = [228, 186, 186] -- U+4EBA
genBytes = [233, 150, 147]  -- U+9593
mushiBytes = [232, 153, 171] -- U+866B
uumlBytes :: [Word8]
uumlBytes = [195, 188]      -- U+00FC, two-byte form
smileBytes :: [Word8]
smileBytes = [237, 160, 189, 237, 184, 128] -- U+1F600 as CESU-8 pair
nulBytes :: [Word8]
nulBytes = [192, 128]       -- U+0000 in modified UTF-8
mainSuffix :: [Word8]
mainSuffix = [46, 109, 97, 105, 110] -- ".main"

checks :: [(String, Bool)]
checks =
  [ -- (R) T1103-shaped: Japanese string constants no longer refused.
    ("R-slice1-japanese", hasBytes (teBytes ++ suBytes ++ toBytes)
      (slice1 ("Uni" ++ ['\x3066', '\x3059', '\x3068'] ++ "Test")))
  , ("R-archive-caf-japanese", hasBytes (teBytes ++ suBytes ++ toBytes ++ [51])
      archiveCaf)
    -- (+) BMP kanji, two-byte form, supplementary, NUL.
  , ("+bmp-kanji", hasBytes (hitoBytes ++ genBytes ++ mushiBytes)
      (slice1 ['\x4EBA', '\x9593', '\x866B']))
  , ("+two-byte", hasBytes uumlBytes (slice1 "M\xFCnchen"))
  , ("+supplementary", hasBytes (smileBytes ++ mainSuffix)
      (slice1 ['\x1F600']))
  , ("+nul", hasBytes ([65] ++ nulBytes ++ [66] ++ mainSuffix)
      (slice1 "A\0B"))
    -- The generated "mstg/prod/" prefix and "$Host" suffix consume
    -- 15 bytes before the simple name. Check the exact class-name
    -- boundary and exercise the raw encoded-text ceiling separately.
  , ("+boundary-exact", isRight (slice1 (replicate 65520 'a')))
  , ("+exact-mutf8", isRight (Closure.checkUtf8Limit "cp"
      (replicate 10922 '\x1F600' ++ "\x3066")))
  , ("-over-mutf8", bad "cp: utf8 constant exceeds 65535 bytes" (Closure.checkUtf8Limit "cp"
      (replicate 10922 '\x1F600' ++ "\x3066!")))
    -- (-) over-limit in encoded bytes, not characters.
  , ("-over-ascii", bad "utf8 constant exceeds 65535 bytes"
      (slice1 (replicate 65521 'a')))
  , ("-over-bmp-bytes", bad "utf8 constant exceeds 65535 bytes"
      (slice1 (replicate 21844 '\x3066')))
  , ("-over-astral-bytes", bad "utf8 constant exceeds 65535 bytes"
      (slice1 (replicate 10923 '\x1F600')))
  ]

main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionMutf210Check ok=" ++ show (length checks))
