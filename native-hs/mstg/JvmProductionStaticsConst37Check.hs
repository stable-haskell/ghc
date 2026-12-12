-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for static-literal limits in 'JvmProductionStatics'
-- (slot const37): (R) regression: 'CharLit' above 1114111 was admitted
-- in wide numeric lanes as a plain word (no Char# holds it);
-- (+) valid boundary literals keep exact Linker word spellings --
-- max char (incl. a surrogate code point), negative zero and NaN raw
-- float/double bits, pinned function labels, lane-boundary numbers;
-- (-) fail-closed refusals: out-of-range/over-width/noncanonical
-- numerics, uppercase/short hex bits, non-function or unpinned labels.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionStaticsConst37Check.hs
module Main (main) where

import Control.Monad (unless)
import Text.Printf (printf)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionStatics (staticTables)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"
moduleName = "GHC.Internal.StaticsConst37Check"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just moduleName) ns name Nothing Nothing

identOf :: MstgIdent -> L.Identity
identOf i = L.Identity
  { L.identEntity = if miNamespace i == "d" then "constructor" else "binding"
  , L.identUnit = maybe "" id (miUnit i)
  , L.identModule = maybe "" id (miModule i)
  , L.identName = miName i
  , L.identNs = miNamespace i
  , L.identOrd = fmap fromInteger (miOrdinal i)
  , L.identParent = miParent i
  }

mkModule :: [String] -> [MstgArg] -> MstgModule
mkModule reps args = MstgModule
  { mstgUnit = unitName
  , mstgName = moduleName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = []
  , mstgAdvisory = []
  , mstgDataCons = [MstgDataCon (top "d" "MkT") (top "t" "T") 1
                      (toInteger (length reps)) (FieldReps (map MstgRep reps))]
  , mstgTyCons = []
  , mstgExternals = []
  , mstgItems = [MBindGroup False [MstgBind (MstgBinder (top "v" "tbl1") [MstgRep "lifted"] Nothing)
                    (MConRhs "singleton" (top "d" "MkT") args Nothing)]]
  }

litModule :: String -> MstgLit -> MstgModule
litModule rep lit = mkModule [rep] [MLitArg lit]

defArgs :: Either String L.Manifest -> Maybe [L.StaticArg]
defArgs (Right m) = case L.manifestStaticDefs m of
  [d] -> Just (L.staticDefArgs d)
  _ -> Nothing
defArgs (Left _) = Nothing

argsOf :: String -> MstgLit -> Maybe [L.StaticArg]
argsOf rep lit = defArgs (staticTables identOf (litModule rep lit))

bad :: String -> MstgLit -> Bool
bad rep lit = argsOf rep lit == Nothing

hexTableCase :: Bool
hexTableCase =
  let arg = MLitArg (LabelLit "hs_bytestring_lower_hex_table" "data")
      actual = staticTables identOf (mkModule ["addr","addr"] [arg,arg])
      expected = concatMap (printf "%02x" . fromEnum)
        (concatMap (printf "%02x") [0..255 :: Int] :: String)
  in case actual of
    Left _ -> False
    Right m -> case [(i, bytes) | L.Binding i _ L.KindAddr _ _ _ _ (Just bytes) _
                                      <- L.manifestBindings m] of
      [(i, bytes)] -> bytes == expected && defArgs actual ==
        Just [L.ArgStatic i "addr", L.ArgStatic i "addr"]
      _ -> False

checks :: [(String, Bool)]
checks =
  [ ("R-Base16-lowerTable", case argsOf "addr" (LabelLit "hs_bytestring_lower_hex_table" "data") of
        Just [L.ArgStatic _ "addr"] -> True
        _ -> False)
  , ("+all-octets-one-shared-address", hexTableCase)
  , ("-wrong-label-kind", bad "addr" (LabelLit "hs_bytestring_lower_hex_table" "function"))
  , ("-wrong-label-lane", bad "word" (LabelLit "hs_bytestring_lower_hex_table" "data"))
  , ("-unknown-table", bad "addr" (LabelLit "hs_bytestring_lower_hex_table2" "data"))
  , -- R: code points above 1114111 refused in every numeric lane.
    ("R-char-above-max-word", bad "word" (CharLit "1114112"))
  , ("R-char-above-max-int64", bad "int64" (CharLit "1114112"))
  , ("R-char-huge-word64", bad "word64" (CharLit "999999999"))
    -- +: max char, a surrogate code point, and NUL keep their words.
  , ("+char-max", argsOf "word" (CharLit "1114111") == Just [L.ArgWord "1114111"])
  , ("+char-surrogate", argsOf "word" (CharLit "55296") == Just [L.ArgWord "55296"])
  , ("+char-nul-int8", argsOf "int8" (CharLit "0") == Just [L.ArgWord "0"])
    -- +: negative zero raw bits survive in both float lanes.
  , ("+float-negzero", argsOf "float" (FloatBits "80000000") == Just [L.ArgWord "2147483648"])
  , ("+double-negzero", argsOf "double" (DoubleBits "8000000000000000")
      == Just [L.ArgWord "-9223372036854775808"])
    -- +: quiet/signaling/negative NaN payloads are never canonicalized.
  , ("+float-nan", argsOf "float" (FloatBits "7fc00000") == Just [L.ArgWord "2143289344"])
  , ("+float-snan", argsOf "float" (FloatBits "7f800001") == Just [L.ArgWord "2139095041"])
  , ("+double-nan", argsOf "double" (DoubleBits "7ff8000000000000")
      == Just [L.ArgWord "9221120237041090560"])
  , ("+double-neg-nan", argsOf "double" (DoubleBits "fff8000000000000")
      == Just [L.ArgWord "-2251799813685248"])
    -- +: pinned function labels in reference lanes (not only addr).
  , ("+label-libdw-addr", argsOf "addr" (LabelLit "libdwPoolRelease" "function")
      == Just [L.ArgLabel "libdwPoolRelease"])
  , ("+label-backtrace-boxed", argsOf "boxed" (LabelLit "backtraceFree" "function")
      == Just [L.ArgLabel "backtraceFree"])
    -- +: lane-boundary numbers wrap exactly as Long.parseLong reads.
  , ("+int64-min", argsOf "int64" (NumberLit "int64" "-9223372036854775808")
      == Just [L.ArgWord "-9223372036854775808"])
  , ("+word32-max", argsOf "word32" (NumberLit "word32" "4294967295")
      == Just [L.ArgWord "4294967295"])
  , ("+int8-min", argsOf "int8" (NumberLit "int8" "-128") == Just [L.ArgWord "-128"])
    -- -: char shape and lane refusals.
  , ("-char-negzero", bad "word" (CharLit "-0"))
  , ("-char-above-int8-lane", bad "int8" (CharLit "1114111"))
  , ("-char-float-rep", bad "float" (CharLit "65"))
    -- -: invalid numerics and word-width overflow fail closed.
  , ("-word-over64", bad "word" (NumberLit "word" "18446744073709551616"))
  , ("-int64-over", bad "int64" (NumberLit "int64" "9223372036854775808"))
  , ("-word8-over", bad "word8" (NumberLit "word8" "256"))
  , ("-int8-under", bad "int8" (NumberLit "int8" "-129"))
  , ("-number-negzero", bad "int" (NumberLit "int" "-0"))
  , ("-number-plus", bad "word" (NumberLit "word" "+5"))
  , ("-number-hex", bad "word" (NumberLit "word" "0x10"))
  , ("-number-type-mismatch", bad "int" (NumberLit "int64" "5"))
    -- -: hex bit patterns are exactly-width lowercase, never parsed.
  , ("-float-nan-uppercase", bad "float" (FloatBits "7FC00000"))
  , ("-float-negzero-short", bad "float" (FloatBits "8000000"))
  , ("-double-nan-uppercase", bad "double" (DoubleBits "7FF8000000000000"))
  , ("-double-negzero-short", bad "double" (DoubleBits "800000000000000"))
    -- -: only pinned function labels admit, only in reference lanes.
  , ("-label-data-free", bad "addr" (LabelLit "free" "data"))
  , ("-label-empty-what", bad "addr" (LabelLit "free" ""))
  , ("-label-enabled-capabilities", bad "addr" (LabelLit "enabled_capabilities" "data"))
  , ("-label-function-word-rep", bad "word" (LabelLit "libdwPoolRelease" "function"))
  ]

main :: IO ()
main = do
  let failures = [name | (name, ok) <- checks, not ok]
  mapM_ (\name -> hPutStrLn stderr ("FAIL " ++ name)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionStaticsConst37Check ok=" ++ show (length checks))
