-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for 'JvmProductionStatics': (R) regression pins that
-- 'dataManifest' stays strict and unchanged on code-free modules,
-- (+) positive mixed-module tables with exact char/float/double/label
-- wire words and a reference to declared code, (-) fail-closed refusals
-- for unbound references, duplicate binders, and malformed literals.
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmProductionStaticsCheck.hs
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as L
import MstgAst
import JvmProductionStatics (dataManifest, staticTables)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, moduleName :: String
unitName = "ghc-internal"
moduleName = "GHC.Internal.StaticsCheck"

top :: String -> String -> MstgIdent
top ns name = MstgIdent (Just unitName) (Just moduleName) ns name Nothing Nothing

binder :: String -> String -> [String] -> MstgBinder
binder ns name reps = MstgBinder (top ns name) (map MstgRep reps) Nothing

-- The production identity provider shape (see JvmProductionLower).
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

mkModule :: [String] -> [MstgItem] -> MstgModule
mkModule reps items = MstgModule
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
  , mstgItems = items
  }

stringItem :: MstgItem
stringItem = MStringItem (binder "v" "str1" ["addr"]) "6869"

closureBody :: MstgExpr
closureBody = MVar (top "v" "code1")

codeBindFor :: String -> MstgBind
codeBindFor name = MstgBind (binder "v" name ["lifted"])
  (MClosure "up" "dont-care" [] [] closureBody Nothing Nothing)

codeBind :: MstgBind
codeBind = codeBindFor "code1"

conBind :: [MstgArg] -> MstgBind
conBind args = MstgBind (binder "v" "tbl1" ["lifted"])
  (MConRhs "singleton" (top "d" "MkT") args Nothing)

litModule :: String -> MstgLit -> MstgModule
litModule rep lit = mkModule [rep] [MBindGroup False [conBind [MLitArg lit]]]

defArgs :: Either String L.Manifest -> Maybe [L.StaticArg]
defArgs (Right m) = case L.manifestStaticDefs m of
  [d] -> Just (L.staticDefArgs d)
  _ -> Nothing
defArgs (Left _) = Nothing

bindingNames :: Either String L.Manifest -> Maybe [String]
bindingNames (Right m) = Just (map (L.identName . L.bindingId) (L.manifestBindings m))
bindingNames (Left _) = Nothing

type Check = (String, Bool, String)

-- | Equality case carrying actual/expected detail for stderr on failure;
-- the detail thunk is only forced when the case fails.
eqCase :: (Eq a, Show a) => String -> a -> a -> Check
eqCase name expected actual =
  (name, actual == expected, "expected=" ++ show expected ++ " actual=" ++ show actual)

-- | Refusal case for 'staticTables': passes only on a 'Left', whose
-- message is the detail reported on failure.
badCase :: String -> MstgModule -> Check
badCase name mm = case staticTables identOf mm of
  Left err -> (name, True, err)
  Right _ -> (name, False, "unexpectedly accepted by staticTables")

-- | Refusal case for an arbitrary manifest result (here 'dataManifest').
leftCase :: String -> Either String L.Manifest -> Check
leftCase name res = case res of
  Left err -> (name, True, err)
  Right _ -> (name, False, "unexpectedly accepted")

mixedLits :: MstgModule
mixedLits = mkModule ["word", "float", "double", "addr"]
  [ stringItem
  , MBindGroup False [conBind
      [ MLitArg (CharLit "65")
      , MLitArg (FloatBits "3f800000")
      , MLitArg (DoubleBits "bff0000000000000")
      , MLitArg (LabelLit "free" "function") ]]
  , MBindGroup False [codeBind]
  ]

-- Regression shape from job-1943 (hartel-sched Main): the static
-- binding @r_nextlevel@ is @I#@ applied to one rubbish literal
-- whose single rep is the @int@ field rep itself.
realRubbish :: MstgModule
realRubbish = mkModule ["int"]
  [ MBindGroup False [ MstgBind (binder "v" "r_nextlevel" ["lifted"])
      (MConRhs "singleton" (top "d" "MkT")
        [MLitArg (RubbishLit [MstgRep "int"])] Nothing) ] ]

rubbishModule :: String -> [String] -> MstgModule
rubbishModule rep reps = litModule rep (RubbishLit (map MstgRep reps))

-- Regression shape from unpack_sums_4 (probe914 smoke): pinned
-- final STG is the static @t = MkT! [2# t]@ over field reps
-- @[word, lifted]@ (unboxed-sum tag slot is @WordRep@), while
-- the literal @2#@ is @MachInt@/@IntRep@, i.e. MSTG
-- @NumberLit \"int\" \"2\"@ on the @word@ field.
realSumTag :: MstgModule
realSumTag = mkModule ["word", "lifted"]
  [ MBindGroup False [ MstgBind (binder "v" "t" ["lifted"])
      (MConRhs "singleton" (top "d" "MkT")
        [MLitArg (NumberLit "int" "2"), MVarArg (top "v" "t")] Nothing) ] ]

codeFree :: MstgModule
codeFree = mkModule ["word"]
  [ stringItem
  , MBindGroup False [conBind [MLitArg (NumberLit "word" "18446744073709551615")]]
  ]

codeRef :: MstgModule
codeRef = mkModule ["lifted"]
  [ MBindGroup False [codeBind]
  , MBindGroup False [conBind [MVarArg (top "v" "code1")]]
  ]

unboundRef :: MstgModule
unboundRef = mkModule ["lifted"]
  [MBindGroup False [conBind [MVarArg (top "v" "nope")]]]

-- Regression shape from upstream simpl021 (live246 probe): the
-- defining module's big 'Integer' constant, materialized into the
-- importing module by 'synthManifest' from its pre-CorePrep
-- interface unfolding, is 'IP#' applied to a 'LitNumBigNat' over
-- the '@unlifted@' ('ByteArray#') field. No static wire encoding
-- exists for that shape (the Linker admits no byte-array payload
-- in a static argument), so 'plan' must refuse it fail-closed;
-- the adapters now keep such constants as plain external entries
-- instead of synthesizing this binding (see 'argLit' in
-- 'StgToMstg' and its twin in 'GhcJvm.Frontend.Export'). The
-- small-constant twin ('IS#' over an '@int@' field, '123') and a
-- reference-shaped '@unlifted@' field remain representable.
bigNatUnlifted :: MstgModule
bigNatUnlifted = litModule "unlifted" (NumberLit "bignat" "12345678901234567890123")

unliftedRef :: MstgModule
unliftedRef = mkModule ["unlifted"]
  [ MBindGroup False [codeBind]
  , MBindGroup False [conBind [MVarArg (top "v" "code1")]]
  ]

dupStaticCode :: MstgModule
dupStaticCode = mkModule ["word"] [stringItem, MBindGroup False [codeBindFor "str1"]]

checks :: [Check]
checks =
  [ -- R: dataManifest is unchanged and strict.
    eqCase "R-codefree-agrees"
      (dataManifest identOf codeFree) (staticTables identOf codeFree)
  , eqCase "R-codefree-word-wrap"
      (Just [L.ArgWord "-1"]) (defArgs (dataManifest identOf codeFree))
  , leftCase "R-mixed-strict" (dataManifest identOf mixedLits)
    -- +: mixed tables omit only executable code.
  , eqCase "+mixed-bindings"
      (Just ["str1", "tbl1"]) (bindingNames (staticTables identOf mixedLits))
    -- DoubleBits "bff0000000000000" (-1.0) as the signed 64-bit word the
    -- Linker reads via Long.parseLong is -4616189618054758400; the former
    -- expectation -4503599627370496 is the signed pattern of
    -- "fff0000000000000" (-infinity), not of the input bits.
  , eqCase "+mixed-literal-words"
      (Just [ L.ArgWord "65", L.ArgWord "1065353216"
            , L.ArgWord "-4616189618054758400", L.ArgLabel "free" ])
      (defArgs (staticTables identOf mixedLits))
    -- R/+job-1943: exact single matching scalar integer word-lane
    -- rubbish lowers to the lane zero ArgWord "0", like the
    -- expression wordRubbishLit row in JvmProductionLower.
  , eqCase "R-rubbish-int-real-shape"
      (Just [L.ArgWord "0"]) (defArgs (staticTables identOf realRubbish))
  , eqCase "+rubbish-word64"
      (Just [L.ArgWord "0"]) (defArgs (staticTables identOf (rubbishModule "word64" ["word64"])))
  , eqCase "+rubbish-int32"
      (Just [L.ArgWord "0"]) (defArgs (staticTables identOf (rubbishModule "int32" ["int32"])))
    -- R/+unpack_sums_4: an @int@ number literal on the @word@
    -- sum-tag field is the identical 64-bit pattern when the
    -- canonical value lies in both lanes (0 <= n < 2^63).
  , eqCase "R-sumtag-int-on-word-real-shape"
      (Just [L.ArgWord "2", L.ArgStatic (identOf (top "v" "t")) "binding"])
      (defArgs (staticTables identOf realSumTag))
  , eqCase "+intlit-word-zero"
      (Just [L.ArgWord "0"])
      (defArgs (staticTables identOf (litModule "word" (NumberLit "int" "0"))))
  , eqCase "+intlit-word-maxint"
      (Just [L.ArgWord "9223372036854775807"])
      (defArgs (staticTables identOf (litModule "word" (NumberLit "int" "9223372036854775807"))))
  , eqCase "+ref-declared-code"
      (Just [L.ArgStatic (identOf (top "v" "code1")) "binding"])
      (defArgs (staticTables identOf codeRef))
    -- simpl021 triad: the small-'Integer' twin ('IS#' over '@int@',
    -- '123') and a reference-shaped '@unlifted@' field plan exactly;
    -- the big-'Integer' shape ('IP#' over '@unlifted@' carrying a
    -- 'bignat' number) refuses on every lane (see '-bignat-*' below).
  , eqCase "+intlit-int-small-integer"
      (Just [L.ArgWord "123"])
      (defArgs (staticTables identOf (litModule "int" (NumberLit "int" "123"))))
  , eqCase "+ref-unlifted-declared-code"
      (Just [L.ArgStatic (identOf (top "v" "code1")) "binding"])
      (defArgs (staticTables identOf unliftedRef))
    -- -: fail closed.
  , badCase "-unbound-ref" unboundRef
  , badCase "-duplicate-static-code" dupStaticCode
  , badCase "-label-data" (litModule "addr" (LabelLit "free" "data"))
  , badCase "-label-unknown" (litModule "addr" (LabelLit "main" "function"))
  , badCase "-label-word-rep" (litModule "word" (LabelLit "free" "function"))
  , badCase "-float-uppercase" (litModule "float" (FloatBits "3F800000"))
  , badCase "-float-short" (litModule "float" (FloatBits "3f80000"))
  , badCase "-double-in-float-rep" (litModule "float" (DoubleBits "3ff0000000000000"))
  , badCase "-char-negative" (litModule "word" (CharLit "-1"))
  , badCase "-char-noncanonical" (litModule "word" (CharLit "065"))
  , badCase "-char-addr-rep" (litModule "addr" (CharLit "65"))
  , badCase "-string-lit-arg" (litModule "addr" (StringLit "6869"))
    -- -rubbish: only exactly one rep, exactly the field rep, on a
    -- scalar integer word lane, is admitted; everything else
    -- refuses fail-closed (no mixing, no reference, no ambiguous).
  , badCase "-rubbish-wrong-width" (rubbishModule "int64" ["int"])
  , badCase "-rubbish-wrong-rep" (rubbishModule "word" ["int"])
  , badCase "-rubbish-wrong-rep2" (rubbishModule "int" ["word"])
  , badCase "-rubbish-zero-reps" (rubbishModule "int" [])
  , badCase "-rubbish-two-reps" (rubbishModule "int" ["int", "int"])
  , badCase "-rubbish-mixed-reps" (rubbishModule "int" ["int", "word"])
  , badCase "-rubbish-ref-lifted" (rubbishModule "lifted" ["lifted"])
  , badCase "-rubbish-ref-addr" (rubbishModule "addr" ["addr"])
  , badCase "-rubbish-ref-boxed" (rubbishModule "boxed" ["boxed"])
  , badCase "-rubbish-ref-unlifted" (rubbishModule "unlifted" ["unlifted"])
  , badCase "-rubbish-float" (rubbishModule "float" ["float"])
  , badCase "-rubbish-double" (rubbishModule "double" ["double"])
    -- -intlit-on-word: only the evidenced @int@-on-@word@ pair,
    -- canonical and in both lanes, is admitted. The reverse
    -- spelling, narrow/other-width pairs, out-of-lane values,
    -- and non-canonical spellings all refuse fail-closed.
  , badCase "-intlit-word-negative" (litModule "word" (NumberLit "int" "-1"))
  , badCase "-intlit-word-overflow" (litModule "word" (NumberLit "int" "9223372036854775808"))
  , badCase "-intlit-word-noncanonical" (litModule "word" (NumberLit "int" "02"))
  , badCase "-wordlit-int-rep" (litModule "int" (NumberLit "word" "2"))
  , badCase "-intlit-int64-rep" (litModule "int64" (NumberLit "int" "2"))
  , badCase "-int8lit-word8-rep" (litModule "word8" (NumberLit "int8" "2"))
  , badCase "-intlit-float-rep" (litModule "float" (NumberLit "int" "2"))
    -- -bignat (simpl021 regression shape): a 'bignat' number has no
    -- admitting lane on any field rep -- not the '@unlifted@'
    -- 'ByteArray#' field it genuinely rides, not a word lane it
    -- could be truncated to, and not under a negative spelling.
  , badCase "-bignat-unlifted-regression" bigNatUnlifted
  , badCase "-bignat-negative" (litModule "unlifted" (NumberLit "bignat" "-5"))
  , badCase "-bignat-int-rep" (litModule "int" (NumberLit "bignat" "7"))
  , badCase "-bignat-word-rep" (litModule "word" (NumberLit "bignat" "7"))
  ]

main :: IO ()
main = do
  let failures = [(name, detail) | (name, ok, detail) <- checks, not ok]
  mapM_ (\(name, detail) -> hPutStrLn stderr ("FAIL " ++ name ++ ": " ++ detail)) failures
  unless (null failures) exitFailure
  putStrLn ("JvmProductionStaticsCheck ok=" ++ show (length checks))
