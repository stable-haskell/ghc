-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused pure checks for ADR29's sealed record -> full AstIdent lookup.
-- Decode the REAL private TargetRecord; never construct or mock it. These
-- records assert caller-supplied hashes and are not source/doc validation or
-- final Codegen/replay evidence. Ghost ROW validation against an AstDoc belongs
-- to decideAutoDoc; this API can only refuse a missing/ghost QUERY identity.
-- Record owner and class remain independent exact strings. The tail-call
-- projector owns its additional same-owner/owner.class eligibility check.
module Main (main) where

import Jstg.Ast (AstIdent (..), Entity (..))
import Jstg.Json (JVal (..))
import NativePlanAuto (ExpectedBindings (..), RecordError (..), decodeTargetRecord, lookupTargetBinding)
import PlanModel (MethodRef (..), TargetBinding (..))
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

expected :: ExpectedBindings
expected = ExpectedBindings "Main" (replicate 64 'a') (replicate 64 'b')

valueId :: Maybe Integer -> AstIdent
valueId ordinal = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "$wactual target with spaces" Nothing ordinal

entityText :: Entity -> String
entityText BindingEntity = "binding"
entityText ConstructorEntity = "constructor"
entityText TyconEntity = "tycon"

identityJson :: AstIdent -> JVal
identityJson identity = JObj
  ([("entity", JStr (entityText (identEntity identity))),
    ("name", JStr (identName identity)), ("ns", JStr (identNamespace identity))]
   ++ maybe [] (\unit -> [("unit",JStr unit)]) (identUnit identity)
   ++ maybe [] (\modul -> [("module",JStr modul)]) (identModule identity)
   ++ maybe [] (\parent -> [("parent",JStr parent)]) (identParent identity)
   ++ maybe [] (\ordinal -> [("ord",JNum (show ordinal))]) (identOrdinal identity))

row :: AstIdent -> Integer -> String -> String -> JVal
row identity label owner archiveEntry = JObj
  [("worker",identityJson identity), ("owner",JStr owner),
   ("method",JStr ("b" ++ show label)), ("class",JStr archiveEntry),
   ("bank_x",JNum "0"), ("bank_y",JNum "1")]

ordinary :: String -> [JVal] -> JVal
ordinary version rows = JObj
  [("plan_targets_v",JNum version), ("entry_doc",JStr (expEntryDoc expected)),
   ("doc_sha256",JStr (expDocSha expected)), ("targets",JArr rows)]

marker :: String -> JVal
marker version = JObj
  [("plan_targets_v",JNum version), ("entry_doc",JStr (expEntryDoc expected)),
   ("doc_sha256",JStr (expDocSha expected)), ("outside_auto_budget",JBool True)]

baseRow :: AstIdent -> JVal
baseRow identity = row identity 17 "hs/main/Main" "hs/main/Main.class"

binding :: AstIdent -> Integer -> String -> String -> TargetBinding
binding identity label owner archiveEntry = TargetBinding
  (entityText (identEntity identity)) (maybe "" id (identUnit identity))
  (maybe "" id (identModule identity)) (identName identity) (identNamespace identity)
  (identParent identity) (identOrdinal identity) (MethodRef owner ("b" ++ show label)) archiveEntry

lookupRaw :: JVal -> AstIdent -> Either RecordError TargetBinding
lookupRaw raw query = decodeTargetRecord expected raw >>= (\decoded -> lookupTargetBinding decoded query)

refusesQuery :: JVal -> AstIdent -> Bool
refusesQuery raw query = case decodeTargetRecord expected raw of
  Right decoded -> lookupTargetBinding decoded query == Left UnparseableRecord
  Left _ -> False -- A decoder refusal must not masquerade as a lookup test.

decodeRefuses :: JVal -> Bool
decodeRefuses raw = case decodeTargetRecord expected raw of
  Left _ -> True
  Right _ -> False

set :: String -> JVal -> JVal -> JVal
set key value (JObj fields) = JObj ((key,value) : filter ((/= key) . fst) fields)
set _ _ value = value

dropKey :: String -> JVal -> JVal
dropKey key (JObj fields) = JObj (filter ((/= key) . fst) fields)
dropKey _ value = value

duplicate :: String -> JVal -> JVal -> JVal
duplicate key value (JObj fields) = JObj ((key,value) : fields)
duplicate _ _ value = value

reverseKeys :: JVal -> JVal
reverseKeys (JObj fields) = JObj [(key,reverseKeys value) | (key,value) <- reverse fields]
reverseKeys (JArr values) = JArr (map reverseKeys values)
reverseKeys value = value

versions :: [String]
versions = ["1","2"]
ordinals :: [Maybe Integer]
ordinals = [Nothing,Just 0,Just 2147483647]

positiveChecks :: [(String,Bool)]
positiveChecks =
  [("exact recorded target " ++ show (version,ordinal),
      lookupRaw (ordinary version [baseRow identity]) identity
        == Right (binding identity 17 "hs/main/Main" "hs/main/Main.class"))
  | version <- versions, ordinal <- ordinals, let identity = valueId ordinal]
  ++ [("object key order irrelevant " ++ show (version,ordinal),
      lookupRaw (reverseKeys (ordinary version [baseRow identity])) identity
        == Right (binding identity 17 "hs/main/Main" "hs/main/Main.class"))
     | version <- versions, ordinal <- ordinals, let identity = valueId ordinal]
  ++ [("exact unusual identity spelling " ++ show (version,name),
      lookupRaw (ordinary version [baseRow identity]) identity
        == Right (binding identity 17 "hs/main/Main" "hs/main/Main.class"))
     | version <- versions, name <- ["plain","quote\"slash\\","unicode-λ-😀","line\nname"],
       let identity = (valueId Nothing) {identName = name}]
  ++ [("record owner and class are independent " ++ version,
      lookupRaw (ordinary version [row identity 2147483647 "hs/Encoded/Owner" "archive/Actual Entry.class"]) identity
        == Right (binding identity 2147483647 "hs/Encoded/Owner" "archive/Actual Entry.class"))
     | version <- versions, let identity = valueId Nothing]
  ++ [("final row of exact1024 remains lookupable",
      lookupRaw (ordinary "2" [row (numberedIdentity n) n "hs/main/Main" "hs/main/Main.class" | n <- [0..1023]])
        (numberedIdentity 1023) == Right (binding (numberedIdentity 1023) 1023 "hs/main/Main" "hs/main/Main.class"))]
  where numberedIdentity :: Integer -> AstIdent
        numberedIdentity n = (valueId Nothing) {identName = "worker" ++ show n}

-- All same-spelling full identities below coexist in ONE decoded record.
-- A short-name, optional-ord-erasing, or unit/module-erasing lookup cannot
-- return the right distinct method/class for every member.
aliasChecks :: [(String,Bool)]
aliasChecks =
  [("same short name, exact full identity " ++ show (version,index),
      lookupRaw (ordinary version rows) identity == Right
        (binding identity index "hs/main/Main" ("archive/Entry" ++ show index ++ ".class")))
  | version <- versions, (index,identity) <- identities]
  ++ [("optional ordinal absent does not mean zero " ++ version,
      refusesQuery (ordinary version [baseRow (valueId Nothing)]) (valueId (Just 0))
        && refusesQuery (ordinary version [baseRow (valueId (Just 0))]) (valueId Nothing))
     | version <- versions]
  ++ [("present ordinal value is exact " ++ show (version,recorded,queried),
      refusesQuery (ordinary version [baseRow (valueId (Just recorded))]) (valueId (Just queried)))
     | version <- versions, (recorded,queried) <- [(0,1),(2147483647,2147483646)]]
  where
    identities = zip [0..]
      [valueId Nothing, valueId (Just 0), valueId (Just 2147483647),
       (valueId Nothing) {identUnit = Just "different-unit"},
       (valueId Nothing) {identModule = Just "Different.Module"}]
    rows = [row identity index "hs/main/Main" ("archive/Entry" ++ show index ++ ".class")
           | (index,identity) <- identities]

badQueries :: [(String,AstIdent)]
badQueries =
  [("constructor entity",base {identEntity = ConstructorEntity}),
   ("tycon entity",base {identEntity = TyconEntity}),
   ("absent unit",base {identUnit = Nothing}), ("empty unit",base {identUnit = Just ""}),
   ("different unit",base {identUnit = Just "other"}),
   ("absent module",base {identModule = Nothing}), ("empty module",base {identModule = Just ""}),
   ("different module",base {identModule = Just "Other"}),
   ("empty name",base {identName = ""}), ("different name",base {identName = "missing"}),
   ("wrong ordinal value",base {identOrdinal = Just 1}),
   ("negative ordinal",base {identOrdinal = Just (-1)}),
   ("ordinal overflow",base {identOrdinal = Just 2147483648}),
   ("present empty parent",base {identParent = Just ""}),
   ("present named parent",base {identParent = Just "Record"})]
  ++ [("non-value namespace " ++ namespace,base {identNamespace = namespace})
      | namespace <- ["d","t","tv","f","unknown",""]]
  where base = valueId Nothing

queryChecks :: [(String,Bool)]
queryChecks =
  [("lookup refusal after successful decode " ++ show (version,label),
      refusesQuery (ordinary version [baseRow (valueId Nothing)]) query)
  | version <- versions, (label,query) <- badQueries]
  ++ [("missing/ghost query " ++ version,
      refusesQuery (ordinary version []) (valueId Nothing)
        && refusesQuery (ordinary version [baseRow ((valueId Nothing) {identName = "recorded-other"})]) (valueId Nothing))
     | version <- versions]
  ++ [("out-of-budget has no lookup target " ++ version,
      refusesQuery (marker version) (valueId Nothing)) | version <- versions]
  ++ [("legitimate non-value schema2 row stays outside lookup " ++ namespace,
      refusesQuery (ordinary "2" [baseRow identity]) identity)
     | namespace <- ["d","t","tv","f"],
       let identity = (valueId Nothing) {identNamespace = namespace,
             identParent = if namespace == "f" then Just "" else Nothing}]

badRecords :: [(String,JVal)]
badRecords =
  [("duplicate exact identity",ordinary "2" [baseRow base,row base 18 "hs/main/Main" "other/Entry.class"]),
   ("duplicate owner/method",ordinary "2" [baseRow base,baseRow (base {identOrdinal = Just 0})]),
   ("same method remains ambiguous despite different class",ordinary "2"
       [baseRow base,row (base {identName = "another"}) 17 "hs/main/Main" "another/Entry.class"]),
   ("more than1024 rows",ordinary "2" [row (base {identName = show n}) n "hs/main/Main" "hs/main/Main.class" | n <- [0..1024]]),
   ("marker plus rows",set "targets" (JArr [baseRow base]) (marker "2")),
   ("marker false",set "outside_auto_budget" (JBool False) (marker "2")),
   ("unknown version",ordinary "3" []),
   ("stale hash",set "doc_sha256" (JStr (replicate 64 'c')) (ordinary "2" [baseRow base])),
   ("different entry",set "entry_doc" (JStr "Other") (ordinary "2" [baseRow base]))]
  ++ [("malformed value identity " ++ label,ordinary "2" [set "worker" changed (baseRow base)])
     | (label,changed) <-
       [("empty parent",set "parent" (JStr "") (identityJson base)),
        ("named parent",set "parent" (JStr "Record") (identityJson base)),
        ("null parent",set "parent" JNull (identityJson base)),
        ("leading zero ordinal",set "ord" (JNum "00") (identityJson base)),
        ("string ordinal",set "ord" (JStr "0") (identityJson base)),
        ("null ordinal",set "ord" JNull (identityJson base)),
        ("negative ordinal",set "ord" (JNum "-1") (identityJson base)),
        ("overflow ordinal",set "ord" (JNum "2147483648") (identityJson base)),
        ("duplicate name",duplicate "name" (JStr "decoy") (identityJson base)),
        ("missing unit",dropKey "unit" (identityJson base)),
        ("unknown namespace",set "ns" (JStr "unknown") (identityJson base))]]
  ++ [("schema1 still refuses non-value " ++ namespace, ordinary "1" [baseRow identity])
     | namespace <- ["d","t","tv","f"],
       let identity = base {identNamespace = namespace,
             identParent = if namespace == "f" then Just "" else Nothing}]
  ++ [("malformed row " ++ label,ordinary "2" [change (baseRow base)])
     | (label,change) <-
       [("missing class",dropKey "class"),
        ("extra key",set "extra" JNull),
        ("duplicate method",duplicate "method" (JStr "b18")),
        ("noncanonical label",set "method" (JStr "b017")),
        ("out-of-range label",set "method" (JStr "b2147483648")),
        ("wrong bank0",set "bank_x" (JNum "1")),
        ("wrong bank1",set "bank_y" (JNum "0"))]]
  where base = valueId Nothing

decoderErrorChecks :: [(String,Bool)]
decoderErrorChecks =
  [("duplicate ID reports DuplicateRows",decodeTargetRecord expected
      (ordinary "2" [baseRow base,row base 18 "hs/main/Main" "other/Entry.class"]) == Left DuplicateRows),
   ("ambiguous method reports DuplicateRows",decodeTargetRecord expected
      (ordinary "2" [baseRow base,baseRow (base {identOrdinal = Just 0})]) == Left DuplicateRows),
   ("stale expected doc binding is explicit",decodeTargetRecord expected
      (set "doc_sha256" (JStr (replicate 64 'c')) (ordinary "2" [baseRow base])) == Left StaleDocSha),
   ("unknown private version is explicit",decodeTargetRecord expected (ordinary "3" []) == Left VersionMismatch)]
  where base = valueId Nothing

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ aliasChecks ++ queryChecks
        ++ [(label,decodeRefuses raw) | (label,raw) <- badRecords] ++ decoderErrorChecks
  mapM_ (\(label,ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ label)) checks
  let failures = [label | (label,False) <- checks]
  putStrLn (show (length checks - length failures) ++ "/" ++ show (length checks) ++ " target-lookup controls passed")
  if null failures then pure () else exitFailure
