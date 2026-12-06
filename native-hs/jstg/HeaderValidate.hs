-- SPDX-License-Identifier: Apache-2.0
-- | Native port of protected jstg2/header.py header-function admission only.
--
-- Order: top_level first (stop on any finding); profile and interface next;
-- then header's V2.3/V2.4 sorted/unique checks. The public Python validate()
-- calls top_level, profile/interface, full _Structure, and only if that phase
-- succeeds enters _Semantics.run/header. A composer must retain that schema
-- barrier: this standalone API does not claim full structure or semantics.
--
-- V1.2, V2.6 and V2.7 own their shapes and yield Fail. opt_flags/requires
-- require schema-admitted arrays of strings; a malformed shape is Uncovered,
-- not an invented header finding. Producer/module contents, known-feature
-- membership, opt, program bodies and canonical bytes remain other rules.
-- Missing top-level fields retain top_level's additional section rule id.
-- Non-object input/duplicate object keys violate the earlier JSON/V1.3
-- prerequisite and yield Uncovered. Pass means only these header functions.
module HeaderValidate (validateHeader) where

import Data.List (intercalate, sort)
import Jstg.Json (JVal (..))
import Validate (Verdict (..), hasDuplicateKeys)

type Fields = [(String, JVal)]
type Check a = Either Verdict a

topKeys :: [String]
topKeys = ["bindings", "constructors", "externals", "format", "interface", "module",
           "opt", "opt_flags", "producer", "profile", "requires", "tycons", "version"]
versions :: [JVal]
versions = map JStr ["2.0-draft", "2.1-draft", "2.2-draft", "2.3-draft"]

validateHeader :: JVal -> Verdict
validateHeader input = either id id $ do
  doc <- object "#" input
  let top = topErrors doc
  if not (null top) then pure (failure top) else do
    p <- profile doc
    i <- interface doc
    if not (null (p ++ i)) then pure (failure (p ++ i)) else do
      flags <- strings "#/opt_flags" (get "opt_flags" doc)
      required <- strings "#/requires" (get "requires" doc)
      let errors = sortedUnique "V2.3" "#/opt_flags" flags ++ sortedUnique "V2.4" "#/requires" required
      pure $ if null errors then Pass else failure errors

failure :: [String] -> Verdict
failure = Fail . intercalate "; "

at :: String -> String -> String -> String
at rule path message = rule ++ " " ++ path ++ ": " ++ message

pointer :: String -> String
pointer = concatMap escape
  where
    escape '~' = "~0"
    escape '/' = "~1"
    escape c = [c]

topErrors :: Fields -> [String]
topErrors doc = concatMap missing (sort (filter (`notElem` map fst doc) topKeys)) ++
  [at "V1.2" ("#/" ++ pointer key) "unknown top-level key" | key <- sort (filter (`notElem` topKeys) (map fst doc))] ++
  [at "V1.2" "#/format" "format is not jstg" | has "format" doc && get "format" doc /= JStr "jstg"] ++
  [at "V1.2" "#/version" "version is not an accepted draft" | has "version" doc && get "version" doc `notElem` versions]
  where
    missing key = at "V1.2" ("#/" ++ key) "missing top-level key" :
      [at rule ("#/" ++ key) "missing top-level key" | Just rule <- [lookup key sectionRules]]
    sectionRules = [("producer", "V2.1"), ("module", "V2.2"), ("opt", "V2.3"),
                    ("opt_flags", "V2.3"), ("requires", "V2.4"), ("profile", "V2.6"), ("interface", "V2.7")]

profile :: Fields -> Check [String]
profile doc = case get "profile" doc of
  JObj obj -> do
    unique "#/profile" obj
    let expectedKeys = ["jstg_abi", "machine_model", "profile_id", "source_profile", "word_bits"]
        missing = [at "V2.6" "#/profile" ("missing " ++ key) | key <- sort (filter (`notElem` map fst obj) expectedKeys)]
        extra = [at "V2.6" ("#/profile/" ++ pointer key) "unknown profile key" | key <- sort (filter (`notElem` expectedKeys) (map fst obj))]
        types = [at "V2.6" ("#/profile/" ++ key) "expected string" |
                   key <- ["jstg_abi", "machine_model", "profile_id", "source_profile"], has key obj, not (isString (get key obj))] ++
                [at "V2.6" "#/profile/word_bits" "expected integer number" | has "word_bits" obj, not (isInteger (get "word_bits" obj))]
        abi = case (get "version" doc, get "jstg_abi" obj) of
          (JStr version, JStr got) -> [at "V2.6" "#/profile/jstg_abi" "ABI differs from jstg- plus document version" | got /= "jstg-" ++ version]
          _ -> []
        machine = case get "machine_model" obj of
          JStr got -> [at "V2.6" "#/profile/machine_model" "reader requires jvm64" | got /= "jvm64"]
          _ -> []
        word = [at "V2.6" "#/profile/word_bits" "reader requires 64" |
                  isInteger (get "word_bits" obj), get "word_bits" obj /= JNum "64"]
    pure (missing ++ extra ++ types ++ abi ++ machine ++ word)
  _ -> pure [at "V2.6" "#/profile" "profile is an object"]

interface :: Fields -> Check [String]
interface doc = case get "interface" doc of
  JObj obj -> do
    unique "#/interface" obj
    if sort (map fst obj) /= ["hash", "imports"] then pure badInterface else do
      let hashErrors = hash (get "hash" obj) "#/interface/hash"
      case get "imports" obj of
        JArr imports -> do
          checked <- mapM entry (zip [0 :: Int ..] imports)
          let errors = concatMap fst checked
              names = [name | (_, Just name) <- checked]
              order = if length names == length imports then sortedUnique "V2.7" "#/interface/imports" names else []
          pure (hashErrors ++ errors ++ order)
        _ -> pure (hashErrors ++ [at "V2.7" "#/interface/imports" "imports is an array"])
  _ -> pure badInterface
  where
    badInterface = [at "V2.7" "#/interface" "interface is an object with exactly hash and imports"]
    entry (index, value) = do
      let path = "#/interface/imports/" ++ show index
          malformed = ([at "V2.7" path "an import is an object with exactly hash and module"], Nothing)
      case value of
        JObj obj -> do
          unique path obj
          if sort (map fst obj) /= ["hash", "module"] then pure malformed else do
            let errors = hash (get "hash" obj) (path ++ "/hash")
            case get "module" obj of
              JStr name | not (null name) -> pure (errors, Just name)
              _ -> pure (errors ++ [at "V2.7" (path ++ "/module") "module is a non-empty string"], Nothing)
        _ -> pure malformed

hash :: JVal -> String -> [String]
hash (JStr value) _ | length value == 32 && all (`elem` "0123456789abcdef") value = []
hash _ path = [at "V2.7" path "a hash is 32 lowercase hexadecimal digits"]

-- Python str ordering is lexicographic Unicode code-point ordering, as is
-- Haskell String/Char Ord; do not use UTF-16 code-unit or locale ordering.
sortedUnique :: String -> String -> [String] -> [String]
sortedUnique rule path values = concatMap pair (zip [1 :: Int ..] (zip values (drop 1 values)))
  where
    pair (index, (previous, current))
      | current == previous = [at rule (path ++ "/" ++ show index) "duplicate adjacent entry"]
      | current < previous = [at rule (path ++ "/" ++ show index) "entries are not sorted"]
      | otherwise = []

strings :: String -> JVal -> Check [String]
strings path (JArr values) = mapM element values
  where
    element (JStr s) = Right s
    element _ = Left (Uncovered (path ++ ": schema array-of-strings prerequisite not met"))
strings path _ = Left (Uncovered (path ++ ": schema array-of-strings prerequisite not met"))

isString :: JVal -> Bool
isString (JStr _) = True
isString _ = False

-- JSON integers stay distinct from booleans and floating-point spellings;
-- no unbounded conversion is needed to test the sole supported value 64.
isInteger :: JVal -> Bool
isInteger (JNum "0") = True
isInteger (JNum "-0") = True
isInteger (JNum ('-' : digits)) = positive digits
isInteger (JNum digits) = positive digits
isInteger _ = False
positive :: String -> Bool
positive (x : xs) = x `elem` ['1' .. '9'] && all (`elem` ['0' .. '9']) xs
positive [] = False

has :: String -> Fields -> Bool
has key = any ((== key) . fst)
get :: String -> Fields -> JVal
get key = maybe JNull id . lookup key
object :: String -> JVal -> Check Fields
object path (JObj obj) = unique path obj >> pure obj
object path _ = Left (Uncovered (path ++ ": JSON object/V1.3 prerequisite not met"))
-- See Note [W169 strict key-scan scale] in Validate.
unique :: String -> Fields -> Check ()
unique path obj
  | not (hasDuplicateKeys (map fst obj)) = Right ()
  | otherwise = Left (Uncovered (path ++ ": canonical JSON duplicate-key prerequisite not met"))
