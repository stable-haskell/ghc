-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the @forwarded@ forward-function marker in 'LinkMetadata':
-- regression (marked @function@ roundtrip; before 'KindForwardFunction'
-- it was refused as an unknown key), positives (marker roundtrip at
-- arity == and > physical count, no lifted rep demanded, legacy plain
-- @function@ wire unchanged), negatives (false/wrong type, missing or
-- bad label/arity/arg_reps, any @result_reps@ incl. @null@, marker on
-- caf/static/refused/addr/imports, conflicting extras, unknown and
-- duplicate keys -- all fail closed through 'decodeManifest').
module Main (main) where

import Data.List (isInfixOf)
import LinkMetadata (Binding (..), BindingKind (..), Identity (..), Manifest (..), decodeManifest, encodeManifest)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

pass :: String -> IO Int
pass label = putStrLn ("PASS " ++ label) >> return 0

refuse :: String -> IO Int
refuse label = hPutStrLn stderr ("FAIL " ++ label) >> return 1

-- Canonical (sorted-key) manifest for module M, unit u.
mkDoc :: String -> String -> String
mkDoc binds imps =
  "{\"bindings\":[" ++ binds ++ "],\"class\":\"c\",\"constructors\":[],\"format\":\"ghc-jvm-link\",\"imports\":[" ++ imps
    ++ "],\"module\":\"M\",\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[],\"statics\":[],\"unit\":\"u\",\"version\":3}"

identJson :: String
identJson = "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"u\"}"

doc :: String -> String
doc b = mkDoc b ""

-- Accept: kind/label/arity as expected and byte-exact re-encode.
checkOk :: String -> String -> BindingKind -> Maybe Int -> Maybe Int -> IO Int
checkOk label input wantKind wantLabel wantArity =
  case decodeManifest input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right m
      | encodeManifest m /= input -> refuse (label ++ " re-encode differs")
      | [b] <- manifestBindings m, bindingKind b == wantKind, bindingLabel b == wantLabel, bindingArity b == wantArity -> pass label
      | otherwise -> refuse (label ++ " unexpected shape: " ++ show (manifestBindings m))

-- Refuse: decodeManifest must fail (parse or model validation).
checkRefuse :: String -> String -> IO Int
checkRefuse label input =
  case decodeManifest input of
    Left _ -> pass label
    Right m -> refuse (label ++ " accepted: " ++ show (manifestBindings m))

checkEncode :: String -> BindingKind -> Bool -> IO Int
checkEncode label kind wantMarker =
  let (arity, argReps, resultReps) = if kind == KindForwardFunction then (Just 2, Just ["word"], Nothing) else (Just 1, Just ["word"], Just ["lifted"])
      ident = Identity "binding" "u" "M" "x" "v" Nothing Nothing
      b = Binding ident [] kind (Just 7) arity argReps resultReps Nothing Nothing
      out = encodeManifest (Manifest "u" "M" "c" [b] [] [] [] [])
      okMarker = ("\"forwarded\":true" `isInfixOf` out) == wantMarker
      okKind = "\"kind\":\"function\"" `isInfixOf` out
      okNoResult = kind /= KindForwardFunction || not ("result_reps" `isInfixOf` out)
  in if okMarker && okKind && okNoResult
       then case decodeManifest out of
              Right m' | [b'] <- manifestBindings m', bindingKind b' == kind -> pass label
              _ -> refuse (label ++ " encode/decode kind mismatch")
       else refuse (label ++ " bad wire: " ++ out)

fwd :: String -> String -> String
fwd arity argReps = "{\"arg_reps\":" ++ argReps ++ ",\"arity\":" ++ arity ++ ",\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"

legacyFn :: String
legacyFn = "{\"arg_reps\":[\"word\"],\"arity\":1,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[],\"result_reps\":[\"lifted\"]}"

main :: IO ()
main = do
  failures <- fmap sum $ mapM id
    [ -- regression + positives: marked function roundtrips byte-exact
      checkOk "regression-forwarded-roundtrip" (doc (fwd "1" "[\"word\"]")) KindForwardFunction (Just 7) (Just 1)
    , checkOk "positive-forwarded-arity-above-physical" (doc (fwd "2" "[\"word\"]")) KindForwardFunction (Just 7) (Just 2)
    , checkOk "positive-forwarded-arity-equals-physical-lifted" (doc (fwd "2" "[\"lifted\",\"word\"]")) KindForwardFunction (Just 7) (Just 2)
    , checkEncode "positive-encode-forwarded" KindForwardFunction True
      -- positives: legacy function wire unchanged, no marker
    , checkOk "positive-legacy-function-roundtrip" (doc legacyFn) KindFunction (Just 7) (Just 1)
    , checkOk "positive-kindonly-function-roundtrip" (doc ("{\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"refs\":[]}")) KindFunction Nothing Nothing
    , checkEncode "positive-encode-legacy-function" KindFunction False
      -- negatives: marker value must be exactly true
    , checkRefuse "negative-forwarded-false" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":false,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-forwarded-string" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":\"true\",\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-forwarded-number" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":1,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
      -- negatives: strict metadata (label / arity / arg_reps / result_reps)
    , checkRefuse "negative-forwarded-without-label" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"refs\":[]}"))
    , checkRefuse "negative-forwarded-label-wrong-type" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":\"7\",\"refs\":[]}"))
    , checkRefuse "negative-forwarded-without-arity" (doc ("{\"arg_reps\":[\"word\"],\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-forwarded-arity-zero" (doc (fwd "0" "[\"word\"]"))
    , checkRefuse "negative-forwarded-arity-below-physical" (doc (fwd "1" "[\"word\",\"word\"]"))
    , checkRefuse "negative-forwarded-without-arg-reps" (doc ("{\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkOk "positive-forwarded-void-formal" (doc (fwd "1" "[]")) KindForwardFunction (Just 7) (Just 1)
    , checkRefuse "negative-forwarded-empty-arg-reps-zero-arity" (doc (fwd "0" "[]"))
    , checkRefuse "negative-void-lane" (doc (fwd "1" "[\"void\"]"))
    , checkRefuse "negative-bogus-lane" (doc (fwd "1" "[\"bogus\"]"))
    , checkRefuse "negative-forwarded-with-result-reps" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[],\"result_reps\":[\"lifted\"]}"))
    , checkRefuse "negative-forwarded-with-null-result-reps" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[],\"result_reps\":null}"))
      -- negatives: marker on wrong kinds / imports, conflicting extras
    , checkRefuse "negative-marker-on-caf" (doc ("{\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-marker-on-static" (doc ("{\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"static\",\"refs\":[]}"))
    , checkRefuse "negative-marker-on-refused" (doc ("{\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"refused\",\"refs\":[],\"refusal\":\"x\"}"))
    , checkRefuse "negative-marker-on-addr" (doc ("{\"bytes\":\"00\",\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"addr\",\"refs\":[]}"))
    , checkRefuse "negative-marker-on-import" (mkDoc "" ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"id\":" ++ identJson ++ "}"))
    , checkRefuse "negative-forwarded-with-dead-end" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"dead_end\":true,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-forwarded-with-bytes" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"bytes\":\"00\",\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-unknown-key-on-forwarded" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"bogus\":1,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-duplicate-forwarded" (doc ("{\"arg_reps\":[\"word\"],\"arity\":1,\"forwarded\":true,\"forwarded\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    ]
  if failures == 0 then putStrLn "ALL PASS" else exitFailure
