-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the @dead_end@ bottom-CAF marker in 'LinkMetadata':
-- regression (marked @caf@ roundtrip; before 'KindBottomCaf' it was
-- refused as an unknown key), positives (marker roundtrip plus the
-- legacy unmarked @caf@ wire unchanged), negatives (false, wrong type,
-- absent label on a marked binding, marker on non-caf kinds, unknown
-- keys, duplicate keys -- all fail closed through 'decodeManifest').
module Main (main) where

import Data.List (isInfixOf)
import LinkMetadata
  ( Binding (..)
  , BindingKind (..)
  , Identity (..)
  , Manifest (..)
  , decodeManifest
  , encodeManifest
  )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

pass :: String -> IO Int
pass label = putStrLn ("PASS " ++ label) >> return 0

refuse :: String -> IO Int
refuse label = hPutStrLn stderr ("FAIL " ++ label) >> return 1

-- Canonical (sorted-key) one-binding manifest for module M, unit u.
doc :: String -> String
doc binding =
  "{\"bindings\":[" ++ binding ++ "],\"class\":\"c\",\"constructors\":[],"
    ++ "\"format\":\"ghc-jvm-link\",\"imports\":[],\"module\":\"M\","
    ++ "\"rts_abi\":\"ghc-jvm-rts-0.4-draft\",\"static_defs\":[],"
    ++ "\"statics\":[],\"unit\":\"u\",\"version\":3}"

identJson :: String
identJson =
  "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"x\",\"ns\":\"v\",\"unit\":\"u\"}"

-- Accept: kind and label as expected and byte-exact re-encode.
checkOk :: String -> String -> BindingKind -> Maybe Int -> IO Int
checkOk label input wantKind wantLabel =
  case decodeManifest input of
    Left err -> refuse (label ++ " refused: " ++ err)
    Right m
      | encodeManifest m /= input -> refuse (label ++ " re-encode differs")
      | [b] <- manifestBindings m
      , bindingKind b == wantKind
      , bindingLabel b == wantLabel -> pass label
      | otherwise -> refuse (label ++ " unexpected shape: " ++ show (manifestBindings m))

-- Refuse: decodeManifest must fail (parse or model validation).
checkRefuse :: String -> String -> IO Int
checkRefuse label input =
  case decodeManifest input of
    Left _ -> pass label
    Right m -> refuse (label ++ " accepted: " ++ show (manifestBindings m))

checkEncode :: String -> BindingKind -> Bool -> IO Int
checkEncode label kind wantMarker =
  let b = Binding
          { bindingId = Identity "binding" "u" "M" "x" "v" Nothing Nothing
          , bindingRefs = []
          , bindingKind = kind
          , bindingLabel = Just 7
          , bindingArity = Nothing
          , bindingArgReps = Nothing
          , bindingResultReps = Nothing
          , bindingBytes = Nothing
          , bindingRefusal = Nothing
          }
      m = Manifest "u" "M" "c" [b] [] [] [] []
      out = encodeManifest m
      markerOk = ("\"dead_end\":true" `isInfixOf` out) == wantMarker
      kindOk = "\"kind\":\"caf\"" `isInfixOf` out
  in if markerOk && kindOk
       then case decodeManifest out of
              Right m' | [b'] <- manifestBindings m', bindingKind b' == kind -> pass label
              _ -> refuse (label ++ " encode/decode kind mismatch")
       else refuse (label ++ " bad wire: " ++ out)

marked :: String
marked = doc ("{\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}")

legacyCaf :: String
legacyCaf = doc ("{\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}")

unlabelledCaf :: String
unlabelledCaf = doc ("{\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"refs\":[]}")

main :: IO ()
main = do
  failures <- fmap sum $ mapM id
    [ -- regression + positive: marked caf decodes to KindBottomCaf, roundtrip exact
      checkOk "regression-marked-caf-roundtrip" marked KindBottomCaf (Just 7)
    , checkEncode "positive-encode-marked-caf" KindBottomCaf True
      -- positives: legacy caf wire unchanged (labelled and kind-only), no marker
    , checkOk "positive-legacy-caf-roundtrip" legacyCaf KindCaf (Just 7)
    , checkOk "positive-kindonly-caf-roundtrip" unlabelledCaf KindCaf Nothing
    , checkEncode "positive-encode-legacy-caf" KindCaf False
      -- negatives: false / wrong type / absent label / wrong label type
    , checkRefuse "negative-dead-end-false"
        (doc ("{\"dead_end\":false,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-dead-end-string"
        (doc ("{\"dead_end\":\"true\",\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-dead-end-number"
        (doc ("{\"dead_end\":1,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-marked-without-label"
        (doc ("{\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"refs\":[]}"))
    , checkRefuse "negative-marked-label-wrong-type"
        (doc ("{\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":\"7\",\"refs\":[]}"))
      -- negatives: marker on non-caf kinds, unknown key, duplicate key
    , checkRefuse "negative-marker-on-function"
        (doc ("{\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"function\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-marker-on-static"
        (doc ("{\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"static\",\"refs\":[]}"))
    , checkRefuse "negative-marker-on-addr"
        (doc ("{\"bytes\":\"00\",\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"addr\",\"refs\":[]}"))
    , checkRefuse "negative-unknown-key-on-marked"
        (doc ("{\"bogus\":1,\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    , checkRefuse "negative-duplicate-dead-end"
        (doc ("{\"dead_end\":true,\"dead_end\":true,\"id\":" ++ identJson ++ ",\"kind\":\"caf\",\"label\":7,\"refs\":[]}"))
    ]
  if failures == 0 then putStrLn "ALL PASS" else exitFailure
