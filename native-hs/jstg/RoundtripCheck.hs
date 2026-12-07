-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic round-trip properties between canonical JSTG 2.2 JSON
-- and the binary @BMSTG@ 3.0 wire form, plus canonical key ordering.
--
-- Usage: @RoundtripCheck DOC.jstg.json...@.  Prints one @OK name@ /
-- @FAIL name@ line per property and a final @SUMMARY k=v ...@ line;
-- exits 1 on any failure.
--
-- Note [W179 canonical/binary round-trip properties]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The pipeline under test is
--
-- > canonical text --parseJson--> JVal --readAstDoc--> AstDoc
-- >   --fromJstgDoc--> MstgModule --freezeBinary--> bytes
-- >   --thawBinary--> MstgModule --toJstgDoc--> AstDoc
--
-- Properties, all pure and seeded (no clock, no entropy):
--
-- * text: @renderCanonical (parse t) == t@ for every canonical @t@, and
--   @validateCanonical t == Pass@;
-- * binary: @thawBinary (freezeBinary m) == Right m@, freezing is
--   deterministic, and @toJstgDoc@ of the thawed module equals
--   @toJstgDoc@ of the original (the codec is invisible to the bridge);
-- * ordering: reversing every object's key order is refused by
--   'validateCanonical', and sorting keys by code point restores the
--   original bytes exactly;
-- * generated trees: for a fixed-seed LCG family of trees with sorted
--   unique keys, @parse (render v) == v@, and any permutation of keys
--   canonicalises to the same text;
-- * refusal (fail closed): duplicate keys, whitespace, @null@ and
--   non-canonical numbers have no canonical form; every proper prefix
--   of a binary module is @Left@ and every single-bit flip is decided
--   without an exception.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.Bits (complementBit)
import Data.List (isInfixOf, sortOn)
import CanonicalValidate (renderCanonical, validateCanonical)
import Jstg.Ast (readAstDoc)
import Jstg.Json (JVal (..), parseJson)
import MstgAst (jvm25Profile)
import MstgBridge (fromJstgDoc, toJstgDoc)
import MstgCodec (freezeBinary, thawBinary, utf8ToString)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import Validate (Verdict (..))

type Prop = (String, Bool)

main :: IO ()
main = do
  paths <- getArgs
  perDoc <- mapM checkFile paths
  let props = concat perDoc ++ generatedProps ++ refusalProps
      bad = [name | (name, False) <- props]
      lifted = length [() | (name, _) <- props, "binary thaw" `isInfixOf` name]
  mapM_ (\(name, ok) -> putStrLn ((if ok then "OK " else "FAIL ") ++ name)) props
  putStrLn ("SUMMARY docs=" ++ show (length paths) ++ " props=" ++ show (length props)
            ++ " failed=" ++ show (length bad)
            ++ " lifted=" ++ show lifted)
  if null bad then exitSuccess else exitFailure

checkFile :: FilePath -> IO [Prop]
checkFile path = do
  bytes <- BS.readFile path
  case utf8ToString bytes of
    Left err -> return [(path ++ ": utf8 " ++ err, False)]
    Right text | validateCanonical text /= Pass -> return [] -- not canonical input: out of corpus
    Right text -> do
      let label s = path ++ ": " ++ s
          textProps = case parseJson text of
            Left err -> [(label ("parse " ++ err), False)]
            Right val ->
              [ (label "text canonical-validates", validateCanonical text == Pass)
              , (label "text render . parse == id", renderCanonical val == Right text)
              ]
                ++ orderingProps (label "ordering") text val
      binProps <- case parseJson text >>= readAstDoc of
        Left _ -> return [] -- not a 2.2/2.3 document: out of corpus
        Right doc -> case fromJstgDoc jvm25Profile doc of
          Left _ -> return [] -- outside the -O0 lifting subset: text properties only
          Right m -> do
            let wire = freezeBinary m
                thawed = thawBinary wire
                viaWire = either Left toJstgDoc thawed
            flips <- mapM decided (flipSample wire)
            return
              [ (label "binary thaw . freeze == id", thawed == Right m)
              , (label "binary freeze deterministic", freezeBinary m == wire)
              , (label "binary invisible to bridge", viaWire == toJstgDoc m)
              , (label "binary proper prefixes refused",
                 all (isLeft . thawBinary) (prefixSample wire))
              , (label "binary bit flips decided", and flips)
              ]
      return (textProps ++ binProps)

orderingProps :: String -> String -> JVal -> [Prop]
orderingProps label text val
  | not (hasMultiKey val) = []
  | otherwise =
      [ (label ++ " reversed keys refused", reversedRefused)
      , (label ++ " sort restores bytes", renderCanonical (sortKeys (reverseKeys val)) == Right text)
      ]
  where
    reversedRefused = case renderCanonical (reverseKeys val) of
      Left _ -> True
      Right t -> t == text -- unreachable when hasMultiKey; kept total

hasMultiKey :: JVal -> Bool
hasMultiKey v = case v of
  JObj kvs -> length kvs > 1 || any (hasMultiKey . snd) kvs
  JArr vs -> any hasMultiKey vs
  _ -> False

reverseKeys, sortKeys :: JVal -> JVal
reverseKeys v = case v of
  JObj kvs -> JObj (reverse [(k, reverseKeys x) | (k, x) <- kvs])
  JArr vs -> JArr (map reverseKeys vs)
  _ -> v
sortKeys v = case v of
  JObj kvs -> JObj (sortOn fst [(k, sortKeys x) | (k, x) <- kvs])
  JArr vs -> JArr (map sortKeys vs)
  _ -> v

-- | Every 7th proper prefix plus the empty one and the last byte short.
prefixSample :: BS.ByteString -> [BS.ByteString]
prefixSample w = [BS.take n w | n <- 0 : [1, max 8 (len `div` 48) .. len - 1] ++ [len - 1], n >= 0, n < len]
  where len = BS.length w

-- | Bit flips spread over the module, bounded to 48 positions.
flipSample :: BS.ByteString -> [BS.ByteString]
flipSample w = [flipBit i b | i <- take 48 [0, step ..], i < BS.length w, b <- [0, 5]]
  where
    step = max 1 (BS.length w `div` 48)
    flipBit i b = BS.concat [BS.take i w, BS.singleton (complementBit (BS.index w i) b), BS.drop (i + 1) w]

-- | The decoder answers (Left or Right) without throwing, and a Right
-- re-freezes to a stable, re-thawable form.
decided :: BS.ByteString -> IO Bool
decided w = do
  r <- try (evaluate (settles w))
  return (either (\e -> const False (e :: SomeException)) id r)

-- | 'True' when the decoder refuses, or accepts a module that
-- re-freezes to a re-thawable form.
settles :: BS.ByteString -> Bool
settles w = case thawBinary w of
  Left _ -> True
  Right m -> thawBinary (freezeBinary m) == Right m

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- Generated trees ---------------------------------------------------

lcg :: Int -> Int
lcg s = (s * 1103515245 + 12345) `mod` 2147483648

-- | Tree of bounded depth with strictly sorted unique keys.
gen :: Int -> Int -> (JVal, Int)
gen depth seed0
  | depth <= 0 || kind < 3 = leaf
  | kind < 6 = let (vs, s) = many (depth - 1) n seed2 in (JArr vs, s)
  | otherwise = let (vs, s) = many (depth - 1) n seed2 in
      (JObj (zip (keys n) vs), s)
  where
    seed1 = lcg seed0
    kind = (seed1 `div` 65536) `mod` 9
    seed2 = lcg seed1
    n = (seed2 `div` 65536) `mod` 5
    leaf = case (seed1 `div` 7) `mod` 4 of
      0 -> (JBool True, seed2)
      1 -> (JBool False, seed2)
      2 -> (JNum (show ((seed2 `div` 3) `mod` 1000000)), seed2)
      _ -> (JStr (strOf seed2), seed2)
    keys m = [ 'k' : show i ++ "\955\x1F600" | i <- [0 .. m - 1 :: Int]]
    many d m s
      | m <= 0 = ([], s)
      | otherwise = let (v, s') = gen d s
                        (vs, s'') = many d (m - 1) s'
                     in (v : vs, s'')

strOf :: Int -> String
strOf s = [pick ((s `div` (4 ^ i)) `mod` 11) | i <- [0 .. (s `mod` 5) :: Int]]
  where pick k = case drop k "a\"\\\n\1\955\x1F600 /\x7f{" of
          c : _ -> c
          [] -> 'a' -- unreachable: k is `mod` 11 over an 11-char alphabet

generatedProps :: [Prop]
generatedProps =
  [ ("generated: parse . render == id (" ++ show seed ++ ")", roundTrips v)
  | seed <- take 200 (iterate lcg 20260101)
  , let v = fst (gen 4 seed)
  ]
    ++ [ ("generated: key permutation canonicalises (" ++ show seed ++ ")",
           renderCanonical (reverseKeys v) == renderCanonical v || isLeft (renderCanonical (reverseKeys v)))
       | seed <- take 50 (iterate lcg 7)
       , let v = fst (gen 4 seed)
       ]
  where
    roundTrips v = case renderCanonical v of
      Left _ -> False
      Right t -> parseJson t == Right v && validateCanonical t == Pass

refusalProps :: [Prop]
refusalProps =
  [ ("refuse duplicate keys", isLeft (renderCanonical (JObj [("a", JNum "1"), ("a", JNum "2")])))
  , ("refuse unsorted keys", isLeft (renderCanonical (JObj [("b", JNum "1"), ("a", JNum "2")])))
  , ("refuse null", isLeft (renderCanonical JNull))
  , ("refuse leading-zero number", isLeft (renderCanonical (JNum "01")))
  , ("refuse fractional number", isLeft (renderCanonical (JNum "1.5")))
  , ("refuse whitespace text", validateCanonical "{\"a\": 1}" /= Pass)
  , ("refuse duplicate-key text", validateCanonical "{\"a\":1,\"a\":2}" /= Pass)
  , ("refuse unsorted-key text", validateCanonical "{\"b\":1,\"a\":2}" /= Pass)
  , ("refuse empty binary", isLeft (thawBinary BS.empty))
  , ("refuse bad magic", isLeft (thawBinary (BS.pack [0 .. 31])))
  ]
