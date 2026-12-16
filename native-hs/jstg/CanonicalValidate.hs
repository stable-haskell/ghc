-- SPDX-License-Identifier: Apache-2.0
-- | V1.1 over finite, strictly UTF-8-decoded text. The caller must reject
-- malformed UTF-8 bytes and apply a byte cap before constructing this String.
-- No UTF-8 byte-decoding, header, schema or semantic claim is made here.
module CanonicalValidate (validateCanonical, validateCanonicalDoc, renderCanonical) where

import Data.Char (ord)
import Data.List (intersperse)
import Jstg.Json (JVal (..), parseJson)
import Validate (Verdict (..))

data Piece = Value JVal | Text String

validateCanonical :: String -> Verdict
validateCanonical source = either id (const Pass) (validateCanonicalDoc source)

-- | Single-parse admission: the same preflight, parse and render as
-- 'validateCanonical', but the admitted document tree is returned so a
-- pipeline can continue over it instead of parsing the raw text twice.
-- The refusal domain is identical: 'Left' carries exactly the verdict
-- 'validateCanonical' would return, and 'Right' is returned exactly
-- when 'validateCanonical' returns 'Pass', holding the same tree a
-- second 'parseJson' over the same input would produce ('parseJson'
-- is pure, so one parse observes the same document as two).
validateCanonicalDoc :: String -> Either Verdict JVal
validateCanonicalDoc source = case preflight source of
  Left verdict -> Left verdict
  Right () -> case parseJson source of
    Left reason -> Left (Fail ("V1.1: JSON syntax: " ++ reason))
    Right value -> case render value of
      Left reason -> Left (Fail ("V1.1: " ++ reason))
      Right canonical
        | canonical == source -> Right value
        | otherwise -> Left (Fail "V1.1: text differs from canonical rendering")

-- Bound before the existing recursive parser sees input. This lexical walk
-- does not construct values or replace that parser. In particular, commas
-- bound its right-recursive wide array/object routines, not just nesting.
-- Note [Sequential statement chains and container depth]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The depth bound counts simultaneously-open JSON containers, not
-- Haskell nesting depth: one sequential IO statement lowers to a
-- nested STG case, costing ~3 containers per statement (the case
-- object, its alts array, and the alt object holding the rest of the
-- chain). A flat 172-statement `do` block -- GHC testsuite
-- numeric/should_run/numrun014 at the normal way (164 `print` plus
-- 8 `putStrLn`) -- therefore nests ~520 deep: valid pinned-frontend
-- output, not an attack (live P0: source-to-jar refused it with
-- Uncovered at the old 512 bound).
-- The 2048 bound admits ~680 such statements (4x the observed live
-- failure; the committed VecStructLaneEntry corpus peaks at 596)
-- while staying a hard fail-closed cap: fuel (1048576 opens+commas)
-- and text (4MiB) are raised with width, per-container width is
-- 131072 commas (see Note [Pixel JSTG bounds] in BoundedInput and
-- Note [Canonical validation bounds] below), and every deeper
-- document is still refused with the same Uncovered reason, never
-- truncated.
-- Note [Canonical validation bounds]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The preflight enforces four finite, fail-closed caps before the
-- existing recursive parser sees input: at most 4194304 source
-- UTF-8 bytes (text; every char costs >=1 byte, so the older char
-- count is subsumed), 1048576 opens plus commas (fuel), 2048
-- simultaneously open containers (depth), and 131072 commas in any
-- single container (width); see Note [Pixel JSTG bounds] in
-- BoundedInput for the shared values. Exceeding any cap is refused
-- with the same Uncovered diagnostic the gate always reported --
-- never truncation, never Pass.
-- The width cap is 131072 (4x the retired 32768) because valid
-- pinned-frontend output is wide as well as deep: large GHC
-- switch/closure tables, big STG binding lists, wide Pixel/ASt
-- documents and 7 live valid Pixel tests carry well above 32768
-- elements per container while staying far below true pathological
-- DoS sizes (live P0: source-to-jar refused valid Pixel documents
-- with Uncovered "canonical container width/token bound exceeded"
-- and InputTooLarge at the old 1 MiB / 32768 ceilings). The 131072
-- figure mirrors the finite width cap of the tree decoder's
-- envelopes (envMaxWidth = 131072 in both the default and the
-- boot-archive envelope in Jstg.Ast, still covering the real
-- 18,508-wide GHC.Internal.Classes boot module), so the text gate
-- and the tree decoder agree on what fits up to 131072 entries per
-- container. Fuel still bounds the total: even a max-width
-- container costs at most 131073 fuel against the 1048576 budget, and
-- only multi-giant documents past the fuel budget -- still refused
-- fail-closed with the same Uncovered needle -- route to the boot
-- pipeline.
-- The 1048576 fuel budget (4x the retired 262144) is the total-module
-- limit: large real pinned-frontend modules carry far more than
-- 262144 opens plus commas spread across the whole document while no
-- single container exceeds the 131072 width cap (live P0: valid Pixel
-- modules refused with the shared width/token needle, which also
-- covers total fuel exhaustion). Fuel counts opens plus commas, at
-- most ~2 per decoded tree node, so the budget covers every document
-- the tree decoder admits (envMaxNodes = 262145 needs at most
-- ~524290 fuel) with headroom, while width still binds first on
-- single-container extremes and comma-dense pathological documents
-- (up to ~2M commas fit in 4MiB) still refuse fail-closed. The decoder counts entries where the preflight counts
-- commas, so a 131073-entry scalar container is the single
-- documented edge the preflight admits and the decoder refuses
-- fail-closed. Depth, escape, BOM, non-scalar and text checks are
-- unchanged.
-- Permit at most 2048 simultaneously open containers (see Note
-- [Sequential statement chains and container depth]). The text,
-- token and comma-count bounds still apply before parsing; the
-- width bound is documented under
-- See Note [Canonical validation bounds].
-- Note [W189 canonical seam text gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The canonical text gate is the seam's first barrier: the preflight
-- bounds above refuse with 'Uncovered' before the recursive parser
-- sees input, and only text identical to its canonical rendering is
-- admitted (single parse shared with later stages through
-- 'validateCanonicalDoc'). Later seam stages never evaluate on
-- non-canonical text (see Note [W189 seam envelope gates] in Validate).
-- The composer depth fuel relies on the 2048 open-container ceiling
-- holding here -- raise it only with that fuel
-- (see Note [W189 seam composer arity walk] in Composer).
preflight :: String -> Either Verdict ()
preflight source
  | utf8BytesExceed 4194304 source = Left (Uncovered "canonical text length bound exceeded")
  | otherwise = scan 1048576 [] False 0 source
  where
    scan :: Int -> [(Char, Int)] -> Bool -> Int -> String -> Either Verdict ()
    scan _ _ True _ [] = bad "unterminated string"
    scan _ frames False _ []
      | null frames = Right ()
      | otherwise = bad "unclosed container"
    scan fuel frames quoted digits (char : rest)
      | not (scalar char) = bad "non-scalar Unicode character"
      | quoted = case char of
          '"' -> scan fuel frames False 0 rest
          '\\' -> escape fuel frames rest
          _ | ord char < 32 -> bad "raw control character in string"
            | otherwise -> scan fuel frames True 0 rest
      | char `elem` " \t\n\r" = bad "whitespace outside string"
      | char == '\xfeff' = bad "byte-order mark outside string"
      | char == '"' = scan fuel frames True 0 rest
      | char `elem` "[{" =
          if fuel <= 0 || length frames >= 2048
            then Left (Uncovered "canonical container depth/token bound exceeded")
            else scan (fuel - 1) ((char, 0) : frames) False 0 rest
      | char `elem` "]}" = case frames of
          (open, _) : more | (open, char) `elem` [('[', ']'), ('{', '}')] -> scan fuel more False 0 rest
          _ -> bad "mismatched container delimiter"
      | char == ',' = case frames of
          (open, count) : more
            | fuel <= 0 || count >= 131072 -> Left (Uncovered "canonical container width/token bound exceeded")
            | otherwise -> scan (fuel - 1) ((open, count + 1) : more) False 0 rest
          _ -> bad "comma outside container"
      | asciiDigit char =
          if digits >= 10 then bad "number not below 2^31"
          else scan fuel frames False (digits + 1) rest
      | char `elem` ":aeflnrstu" = scan fuel frames False 0 rest
      | otherwise = bad "non-canonical character outside string"

    escape fuel frames ('"' : rest) = scan fuel frames True 0 rest
    escape fuel frames ('\\' : rest) = scan fuel frames True 0 rest
    escape fuel frames ('u' : '0' : '0' : a : b : rest)
      | a `elem` "01" && b `elem` "0123456789abcdef" = scan fuel frames True 0 rest
    escape _ _ _ = bad "non-canonical string escape"

    bad = Left . Fail . ("V1.1: " ++)

scalar :: Char -> Bool
scalar char = let code = ord char in code < 0xd800 || code > 0xdfff && code <= 0x10ffff

asciiDigit :: Char -> Bool
asciiDigit char = char >= '0' && char <= '9'

-- | True when the UTF-8 encoding of the text exceeds the byte budget.
-- The shared Pixel cap is a byte cap (see Note [Pixel JSTG bounds] in
-- 'BoundedInput', whose reader counts bytes read from disk): counting
-- characters here admitted up to 4x the byte budget in astral text.
-- Each scalar costs its UTF-8 length (1-4 bytes); surrogates cost 3
-- and are refused by the preflight scan regardless.
utf8BytesExceed :: Int -> String -> Bool
utf8BytesExceed _ [] = False
utf8BytesExceed budget (c : cs)
  | cost > budget = True
  | otherwise = utf8BytesExceed (budget - cost) cs
  where
    code = ord c
    cost | code < 0x80 = 1
         | code < 0x800 = 2
         | code < 0x10000 = 3
         | otherwise = 4

-- | The canonical text of a document tree, or the reason it has none
-- (null, non-integer numbers, duplicate or unsorted keys, non-scalar
-- text).  This is the exact renderer 'validateCanonical' compares
-- against, exported so round-trip properties can build canonical text
-- from a tree.
renderCanonical :: JVal -> Either String String
renderCanonical = render

render :: JVal -> Either String String
render root = walk [Value root] []
  where
    walk :: [Piece] -> [String] -> Either String String
    walk [] output = Right (concat (reverse output))
    walk (Text text : rest) output = walk rest (text : output)
    walk (Value value : rest) output = case value of
      JNull -> Left "null has no canonical form"
      JBool True -> walk (Text "true" : rest) output
      JBool False -> walk (Text "false" : rest) output
      JNum raw
        | integer raw -> walk (Text raw : rest) output
        | otherwise -> Left "non-canonical integer"
      JStr text
        | all scalar text -> walk (Text (quote text) : rest) output
        | otherwise -> Left "non-scalar Unicode string"
      JArr values -> walk (Text "[" : separated (map (\v -> [Value v]) values) ++ Text "]" : rest) output
      JObj fields
        | not (strictlySorted (map fst fields)) -> Left "object keys are duplicated or not in Unicode code-point order"
        | any (not . all scalar . fst) fields -> Left "non-scalar Unicode key"
        | otherwise -> walk (Text "{" : separated (map field fields) ++ Text "}" : rest) output
    field (key, value) = [Text (quote key), Text ":", Value value]

integer :: String -> Bool
integer raw = not (null raw) && all asciiDigit raw &&
  (raw == "0" || take 1 raw /= "0") &&
  (length raw < 10 || length raw == 10 && raw <= "2147483647")

strictlySorted :: [String] -> Bool
strictlySorted [] = True
strictlySorted [_] = True
strictlySorted (a : b : rest) = a < b && strictlySorted (b : rest)

-- Note [B3 JSTG Frontend Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The old 'separated' rebuilt comma-separated piece lists with
-- right-nested ('++') appends: one copy of the remaining pieces per
-- array\/object element (quadratic on wide arrays\/objects).  It is
-- now a single 'concat' over 'intersperse'd singletons (linear), and
-- 'render' still accumulates on a reversed spine rendered once.
-- 'preflight' stays a single lexical pass with a strict fuel counter.
-- See Note [B3 JSTG Frontend Perf] in 'NativeUnlit' for the
-- slice-wide linearization contract.
separated :: [[Piece]] -> [Piece]
separated pieces = concat (intersperse [Text ","] pieces)

-- Only controls use Unicode escapes. Every other scalar, including astral
-- characters, is emitted literally; Haskell Show is not a JSON renderer.
quote :: String -> String
quote text = '"' : concatMap escape text ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape char
      | ord char < 32 = "\\u00" ++ [hex (ord char `div` 16), hex (ord char `mod` 16)]
      | otherwise = [char]
    hex value = toEnum (if value < 10 then ord '0' + value else ord 'a' + value - 10)
