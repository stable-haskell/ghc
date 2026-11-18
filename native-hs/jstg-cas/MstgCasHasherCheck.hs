-- SPDX-License-Identifier: Apache-2.0
-- | Shared-vector parity check: builds the exact 4 @svec-*@ fixtures
-- mirrored from @WaveCasSlice1MstgHasherCheck.java@, asserts the exact
-- 64-hex-char SHA-256 parity on both declaration orders, and (with
-- @--java-cp@) verifies live cross-process Java == Haskell vector output.
module Main (main) where

import Control.Exception (try)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import MstgCasHasher
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import System.Process (readProcess)

expectedSingleton, expectedAlpha, expectedLocalRec, expectedEvenOdd :: String
expectedSingleton = "e973613021734efa6f14ca22e709dcd9e7a0f69701317387486c346fa867a335"
expectedAlpha = "619d4e1504fed2a16c15bd4f43ebe7ecf857a80b16e515adf7306c17aab16202"
expectedLocalRec = "e2583475f1ed1631d9955aa8d055eb5ac7d635b0362baa9221587f08d85e2ea5"
expectedEvenOdd = "383670bd172cf8951261f1e8dcc2c0f9a048c4aa924c5bf1ef959b7aa03fb032"

-- B2 discriminating vector (filled from the Java --print-vectors run; the
-- live crossCheck below verifies Java == Haskell byte parity independently).
expectedLexFlip :: String
expectedLexFlip = "fa9e6e8fa79864278040709326241957452fa4a8afd5c9edf0c6f13f9b161046"

expectedLexSlotA, expectedLexSlotB :: Int
expectedLexSlotA = 1
expectedLexSlotB = 0

svecSingleton :: Doc
svecSingleton =
  let inc = topIdent "test" "Vec" "v" "inc" 0
      x = localIdent "x" 0
      body = OpE (primop "+#") [VarArg x, LitArg (numLit "int" "1")] [] Nothing
   in mkDoc "test" "Vec" [BindGroup False [Bind (mkBinder inc ["LIFTED"]) (clos [mkBinder x ["LIFTED"]] body [])]]

svecAlpha :: Bool -> Doc
svecAlpha renamed =
  let f = topIdent "test" "Alpha2" "v" "f" 0
      a = if renamed then localIdent "b" 7 else localIdent "a" 1
      body = OpE (primop "+#") [VarArg a, LitArg (numLit "int" "2")] [] Nothing
   in mkDoc "test" "Alpha2" [BindGroup False [Bind (mkBinder f ["LIFTED"]) (clos [mkBinder a ["LIFTED"]] body [])]]

svecLocalRec :: Bool -> Doc
svecLocalRec swapped =
  let g = topIdent "test" "LRec" "v" "g" 0
      n = localIdent "n" 0
      u = localIdent "u" 10
      v = localIdent "v" 11
      y = localIdent "y" 20
      z = localIdent "z" 21
      ub = Bind (mkBinder u ["LIFTED"]) (clos [mkBinder y ["LIFTED"]] (App v [VarArg y]) [v])
      vb = Bind (mkBinder v ["LIFTED"]) (clos [mkBinder z ["LIFTED"]] (App g [VarArg z]) [g])
      binds = if swapped then [vb, ub] else [ub, vb]
      body = LetE False True binds (App u [VarArg n])
   in mkDoc "test" "LRec" [BindGroup False [Bind (mkBinder g ["LIFTED"]) (clos [mkBinder n ["LIFTED"]] body [])]]

svecParityBind :: Ident -> Ident -> String -> Bind
svecParityBind self other base =
  let n = localIdent "n" 0
      w = localIdent "w" 1
      baseLit = LitE (numLit "int" base)
      litAlt = Alt "lit" Nothing (Just (numLit "int" "0")) [] baseLit
      defAlt = Alt "default" Nothing Nothing [] (App other [VarArg n])
      body = CaseE (var n) (mkBinder w ["LIFTED"]) (AltType "prim" 0 Nothing "INT") [litAlt, defAlt]
   in Bind (mkBinder self ["LIFTED"]) (clos [mkBinder n ["LIFTED"]] body [])

svecEvenOdd :: Bool -> Doc
svecEvenOdd swapped =
  let evenI = topIdent "test" "EO" "v" "evenN" 0
      oddI = topIdent "test" "EO" "v" "oddN" 1
      binds =
        if swapped
          then [svecParityBind oddI evenI "0", svecParityBind evenI oddI "1"]
          else [svecParityBind evenI oddI "1", svecParityBind oddI evenI "0"]
   in mkDoc "test" "EO" [BindGroup True binds]

-- | B2 discriminating fixture, mirroring @probePairDoc@ in
-- @WaveCasSlice1MstgHasherCheck.java@: the enclosing mutual SCC (a, b)
-- contains a preHash-tied local letrec {u, v} with u calling b and v
-- calling a (both erase to SelfEdge in probes, so {u, v} ties).
-- @topSwapped@ flips top-level declaration order; @localFlip@ swaps the
-- local binder names (alpha-equivalent).
lexFlipDoc :: String -> String -> Bool -> Bool -> Bool -> Doc
lexFlipDoc aName bName swapped topSwapped localFlip =
  let aId = topIdent "test" "LexFlip" "v" aName 0
      bId = topIdent "test" "LexFlip" "v" bName 1
      n = localIdent "n" 0
      m = localIdent "m" 1
      u = localIdent (if localFlip then "v" else "u") 10
      v = localIdent (if localFlip then "u" else "v") 11
      ub = Bind (mkBinder u ["LIFTED"]) (clos [mkBinder m ["LIFTED"]] (App bId [VarArg m]) [bId])
      vb = Bind (mkBinder v ["LIFTED"]) (clos [mkBinder n ["LIFTED"]] (App aId [VarArg n]) [aId])
      binds = if swapped then [vb, ub] else [ub, vb]
      aBind =
        Bind
          (mkBinder aId ["LIFTED"])
          (clos [mkBinder m ["LIFTED"]] (LetE False True binds (App u [VarArg m])) [])
      bBind = Bind (mkBinder bId ["LIFTED"]) (clos [mkBinder m ["LIFTED"]] (App aId [VarArg m]) [aId])
      topBinds = if topSwapped then [bBind, aBind] else [aBind, bBind]
   in mkDoc "test" "LexFlip" [BindGroup True topBinds]

addrOf :: Result -> Ident -> Addr
addrOf res ident =
  case Map.lookup (identKey ident) (resAddresses res) of
    Just addr -> addr
    Nothing -> error ("missing address for " ++ identKey ident)

main :: IO ()
main = do
  -- Self-test the SHA-256 core against the FIPS empty-string digest.
  let emptyDigest = hashToHex (hashRaw mempty)
  putStrLn ("SHA256 self-test: " ++ show (emptyDigest == "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
  failures <- runChecks
  args <- getArgs
  case args of
    ("--java-cp" : cp : _) -> do
      javaFailures <- crossCheck cp
      let total = failures + javaFailures
      putStrLn ("haskell-checks failures=" ++ show total)
      if total == 0 then return () else exitFailure
    _ -> do
      putStrLn ("haskell-checks failures=" ++ show failures)
      if failures == 0 then return () else exitFailure

runChecks :: IO Int
runChecks = do
  let v1 = hashDoc svecSingleton
      h1 = hashToHex (addrHash (addrOf v1 (topIdent "test" "Vec" "v" "inc" 0)))
  putStrLn ("VECTOR svec-singleton " ++ h1)
  let v2a = hashDoc (svecAlpha False)
      v2b = hashDoc (svecAlpha True)
      h2a = hashToHex (addrHash (addrOf v2a (topIdent "test" "Alpha2" "v" "f" 0)))
      h2b = hashToHex (addrHash (addrOf v2b (topIdent "test" "Alpha2" "v" "f" 0)))
  putStrLn ("VECTOR svec-alpha " ++ h2a)
  let v3a = hashDoc (svecLocalRec False)
      v3b = hashDoc (svecLocalRec True)
      h3a = hashToHex (addrHash (addrOf v3a (topIdent "test" "LRec" "v" "g" 0)))
      h3b = hashToHex (addrHash (addrOf v3b (topIdent "test" "LRec" "v" "g" 0)))
  putStrLn ("VECTOR svec-localrec " ++ h3a)
  let v4a = hashDoc (svecEvenOdd False)
      v4b = hashDoc (svecEvenOdd True)
      evenA = addrOf v4a (topIdent "test" "EO" "v" "evenN" 0)
      oddA = addrOf v4a (topIdent "test" "EO" "v" "oddN" 1)
      evenB = addrOf v4b (topIdent "test" "EO" "v" "evenN" 0)
      oddB = addrOf v4b (topIdent "test" "EO" "v" "oddN" 1)
      h4a = hashToHex (addrHash evenA)
  putStrLn ("VECTOR svec-evenodd " ++ h4a ++ " " ++ show (addrSlot evenA) ++ " " ++ show (addrSlot oddA))
  -- B2: all 16 lexical inversions (top names x local decl order x top decl
  -- order x local names) share exactly one H_mstg with a stable a-role slot.
  let lexVariants =
        [ (aHash, aSlot, bSlot)
          | nameFlip <- [False, True],
            let aN = if nameFlip then "zz" else "aa",
            let bN = if nameFlip then "aa" else "zz",
            sw <- [False, True],
            ts <- [False, True],
            lf <- [False, True],
            let res = hashDoc (lexFlipDoc aN bN sw ts lf),
            let aAddr = addrOf res (topIdent "test" "LexFlip" "v" aN 0),
            let bAddr = addrOf res (topIdent "test" "LexFlip" "v" bN 1),
            let aHash = hashToHex (addrHash aAddr),
            let aSlot = addrSlot aAddr,
            let bSlot = addrSlot bAddr
        ]
      (lexH, lexSlotA, lexSlotB) = case lexVariants of
        v0 : _ -> v0
        [] -> ("", -1, -1)
  putStrLn ("VECTOR svec-lexflip " ++ lexH ++ " " ++ show lexSlotA ++ " " ++ show lexSlotB)
  let checks =
        [ ("svec-singleton parity", h1 == expectedSingleton),
          ("svec-alpha parity", h2a == expectedAlpha),
          ("svec-alpha renamed parity", h2b == expectedAlpha),
          ("svec-localrec parity", h3a == expectedLocalRec),
          ("svec-localrec swapped parity", h3b == expectedLocalRec),
          ("svec-evenodd parity", h4a == expectedEvenOdd),
          ("svec-evenodd swapped parity", hashToHex (addrHash evenB) == expectedEvenOdd),
          ("svec-evenodd shared hash", addrHash evenA == addrHash oddA),
          ("svec-evenodd distinct slots", addrSlot evenA /= addrSlot oddA),
          ("svec-evenodd slots 0 1", addrSlot evenA == 0 && addrSlot oddA == 1),
          ("svec-evenodd swapped slots 0 1", addrSlot evenB == 0 && addrSlot oddB == 1),
          ("svec-lexflip parity", lexH == expectedLexFlip),
          ("svec-lexflip slots parity", lexSlotA == expectedLexSlotA && lexSlotB == expectedLexSlotB),
          ("svec-lexflip single H across 16 inversions", all (\(h, _, _) -> h == lexH) lexVariants),
          ("svec-lexflip stable a-role slot", all (\(_, s, _) -> s == lexSlotA) lexVariants),
          ("svec-lexflip distinct slots", all (\(_, sA, sB) -> sA /= sB) lexVariants)
        ]
  mapM_ (\(name, ok) -> if ok then return () else hPutStrLn stderr ("FAIL " ++ name)) checks
  return (length (filter (not . snd) checks))

crossCheck :: String -> IO Int
crossCheck cp = do
  out <-
    try (readProcess "java" ["-cp", cp, "ghcjvm.compiler.WaveCasSlice1MstgHasherCheck", "--print-vectors"] "")
      :: IO (Either IOError String)
  case out of
    Left err -> do
      hPutStrLn stderr ("FAIL java invocation failed: " ++ show err)
      return 1
    Right text -> do
      let vecLines = filter (isPrefixOf "VECTOR ") (lines text)
          expected =
            [ "VECTOR svec-singleton " ++ expectedSingleton,
              "VECTOR svec-alpha " ++ expectedAlpha,
              "VECTOR svec-localrec " ++ expectedLocalRec,
              "VECTOR svec-evenodd " ++ expectedEvenOdd ++ " 0 1",
              "VECTOR svec-lexflip "
                ++ expectedLexFlip
                ++ " "
                ++ show expectedLexSlotA
                ++ " "
                ++ show expectedLexSlotB
            ]
          missing = filter (`notElem` vecLines) expected
      mapM_ (\l -> hPutStrLn stderr ("FAIL java vector mismatch, missing: " ++ l)) missing
      return (length missing)
