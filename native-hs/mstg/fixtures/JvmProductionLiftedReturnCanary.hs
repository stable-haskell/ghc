-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE ScopedTypeVariables #-}
-- LiftedReturnCanary: semantic user canary for the one-frame
-- lifted-scrutinee optimization (DemandLifted in JvmProductionLower).
-- Integrator: run with native ghc and with the generated JVM
-- program on the same inputs; stdout must be byte-identical and
-- both must end with "CANARY-OK failures=0".
-- Coverage: NOINLINE thunk chains ending in Con and in Pap,
-- nested application-scrutinee lifted cases preserving a live
-- outer Word field and String reference, a PAP bound by a
-- default case and then applied, an unused bottom field/binding,
-- strict forcing of a raising Word/String field caught via
-- Control.Exception (only a boolean marker is printed, never the
-- raw exception text, whose location rendering may differ), and
-- varied inputs including edge values.  Expected values are
-- computed directly in this file, independent of the chain under
-- test, so a wrong-field, wrong-binder or premature/dropped
-- evaluation on the JVM path shows up as a mismatch here as well
-- as in the native-vs-JVM stdout diff.
module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Data.Bits (xor)
import Data.List (isInfixOf)
import Data.Word (Word)
import System.Exit (exitFailure)

data Box = MkBox Word String Int
  deriving (Eq, Show)

-- Box source and constructors are NOINLINE so cases on their
-- results cross a real call/return boundary.
{-# NOINLINE srcBox #-}
srcBox :: Int -> Word -> String -> Box
srcBox n w s = MkBox w s n

{-# NOINLINE mkBox #-}
mkBox :: Int -> Word -> String -> Box
mkBox n w s = MkBox (w + fromIntegral (n * n + 7)) (s ++ "#" ++ show n) n

expectedBox :: Int -> Word -> String -> Box
expectedBox n w s = MkBox (w + fromIntegral (n * n + 7)) (s ++ "#" ++ show n) n

-- Thunk-returning-thunk chain: wrap1 -> wrap2 -> idBox -> Con.
{-# NOINLINE wrap1 #-}
wrap1 :: Box -> Box
wrap1 b = wrap2 b

{-# NOINLINE wrap2 #-}
wrap2 :: Box -> Box
wrap2 b = idBox b

{-# NOINLINE idBox #-}
idBox :: Box -> Box
idBox b = b

-- Recursive NOINLINE chain ending in a constructor at depth 0;
-- intermediate calls return further thunks.
{-# NOINLINE chainBox #-}
chainBox :: Int -> Word -> String -> Box
chainBox n w s
  | n <= 0 = mkBox 0 w s
  | otherwise = chainBox (n - 1) w s

depthOf :: Int -> Int
depthOf n = if n <= 0 then 0 else n

-- Nested lifted cases: outer case on srcBox, inner case on the
-- application mkBox/chainBox using live outer fields afterwards.
-- chainBox always ends in mkBox 0, whatever the depth.
probe :: Int -> Word -> String -> Word
probe n w s =
  case srcBox n w s of
    MkBox wOuter sOuter nOuter ->
      case wrap1 (chainBox (depthOf nOuter) wOuter sOuter) of
        MkBox wInner sInner nInner ->
          let refOk = if sInner == sOuter ++ "#0" then 1000003 else 0
              nOk = if nInner == 0 then 17 else 0
          in wOuter + wInner + fromIntegral (length sOuter + length sInner)
               + fromIntegral nOuter + refOk + nOk

expectedProbe :: Int -> Word -> String -> Word
expectedProbe n w s =
  let MkBox wI sI _nI = expectedBox 0 w s
  in w + wI + fromIntegral (length s + length sI) + fromIntegral n + 1000003 + 17

-- Default-only case discarding the inner binder, live outer word.
probeDefault :: Int -> Word -> String -> Word
probeDefault n w s =
  case srcBox n w s of
    MkBox wOuter _ _ ->
      case mkBox n wOuter s of
        _discarded -> wOuter + fromIntegral n

-- PAP: partial application bound by a default case, then applied.
{-# NOINLINE addK #-}
addK :: Int -> Int -> Int
addK k x = k * 1000 + x

{-# NOINLINE partialK #-}
partialK :: Int -> (Int -> Int)
partialK k = addK k

applyBound :: (Int -> Int) -> Int -> Int
applyBound f x = case f of g -> g x

-- PAP whose application returns a thunk chain ending in Con.
{-# NOINLINE packFun #-}
packFun :: Int -> Word -> String -> Box
packFun n w s = wrap1 (mkBox n w s)

probePapBox :: Int -> Word -> String -> Word
probePapBox n w s =
  case packFun n w of
    g -> case g s of MkBox w2 _ _ -> w2

-- Unused bottom: second field and a let binding never forced.
{-# NOINLINE deadStr #-}
deadStr :: String
deadStr = error "must-not-run-unused-bottom"

pickWord :: Box -> Word
pickWord b = case b of MkBox w _ _ -> w

unusedBottomValue :: Int
unusedBottomValue = let _unused = deadStr in 12345

-- Raising fields for strict-forcing checks.
{-# NOINLINE boomWord #-}
boomWord :: Word
boomWord = fromIntegral (error "word-boom-3" :: Int)

{-# NOINLINE boomStr #-}
boomStr :: Int -> String
boomStr n = if n <= 0 then error "canary-boom-7" else boomStr (n - 1)

forceWordField :: Box -> Word
forceWordField b = case b of MkBox w _ _ -> w

forceStrLen :: Int -> Int
forceStrLen n = length (boomStr n) + n

expectEq :: (Eq a, Show a) => String -> a -> a -> IO Int
expectEq name expected actual = do
  unless (expected == actual) $
    putStrLn ("MISMATCH " ++ name ++ " expected=" ++ show expected
                ++ " actual=" ++ show actual)
  pure (if expected == actual then 0 else 1)

-- Catch an exception, print only whether its first line carries
-- the expected marker (raw text/location may differ by backend).
caughtMarker :: String -> IO a -> IO (Int, Bool)
caughtMarker marker act = do
  r <- try act
  case r of
    Left (e :: SomeException) ->
      pure (1, marker `isInfixOf` takeWhile (/= '\n') (show e))
    Right _ -> pure (0, False)

main :: IO ()
main = do
  let edges :: [Int]
      edges = [-100000, -2, -1, 0, 1, 2, 3, 7, 97, 1000, 65535, 1000003]
      inputs :: [(Int, Word, String)]
      inputs =
        [ (n, fromIntegral (n * 2654435761 + 12345), replicate (n `mod` 37)
             (toEnum (97 + (n `mod` 23)) :: Char))
        | n <- edges ++ [0 .. 120] ]
  fails1 <- mapM (\(n, w, s) -> expectEq ("probe-" ++ show n)
                    (expectedProbe n w s) (probe n w s)) inputs
  fails2 <- mapM (\(n, w, s) -> expectEq ("probeDefault-" ++ show n)
                    (w + fromIntegral n) (probeDefault n w s)) inputs
  fails3 <- mapM (\(n, w, s) -> expectEq ("probePapBox-" ++ show n)
                    (case expectedBox n w s of MkBox w2 _ _ -> w2)
                    (probePapBox n w s)) inputs
  fails4 <- mapM (\k -> expectEq ("pap-" ++ show k)
                    (addK k 41) (applyBound (partialK k) 41))
            [-3, -1, 0, 1, 2, 17, 1000, 123456]
  f5 <- expectEq "unused-bottom-field" 42 (pickWord (MkBox 42 deadStr 0))
  f6 <- expectEq "unused-bottom-let" 12345 unusedBottomValue
  -- Strict forcing: any exception escaping these 'evaluate's
  -- would abort main before the caught-marker lines below.
  strictWord <- evaluate (forceWordField (MkBox 99 "live-ref" 5))
  f7 <- expectEq "strict-word-ok" 99 strictWord
  (caught1, wordMarker) <- caughtMarker "word-boom-3"
    (evaluate (forceWordField (MkBox boomWord "live-ref" 5)))
  (caught2, strMarker) <- caughtMarker "canary-boom-7"
    (evaluate (forceStrLen 4))
  putStrLn ("strict-word-caught=" ++ show caught1
              ++ " marker=" ++ show wordMarker)
  putStrLn ("strict-str-caught=" ++ show caught2
              ++ " marker=" ++ show strMarker)
  let checksum :: Word
      checksum = foldl (\acc (n, w, s) -> acc `xor` (probe n w s)
                           `xor` (w + fromIntegral (length s) + fromIntegral n))
                       0 inputs
  putStrLn ("inputs=" ++ show (length inputs))
  putStrLn ("checksum=" ++ show checksum)
  let total = sum (fails1 ++ fails2 ++ fails3 ++ fails4)
                + f5 + f6 + f7
                + (if caught1 == 1 && wordMarker then 0 else 1)
                + (if caught2 == 1 && strMarker then 0 else 1)
  putStrLn (if total == 0 then "CANARY-OK failures=0"
            else "CANARY-FAIL failures=" ++ show total)
  unless (total == 0) exitFailure
