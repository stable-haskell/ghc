-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
--
-- | Phase B9 of the unified in-process driver: deterministic
-- dependency-closure cache keys and interface hashes over the checked
-- executable receipts of "InTreeMstgPipeline". Pure and total: no
-- process delegation and no file reads (INV-COMP-006).
-- See Note [Unified driver closure keys].
module DriverClosure
  ( UnitKey (..)
  , ClosureReceipt (..)
  , interfaceHash
  , closeDriverPackage
  , closeDriverPlan
  , verifyClosureReceipt
  , renderClosureReceipt
  , verifyClosureChain
  , driverClosureSelfCheck
    -- * Total hashing helpers (explicit strict recursion)
  , fnv1a64
  , hashOf
  ) where

import Data.Bits (xor)
import Data.Char (intToDigit, ord)
import Data.List (intercalate, nub, sort)
import Data.Word (Word64)

import InTreeMstgPipeline
  ( DriverDiag
  , DriverEmission (..)
  , ExeReceipt (..)
  , LegArtifact (..)
  , LinkReceipt (..)
  , MstgInput (..)
  , SelfCheckItem (..)
  , asDriverDiag
  , assembleDriverPackage
  , linkWithDiag
  )
import UnifiedBackend (UnifiedBackend (..), backendFlag)
import UnifiedCli (CompilerJob (..), UnifiedDriverPlan (..))

-- Note [Unified driver closure keys]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A build cache must key a unit by everything that can change its
-- output and by nothing else. Phase B9 derives, per home module of
-- one 'ExeReceipt':
--
-- * an interface hash over the module name and its declaration set
--   (sorted, so declaration order does not matter, duplicates already
--   refused by the leg verifier);
-- * a unit key over the module name, its interface hash, and the keys
--   of its dependencies in name order. Home dependencies contribute
--   their own unit key, so a change propagates to every dependent;
--   boot dependencies contribute their name only (boot content is
--   pinned by the boot archive, not by this key).
--
-- The closure key additionally covers the leg flag, emission
-- capability, object format, package name, every unit key in order and
-- the sorted boot roster, so two legs of one source never share a key.
--
-- The hash is 64-bit FNV-1a. It is a cache identity, not an integrity
-- or security primitive; consumers that need collision resistance must
-- compare the CAS content digest as well. Hand-written cryptography is
-- deliberately not introduced here.
--
-- 'verifyClosureReceipt' recomputes the closure from the sources and
-- refuses fail-closed on the first stale field (interface hash, unit
-- key, closure key, receipt line). 'verifyClosureChain' checks an
-- ordered roster of executable/library closures: non-empty, unique
-- packages, unique keys, well-formed receipt lines, and an
-- order-sensitive chain key.

-- | Per-module identity inside one closure.
data UnitKey = UnitKey
  { ukModule :: !String
  , ukInterface :: !String
  , ukKey :: !String
  } deriving (Eq, Show)

-- | A checked executable receipt bound to its closure cache identity.
data ClosureReceipt = ClosureReceipt
  { crExe :: !ExeReceipt
  , crUnits :: ![UnitKey]
  , crKey :: !String
  , crReceipt :: !String
  } deriving (Eq, Show)

-- | 64-bit FNV-1a over the code points of a string, separator-framed
-- by callers. Total: an explicit strict recursion, so GHC 9.8.4 and
-- 9.14 agree without a buffered fold.
fnv1a64 :: String -> Word64
fnv1a64 = go 14695981039346656037
  where
    go :: Word64 -> String -> Word64
    go acc [] = acc
    go acc (c : rest) =
      let acc' = step acc c
      in acc' `seq` go acc' rest
    step :: Word64 -> Char -> Word64
    step acc c = (acc `xor` fromIntegral (ord c)) * 1099511628211

-- | Sixteen lowercase hex digits. Total.
hex16 :: Word64 -> String
hex16 w = [intToDigit (fromIntegral ((w `div` (16 ^ (i :: Int))) `mod` 16)) | i <- [15, 14 .. 0]]

hashOf :: [String] -> String
hashOf = hex16 . fnv1a64 . intercalate "\0"

-- | Interface hash of one unit: module name plus sorted declarations.
-- See Note [Unified driver closure keys].
interfaceHash :: MstgInput -> String
interfaceHash input = hashOf ("iface" : miModule input : sort (miDecls input))

-- | Fold unit keys in home order; refuse unresolved, self, or
-- forward dependencies, each named distinctly (a forward home
-- dependency is present in the roster, so reporting it as
-- "unresolved" misdirects diagnosis; a home module also shadows a
-- boot name here exactly as the link manifest refuses it).
-- Duplicate edges (repeated entries or repeated imports) are
-- deduplicated after sorting, so they cannot move the key.
-- See Note [Unified driver closure keys].
unitKeys :: [MstgInput] -> [(String, [String])] -> [String] -> Either String [UnitKey]
unitKeys inputs deps boot = go inputs []
  where
    roster :: [String]
    roster = map miModule inputs
    go :: [MstgInput] -> [UnitKey] -> Either String [UnitKey]
    go [] acc = Right (reverse acc)
    go (input : rest) acc = case resolve (miModule input) (nub (sort (depsOf (miModule input)))) acc of
      Left err -> Left err
      Right depKeys ->
        let iface = interfaceHash input
            key = hashOf ("unit" : miModule input : iface : depKeys)
        in go rest (UnitKey (miModule input) iface key : acc)
    depsOf :: String -> [String]
    depsOf m = concat [ds | (n, ds) <- deps, n == m]
    resolve :: String -> [String] -> [UnitKey] -> Either String [String]
    resolve _ [] _ = Right []
    resolve m (d : ds) acc
      | d == m = Left ("cache: module " ++ m ++ " depends on itself")
      | otherwise = case [ukKey u | u <- acc, ukModule u == d] of
          (k : _) -> fmap (k :) (resolve m ds acc)
          []
            | d `elem` roster -> Left ("cache: module " ++ m ++ " depends on module " ++ d ++ " ordered after it")
            | d `elem` boot -> fmap (("boot:" ++ d) :) (resolve m ds acc)
            | otherwise -> Left ("cache: module " ++ m ++ " depends on unresolved module " ++ d)

closureKeyOf :: ExeReceipt -> [UnitKey] -> String
closureKeyOf exe units = hashOf
  ( "closure" : backendFlag (laBackend art) : laCapability art : laObjectFormat art
  : lrPackage link : map ukKey units ++ ("boot" : nub (sort (lrBoot link))) )
  where
    link = erLink exe
    art = deArtifact (lrEmission link)

receiptLine :: ExeReceipt -> [UnitKey] -> String -> String
receiptLine exe units key =
  "cache: " ++ backendFlag (laBackend (deArtifact (lrEmission link)))
    ++ " key=" ++ key ++ " units=" ++ show (length units)
    ++ " package=" ++ lrPackage link
  where
    link = erLink exe

-- | Bind a checked executable receipt to its closure identity. Refuses
-- a source roster that differs from the linked home roster, duplicate
-- modules, and unresolved dependencies. Total.
-- See Note [Unified driver closure keys].
closeDriverPackage :: ExeReceipt -> [MstgInput] -> [(String, [String])] -> Either String ClosureReceipt
closeDriverPackage exe inputs deps
  | map miModule inputs /= lrHome link = Left "cache: source roster does not match linked home roster"
  | length (nub (map miModule inputs)) /= length inputs = Left "cache: duplicate module in source roster"
  | otherwise = case [n | (n, _) <- deps, n `notElem` lrHome link] of
      (unknown : _) -> Left ("cache: dependency edge for unknown module " ++ unknown)
      [] -> case unitKeys inputs deps (lrBoot link) of
        Left err -> Left err
        Right units ->
          let key = closureKeyOf exe units
          in Right (ClosureReceipt exe units key (receiptLine exe units key))
  where
    link = erLink exe

-- | Plan-to-closure bridge: link, assemble, close, with stage-tagged
-- diagnostics. Total.
closeDriverPlan :: UnifiedDriverPlan -> [MstgInput] -> [(String, [String])] -> [String] -> Either DriverDiag ClosureReceipt
closeDriverPlan plan inputs deps boot = case linkWithDiag plan inputs deps boot of
  Left diag -> Left diag
  Right link -> case closeDriverPackage (assembleDriverPackage link) inputs deps of
    Left err -> Left (asDriverDiag "cache" err)
    Right closure -> Right closure

-- | Recompute a closure from sources and refuse on the first stale
-- field. See Note [Unified driver closure keys].
verifyClosureReceipt :: ClosureReceipt -> [MstgInput] -> [(String, [String])] -> Either String ()
verifyClosureReceipt claimed inputs deps = case closeDriverPackage (crExe claimed) inputs deps of
  Left err -> Left err
  Right fresh -> case firstStale (zip (crUnits claimed) (crUnits fresh)) of
    Just err -> Left err
    Nothing
      | length (crUnits claimed) /= length (crUnits fresh) -> Left "cache: stale unit count"
      | crKey claimed /= crKey fresh -> Left "cache: stale closure key"
      | crReceipt claimed /= crReceipt fresh -> Left "cache: stale receipt line"
      | otherwise -> Right ()
  where
    firstStale :: [(UnitKey, UnitKey)] -> Maybe String
    firstStale [] = Nothing
    firstStale ((c, f) : rest)
      | ukModule c /= ukModule f = Just ("cache: stale unit order at module " ++ ukModule f)
      | ukInterface c /= ukInterface f = Just ("cache: stale interface hash for module " ++ ukModule f)
      | ukKey c /= ukKey f = Just ("cache: stale unit key for module " ++ ukModule f)
      | otherwise = firstStale rest

-- | The closure receipt line. Total.
renderClosureReceipt :: ClosureReceipt -> String
renderClosureReceipt = crReceipt

-- | Verify an ordered roster of executable/library closures and name
-- the chain deterministically. See Note [Unified driver closure keys].
verifyClosureChain :: [ClosureReceipt] -> Either String String
verifyClosureChain [] = Left "cache: no closure receipts"
verifyClosureChain closures = case firstProblem of
  Just err -> Left err
  Nothing -> Right ("cache: chain closures=" ++ show (length closures)
                      ++ " key=" ++ hashOf ("chain" : map crKey closures))
  where
    packages = map (lrPackage . erLink . crExe) closures
    keys = map crKey closures
    firstProblem :: Maybe String
    firstProblem = case [c | c <- closures, crReceipt c /= receiptLine (crExe c) (crUnits c) (crKey c)] of
      (bad : _) -> Just ("cache: malformed receipt line for package " ++ lrPackage (erLink (crExe bad)))
      [] -> case dupOf packages of
        Just p -> Just ("cache: duplicate package " ++ p)
        Nothing -> fmap ("cache: duplicate closure key " ++) (dupOf keys)
    dupOf :: [String] -> Maybe String
    dupOf [] = Nothing
    dupOf (x : xs) | x `elem` xs = Just x
                   | otherwise = dupOf xs

-- | Offline self-check rows. Pure and total.
driverClosureSelfCheck :: [SelfCheckItem]
driverClosureSelfCheck =
  [ SelfCheckItem "closure-deterministic" (closeOf sampleTwo == closeOf sampleTwo)
  , SelfCheckItem "closure-decl-order-insensitive"
      (fmap crKey (closeOf [MstgInput "LibA" ["g", "f"], MstgInput "Main" ["main"]]) == fmap crKey (closeOf sampleTwo))
  , SelfCheckItem "closure-key-hex16" (fmap (length . crKey) (closeOf sampleTwo) == Right 16)
  , SelfCheckItem "closure-decl-change-moves-key"
      (fmap crKey (closeOf [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]]) /= fmap crKey (closeOf sampleTwo))
  , SelfCheckItem "closure-change-propagates-to-dependent"
      (fmap (map ukKey . crUnits) (closeOf [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]])
        /= fmap (map ukKey . crUnits) (closeOf sampleTwo)
        && fmap (map ukInterface . crUnits) (closeOf [MstgInput "LibA" ["f", "h"], MstgInput "Main" ["main"]])
        /= fmap (map ukInterface . crUnits) (closeOf sampleTwo))
  , SelfCheckItem "closure-legs-differ" (fmap crKey (closeOf sampleTwo) /= fmap crKey (closeFor clrJob))
  , SelfCheckItem "closure-verify-fresh" (fmap (\c -> verifyClosureReceipt c sampleTwo deps) (closeOf sampleTwo) == Right (Right ()))
  , SelfCheckItem "closure-verify-stale-iface"
      (fmap (\c -> verifyClosureReceipt c [MstgInput "LibA" ["f"], MstgInput "Main" ["main"]] deps) (closeOf sampleTwo)
        == Right (Left "cache: stale interface hash for module LibA"))
  , SelfCheckItem "closure-verify-stale-key"
      (fmap (\c -> verifyClosureReceipt c { crKey = "0000000000000000" } sampleTwo deps) (closeOf sampleTwo)
        == Right (Left "cache: stale closure key"))
  , SelfCheckItem "closure-unresolved-refuses"
      (fmap (\c -> fmap (const ()) (closeDriverPackage (crExe c) sampleTwo [("Main", ["Ghost"])])) (closeOf sampleTwo)
        == Right (Left "cache: module Main depends on unresolved module Ghost"))
  , SelfCheckItem "closure-roster-mismatch-refuses"
      (fmap (\c -> fmap (const ()) (closeDriverPackage (crExe c) [MstgInput "Main" ["main"]] [])) (closeOf sampleTwo)
        == Right (Left "cache: source roster does not match linked home roster")
        && either (const False) (\c -> fmap crKey (closeDriverPackage (crExe c) sampleTwo [("Main", ["LibA", "LibA"]), ("Main", ["LibA"])]) == Right (crKey c)) (closeOf sampleTwo))
  , SelfCheckItem "chain-empty-refuses" (verifyClosureChain [] == Left "cache: no closure receipts")
  , SelfCheckItem "chain-duplicate-refuses"
      (either (const False) (\c -> verifyClosureChain [c, c] == Left ("cache: duplicate package " ++ lrPackage (erLink (crExe c)))) (closeOf sampleTwo))
  , SelfCheckItem "chain-order-sensitive"
      (case (closeOf sampleTwo, closeFor clrJob) of
        (Right a, Right b) -> verifyClosureChain [a, b] /= verifyClosureChain [b, a]
                                && either (const False) (const True) (verifyClosureChain [a, b])
        _ -> False)
  ]
  where
    sampleTwo :: [MstgInput]
    sampleTwo = [MstgInput "LibA" ["f", "g"], MstgInput "Main" ["main"]]
    deps :: [(String, [String])]
    deps = [("Main", ["LibA"])]
    jvmJob, clrJob :: UnifiedDriverPlan
    jvmJob = PlanCompileJob (CompilerJob BackendJvm ["--make", "Foo.hs"])
    clrJob = PlanCompileJob (CompilerJob BackendClr ["-fclr", "Foo.hs"])
    closeFor :: UnifiedDriverPlan -> Either DriverDiag ClosureReceipt
    closeFor plan = closeDriverPlan plan sampleTwo deps ["Prelude"]
    closeOf :: [MstgInput] -> Either DriverDiag ClosureReceipt
    closeOf inputs = closeDriverPlan jvmJob inputs deps ["Prelude"]
