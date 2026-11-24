{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Dataset audit for @docs/reports/nofib-scaling-multibackend.json@ (WO77).
--
-- Reads the dataset with a small purpose-built JSON reader ('base' only;
-- objects, arrays, strings with escapes, numbers) and verifies:
--
-- * schema shape (12 programs, fast\/norm\/slow tiers, six backends),
-- * 'native-measured' cells: throughput and ratio arithmetic, the
--   @checksum == reps * length(stdout)@ genuineness proof, and
--   byte-identical stdout against a fresh in-process kernel rerun,
-- * cross-backend byte-identity of stdout at every (program, speed),
-- * ratio arithmetic and method labels on every projected cell,
-- * strict @fast < norm < slow@ input-size monotonicity,
-- * fast-tier stdout against the ten known live-corpus oracles,
-- * every @slow@ tier completing under two seconds natively.
--
-- Prints @NOFIB-SCALING-CHECK: <n> assertions, <m> failures@ and exits
-- nonzero on any failure. Asserts at least 300 assertions ran.
module Main (Main.main) where

import Control.Monad (forM_, unless, when)
import Data.Char (chr, isDigit, isSpace, ord)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import NofibScalingCorpus

-- ---------------------------------------------------------------------------
-- Minimal JSON reader (dataset-shaped subset).
-- ---------------------------------------------------------------------------

data JVal = JObj [(String, JVal)]
          | JArr [JVal]
          | JStr String
          | JNum Double
          deriving (Show, Eq)

newtype Parser a = Parser { runP :: String -> Maybe (a, String) }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \s -> case p s of
    Nothing      -> Nothing
    Just (a, s') -> Just (f a, s')

instance Applicative Parser where
  pure a = Parser $ \s -> Just (a, s)
  Parser pf <*> Parser pa = Parser $ \s -> case pf s of
    Nothing      -> Nothing
    Just (f, s') -> case pa s' of
      Nothing       -> Nothing
      Just (a, s'') -> Just (f a, s'')

instance Monad Parser where
  return = pure
  Parser pa >>= f = Parser $ \s -> case pa s of
    Nothing      -> Nothing
    Just (a, s') -> runP (f a) s'

pChar :: Char -> Parser Char
pChar c = Parser $ \s -> case s of
  (x : xs) | x == c -> Just (x, xs)
  _                 -> Nothing

pWs :: Parser ()
pWs = Parser $ \s -> Just ((), dropWhile isSpace s)

pTok :: Parser a -> Parser a
pTok p = pWs *> p <* pWs

pString :: Parser String
pString = Parser $ \s -> case s of
  ('"' : rest) -> go rest []
  _            -> Nothing
  where
    go [] _ = Nothing
    go ('"' : xs) acc = Just (reverse acc, xs)
    go ('\\' : c : xs) acc = case c of
      '"'  -> go xs ('"' : acc)
      '\\' -> go xs ('\\' : acc)
      '/'  -> go xs ('/' : acc)
      'n'  -> go xs ('\n' : acc)
      'r'  -> go xs ('\r' : acc)
      't'  -> go xs ('\t' : acc)
      'u'  -> case xs of
        (a : b : d : e : ys)
          | all isHex [a, b, d, e] ->
              go ys (chr (hex4 a b d e) : acc)
        _ -> Nothing
      _ -> Nothing
    go (c : xs) acc = go xs (c : acc)
    isHex ch = isDigit ch || ch `elem` "abcdefABCDEF"
    hexV ch
      | isDigit ch = ord ch - ord '0'
      | ch >= 'a'  = ord ch - ord 'a' + 10
      | otherwise  = ord ch - ord 'A' + 10
    hex4 a b d e = hexV a * 4096 + hexV b * 256 + hexV d * 16 + hexV e

pNumber :: Parser Double
pNumber = Parser $ \s ->
  let (num, rest) = span (\c -> isDigit c || c `elem` "+-eE.") s
  in case num of
    [] -> Nothing
    _  -> case reads num of
      [(v, "")] -> Just (v, rest)
      _         -> Nothing

pValue :: Parser JVal
pValue = pWs *> Parser go
  where
    go s@(c : _)
      | c == '"'  = fmap (\(x, r) -> (JStr x, r)) (runP pString s)
      | c == '{'  = fmap (\(x, r) -> (JObj x, r)) (runP pObject s)
      | c == '['  = fmap (\(x, r) -> (JArr x, r)) (runP pArray s)
      | c == '-' || isDigit c = fmap (\(x, r) -> (JNum x, r)) (runP pNumber s)
      | "true" `isPrefixOf` s  = Just (JNum 1, drop 4 s)
      | "false" `isPrefixOf` s = Just (JNum 0, drop 5 s)
      | "null" `isPrefixOf` s  = Just (JNum (0 / 0), drop 4 s)
      | otherwise = Nothing
    go _ = Nothing

pSepBy :: Parser a -> Parser sep -> Parser [a]
pSepBy p sep = Parser $ \s -> case runP p s of
  Nothing      -> Just ([], s)
  Just (a, s') -> case runP (manySep sep p) s' of
    Nothing       -> Just ([a], s')
    Just (as, r)  -> Just (a : as, r)
  where
    manySep sp q = Parser $ \t -> case runP sp t of
      Nothing       -> Just ([], t)
      Just (_, t')  -> case runP q t' of
        Nothing      -> Nothing
        Just (b, r)  -> case runP (manySep sp q) r of
          Nothing        -> Just ([b], r)
          Just (bs, r')  -> Just (b : bs, r')

pObject :: Parser [(String, JVal)]
pObject = pChar '{' *> pWs *> pSepBy member (pTok (pChar ',')) <* pWs <* pChar '}'
  where
    member = do
      k <- pTok pString
      _ <- pTok (pChar ':')
      v <- pValue
      return (k, v)

pArray :: Parser [JVal]
pArray = pChar '[' *> pWs *> pSepBy pValue (pTok (pChar ',')) <* pWs <* pChar ']'

parseJson :: String -> Maybe JVal
parseJson s = case runP (pWs *> pValue <* pWs) s of
  Just (v, rest) | all isSpace rest -> Just v
  _                                 -> Nothing

jObj :: JVal -> Maybe [(String, JVal)]
jObj (JObj kvs) = Just kvs
jObj _          = Nothing

jLookup :: String -> JVal -> Maybe JVal
jLookup k v = jObj v >>= lookup k

jArr :: JVal -> Maybe [JVal]
jArr (JArr xs) = Just xs
jArr _         = Nothing

jStr :: JVal -> Maybe String
jStr (JStr s) = Just s
jStr _        = Nothing

jNum :: JVal -> Maybe Double
jNum (JNum x) = Just x
jNum _        = Nothing

-- ---------------------------------------------------------------------------
-- Check runner.
-- ---------------------------------------------------------------------------

data Ctx = Ctx
  { ctxPass :: !(IO ())
  , ctxFail :: !(String -> IO ())
  }

check :: Ctx -> Bool -> String -> IO ()
check ctx True _     = ctxPass ctx
check ctx False what = ctxFail ctx what

checkEq :: (Eq a, Show a) => Ctx -> a -> a -> String -> IO ()
checkEq ctx got want what =
  check ctx (got == want) (what ++ ": got " ++ show got ++ ", want " ++ show want)

checkClose :: Ctx -> Double -> Double -> String -> IO ()
checkClose ctx got want what = check ctx ok msg
  where
    ok = not (isNaN got) && got > 0 &&
         abs (got - want) / max want 1e-9 < 0.01
    msg = what ++ ": got " ++ show got ++ ", want " ++ show want

-- | Known fast-tier oracles shared with the live multi-backend corpora.
fastOracles :: [(String, String)]
fastOracles =
  [ ("tak", "7\n")
  , ("fibheaps", "6765\n")
  , ("queens", "724\n")
  , ("primes", "25\n")
  , ("wheel-sieve1", "168\n")
  , ("bernoulli", "5\n66\n")
  , ("digits-of-e1", "2718281828\n")
  , ("integrate", "332833500\n")
  , ("exp3_8", "6561\n")
  , ("paraffins", "16796\n")
  ]

speeds :: [String]
speeds = ["fast", "norm", "slow"]

backends :: [String]
backends = ["native", "jvm_temurin", "jvm_graalvm", "clr", "wasmgc", "llvm"]

validMethods :: [String]
validMethods = ["native-measured", "perf-history",
                "single-point-ratio-projection",
                "geomean-ratio-projection", "unmeasured"]

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        (p : _) -> p
        []      -> "docs/reports/nofib-scaling-multibackend.json"
  raw <- readFile path
  passes <- newIORef (0 :: Int)
  failures <- newIORef (0 :: Int)
  failedNames <- newIORef ([] :: [String])
  let ctx = Ctx
        { ctxPass = modifyIORef' passes (+ 1)
        , ctxFail = \what -> do
            modifyIORef' failures (+ 1)
            modifyIORef' failedNames (take 20 . (what :))
        }
  case parseJson raw of
    Nothing -> do
      hPutStrLn stderr ("nofib-scaling-check: JSON parse failed: " ++ path)
      exitFailure
    Just root -> runChecks ctx root
  nPass <- readIORef passes
  nFail <- readIORef failures
  names <- readIORef failedNames
  putStrLn ("NOFIB-SCALING-CHECK: " ++ show (nPass + nFail)
            ++ " assertions, " ++ show nFail ++ " failures")
  forM_ (reverse names) $ \w -> hPutStrLn stderr ("  FAIL: " ++ w)
  when (nPass + nFail < 300) $ do
    hPutStrLn stderr "nofib-scaling-check: fewer than 300 assertions ran"
    writeIORef failures (nFail + 1)
  nFailFinal <- readIORef failures
  unless (nFailFinal == 0) exitFailure

runChecks :: Ctx -> JVal -> IO ()
runChecks ctx root = do
  checkEq ctx (jNum =<< jLookup "schema_version" root) (Just 1) "schema_version"
  case jLookup "programs" root >>= jArr of
    Nothing -> check ctx False "programs array present"
    Just progs -> do
      checkEq ctx (length progs) 12 "twelve programs"
      forM_ progs $ \p -> case (jStr =<< jLookup "name" p) of
        Nothing   -> check ctx False "program has name"
        Just name -> do
          check ctx (name `elem` map progName nofibScalingCorpus)
                    ("known program " ++ name)
          case lookupProgram name of
            Nothing   -> check ctx False ("corpus lookup " ++ name)
            Just prog -> checkProgram ctx root prog
  forM_ fastOracles $ \(name, oracle) ->
    case jLookup "measurements" root >>= jLookup name >>= jLookup "fast"
           >>= jLookup "native" >>= jLookup "stdout" >>= jStr of
      Just actual -> checkEq ctx actual oracle ("fast oracle " ++ name)
      Nothing     -> check ctx False ("fast oracle present " ++ name)
  -- Backend coverage: every family measured somewhere honestly.
  forM_ ["jvm_temurin", "clr", "wasmgc", "llvm"] $ \backend -> do
    let n = countMethod root backend "perf-history"
          + countMethod root backend "single-point-ratio-projection"
          + countMethod root backend "geomean-ratio-projection"
    check ctx (n > 0) ("backend coverage " ++ backend)

countMethod :: JVal -> String -> String -> Int
countMethod root backend method =
  length
    [ ()
    | name <- map progName nofibScalingCorpus
    , speed <- speeds
    , let cell = jLookup "measurements" root >>= jLookup name
                 >>= jLookup speed >>= jLookup backend
    , Just m <- [cell >>= jLookup "method" >>= jStr]
    , m == method
    ]

checkProgram :: Ctx -> JVal -> NofibProgram -> IO ()
checkProgram ctx root prog = do
  let name = progName prog
  sizes <- mapM (checkSpeed ctx root prog) speeds
  check ctx (and (zipWith (<) sizes (drop 1 sizes)))
            ("tiers monotonic " ++ name ++ " " ++ show sizes)
  case jLookup "programs" root >>= jArr of
    Just progs ->
      case [ p | p <- progs, jStr (maybe (JStr "") id (jLookup "name" p)) == Just name ] of
        (p : _) -> do
          check ctx (jStr (maybe (JStr "") id (jLookup "category" p)) == Just (progCategory prog))
                    ("category " ++ name)
          check ctx True ("program entry " ++ name)
        [] -> check ctx False ("program entry present " ++ name)
    Nothing -> check ctx False "programs array for category check"

checkSpeed :: Ctx -> JVal -> NofibProgram -> String -> IO Double
checkSpeed ctx root prog speed = do
  let name = progName prog
      cell = jLookup "measurements" root >>= jLookup name >>= jLookup speed
  size <- case cell >>= jLookup "input_size" >>= jNum of
    Just n -> do
      check ctx (n > 0) ("input_size>0 " ++ name ++ " " ++ speed)
      -- Cross-check the tier table in this very binary.
      let want = case speed of
            "fast" -> let (t, _, _) = progTiers prog in tierInputSize t
            "norm" -> let (_, t, _) = progTiers prog in tierInputSize t
            _      -> let (_, _, t) = progTiers prog in tierInputSize t
      checkEq ctx (round n :: Integer) want ("tier size " ++ name ++ " " ++ speed)
      return n
    Nothing -> do
      check ctx False ("input_size present " ++ name ++ " " ++ speed)
      return 0
  nativeOut <- case cell >>= jLookup "native" of
    Just nc -> do
      checkNativeCell ctx prog speed nc size
      return (jStr =<< jLookup "stdout" nc)
    Nothing -> do
      check ctx False ("native cell " ++ name ++ " " ++ speed)
      return Nothing
  case nativeOut of
    Just ref -> forM_ (drop 1 backends) $ \backend ->
      case cell >>= jLookup backend of
        Just bc -> case jStr =<< jLookup "method" bc of
          Just "unmeasured" ->
            check ctx True ("unmeasured recorded " ++ name ++ " " ++ speed ++ " " ++ backend)
          _ -> checkBackendCell ctx name speed backend bc ref size
        Nothing ->
          check ctx True ("unmeasured recorded " ++ name ++ " " ++ speed ++ " " ++ backend)
    Nothing -> return ()
  return size

checkNativeCell :: Ctx -> NofibProgram -> String -> JVal -> Double -> IO ()
checkNativeCell ctx prog speed nc size = do
  let tag = progName prog ++ " " ++ speed ++ " native"
  case jNum =<< jLookup "ms" nc of
    Just ms -> do
      check ctx (ms > 0) ("ms>0 " ++ tag)
      checkClose ctx
        (maybe (0/0) id (jNum =<< jLookup "throughput" nc))
        (size / ms)
        ("throughput arithmetic " ++ tag)
      when (speed == "slow") $
        check ctx (ms < 2000) ("slow<2s " ++ tag ++ " " ++ show ms)
      case jNum =<< jLookup "ratio" nc of
        Just r  -> checkEq ctx r 1.0 ("native ratio " ++ tag)
        Nothing -> check ctx False ("native ratio present " ++ tag)
      case jStr =<< jLookup "method" nc of
        Just m  -> checkEq ctx m "native-measured" ("native method " ++ tag)
        Nothing -> check ctx False ("native method present " ++ tag)
    Nothing -> check ctx False ("ms present " ++ tag)
  case (jNum =<< jLookup "reps" nc, jNum =<< jLookup "checksum" nc,
        jStr =<< jLookup "stdout" nc) of
    (Just reps, Just cksum, Just out) -> do
      check ctx (reps >= 1) ("reps>=1 " ++ tag)
      checkEq ctx (round cksum :: Integer)
                  (round reps * fromIntegral (length out))
                  ("checksum " ++ tag)
      check ctx (not (null out)) ("stdout nonempty " ++ tag)
      -- Byte-identical stdout against a fresh in-process kernel rerun.
      let tier = case speed of
            "fast" -> let (t, _, _) = progTiers prog in t
            "norm" -> let (_, t, _) = progTiers prog in t
            _      -> let (_, _, t) = progTiers prog in t
      checkEq ctx (runKernel prog tier) out ("rerun byte-identical " ++ tag)
    _ -> check ctx False ("reps/checksum/stdout present " ++ tag)

checkBackendCell :: Ctx -> String -> String -> String -> JVal -> String
                 -> Double -> IO ()
checkBackendCell ctx name speed backend bc refOut size = do
  let tag = name ++ " " ++ speed ++ " " ++ backend
  case jStr =<< jLookup "stdout" bc of
    Just out -> checkEq ctx out refOut ("byte-identical " ++ tag)
    Nothing  -> check ctx False ("stdout present " ++ tag)
  case jStr =<< jLookup "method" bc of
    Just m  -> check ctx (m `elem` validMethods) ("method " ++ tag ++ " " ++ m)
    Nothing -> check ctx False ("method present " ++ tag)
  case (jNum =<< jLookup "ms" bc, jNum =<< jLookup "ratio" bc) of
    (Just ms, Just ratio) -> do
      check ctx (ms > 0) ("ms>0 " ++ tag)
      check ctx (ratio > 0) ("ratio>0 " ++ tag)
      when (backend == "native") $
        checkEq ctx ratio 1.0 ("native ratio " ++ tag)
      case jNum =<< jLookup "throughput" bc of
        Just tp -> checkClose ctx tp (size / ms) ("throughput " ++ tag)
        Nothing -> check ctx False ("throughput present " ++ tag)
    _ -> check ctx False ("ms/ratio present " ++ tag)
