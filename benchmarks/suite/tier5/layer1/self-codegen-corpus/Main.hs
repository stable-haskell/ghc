{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Tier 5 family 1: self-codegen-corpus (Layer 1).
-- Real compiler-style lowering/classfile emission workload: deterministic
-- multi-SCC module corpus with an algebraic IR AST, deep pattern matching
-- over expressions and types, Map-based constant-pool deduplication, and
-- deterministic binary classfile emission via ByteString.Builder.
module Main (main) where

import BenchmarkHarness (Params (..), maskResult, mix, runBenchmark)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word16, Word32, Word64, Word8)
import Tier5Util (indexOf, readInt)

-- Deterministic 64-bit LCG stream; every iteration derives fresh state
-- from its seed so preparation stays immutable and kernels allocate fresh.
nextRnd :: Word64 -> Word64
nextRnd s = 6364136223846793005 * s + 1442695040888963407

pick :: Word64 -> Int -> (Int, Word64)
pick s n = (fromIntegral (s `mod` fromIntegral (max 1 n)), nextRnd s)

-- Algebraic IR: a lowering pass pattern matches over these types.
data Ty
  = TInt
  | TLong
  | TStr
  | TCon String [Ty]
  | TFun Ty Ty
  deriving (Eq, Ord, Show)

data Expr
  = EVar String
  | ELit !Int
  | ELam String Ty Expr
  | EApp Expr Expr
  | ELet [(String, Expr)] Expr
  | ECase Expr [(String, [String], Expr)]
  | ECon String [Expr]
  | EPrim String [Expr]
  deriving (Eq, Show)

data Module = Module
  { modName :: !String
  , modImports :: ![Int]
  , modMethods :: ![(String, Ty, Expr)]
  } deriving (Show)

varPool :: [String]
varPool = ["x", "y", "z", "w", "v", "u", "t", "s"]

conPool :: [String]
conPool = ["Just", "Nothing", "Cons", "Nil", "Pair", "Leaf", "Node"]

primPool :: [String]
primPool = ["addInt", "mulInt", "concatStr", "mkArray", "writeMut"]

genTy :: Int -> Word64 -> (Ty, Word64)
genTy 0 s =
  let (c, s1) = pick s 3
   in case c of
        (0 :: Int) -> (TInt, s1)
        1 -> (TLong, s1)
        _ -> (TStr, s1)
genTy d s =
  let (c, s1) = pick s 5
   in case c of
        (0 :: Int) -> (TInt, s1)
        1 -> (TLong, s1)
        2 -> (TStr, s1)
        3 ->
          let (n, s2) = pick s1 (length conPool)
              (t, s3) = genTy (d - 1) s2
           in (TCon (indexOf conPool n) [t], s3)
        _ ->
          let (a, s2) = genTy (d - 1) s1
              (b, s3) = genTy (d - 1) s2
           in (TFun a b, s3)

genExpr :: Int -> Word64 -> (Expr, Word64)
genExpr 0 s =
  let (c, s1) = pick s 2
   in case c of
        (0 :: Int) ->
          let (v, s2) = pick s1 (length varPool)
           in (EVar (indexOf varPool v), s2)
        _ ->
          let (l, s2) = pick s1 1000
           in (ELit (l - 500), s2)
genExpr d s =
  let (c, s1) = pick s 8
   in case c of
        (0 :: Int) ->
          let (v, s2) = pick s1 (length varPool)
           in (EVar (indexOf varPool v), s2)
        1 ->
          let (l, s2) = pick s1 1000
           in (ELit (l - 500), s2)
        2 ->
          let (v, s2) = pick s1 (length varPool)
              (t, s3) = genTy 2 s2
              (b, s4) = genExpr (d - 1) s3
           in (ELam (indexOf varPool v) t b, s4)
        3 ->
          let (f, s2) = genExpr (d - 1) s1
              (a, s3) = genExpr (d - 1) s2
           in (EApp f a, s3)
        4 ->
          let (v, s2) = pick s1 (length varPool)
              (rhs, s3) = genExpr (d - 1) s2
              (body, s4) = genExpr (d - 1) s3
           in (ELet [(indexOf varPool v, rhs)] body, s4)
        5 ->
          let (scr, s2) = genExpr (d - 1) s1
              (n, s3) = pick s2 (length conPool)
              (b1, s4) = genExpr (d - 1) s3
              (b2, s5) = genExpr (d - 1) s4
           in (ECase scr [(indexOf conPool n, ["p", "q"], b1), ("_", [], b2)], s5)
        6 ->
          let (n, s2) = pick s1 (length conPool)
              (a, s3) = genExpr (d - 1) s2
              (b, s4) = genExpr (d - 1) s3
           in (ECon (indexOf conPool n) [a, b], s4)
        _ ->
          let (n, s2) = pick s1 (length primPool)
              (a, s3) = genExpr (d - 1) s2
              (b, s4) = genExpr (d - 1) s3
           in (EPrim (indexOf primPool n) [a, b], s4)

mkModName :: Int -> String
mkModName i = "Tier5.Gen.M" ++ show i

genModule :: Int -> Int -> Int -> Word64 -> (Module, Word64)
genModule nMods nMethods idx s0 =
  let (nImp, s1) = pick s0 4
      imps = sort [ (idx + k * 7 + 3) `mod` nMods | k <- [0 .. nImp], (idx + k * 7 + 3) `mod` nMods /= idx ]
      go 0 s acc = (reverse acc, s)
      go m s acc =
        let (t, s1a) = genTy 2 s
            (e, s2a) = genExpr 3 s1a
         in go (m - 1) s2a (("m" ++ show (nMethods - m), t, e) : acc)
      (meths, s2) = go nMethods s1 []
   in (Module (mkModName idx) imps meths, s2)

genCorpus :: Int -> Int -> Word64 -> [Module]
genCorpus nMods nMethods seed = go 0 (seed * 2654435761 + 1) []
  where
    go i s acc
      | i >= nMods = reverse acc
      | otherwise =
          let (m, s1) = genModule nMods nMethods i s
           in go (i + 1) s1 (m : acc)

-- Kosaraju SCCs over the module import graph (deterministic order).
sccs :: [[Int]] -> [[Int]]
sccs adj = go order [] Map.empty
  where
    n = length adj
    dfs1 seen i
      | Map.member i seen = (seen, [])
      | otherwise =
          let seen1 = Map.insert i () seen
              (seen2, rest) = foldl' step (seen1, []) (sort (indexOf adj i))
              step (sn, acc) j = let (sn1, r) = dfs1 sn j in (sn1, r ++ acc)
           in (seen2, rest ++ [i])
    (_, order) = foldl' (\(sn, acc) i -> let (sn1, r) = dfs1 sn i in (sn1, r ++ acc)) (Map.empty, []) [0 .. n - 1]
    radj = foldl' (\m (i, js) -> foldl' (\m2 j -> Map.insertWith (++) j [i] m2) m (sort js)) Map.empty (zip [0 ..] adj)
    dfs2 seen i
      | Map.member i seen = (seen, [])
      | otherwise =
          let seen1 = Map.insert i () seen
              (seen2, rest) = foldl' step (seen1, []) (sort (Map.findWithDefault [] i radj))
              step (sn, acc) j = let (sn1, r) = dfs2 sn j in (sn1, r ++ acc)
           in (seen2, i : rest)
    go [] comps _ = reverse comps
    go (i : is) comps seen
      | Map.member i seen = go is comps seen
      | otherwise =
          let (seen1, comp) = dfs2 seen i
           in go is (sort comp : comps) seen1

-- Type descriptor rendering (deep match over the type AST).
renderDesc :: Ty -> String
renderDesc TInt = "I"
renderDesc TLong = "J"
renderDesc TStr = "Ljava/lang/String;"
renderDesc (TCon n _) = "L" ++ map dot n ++ ";"
  where
    dot '.' = '/'
    dot c = c
renderDesc (TFun a b) = "(" ++ renderDesc a ++ ")" ++ renderDesc b

-- Expression node weight (deep match driving bytecode size).
exprWeight :: Expr -> Int
exprWeight (EVar _) = 1
exprWeight (ELit _) = 2
exprWeight (ELam _ t b) = 2 + length (renderDesc t) + exprWeight b
exprWeight (EApp f a) = 2 + exprWeight f + exprWeight a
exprWeight (ELet binds b) = 1 + sum (map (exprWeight . snd) binds) + exprWeight b
exprWeight (ECase s alts) = 3 + exprWeight s + sum [1 + length ps + exprWeight e | (_, ps, e) <- alts]
exprWeight (ECon _ args) = 2 + sum (map exprWeight args)
exprWeight (EPrim _ args) = 2 + sum (map exprWeight args)

toBS :: String -> BS.ByteString
toBS = BS.pack . map (fromIntegral . fromEnum)

putU16 :: Word16 -> BB.Builder
putU16 w = BB.word8 (fromIntegral (w `div` 256)) <> BB.word8 (fromIntegral (w `mod` 256))

putU32 :: Word32 -> BB.Builder
putU32 w =
  BB.word8 (fromIntegral (w `div` 16777216))
    <> BB.word8 (fromIntegral ((w `div` 65536) `mod` 256))
    <> BB.word8 (fromIntegral ((w `div` 256) `mod` 256))
    <> BB.word8 (fromIntegral (w `mod` 256))

-- First-seen-order deduplication of Utf8 constants.
dedup :: [BS.ByteString] -> (Map.Map BS.ByteString Word16, [BS.ByteString])
dedup = foldl' step (Map.empty, [])
  where
    step (m, os) b =
      case Map.lookup b m of
        Just _ -> (m, os)
        Nothing -> (Map.insert b (fromIntegral (length os)) m, os ++ [b])

-- Emit one classfile; returns (bytes, utf8EntryCount). Repeated
-- descriptors across methods share one Utf8 entry through the dedup map.
emitClass :: Module -> (BL.ByteString, Int)
emitClass modl = (BB.toLazyByteString out, length ordered)
  where
    methNames = [toBS n | (n, _, _) <- modMethods modl]
    methDescs = [toBS (renderDesc t) | (_, t, _) <- modMethods modl]
    (lut, ordered) = dedup ([toBS (modName modl), toBS "java/lang/Object", toBS "Code"] ++ methNames ++ methDescs)
    idx b = 1 + (lut Map.! b) -- constant-pool indices are 1-based
    nUtf8 = fromIntegral (length ordered) :: Word16
    emitUtf8 b =
      let bs = BS.unpack b
       in BB.word8 1 <> putU16 (fromIntegral (length bs)) <> mconcat (map BB.word8 bs)
    thisIdx = nUtf8 + 1
    superIdx = nUtf8 + 2
    codeNameIdx = idx (toBS "Code")
    natIdx k = nUtf8 + 3 + 2 * fromIntegral k
    cpRest =
      BB.word8 7 <> putU16 (idx (toBS (modName modl)))
        <> BB.word8 7 <> putU16 (idx (toBS "java/lang/Object"))
        <> mconcat
          [ BB.word8 12 <> putU16 (idx nb) <> putU16 (idx db)
              <> BB.word8 10 <> putU16 thisIdx <> putU16 (natIdx k)
          | (k, (nb, db)) <- zip [0 :: Int ..] (zip methNames methDescs)
          ]
    nRest = 2 + 2 * fromIntegral (length (modMethods modl)) :: Word16
    cpCount = 1 + nUtf8 + nRest
    emitMethod _k nb db ex =
      let w = max 1 (exprWeight ex `mod` 64)
          code = take w (cycle [0x1a :: Word8, 0x1b, 0x60, 0x1a, 0x64, 0x3c, 0xac])
          codeLen = fromIntegral (length code) :: Word32
       in BB.word8 0 <> BB.word8 1 -- public static
            <> putU16 (idx nb) <> putU16 (idx db)
            <> putU16 1 -- one attribute
            <> putU16 codeNameIdx <> putU32 (12 + codeLen)
            <> putU16 8 <> putU16 4 -- max_stack, max_locals
            <> putU32 codeLen <> mconcat (map BB.word8 code)
            <> putU16 0 <> putU16 0 -- no exceptions, no attributes
    out =
      putU32 0xCAFEBABE <> putU16 0 <> putU16 65
        <> putU16 cpCount <> mconcat (map emitUtf8 ordered) <> cpRest
        <> putU16 0x0021 <> putU16 thisIdx <> putU16 superIdx
        <> putU16 0 <> putU16 (fromIntegral (length (modMethods modl)))
        <> mconcat [emitMethod k nb db ex | (k, (nb, db), (_, _, ex)) <- zip3 [0 :: Int ..] (zip methNames methDescs) (modMethods modl)]
        <> putU16 0 -- no class attributes

getParam :: Params -> String -> Int -> Int -> Int
getParam p name full smoke =
  case lookup name (pExtra p) of
    Just v -> readInt v
    Nothing ->
      if lookup "smoke" (pExtra p) == Just "true" then smoke else full

kernel :: Int -> Int -> Int -> Int
kernel nMods nMethods seed =
  let corpus = genCorpus nMods nMethods (fromIntegral seed)
      adj = map modImports corpus
      comps = sccs adj
      (totalBytes, totalUtf8, totalMethods, digest) =
        foldl' step (0 :: Int, 0, 0, 0 :: Word64) corpus
      step (!tb, !tu, !tm, !dg) m =
        let (bytes, u) = emitClass m
            bl = BL.length bytes
            s = BL.foldl' (\a w -> a * 33 + fromIntegral w) (0 :: Word64) bytes
         in (tb + fromIntegral bl, tu + u, tm + length (modMethods m), mix (mix dg (fromIntegral bl)) (fromIntegral (s `mod` 1000000007)))
      nComps = length comps
      bigComp = foldl' max 0 (map length comps)
   in if totalMethods /= nMods * nMethods
        then error "self-codegen-corpus: emitted method count mismatch"
        else fromIntegral (maskResult (mix (mix digest (fromIntegral totalBytes)) (fromIntegral (nComps * 1000 + bigComp + totalUtf8))))

prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let nMods = getParam params "modules" 50 4
      nMethods = getParam params "methods_per_module" 24 6
      !_ = (nMods, nMethods)
  pure (\seed -> pure $! kernel nMods nMethods seed)

main :: IO ()
main = runBenchmark "self-codegen-corpus" prepare
