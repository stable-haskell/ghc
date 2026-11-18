-- SPDX-License-Identifier: Apache-2.0
-- | Pure-Haskell mirror of @MstgSccHasher.java@: canonical MSTG SCC
-- hashing (Tarjan + De Bruijn alpha-normalization + SelfEdge pre-hash +
-- 1D Weisfeiler-Lehman canonical order). Byte-for-byte compatible with the
-- Java implementation over the shared test vectors; see
-- @MstgCasHasherCheck.hs@.
--
-- Only GHC boot libraries are used (@base@, @bytestring@, @containers@).
module MstgCasHasher
  ( Ident (..),
    Binder (..),
    Lit (..),
    Op (..),
    Arg (..),
    Expr (..),
    AltType (..),
    Alt (..),
    Rhs (..),
    Bind (..),
    Item (..),
    Doc (..),
    Addr (..),
    Result (..),
    Hash256 (..),
    hashRaw,
    hashToHex,
    sha256,
    hashDoc,
    debugNodeHex,
    topIdent,
    localIdent,
    mkBinder,
    clos,
    var,
    numLit,
    primop,
    mkDoc,
  )
where

import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Bits (complement, shiftL, shiftR, xor, (.&.), (.|.))
import Data.Char (ord)
import Data.List (elemIndex, intercalate, sortBy)
import Data.Ord (comparing)
import Data.Word (Word32, Word64, Word8)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

-- ------------------------------------------------------------ SHA-256 (FIPS 180-4)

rotr32 :: Word32 -> Int -> Word32
rotr32 w n = (w `shiftR` n) .|. (w `shiftL` (32 - n))

shaK :: [Word32]
shaK =
  [ 0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5,
    0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
    0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3,
    0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
    0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc,
    0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
    0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7,
    0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
    0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13,
    0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
    0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3,
    0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
    0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5,
    0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
    0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208,
    0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2
  ]

word32BE :: [Word8] -> Word32
word32BE [a, b, c, d] =
  (fromIntegral a `shiftL` 24)
    .|. (fromIntegral b `shiftL` 16)
    .|. (fromIntegral c `shiftL` 8)
    .|. fromIntegral d
word32BE _ = 0

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = take n xs : chunksOf n (drop n xs)

-- | Plain SHA-256 of a byte string.
sha256 :: B.ByteString -> B.ByteString
sha256 input =
  let ml = B.length input
      bitLen = fromIntegral ml * 8 :: Word64
      padLen = (55 - ml) `mod` 64
      padded =
        input <> B.singleton 0x80 <> B.replicate padLen 0 <> word64BEBytes bitLen
      blocks = chunksOf 64 (B.unpack padded)
      (h0, h1, h2, h3, h4, h5, h6, h7) =
        foldl' compress (0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
                         0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19)
          blocks
   in B.pack (concatMap word32BEList [h0, h1, h2, h3, h4, h5, h6, h7])
  where
    word64BEBytes :: Word64 -> B.ByteString
    word64BEBytes w = B.pack [fromIntegral (w `shiftR` s) | s <- [56, 48 .. 0]]
    word32BEList :: Word32 -> [Word8]
    word32BEList w = [fromIntegral (w `shiftR` s) | s <- [24, 16, 8, 0]]
    compress (a, b, c, d, e, f, g, h) blk =
      let w0 = map word32BE (chunksOf 4 blk)
          ws = sched w0
          (a', b', c', d', e', f', g', h') =
            foldl' rnd (a, b, c, d, e, f, g, h) (zip ws shaK)
       in (a + a', b + b', c + c', d + d', e + e', f + f', g + g', h + h')
    sched w0 = w0 ++ go (length w0) w0
      where
        go i acc
          | i > 63 = []
          | otherwise =
              let s0 = rotr32 (acc !! (i - 15)) 7 `xor` rotr32 (acc !! (i - 15)) 18 `xor` (acc !! (i - 15) `shiftR` 3)
                  s1 = rotr32 (acc !! (i - 2)) 17 `xor` rotr32 (acc !! (i - 2)) 19 `xor` (acc !! (i - 2) `shiftR` 10)
                  wi = acc !! (i - 16) + s0 + acc !! (i - 7) + s1
               in wi : go (i + 1) (acc ++ [wi])
    rnd (a, b, c, d, e, f, g, h) (wi, ki) =
      let s1 = rotr32 e 6 `xor` rotr32 e 11 `xor` rotr32 e 25
          ch = (e .&. f) `xor` (complement e .&. g)
          t1 = h + s1 + ch + ki + wi
          s0 = rotr32 a 2 `xor` rotr32 a 13 `xor` rotr32 a 22
          mj = (a .&. b) `xor` (a .&. c) `xor` (b .&. c)
          t2 = s0 + mj
       in (t1 + t2, a, b, c, d + t1, e, f, g)

-- ------------------------------------------------------------ framing utils

-- | UTF-8 encoding of a Haskell String.
utf8 :: String -> B.ByteString
utf8 = B.pack . concatMap enc
  where
    enc c =
      let o = ord c
       in if o < 0x80
            then [fromIntegral o]
            else
              if o < 0x800
                then [fromIntegral (0xC0 .|. (o `shiftR` 6)), fromIntegral (0x80 .|. (o .&. 0x3F))]
                else
                  if o < 0x10000
                    then
                      [ fromIntegral (0xE0 .|. (o `shiftR` 12)),
                        fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)),
                        fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]
                    else
                      [ fromIntegral (0xF0 .|. (o `shiftR` 18)),
                        fromIntegral (0x80 .|. ((o `shiftR` 12) .&. 0x3F)),
                        fromIntegral (0x80 .|. ((o `shiftR` 6) .&. 0x3F)),
                        fromIntegral (0x80 .|. (o .&. 0x3F))
                      ]

-- | Unsigned LEB128 of a non-negative Int.
leb128 :: Int -> BB.Builder
leb128 n
  | n < 0 = error "leb128 of negative"
  | n < 0x80 = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral (n .&. 0x7F) .|. 0x80) <> leb128 (n `shiftR` 7)

-- | Lowercase hex rendering.
hexLower :: B.ByteString -> String
hexLower bs = concatMap hexByte (B.unpack bs)
  where
    hexByte w =
      let hi = fromIntegral (w `shiftR` 4) :: Int
          lo = fromIntegral (w .&. 0xF) :: Int
       in [hexDig hi, hexDig lo]
    hexDig d = "0123456789abcdef" !! d

-- ------------------------------------------------------------ domain Hasher

-- | Incremental domain-separated SHA-256 builder with the exact Java
-- @Hash256.Hasher@ framing: tag length (unsigned LEB128) + tag bytes,
-- then big-endian fixed-width integers and LEB128-framed fields.
newtype Hasher = Hasher BB.Builder

unHasher :: Hasher -> BB.Builder
unHasher (Hasher b) = b

newHasher :: String -> Hasher
newHasher tag =
  let bs = utf8 tag
   in Hasher (leb128 (B.length bs) <> BB.byteString bs)

mixInt :: Hasher -> Int -> Hasher
mixInt (Hasher b) v =
  Hasher
    ( b <> BB.word8 (fromIntegral (v `shiftR` 24))
        <> BB.word8 (fromIntegral (v `shiftR` 16))
        <> BB.word8 (fromIntegral (v `shiftR` 8))
        <> BB.word8 (fromIntegral v)
    )

mixBool :: Hasher -> Bool -> Hasher
mixBool (Hasher b) v = Hasher (b <> BB.word8 (if v then 1 else 0))

mixBytes :: Hasher -> B.ByteString -> Hasher
mixBytes (Hasher b) v = Hasher (b <> leb128 (B.length v) <> BB.byteString v)

mixString :: Hasher -> String -> Hasher
mixString h s = mixBytes h (utf8 s)

mixHash :: Hasher -> Hash256 -> Hasher
mixHash (Hasher b) h = Hasher (b <> BB.byteString (unHash h))

byteStream :: Hasher -> B.ByteString
byteStream = BL.toStrict . BB.toLazyByteString . unHasher

-- ------------------------------------------------------------ Hash256

-- | Immutable 256-bit digest; ordering is unsigned lexicographic.
newtype Hash256 = Hash256 {unHash :: B.ByteString} deriving (Eq, Ord, Show)

-- | Plain SHA-256 of a byte string.
hashRaw :: B.ByteString -> Hash256
hashRaw = Hash256 . sha256

-- | Lowercase hex rendering (64 digits).
hashToHex :: Hash256 -> String
hashToHex = hexLower . unHash

-- ------------------------------------------------------------ minimal MSTG AST

data Ident = Ident
  { identKey :: String,
    identUnit :: Maybe String,
    identModule :: Maybe String,
    identNs :: Maybe String,
    identName :: String,
    identOrd :: Int
  }
  deriving (Eq, Show)

data Binder = Binder {binderId :: Ident, binderReps :: [String]} deriving (Eq, Show)

data Lit
  = NumLit String String
  | CharLit String
  | FloatLit String
  | DoubleLit String
  | StringLit B.ByteString
  | NullAddr
  | Rubbish [String]
  | LabelLit String String
  | OtherLit String
  deriving (Eq, Show)

data Op = Op
  { opK :: String,
    opName :: String,
    opUnit :: Maybe String,
    opConv :: Maybe String,
    opSafety :: Maybe String,
    opTarget :: Maybe String,
    opIsFunction :: Bool
  }
  deriving (Eq, Show)

data Arg = VarArg Ident | LitArg Lit deriving (Eq, Show)

data Expr
  = App Ident [Arg]
  | LitE Lit
  | ConE Ident [Arg] [[String]]
  | OpE Op [Arg] [String] (Maybe Ident)
  | CaseE Expr Binder AltType [Alt]
  | LetE Bool Bool [Bind] Expr
  | TickE String Expr
  deriving (Eq, Show)

data AltType = AltType String Int (Maybe Ident) String deriving (Eq, Show)

data Alt = Alt String (Maybe Ident) (Maybe Lit) [Binder] Expr deriving (Eq, Show)

data Rhs
  = Closure
      { closUpdate :: String,
        closDeadEnd :: Bool,
        closFree :: [Ident],
        closArgs :: [Binder],
        closBody :: Expr,
        closTypeReps :: Maybe [String]
      }
  | ConRhs { conCcs :: String, conCon :: Ident, conArgs :: [Arg], conTicks :: [String]}
  deriving (Eq, Show)

data Bind = Bind Binder Rhs deriving (Eq, Show)

data Item = BindGroup Bool [Bind] | StringItem Binder B.ByteString deriving (Eq, Show)

data Doc = Doc {docUnit :: String, docModule :: String, docBindings :: [Item]}
  deriving (Eq, Show)

-- ------------------------------------------------------------ tags and codes

tagNode, tagFree, tagAltDisc, tagWL :: String
tagNode = "CAS-NODE-v1"
tagFree = "CAS-FREE-v1"
tagAltDisc = "CAS-ALT-DISC-v1"
tagWL = "CAS-WL-v1"

tagLocalLet, tagLocalLetEval, tagRecSCC, tagNonRecSCC :: String
tagLocalLet = "CAS-LOCAL-LET-v1"
tagLocalLetEval = "CAS-LOCAL-LET-EVAL-v1"
tagRecSCC = "CAS-REC-SCC-v1"
tagNonRecSCC = "CAS-NONREC-SCC-v1"

tApp, tLit, tCon, tOp, tCase, tLet, tTick :: Int
tApp = 1
tLit = 2
tCon = 3
tOp = 4
tCase = 5
tLet = 6
tTick = 7

rLocal, rSelfEdge, rSelfKey, rMutual, rExt, rUnresolvedExt :: Int
rLocal = 11
rSelfEdge = 12
rSelfKey = 20
rMutual = 13
rExt = 14
rUnresolvedExt = 15

rExtCon, rDangling :: Int
rExtCon = 18
rDangling = 19

hClosure, hConRhs, hString :: Int
hClosure = 21
hConRhs = 22
hString = 23

-- ------------------------------------------------------------ scope

-- | Ordered binder frames, innermost last. Tiny vectors: linear lookup
-- with identical (depth, slot) semantics to the Java O(1) ScopeStack.
type Scope = [[String]]

lookupScope :: String -> Scope -> Maybe (Int, Int)
lookupScope key sc = go 0 (reverse sc)
  where
    go _ [] = Nothing
    go depth (frame : frames) =
      case elemIndex key frame of
        Just slot -> Just (depth, slot)
        Nothing -> go (depth + 1) frames

pushSingle :: String -> Scope -> Scope
pushSingle key sc = sc ++ [[key]]

pushFrame :: [String] -> Scope -> Scope
pushFrame [] sc = sc
pushFrame frame sc = sc ++ [frame]

-- ------------------------------------------------------------ graph

type Bound = Map.Map String Int

enterBinder :: String -> Bound -> Bound
enterBinder k m = Map.insertWith (+) k 1 m

enterBinders :: [Binder] -> Bound -> Bound
enterBinders bs m = foldl' (flip (enterBinder . identKey . binderId)) m bs

-- | Free top-level references of a right-hand side. Mirrors
-- @collectRefs@: only free identifiers land in the set, and non-node
-- keys are skipped up front (the value graph would filter them anyway).
freeRefsRhs :: Map.Map String Int -> Bound -> Rhs -> Set.Set String
freeRefsRhs nodeIdx bound rhs =
  case rhs of
    Closure _ _ _ args body _ -> freeRefsExpr nodeIdx (enterBinders args bound) body
    ConRhs _ con args _ ->
      noteIdent nodeIdx bound con
        <> Set.unions (map (freeRefsArg nodeIdx bound) args)
  where
    noteIdent idx bnd ident =
      if Map.member (identKey ident) bnd || not (Map.member (identKey ident) idx)
        then Set.empty
        else Set.singleton (identKey ident)

freeRefsArg :: Map.Map String Int -> Bound -> Arg -> Set.Set String
freeRefsArg nodeIdx bound arg =
  case arg of
    VarArg ident ->
      if Map.member (identKey ident) bound || not (Map.member (identKey ident) nodeIdx)
        then Set.empty
        else Set.singleton (identKey ident)
    LitArg _ -> Set.empty

freeRefsExpr :: Map.Map String Int -> Bound -> Expr -> Set.Set String
freeRefsExpr nodeIdx bound expr =
  case expr of
    App fun args ->
      note fun <> Set.unions (map (freeRefsArg nodeIdx bound) args)
    LitE _ -> Set.empty
    ConE con args _ ->
      note con <> Set.unions (map (freeRefsArg nodeIdx bound) args)
    OpE _ args _ resultTycon ->
      Set.unions (map (freeRefsArg nodeIdx bound) args)
        <> maybe Set.empty Set.singleton (fmap identKey resultTycon)
    CaseE scrut binder (AltType _ _ tycon _) alts ->
      freeRefsExpr nodeIdx bound scrut
        <> maybe Set.empty (Set.singleton . identKey) tycon
        <> Set.unions (map freeAlt alts)
      where
        bound1 = enterBinder (identKey (binderId binder)) bound
        freeAlt (Alt _ con _ binders rhs) =
          maybe Set.empty (Set.singleton . identKey) con
            <> freeRefsExpr nodeIdx (enterBinders binders bound1) rhs
    LetE _ rec binds body ->
      if rec
        then
          let binders = map (\(Bind b _) -> b) binds
              bound1 = enterBinders binders bound
           in Set.unions (map (\(Bind _ rhs) -> freeRefsRhs nodeIdx bound1 rhs) binds)
                <> freeRefsExpr nodeIdx bound1 body
        else case binds of
          (Bind b rhs : _) ->
            freeRefsRhs nodeIdx bound rhs
              <> freeRefsExpr nodeIdx (enterBinder (identKey (binderId b)) bound) body
          [] -> Set.empty
    TickE _ body -> freeRefsExpr nodeIdx bound body
  where
    note ident =
      if Map.member (identKey ident) bound || not (Map.member (identKey ident) nodeIdx)
        then Set.empty
        else Set.singleton (identKey ident)

-- ------------------------------------------------------------ Tarjan SCC

-- | Tarjan over successor lists; visit order and successor order are
-- key-sorted, members of each component are key-sorted. Returns
-- components in discovery order plus the component index per node.
-- Only the partition matters for the final bytes (components hash
-- independently), so any correct SCC partition agrees with Java.
tarjan :: [(String, [Int])] -> ([[Int]], Map.Map Int Int)
tarjan keyedSuccs = (comps, compOf)
  where
    keyAt v = fst (keyedSuccs !! v)
    succAt v = sortBy (comparing keyAt) (snd (keyedSuccs !! v))
    order = sortBy (comparing keyAt) [0 .. length keyedSuccs - 1]
    initial :: (Map.Map Int Int, Map.Map Int Int, Set.Set Int, [Int], Int, [[Int]])
    initial = (Map.empty, Map.empty, Set.empty, [], 0, [])
    go [] st = st
    go (v : vs) st@(idx, _, _, _, _, _)
      | Map.member v idx = go vs st
      | otherwise = go vs (strong v st)
    strong v (idx, low, onS, stack, next, cs) =
      let me = next
          st0 = (Map.insert v me idx, Map.insert v me low, Set.insert v onS, stack ++ [v], next + 1, cs)
          st1 = foldl' (visit v) st0 (succAt v)
       in if getLow st1 v == getIdx st1 v
            then popComp v st1
            else st1
    visit v st w
      | not (Map.member w (getIdxMap st)) =
          let st1 = strong w st
           in setLow st1 v (min (getLow st1 v) (getLow st1 w))
      | Set.member w (getOnS st) = setLow st v (min (getLow st v) (getIdx st w))
      | otherwise = st
    popComp v (idx, low, onS, stack, next, cs) =
      let (compRev, restRev) = span (/= v) (reverse stack)
          comp = sortBy (comparing keyAt) (reverse compRev ++ [v])
       in (idx, low, foldl' (flip Set.delete) onS comp, reverse restRev, next, cs ++ [comp])
    getIdxMap (idx, _, _, _, _, _) = idx
    getIdx (idx, _, _, _, _, _) v = idx Map.! v
    getLow (_, low, _, _, _, _) v = low Map.! v
    getOnS (_, _, onS, _, _, _) = onS
    setLow (idx, low, onS, stack, next, cs) v x = (idx, Map.insert v x low, onS, stack, next, cs)
    (_, _, _, _, _, comps) = go order initial
    compOf = Map.fromList (concatMap (\(c, vs) -> map (\v -> (v, c)) vs) (zip [0 ..] comps))

-- ------------------------------------------------------------ canonical order

-- | First-occurrence partition class ids.
partitionClasses :: [Hash256] -> [Int]
partitionClasses colors =
  snd (foldl' step (Map.empty, []) colors)
  where
    step (seen, acc) c =
      case Map.lookup c seen of
        Just i -> (seen, acc ++ [i])
        Nothing ->
          let i = Map.size seen
           in (Map.insert c i seen, acc ++ [i])

-- | Canonical member order: ascending (final WL color, preHash) with
-- 1D Weisfeiler-Lehman refinement on ties.
canonicalOrder :: [B.ByteString] -> [[Int]] -> ([Int], [Hash256])
canonicalOrder pres outTargets
  | n <= 1 = ([0 .. n - 1], map Hash256 pres)
  | otherwise = wlLoop 0 colors0 (partitionClasses colors0)
  where
    n = length pres
    colors0 = map hashOfDigest pres
    hashOfDigest p
      | B.length p == 32 = Hash256 p
      | otherwise = error "preHash must be 32 bytes"
    rounds = 2 * n + 16
    refine color =
      [ hashRaw (byteStream h)
        | i <- [0 .. n - 1],
          let tgts = outTargets !! i,
          let h0 = newHasher tagWL,
          let h1 = mixHash h0 (color !! i),
          let h2 = mixInt h1 (length tgts),
          let h = foldl' mixHash h2 (map (color !!) tgts)
      ]
    wlLoop r color cls
      | r >= rounds = finish color
      | otherwise =
          let next = refine color
              nextCls = partitionClasses next
           in if nextCls == cls then finish next else wlLoop (r + 1) next nextCls
    finish color =
      let perm = sortBy (comparing (\i -> (color !! i, pres !! i))) [0 .. n - 1]
       in (perm, color)

-- ------------------------------------------------------------ encoding

data Mode = SelfEdge | Mutual deriving (Eq, Show)

data Ctx = Ctx Mode (Map.Map String Int) (Set.Set String) (Maybe [String]) Bool
  deriving (Show)

-- | Open local recursive groups: members plus traversal visit log.
-- Innermost group is last.
type Open = [(Set.Set String, [String])]

truncOpen :: [Int] -> Open -> Open
truncOpen bases open = zipWith (\(m, l) b -> (m, take b l)) open bases

data Env = Env
  { envNodeIdx :: Map.Map String Int,
    envCompOf :: Map.Map Int Int,
    envCompHash :: Map.Map Int Hash256,
    envCompSlots :: Map.Map Int (Map.Map String Int)
  }

maybeStr :: Maybe String -> String
maybeStr = maybe "" id

-- | Leaf for an unresolvable constructor reference with empty tables.
encodeConRefLeaf :: Ident -> Hasher -> Hasher
encodeConRefLeaf con h =
  mixInt
    ( mixString
        ( mixString
            (mixString (mixInt h rExtCon) (maybeStr (identUnit con)))
            (maybeStr (identModule con))
        )
        (identName con)
    )
    (-1)

encodeTyconRefLeaf :: Ident -> Hasher -> Hasher
encodeTyconRefLeaf tycon h =
  mixString
    ( mixString
        ( mixString
            (mixString (mixInt h rUnresolvedExt) (maybeStr (identUnit tycon)))
            (maybeStr (identModule tycon))
        )
        "t"
    )
    (identName tycon)

-- | Returns the updated hasher, the updated open stack, and the visit
-- entries appended during this call (in traversal order). The entries
-- are only non-empty when the context records top-level pre-hash edges.
encodeIdentRef :: Env -> Scope -> Open -> Ctx -> Ident -> Hasher -> (Hasher, Open, [String])
encodeIdentRef env scope open (Ctx mode slots sccKeys visitLog probeKeys) ident h =
  let key = identKey ident
   in case lookupScope key scope of
        Just (depth, slot) ->
          (mixInt (mixInt (mixInt h rLocal) depth) slot, open, [])
        Nothing ->
          case findOpen key open of
            Just open1 ->
              (mixInt h rSelfEdge, open1, [])
            Nothing
              | Set.member key sccKeys ->
                  if probeKeys
                    then (mixString (mixInt h rSelfKey) key, open, [])
                    else case mode of
                      SelfEdge ->
                        (mixInt h rSelfEdge, open, if recording then [key] else [])
                      Mutual ->
                        (mixInt (mixInt h rMutual) (slots Map.! key), open, [])
              | otherwise ->
                  case Map.lookup key (envNodeIdx env) of
                    Just target ->
                      let depComp = envCompOf env Map.! target
                          depHash = envCompHash env Map.! depComp
                          proj = (envCompSlots env Map.! depComp) Map.! key
                       in (mixInt (mixHash (mixInt h rExt) depHash) proj, open, [])
                    Nothing
                      | hasUnit || hasModule ->
                          ( mixString
                              ( mixString
                                  ( mixString
                                      (mixString (mixInt h rUnresolvedExt) (maybeStr (identUnit ident)))
                                      (maybeStr (identModule ident))
                                  )
                                  (maybeStr (identNs ident))
                              )
                              (identName ident),
                            open,
                            []
                          )
                      | otherwise -> (mixString (mixInt h rDangling) key, open, [])
  where
    recording = maybe False (const True) visitLog
    hasUnit = maybe False (const True) (identUnit ident)
    hasModule = maybe False (const True) (identModule ident)
    -- Innermost matching group first; appends the key to its visit log.
    findOpen k os = go (length os - 1)
      where
        go gi
          | gi < 0 = Nothing
          | Set.member k (fst (os !! gi)) =
              let (before, grp, after) = split3 gi os
                  (members, lg) = grp
               in Just (before ++ [(members, lg ++ [k])] ++ after)
          | otherwise = go (gi - 1)
    split3 gi os =
      let (before, rest) = splitAt gi os
       in case rest of
            (grp : after) -> (before, grp, after)
            [] -> (before, (Set.empty, []), [])

encodeLit :: Lit -> Hasher -> Hasher
encodeLit lit h =
  case lit of
    NumLit t v -> mixString (mixString (mixInt h 31) t) v
    CharLit v -> mixString (mixInt h 32) v
    FloatLit bits -> mixString (mixInt h 33) bits
    DoubleLit bits -> mixString (mixInt h 34) bits
    StringLit bytes -> mixBytes (mixInt h 35) bytes
    NullAddr -> mixInt h 36
    Rubbish reps -> foldl' mixString (mixInt (mixInt h 37) (length reps)) reps
    LabelLit name what -> mixString (mixString (mixInt h 38) name) what
    OtherLit kind -> mixString (mixInt h 39) kind

encodeBinder :: Binder -> Hasher -> Hasher
encodeBinder b h = foldl' mixString (mixInt h (length (binderReps b))) (binderReps b)

encodeArg :: Env -> Scope -> Open -> Ctx -> Arg -> Hasher -> (Hasher, Open, [String])
encodeArg env scope open ctx arg h =
  case arg of
    VarArg ident -> encodeIdentRef env scope open ctx ident (mixBool h True)
    LitArg lit -> (encodeLit lit (mixBool h False), open, [])

encodeClosure :: Env -> Scope -> Open -> Ctx -> Rhs -> Hasher -> (Hasher, Open, [String])
encodeClosure env scope open ctx (Closure upd deadEnd free args body treps) h =
  let h1 = mixBool (mixString (mixInt h hClosure) upd) deadEnd
      h2 = case treps of
        Nothing -> mixBool h1 False
        Just reps -> foldl' mixString (mixInt (mixBool h1 True) (length reps)) reps
      -- Free identifiers encode in original order (open/visit effects),
      -- then their digests sort canonically before mixing.
      (freeDigests, open1, es1) =
        foldl'
          ( \(ds, o, es) f ->
              let fh = newHasher tagFree
                  (fh1, o1, es') = encodeIdentRef env scope o ctx f fh
               in (ds ++ [unHash (hashRaw (byteStream fh1))], o1, es ++ es')
          )
          ([], open, [])
          free
      h3 = foldl' mixBytes (mixInt h2 (length freeDigests)) (sortBy compare freeDigests)
      frame = map (identKey . binderId) args
      scope1 = pushFrame frame scope
      h4 = foldl' (\hh b -> encodeBinder b hh) (mixInt h3 (length args)) args
      (h5, open2, es2) = encodeExpr env scope1 open1 ctx body h4
   in (h5, open2, es1 ++ es2)
encodeClosure _ _ _ _ _ h = (h, [], [])

encodeConRhs :: Env -> Scope -> Open -> Ctx -> Rhs -> Hasher -> (Hasher, Open, [String])
encodeConRhs env scope open ctx (ConRhs _ con args ticks) h =
  let h1 = encodeConRefLeaf con (mixInt h hConRhs)
      (h2, open1, es1) = foldl' (\(hh, o, es) a -> let (hh1, o1, es') = encodeArg env scope o ctx a hh in (hh1, o1, es ++ es')) (mixInt h1 (length args), open, []) args
      h3 = foldl' mixString (mixInt h2 (length ticks)) ticks
   in (h3, open1, es1)
encodeConRhs _ _ _ _ _ h = (h, [], [])

encodeRhs :: Env -> Scope -> Open -> Ctx -> Rhs -> Hasher -> (Hasher, Open, [String])
encodeRhs env scope open ctx rhs h =
  case rhs of
    Closure {} -> encodeClosure env scope open ctx rhs h
    ConRhs {} -> encodeConRhs env scope open ctx rhs h

encodeExpr :: Env -> Scope -> Open -> Ctx -> Expr -> Hasher -> (Hasher, Open, [String])
encodeExpr env scope open ctx expr h =
  case expr of
    App fun args ->
      let (h1, open1, es1) = encodeIdentRef env scope open ctx fun (mixInt h tApp)
          (h2, open2, es2) =
            foldl'
              (\(hh, o, es) a -> let (hh1, o1, es') = encodeArg env scope o ctx a hh in (hh1, o1, es ++ es'))
              (mixInt h1 (length args), open1, es1)
              args
       in (h2, open2, es2)
    LitE lit -> (encodeLit lit (mixInt h tLit), open, [])
    ConE con args argReps ->
      let h1 = encodeConRefLeaf con (mixInt h tCon)
          (h2, open1, es1) =
            foldl'
              (\(hh, o, es) a -> let (hh1, o1, es') = encodeArg env scope o ctx a hh in (hh1, o1, es ++ es'))
              (mixInt h1 (length args), open, [])
              args
       in (mixInt h2 (length argReps), open1, es1)
    OpE op args resultReps resultTycon ->
      let h1 =
            mixBool
              ( mixString
                  ( mixString
                      ( mixString
                          ( mixString
                              (mixString (mixString (mixInt h tOp) (opK op)) (opName op))
                              (maybeStr (opUnit op))
                          )
                          (maybeStr (opConv op))
                      )
                      (maybeStr (opSafety op))
                  )
                  (maybeStr (opTarget op))
              )
              (opIsFunction op)
          (h2, open1, es1) =
            foldl'
              (\(hh, o, es) a -> let (hh1, o1, es') = encodeArg env scope o ctx a hh in (hh1, o1, es ++ es'))
              (mixInt h1 (length args), open, [])
              args
          h3 = foldl' mixString (mixInt h2 (length resultReps)) resultReps
       in case resultTycon of
            Nothing -> (mixBool h3 False, open1, es1)
            Just tycon -> (encodeTyconRefLeaf tycon (mixBool h3 True), open1, es1)
    CaseE scrut binder (AltType t arity tycon rep) alts ->
      let (h1, open1, es1) = encodeExpr env scope open ctx scrut (mixInt h tCase)
          h2 = encodeBinder binder h1
          scope1 = pushSingle (identKey (binderId binder)) scope
          h3 = mixInt (mixString h2 t) arity
          h4 = case tycon of
            Nothing -> mixBool h3 False
            Just tc -> encodeTyconRefLeaf tc (mixBool h3 True)
          h5 = mixString h4 rep
          discs = map (altDisc env) alts
          idx = sortBy (comparingAlt discs alts) [0 .. length alts - 1]
          (h6, open2, es2) =
            foldl'
              (\(hh, o, es) i ->
                let (Alt _ _ _ binders rhs) = alts !! i
                    hh1 = mixInt (mixBytes hh (discs !! i)) (length binders)
                    (scope2, hh2) = foldl' (\(sc, hhb) b -> (pushSingle (identKey (binderId b)) sc, encodeBinder b hhb)) (scope1, hh1) binders
                    (hh3, o1, es') = encodeExpr env scope2 o ctx rhs hh2
                 in (hh3, o1, es ++ es'))
              (mixInt h5 (length alts), open1, es1)
              idx
       in (h6, open2, es2)
    LetE noEscape rec binds body ->
      let h1 = mixBool (mixInt h tLet) noEscape
          h2 = mixBool h1 rec
       in if rec
            then encodeRecLet env scope open ctx binds body h2
            else case binds of
              (Bind b rhs : _) ->
                let h3 = encodeBinder b h2
                    (h4, open1, es1) = encodeRhs env scope open ctx rhs h3
                    scope1 = pushSingle (identKey (binderId b)) scope
                    (h5, open2, es2) = encodeExpr env scope1 open1 ctx body h4
                 in (h5, open2, es1 ++ es2)
              [] -> error "nonrec let with no binds"
    TickE tick body
      | take 6 tick == "source" -> encodeExpr env scope open ctx body h
      | otherwise ->
          let (h1, open1, es1) = encodeExpr env scope open ctx body (mixString (mixInt h tTick) tick)
           in (h1, open1, es1)
  where
    altDisc _ (Alt c con lit _ _) =
      let d0 = mixString (newHasher tagAltDisc) c
          d1 = maybe d0 (\co -> encodeConRefLeaf co d0) con
          d2 = maybe d1 (`encodeLit` d1) lit
       in unHash (hashRaw (byteStream d2))
    comparingAlt discs as i j =
      let (Alt ci _ _ _ _) = as !! i
          (Alt cj _ _ _ _) = as !! j
          di = ci == "default"
          dj = cj == "default"
       in if di /= dj
            then if di then GT else LT
            else compare (discs !! i) (discs !! j)

encodeRecLet :: Env -> Scope -> Open -> Ctx -> [Bind] -> Expr -> Hasher -> (Hasher, Open, [String])
encodeRecLet env scope open ctx binds body h =
  let k = length binds
      h0 = mixInt h k
   in if k == 1
        then case binds of
          [Bind b rhs] ->
            let scope1 = pushFrame [identKey (binderId b)] scope
                h1 = encodeBinder b h0
                (h2, open1, es1) = encodeRhs env scope1 open ctx rhs h1
                (h3, open2, es2) = encodeExpr env scope1 open1 ctx body h2
             in (h3, open2, es1 ++ es2)
          _ -> (h0, open, [])
        else
          let declKeys = map (\(Bind b _) -> identKey (binderId b)) binds
              groupKeys = Set.fromList declKeys
              declIndex = Map.fromList (zip declKeys [0 ..])
              Ctx mode slots sccKeys _ _ = ctx
              probeCtx = Ctx mode slots sccKeys Nothing True
              bases = map (length . snd) open
              probeMember outer (Bind b rhs) =
                let inner = outer ++ [(groupKeys, [])]
                    ph = encodeBinder b (newHasher tagLocalLet)
                    (ph1, inner1, _) = encodeRhs env scope inner probeCtx rhs ph
                    groupLog = snd (last inner1)
                    outer1 = truncOpen bases (init inner1)
                    targets = [declIndex Map.! gk | gk <- groupLog, Map.member gk declIndex]
                 in (unHash (hashRaw (byteStream ph1)), targets, outer1)
              (pres, visitLogs, outerF) =
                foldl'
                  (\(ps, ls, o) b -> let (p, t, o1) = probeMember o b in (ps ++ [p], ls ++ [t], o1))
                  ([], [], open)
                  binds
              (perm, colors) = canonicalOrder pres visitLogs
              slotOrder = minimizeLetOrder env binds scope outerF ctx perm colors pres body
              frame = [declKeys !! (slotOrder !! s) | s <- [0 .. k - 1]]
              scope1 = pushFrame frame scope
              (h1, open1, es1) =
                foldl'
                  (\(hh, o, es) s ->
                    let (Bind b rhs) = binds !! (slotOrder !! s)
                        hhb = encodeBinder b hh
                        (hh1, o1, es') = encodeRhs env scope1 o ctx rhs hhb
                     in (hh1, o1, es ++ es'))
                  (h0, outerF, [])
                  [0 .. k - 1]
              (h2, open2, es2) = encodeExpr env scope1 open1 ctx body h1
           in (h2, open2, es1 ++ es2)

minimizeLetOrder :: Env -> [Bind] -> Scope -> Open -> Ctx -> [Int] -> [Hash256] -> [B.ByteString] -> Expr -> [Int]
minimizeLetOrder env decl scope open ctx basePerm colors pres body =
  let k = length decl
      anyTie =
        any
          (\s -> let a = basePerm !! s; b = basePerm !! (s + 1) in colors !! a == colors !! b && pres !! a == pres !! b)
          [0 .. k - 2]
   in if not anyTie
        then basePerm
        else
          let tieKey i = hashToHex (colors !! i) ++ "/" ++ hexLower (pres !! i)
              byTie =
                foldl'
                  ( \acc i ->
                      let tk = tieKey i
                       in case lookup tk acc of
                            Just _ -> map (\(kk, vv) -> if kk == tk then (kk, vv ++ [i]) else (kk, vv)) acc
                            Nothing -> acc ++ [(tk, [i])]
                  )
                  []
                  [0 .. k - 1]
              tiedBlocks = [b | (_, b) <- byTie, length b > 1]
           in if null tiedBlocks
                then basePerm
                else
                  let blockSlots = [[s | s <- [0 .. k - 1], (basePerm !! s) `elem` block] | block <- tiedBlocks]
                      arrangements = [permuteInto block 0 | block <- tiedBlocks]
                      total = product (map length arrangements)
                   in if total > 1024
                        then basePerm
                        else
                          let best0 = evalLetOrder env decl scope open ctx basePerm body
                              search combo best bestBytes =
                                case nextCombo combo (map length arrangements) of
                                  Nothing -> best
                                  Just combo' ->
                                    let cand = applyCombo combo'
                                        cb = evalLetOrder env decl scope open ctx cand body
                                     in if cb < bestBytes
                                          then search combo' cand cb
                                          else search combo' best bestBytes
                              applyCombo combo =
                                foldl'
                                  ( \cand (j, sl, arr) ->
                                      let chosen = arr !! (combo !! j)
                                       in updateList cand (zip sl chosen)
                                  )
                                  basePerm
                                  (zip3 [0 ..] blockSlots arrangements)
                           in search (replicate (length tiedBlocks) 0) basePerm best0
  where
    updateList xs ups = [maybe x id (lookup i ups) | (i, x) <- zip [0 ..] xs]

nextCombo :: [Int] -> [Int] -> Maybe [Int]
nextCombo combo sizes = go 0 combo
  where
    go j c
      | j >= length c = Nothing
      | c !! j + 1 < sizes !! j = Just (take j c ++ [c !! j + 1] ++ drop (j + 1) c)
      | otherwise = go (j + 1) (take j c ++ [0] ++ drop (j + 1) c)

permuteInto :: [Int] -> Int -> [[Int]]
permuteInto a from
  | from >= length a = [a]
  | otherwise = concat [permuteInto (swapElems a from i) (from + 1) | i <- [from .. length a - 1]]
  where
    swapElems xs p q = [if kk == p then xs !! q else if kk == q then xs !! p else x | (kk, x) <- zip [0 ..] xs]

evalLetOrder :: Env -> [Bind] -> Scope -> Open -> Ctx -> [Int] -> Expr -> B.ByteString
evalLetOrder env decl scope open ctx slotOrder body =
  let k = length decl
      h0 = mixInt (newHasher tagLocalLetEval) k
      frame = [identKey (binderId b) | s <- [0 .. k - 1], let (Bind b _) = decl !! (slotOrder !! s)]
      scope1 = pushFrame frame scope
      Ctx mode slots sccKeys _ _ = ctx
      cand = Ctx mode slots sccKeys Nothing False
      (h1, open1, _) =
        foldl'
          ( \(hh, o, _) s ->
              let (Bind b rhs) = decl !! (slotOrder !! s)
                  hhb = encodeBinder b hh
               in encodeRhs env scope1 o cand rhs hhb
          )
          (h0, open, [])
          [0 .. k - 1]
      -- Enclosing open logs are restored (purity: the updated stack is
      -- simply dropped); losing candidates leave no trace.
      (h2, _, _) = encodeExpr env scope1 open1 cand body h1
   in byteStream h2

-- ------------------------------------------------------------ nodes and job

data Node = Node {nodeKey :: String, nodeBinder :: Binder, nodeRhs :: Maybe Rhs, nodeBytes :: Maybe B.ByteString}
  deriving (Show)

encodeNode :: Env -> Scope -> Open -> Ctx -> Node -> (B.ByteString, Open, [String])
encodeNode env scope open ctx node =
  let h0 = encodeBinder (nodeBinder node) (newHasher tagNode)
   in case (nodeRhs node, nodeBytes node) of
        (Nothing, Just bs) ->
          (unHash (hashRaw (byteStream (mixBytes (mixInt h0 hString) bs))), open, [])
        (Just rhs, _) ->
          let (h1, open1, es) = encodeRhs env scope open ctx rhs h0
           in (unHash (hashRaw (byteStream h1)), open1, es)
        _ -> error "node needs an rhs or string bytes"

data Job = Job
  { jobNodes :: [Node],
    jobNodeIdx :: Map.Map String Int,
    jobGraph :: [[Int]],
    jobComps :: [[Int]],
    jobCompOf :: Map.Map Int Int
  }

buildJob :: Doc -> Job
buildJob doc =
  let (nodes, nodeIdx) = collectNodes doc
      graph =
        [ sortBy (comparing (nodeKey . (nodes !!))) (Set.toList refs)
          | n <- nodes,
            let refs = case nodeRhs n of
                  Nothing -> Set.empty
                  Just rhs ->
                    Set.map (nodeIdx Map.!) (Set.filter (`Map.member` nodeIdx) (freeRefsRhs nodeIdx Map.empty rhs))
        ]
      (comps, compOf) = tarjan (zip (map nodeKey nodes) graph)
   in Job nodes nodeIdx graph comps compOf

collectNodes :: Doc -> ([Node], Map.Map String Int)
collectNodes doc =
  foldl' step ([], Map.empty) (docBindings doc)
  where
    step (ns, idx) item =
      case item of
        BindGroup _ binds ->
          foldl' (\(ns1, idx1) (Bind b rhs) -> addNode ns1 idx1 (nodeOf b (Just rhs) Nothing)) (ns, idx) binds
        StringItem b bs -> addNode ns idx (nodeOf b Nothing (Just bs))
    nodeOf b rhs bs = Node (identKey (binderId b)) b rhs bs
    addNode ns idx n
      | Map.member (nodeKey n) idx = (ns, idx)
      | otherwise = (ns ++ [n], Map.insert (nodeKey n) (length ns) idx)

type Memo = Map.Map Int (Hash256, Map.Map String Int)

hashComponent :: Job -> Memo -> Int -> (Memo, (Hash256, Map.Map String Int))
hashComponent job memo comp =
  case Map.lookup comp memo of
    Just r -> (memo, r)
    Nothing ->
      let members = jobComps job !! comp
          deps =
            Set.toAscList
              ( Set.fromList
                  [ jobCompOf job Map.! w
                    | v <- members,
                      w <- jobGraph job !! v,
                      jobCompOf job Map.! w /= comp
                  ]
              )
          memo1 = foldl' (\m d -> fst (hashComponent job m d)) memo deps
          env =
            Env
              (jobNodeIdx job)
              (jobCompOf job)
              (Map.map fst memo1)
              (Map.map snd memo1)
          (hsh, slots) = case members of
            [v] -> hashSingle env v
            _ -> hashMulti env members
       in (Map.insert comp (hsh, slots) memo1, (hsh, slots))
  where
    hashSingle env v =
      let node = jobNodes job !! v
          key = nodeKey node
          selfRec = v `elem` (jobGraph job !! v)
          slots = Map.singleton key 0
          ctx = Ctx Mutual slots (Set.singleton key) Nothing False
          (bodyBytes, _, _) = encodeNode env [] [] ctx node
          h = if selfRec then mixInt (newHasher tagRecSCC) 1 else newHasher tagNonRecSCC
          canonical = byteStream (mixBytes h bodyBytes)
       in (hashRaw canonical, slots)
    hashMulti env members =
      let ordered = sortBy (comparing (\v -> nodeKey (jobNodes job !! v))) members
          k = length ordered
          keys = map (\v -> nodeKey (jobNodes job !! v)) ordered
          sccKeys = Set.fromList keys
          preIndex = Map.fromList (zip keys [0 ..])
          probeOne v =
            let ctx = Ctx SelfEdge Map.empty sccKeys (Just []) False
                (pre, _, entries) = encodeNode env [] [] ctx (jobNodes job !! v)
                targets = [preIndex Map.! e | e <- entries, Map.member e preIndex]
             in (pre, targets)
          (pres, visitLogs) = unzip (map probeOne ordered)
          (perm, _) = canonicalOrder pres visitLogs
          slots = Map.fromList [(keys !! (perm !! slot), slot) | slot <- [0 .. k - 1]]
          nodeByKey key = jobNodes job !! (jobNodeIdx job Map.! key)
          hF =
            foldl'
              ( \hh slot ->
                  let key = keys !! (perm !! slot)
                      ctx = Ctx Mutual slots sccKeys Nothing False
                      (b, _, _) = encodeNode env [] [] ctx (nodeByKey key)
                   in mixBytes hh b
              )
              (mixInt (newHasher tagRecSCC) k)
              [0 .. k - 1]
          canonical = byteStream hF
       in (hashRaw canonical, slots)

-- TEMPORARY debug helper (removed before commit).
debugNodeHex :: Doc -> String
debugNodeHex doc =
  let job = buildJob doc
      env =
        Env (jobNodeIdx job) (jobCompOf job) Map.empty Map.empty
      node = case jobNodes job of
        (n : _) -> n
        [] -> error "empty doc"
      ctx = Ctx Mutual Map.empty Set.empty Nothing False
      h0 = encodeBinder (nodeBinder node) (newHasher tagNode)
      (h1, _, _) = case nodeRhs node of
        Just rhs -> encodeRhs env [] [] ctx rhs h0
        Nothing -> (h0, [], [])
   in hexLower (byteStream h1)

-- ------------------------------------------------------------ result and entry point

data Addr = Addr {addrHash :: Hash256, addrSlot :: Int} deriving (Eq, Show)

data Result = Result {resAddresses :: Map.Map String Addr} deriving (Show)

hashDoc :: Doc -> Result
hashDoc doc =
  let job = buildJob doc
      memo =
        foldl' (\m c -> fst (hashComponent job m c)) Map.empty [0 .. length (jobComps job) - 1]
      addrs =
        concatMap
          (\(_, (hsh, slots)) -> [(k, Addr hsh s) | (k, s) <- Map.toList slots])
          (Map.toList memo)
   in Result (Map.fromList addrs)

-- ------------------------------------------------------------ shared-vector builders

-- | Top-level identity: key is unit\\NULmodule\\NULns\\NULname\\NULord.
topIdent :: String -> String -> String -> String -> Int -> Ident
topIdent unit modul ns name o =
  Ident (intercalate "\0" [unit, modul, ns, name, show o]) (Just unit) (Just modul) (Just ns) name o

-- | Local identity: key is @local:name#ord@.
localIdent :: String -> Int -> Ident
localIdent name o = Ident ("local:" ++ name ++ "#" ++ show o) Nothing Nothing (Just "v") name o

mkBinder :: Ident -> [String] -> Binder
mkBinder = Binder

-- | @reentrant@ closure with no type reps, matching the test fixtures.
clos :: [Binder] -> Expr -> [Ident] -> Rhs
clos args body free = Closure "reentrant" False free args body Nothing

-- | A bare variable occurrence.
var :: Ident -> Expr
var ident = App ident []

numLit :: String -> String -> Lit
numLit = NumLit

primop :: String -> Op
primop name = Op "primop" name Nothing Nothing Nothing Nothing False

mkDoc :: String -> String -> [Item] -> Doc
mkDoc = Doc
