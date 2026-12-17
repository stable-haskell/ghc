-- SPDX-License-Identifier: Apache-2.0
-- | Static data in a production module is allocated by the RTS linker.
-- See Note [Static boot bindings].
module JvmProductionStatics (dataManifest, staticTables, heapConstructors, moduleOwner, pinnedReadOnlyData, pinnedDataLoad) where

import Control.Monad (unless)
import Data.Bits ((.&.), shiftR)
import Data.Char (isAscii, isAlphaNum, ord)
import Data.Int (Int64)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Numeric (showHex)
import Text.Read (readMaybe)
import qualified LinkMetadata as L
import MstgAst

-- Note [Static boot bindings]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The linker ties the knot between top-level constructor objects. Preserve
-- the references by identity, including forward edges and address literals.
-- A code-free module still has one Code subclass and a link document. A
-- mixed module needs executable labels too, so reject it as a whole until
-- its code and static tables can be emitted together.
dataManifest :: (MstgIdent -> L.Identity) -> MstgModule -> Either String L.Manifest
dataManifest ident mm = plan ident mm False

-- Note [Mixed-module statics]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'staticTables' is the mixed-module counterpart of 'dataManifest': it
-- plans every string item and every constructor-RHS table of the module,
-- omitting only executable code bindings (closures, thunks, selectors).
-- References to code bindings declared in the same module are permitted:
-- the code emitter supplies those bindings (with their labels) in its
-- own manifest, and the linker resolves them across the merged unit.
-- A reference to a same-module binding declared nowhere in the module
-- still fails closed, as does any duplicate top-level binder, planned
-- or omitted. Everything else (constructors, literal validation, the
-- manifest round-trip) is exactly 'dataManifest' behaviour.
staticTables :: (MstgIdent -> L.Identity) -> MstgModule -> Either String L.Manifest
staticTables ident mm = plan ident mm True

-- Note [Heap Constructor Selection (g37-ctortables)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The single selection of actual heap constructors shared by this
-- manifest ('plan') and the production planner's local constructor
-- rows (@JvmProductionLower.planLocalCtors@). A heap constructor is
-- exactly a 'FieldReps' descriptor: the RTS @Linker@ builds its
-- constructor 'Info' only from manifest @field_reps@ rows, and the
-- Java compiler admits a boxed constructor only with physical fields
-- (@Admission.boxedFields@: "rep_arity is deliberately not a field
-- count"). An 'UnboxedLayout' descriptor (@tuple@\/@sum@, the closed
-- JSTG vocabulary) has no heap object: tuples are register sequences
-- with no runtime constructor ("tuple" in @Admission.con@ returns the
-- descriptor without a linker ref) and sums are refused at every
-- executable use. The real 207-module archive confirms the split:
-- 2396 of 2399 @unboxed@ rows are absent from their @.link.json@
-- constructor tables (the three exceptions are stale empty-tuple
-- @(##)@ rows in the older Java-compiler archive, which the current
-- compiler's tuple rule above supersedes), and @field_reps@ rows
-- match the docs per module. Unboxed rows are therefore omitted
-- here, never
-- dropped silently at a use: an executable @MCon@\/case on one finds
-- no heap row downstream and refuses by name, and a static
-- constructor binding over one fails the layout lookup in 'plan'.
--
-- @rep_arity@ counts every logical field, including zero-width
-- erased ones (coercion\/@Void#@ type parameters: @HRefl@ arity 2,
-- @Refl@\/@STret@\/@TrApp@), while @field_reps@ names only physical
-- fields, so the sound invariant is
-- @0 <= length fieldReps <= repArity@ (see @MstgLint@ Note
-- [Zero-Width Constructor Fields]); equality is not required. The
-- 207-module census carries 61 such short rows and none longer.
-- Malformed layouts fail closed: a tag outside @1..2^31-1@, a
-- negative or @Int@-range-exceeding arity, more physical reps than
-- @rep_arity@, a rep spelling outside the @Linker.repCode@
-- vocabulary, an unboxed kind outside @tuple\/sum@, or any duplicate
-- constructor identity (over the whole table, heap or not).
-- See Note [Heap Constructor Selection (g37-ctortables)].
heapConstructors :: (MstgIdent -> L.Identity) -> MstgModule -> Either String [MstgDataCon]
heapConstructors ident mm = do
  let key (MstgDataCon c _ _ _ _) = L.identityKey (ident c)
      counts = Map.fromListWith (+) [(key c, 1 :: Int) | c <- mstgDataCons mm]
      dupes = [k | (k, n) <- Map.toList counts, n > 1]
  case dupes of
    (k : _) -> bad ("duplicate constructor " ++ k)
    [] -> concat <$> mapM one (mstgDataCons mm)
  where
    bad why = Left ("production-rts: " ++ mstgName mm ++ ": " ++ why)
    one c@(MstgDataCon _ _ tag arity (FieldReps rs))
      | validHeapLayout tag arity rs = Right [c]
      | otherwise = bad ("invalid constructor layout " ++ miName (conIdent c))
    one c@(MstgDataCon _ _ _ _ (UnboxedLayout kind))
      | kind `elem` ["tuple", "sum"] = Right []
      | otherwise = bad ("invalid constructor layout " ++ miName (conIdent c))
    conIdent (MstgDataCon c _ _ _ _) = c
    validHeapLayout tag arity rs =
      tag >= 1 && tag <= 2147483647
        && arity >= 0 && arity <= 2147483647
        && toInteger (length rs) <= arity
        && all (`elem` heapRepVocab) (map repSpelling rs)

-- | The exact @ghcjvm.rts.Linker.repCode@ vocabulary (identical to
-- @JvmProductionLower.validReps@): a physical heap field spelling
-- outside it is refused by the linker, so it is refused here first.
heapRepVocab :: [String]
heapRepVocab =
  [ "lifted", "unlifted", "boxed", "addr", "int", "int64"
  , "word", "word64", "int8", "int16", "int32"
  , "word8", "word16", "word32", "double", "float" ]

plan :: (MstgIdent -> L.Identity) -> MstgModule -> Bool -> Either String L.Manifest
plan ident mm mixed = do
  owner <- moduleOwner (mstgUnit mm) (mstgName mm)
  heaps <- heapConstructors ident mm
  rows <- concat <$> mapM item (mstgItems mm)
  let litRows = [row (litBinder bytes) [] L.KindAddr (Just bytes)
                | bytes <- exprStringLitBytes mm]
      bindings = map fst rows ++ litRows
      defs = [def | (_, Just def) <- rows]
      planned = Map.fromList [(L.identityKey (L.bindingId b), ()) | b <- bindings]
      declared = [ident (binderIdent b) | it <- mstgItems mm, b <- boundBindersItem it]
      declaredKeys = Map.fromList [(L.identityKey d, ()) | d <- declared]
  unless (Map.size planned == length bindings) (bad "duplicate binding")
  unless (not mixed || Map.size declaredKeys == length declared) (bad "duplicate binding")
  let keys = if mixed then Map.union planned declaredKeys else planned
  mapM_ (checkRef keys) (concatMap L.bindingRefs bindings)
  let ctors = [L.Constructor (ident c) (fromInteger tag) (map repSpelling rs)
              | MstgDataCon c _ tag _ (FieldReps rs) <- heaps]
  let result = L.Manifest (mstgUnit mm) (mstgName mm) owner bindings [] [] ctors defs
  decoded <- L.decodeManifest (L.encodeManifest result)
  unless (decoded == result) (bad "manifest round-trip mismatch")
  pure result
  where
    bad why = Left ("production-rts: " ++ mstgName mm ++ ": " ++ why)
    -- A constructor worker has a value identity in the static
    -- argument list. The pruner also needs its constructor identity.
    workers = Map.fromList
      [(v, c) | MstgExternal v 0 "constructor" "con-worker" _ _ <- mstgExternals mm
              , let c = v { miNamespace = "d" }, Map.member c fields]
    fields = Map.fromList [(c, map repSpelling rs) | MstgDataCon c _ _ _ (FieldReps rs) <- mstgDataCons mm]
    item (MStringItem b bytes) = do
      unless (binderReps b == [MstgRep "addr"]) (bad "non-address string")
      pure [(row b [] L.KindAddr (Just bytes), Nothing)]
    item (MBindGroup _ binds) = concat <$> mapM binding binds
    binding (MstgBind b (MConRhs _ c args _)) = do
      rs <- maybe (bad ("missing layout for " ++ miName c)) Right (Map.lookup c fields)
      unless (length rs == length args) (bad ("wrong field count for " ++ miName c))
      as <- sequence (zipWith arg rs args)
      let refs = ident c : [i | L.ArgStatic i _ <- as] ++
                 [ident k | MVarArg v <- args, Just k <- [Map.lookup v workers]]
          unique = Map.elems (Map.fromList [(L.identityKey r, r) | r <- refs])
      pure [(row b unique L.KindStatic Nothing, Just (L.StaticDef (ident (binderIdent b)) (ident c) as))]
    binding _ | mixed = pure []
    binding (MstgBind b _) = bad ("executable boot binding requires code: " ++ miName (binderIdent b))
    row b refs kind bytes = L.Binding (ident (binderIdent b)) refs kind Nothing Nothing Nothing Nothing bytes Nothing
    litBinder bytes = MstgBinder
      (MstgIdent (Just (mstgUnit mm)) (Just (mstgName mm)) "v"
        ("$lit" ++ bytes) Nothing Nothing)
      [MstgRep "addr"] Nothing
    checkRef keys r
      | L.identEntity r == "binding", L.identModule r == mstgName mm,
        L.identUnit r == mstgUnit mm, Map.notMember (L.identityKey r) keys =
          bad ("unbound static reference " ++ L.identName r)
      | otherwise = Right ()
    arg rep (MVarArg v)
      | rep == "addr" = Right (L.ArgStatic (ident v) "addr")
      | rep `elem` ["lifted","unlifted","boxed"] =
          Right (L.ArgStatic (ident v) (if miNamespace v == "d" then "constructor" else "binding"))
      | otherwise = bad ("non-reference static variable " ++ miName v)
    arg "addr" (MLitArg NullAddrLit) = Right L.ArgNullAddr
    arg "addr" (MLitArg lit)
      | Just bytes <- pinnedReadOnlyData lit =
          Right (L.ArgStatic (ident (binderIdent (litBinder bytes))) "addr")
    arg rep (MLitArg (NumberLit ty raw))
      | ty == rep, length raw <= 20, Just n <- readMaybe raw :: Maybe Integer,
        show n == raw, withinLane rep n =
          -- Linker decodes the bit pattern through Long.parseLong.
          Right (L.ArgWord (show (fromInteger n :: Int64)))
    -- Unboxed-sum tag lane (unpack_sums_4): pinned final STG has
    -- the static @t = MkT! [2# t]@, where the tag field rep is
    -- @WordRep@ (@ubxSumRepType@ gives the tag a @WordSlot@, and
    -- @slotPrimRep WordSlot = WordRep@) but the literal @2#@ is
    -- @LitNumInt@ (@MachInt@, @IntRep@), so the MSTG arg is
    -- @NumberLit \"int\" \"2\"@ on a @word@ field. Both spellings
    -- are the word-sized 64-bit lane in 'withinLane'; admit this
    -- exact pair only when the canonical value lies in both
    -- lanes (so 0 <= n < 2^63, the identical bit pattern, with
    -- no masking or width assumption). Every other cross-spelling
    -- falls through to the refusal below.
    arg "word" (MLitArg (NumberLit "int" raw))
      | length raw <= 20, Just n <- readMaybe raw :: Maybe Integer,
        show n == raw, withinLane "int" n, withinLane "word" n =
          Right (L.ArgWord (show (fromInteger n :: Int64)))
    -- Rubbish on a scalar integer word lane is the lane zero, as
    -- in expression 'wordRubbishLit' (@JvmProductionLower@), but
    -- tied to this field: exactly one rep, spelled exactly as the
    -- field rep, in 'numericLanes'. Zero or multiple reps,
    -- wrong-width or wrong-rep spellings, and reference or
    -- float/double reps all fall through to the refusal below.
    arg rep (MLitArg (RubbishLit reps))
      | map repSpelling reps == [rep], rep `elem` numericLanes =
          Right (L.ArgWord "0")
    -- Official wire for the remaining literal kinds (the retired Java
    -- writer's literal-word conversion, read back by the RTS Linker;
    -- see Note [Mixed-module statics]): a char word is its canonical
    -- decimal code point in an integer lane, float bits are the
    -- unsigned 32-bit pattern ('Long.parseLong(bits, 16)'), double bits
    -- are the signed 64-bit pattern ('Long.parseUnsignedLong(bits, 16)'
    -- then 'Long.toString'), and a function label is {"label": name}
    -- for exactly the pinned stub names the Linker admits without the
    -- user-FFI system property. Anything else falls through to the
    -- refusal below; nothing is guessed or masked.
    arg rep (MLitArg (CharLit raw))
      -- Admission's char row: canonical decimal, code-point bound
      -- 1114111 including surrogate code points. The lane check alone
      -- admitted e.g. 1114112 in a word field, which no Char# can hold;
      -- the 7-digit length guard (1114111 is 7 digits) also bounds the
      -- parse before any unbounded numeric reader runs.
      | rep `elem` numericLanes, length raw <= 7,
        Just n <- readMaybe raw :: Maybe Integer,
        show n == raw, n >= 0, n <= 1114111, withinLane rep n =
          Right (L.ArgWord (show n))
    arg "float" (MLitArg (FloatBits bits))
      | Just n <- hexBitsValue 8 bits = Right (L.ArgWord (show n))
    arg "double" (MLitArg (DoubleBits bits))
      | Just n <- hexBitsValue 16 bits = Right (L.ArgWord (show (signed64 n)))
    -- Foreign data imports (@foreign import ccall "&sym"@, e.g.
    -- T16180's @_mydata@ and T7160's @debugBelch2@) are static
    -- @Ptr@\/@FunPtr@ constructors over a data 'LabelLit' on an
    -- @addr@ field. Admit a plain C-symbol spelling here (never the
    -- scheduler's @enabled_capabilities@ cell, never a pinned stub
    -- name, which the legacy label wire would mis-materialize as a
    -- function stub): the Linker resolves a recorded data label
    -- natively under @ghcjvm.allowUserFfi@ and refuses fail-closed
    -- otherwise (Linker D-090). Pinned bytestring data labels never
    -- reach this clause (the @addr@ pinned row above fires first).
    arg "addr" (MLitArg (LabelLit name "data"))
      | validDataLabel name = Right (L.ArgLabel name)
    arg rep (MLitArg (LabelLit name what))
      | rep `elem` refLanes, what == "function", name `elem` pinnedLabels =
          Right (L.ArgLabel name)
    arg rep (MLitArg _) = bad ("invalid static literal for " ++ rep)
    numericLanes = ["int", "int8", "int16", "int32", "int64",
                    "word", "word8", "word16", "word32", "word64"]
    refLanes = ["addr", "lifted", "unlifted", "boxed"]
    pinnedLabels = ["libdwPoolRelease", "backtraceFree", "free"]
    validDataLabel name =
      not (null name) && name /= "enabled_capabilities"
        && name `notElem` pinnedLabels
        && all (\c -> isAscii c && (isAlphaNum c || c `elem` "_.$")) name

-- Note [Static bytestring hex table]
-- The pinned bytestring C library exports a read-only array containing
-- two lower-case hex digits per octet, most significant digit first.
-- Reproduce the 512 ASCII bytes in the module's literal pool. This is
-- data, never a callable function label or a mutable external cell.
-- Interning the payload lets multiple fields share one linker address.
pinnedReadOnlyData :: MstgLit -> Maybe String
pinnedReadOnlyData lit = snd <$> pinnedTable lit

-- Note [Pinned bytestring data loads]
-- Keep each admitted C data label, its access width and its payload
-- together. Both expression planning and emission use this table.
-- For the split powers of five, reproduce the integer definitions in
-- bytestring's aligned-static-hs-data.c. The target is little endian.
pinnedDataLoad :: String -> MstgLit -> Bool
pinnedDataLoad op lit = (fst <$> pinnedTable lit) == Just op

pinnedTable :: MstgLit -> Maybe (String, String)
pinnedTable (LabelLit label "data") = lookup label byteStringTables
pinnedTable _ = Nothing

byteStringTables :: [(String, (String, String))]
byteStringTables =
  [ ("hs_bytestring_lower_hex_table", ("readWord16OffAddr#", lowerHexTable))
  , ("hs_bytestring_digit_pairs_table", ("indexWord16OffAddr#", digitPairsHex))
  , ("hs_bytestring_float_pow5_inv_split", words64 59 30 False False)
  , ("hs_bytestring_float_pow5_split", words64 61 46 False True)
  , ("hs_bytestring_double_pow5_inv_split", words64 125 291 True False)
  , ("hs_bytestring_double_pow5_split", words64 125 325 True True)
  ]
  where
    words64 bits limit wide normal =
      ("indexWord64OffAddr#", pow5Hex bits limit wide normal)
    byteHex :: Integer -> String
    byteHex b = showHex (b `shiftR` 4) (showHex (b .&. 15) "")
    digitPairsHex :: String
    digitPairsHex = concat
      [ byteHex (48 + i `div` 10) ++ byteHex (48 + i `mod` 10)
      | i <- [0 .. 99] ]
    -- Pow5 table payload (integer closed form): entry
    -- @i@ over @p = 5^i@ is @finv@ (@(1 << (blen-1+bitcount))\/p + 1@)
    -- or @fnorm@ (@p@ shifted so its bit length becomes
    -- @bitcount@), stored little-endian; 128-bit entries store the
    -- low word first.
    pow5Hex :: Integer -> Integer -> Bool -> Bool -> String
    pow5Hex bitcount maxI split128 norm = go 0 1
      where
        go i p
          | i > maxI = []
          | otherwise = le64Hex x ++ hiHex ++ go (i + 1) (p * 5)
          where
            blen = bitLen p
            x | norm = let s = blen - bitcount
                       in if s < 0 then p * 2 ^ negate s
                                  else p `shiftR` fromInteger s
              | otherwise = 2 ^ (blen - 1 + bitcount) `div` p + 1
            hiHex | split128 = le64Hex (x `shiftR` 64)
                  | otherwise = ""
        le64Hex :: Integer -> String
        le64Hex v = concat [byteHex ((v `shiftR` (8 * k)) .&. 255) | k <- [0 .. 7]]
    bitLen :: Integer -> Integer
    bitLen v | v <= 0 = 0
             | otherwise = go 0 v
      where
        go n 0 = n
        go n u = go (n + 1) (u `shiftR` 1)

lowerHexTable :: String
lowerHexTable =
  let digits = "0123456789abcdef"
  in concat [showHex (ord c) "" | hi <- digits, lo <- digits, c <- [hi, lo]]

-- Note [Expression string literals (g37-stringpool)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An expression-level @StringLit@ has no top-level @MStringItem@:
-- the pinned corpus carries it inline (e.g. the @TypeLitSymbol @
-- case scrutinee in @GHC.Internal.Show@), so 'plan' synthesizes
-- one @addr@ manifest binding per distinct payload, under the
-- exact Java @Admission.exprLiteralKey@ identity ($lit plus the
-- payload hex, this module, namespace @v@, no parent\/ordinal) --
-- the row the Java @Codegen@ appends for every materialized
-- @exprLiterals@ entry, and the row @ghcjvm.rts.Linker.addrValue@
-- fills a @$lit@ statics slot from (exact bytes, never altered).
-- Only payloads the Linker admits (even-length lowercase hex)
-- are synthesized; a malformed payload plans no binding and no
-- slot, so the use site refuses fail-closed with its existing
-- no-planned-slot message. Static-constructor arguments are not
-- collected ('arg' below refuses a @StringLit@ there, unchanged),
-- and a string literal alternative is not collected (the Java
-- admission refuses it outright). Same bytes in one module share
-- the one binding, exactly as in Java.
-- See Note [Expression string literals (g37-stringpool)].
exprStringLitBytes :: MstgModule -> [String]
exprStringLitBytes mm =
  Map.keys (Map.fromList [(bytes, ()) | bytes <- concatMap itemBytes (mstgItems mm)])
  where
    itemBytes (MBindGroup _ binds) = concatMap (rhsBytes . bindRhsOf) binds
    itemBytes (MStringItem _ _) = []
    bindRhsOf (MstgBind _ rhs) = rhs

rhsBytes :: MstgRhs -> [String]
rhsBytes (MClosure _ _ _ _ body _ _) = exprBytes body
rhsBytes (MThunk body) = exprBytes body
rhsBytes (MSingleEntry body) = exprBytes body
-- See Note [Static bytestring hex table]. Only pool admitted data
-- labels here. Inline strings in constructor fields still refuse.
rhsBytes (MConRhs _ _ args _) =
  [bytes | MLitArg lit <- args, Just bytes <- [pinnedReadOnlyData lit]]
rhsBytes (MSelector _ _ _) = []

exprBytes :: MstgExpr -> [String]
exprBytes expr = case expr of
  MApp _ args -> concatMap argBytes args
  MVar _ -> []
  MLit lit -> litBytes lit
  MCon _ args -> concatMap argBytes args
  MOp _ args _ _ -> concatMap argBytes args
  MCase scrut _ _ alts -> exprBytes scrut ++ concatMap altBody alts
  MLet _ bs body -> concatMap (rhsBytes . bindRhsOf) bs ++ exprBytes body
  MLetNoEscape _ bs body -> concatMap (rhsBytes . bindRhsOf) bs ++ exprBytes body
  MTick _ e -> exprBytes e
  MDirectCall _ args _ -> concatMap argBytes args
  MPureRecCall _ args _ _ -> concatMap argBytes args
  MUnboxedReturn _ args -> concatMap argBytes args
  MAllocCon _ _ args -> concatMap argBytes args
  MAllocSelector _ _ arg -> argBytes arg
  MSpeculativeEval _ fast fallback -> exprBytes fast ++ exprBytes fallback
  MRegionVirtualCon _ args -> concatMap argBytes args
  MTmcLoop _ arg body _ _ _ -> argBytes arg ++ exprBytes body
  MManagedSlice owner off len -> concatMap argBytes [owner, off, len]
  MSimdCountedLoop _ _ arg body -> argBytes arg ++ exprBytes body
  MMakeHaskellWeak key val fin -> argBytes key ++ argBytes val ++ maybe [] argBytes fin
  MChargeBytes _ e -> exprBytes e
  where
    altBody (MstgAlt _ _ body) = exprBytes body
    bindRhsOf (MstgBind _ rhs) = rhs

argBytes :: MstgArg -> [String]
argBytes (MLitArg lit) = litBytes lit
argBytes (MVarArg _) = []

litBytes :: MstgLit -> [String]
litBytes (StringLit bytes)
  | even (length bytes) && all isLowerHexDigit bytes = [bytes]
-- See Note [Static bytestring hex table]: the exact pinned read-only
-- data label carries the same shared $lit payload in expression
-- position (argument, scrutinee primop carrier, direct and tail
-- uses) as in a static constructor field. No other data label is
-- admitted here.
litBytes lit
  | Just bytes <- pinnedReadOnlyData lit = [bytes]
litBytes _ = []

withinLane :: String -> Integer -> Bool
withinLane rep n = case lookup rep lanes of
  Just (lo, hi) -> n >= lo && n < hi
  Nothing -> False
  where
    lanes = concat
      [[("int" ++ suffix, (-bound, bound)), ("word" ++ suffix, (0, 2 * bound))]
       | (suffix, bits) <- [("",64),("8",8),("16",16),("32",32),("64",64)] :: [(String, Int)]
       , let bound = 2 ^ (bits - 1)]

-- | Canonical lowercase zero-padded hex bit pattern (the @hexN@
-- spelling): exactly @width@ digits @0-9a-f@, read as unsigned.
-- Uppercase, shortened, or non-hex spellings are refused by the
-- caller falling through to the generic invalid-literal refusal.
hexBitsValue :: Int -> String -> Maybe Integer
hexBitsValue width bits
  | length bits == width && all isLowerHexDigit bits =
      Just (foldl step 0 bits)
  | otherwise = Nothing
  where
    step acc c = acc * 16 + hexDigitValue c

isLowerHexDigit :: Char -> Bool
isLowerHexDigit c = ('0' <= c && c <= '9') || ('a' <= c && c <= 'f')

-- | The trailing branch is unreachable: 'hexBitsValue' admits only
-- 'isLowerHexDigit' characters before folding.
hexDigitValue :: Char -> Integer
hexDigitValue c
  | '0' <= c && c <= '9' = toInteger (ord c - ord '0')
  | 'a' <= c && c <= 'f' = toInteger (ord c - ord 'a' + 10)
  | otherwise = 0

-- | Unsigned 64-bit pattern as the signed word the linker reads back
-- through @Long.parseLong@ on the decimal spelling: values at or
-- above @2^63@ wrap by subtracting @2^64@, exactly the bit pattern.
signed64 :: Integer -> Integer
signed64 n
  | n >= 2 ^ (63 :: Int) = n - 2 ^ (64 :: Int)
  | otherwise = n

-- Match ghcjvm.rts.UnitPaths.modulePrefix, including versioned units.
moduleOwner :: String -> String -> Either String String
moduleOwner unit name
  | null unit || any (\c -> c < ' ' || c > '~') unit = Left "production-rts: bad unit"
  | null name || ".." `isInfixOf` name || any invalid name || take 1 name == "." || take 1 (reverse name) == "." =
      Left "production-rts: bad module"
  | otherwise = Right ("hs/" ++ concatMap escape unit ++ "/" ++ map slash name)
  where
    invalid c = not (isAscii c && (isAlphaNum c || c `elem` "._'"))
    escape 'z' = "zz"
    escape '.' = "zi"
    escape c | isAlphaNum c || c `elem` "_-" = [c]
             | otherwise = "zx" ++ showHex (ord c) ""
    slash '.' = '/'
    slash c = c
