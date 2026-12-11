-- SPDX-License-Identifier: Apache-2.0
-- | ECMA-335 signature-blob encoding and decoding over 'CilAst' types.
--
-- Covers ECMA-335 II.23.2 (compressed integers, @Type@,
-- @MethodDefSig@/@MethodRefSig@, @FieldSig@, @PropertySig@,
-- @LocalVarSig@) plus the custom-attribute blob shape used for the
-- assembly-level attribute (II.23.3: @0x0001@ prolog, @SerString@,
-- @NumNamed@) and the UTF-8/UTF-16LE text encodings needed for the
-- @#Strings@ and @#US@ heaps.
--
-- 'CilTypeRef' values resolve to metadata-table coded indexes through
-- a caller-supplied 'TypeRefResolver'; 'decodeTypeSig' inverts the
-- mapping through a caller-supplied 'TypeRefUnresolver', so
-- @decode . encode == id@ holds for every matching resolver pair.
-- The writer ('CilDllWriter') builds both sides from one table
-- assignment, which makes its blobs round-trip by construction.
module CilBlobSig
  ( encodeCompressedUInt
  , decodeCompressedUInt
  , encodeCompressedInt
  , decodeCompressedInt
  , TypeDefOrRef (..)
  , encodeTypeDefOrRef
  , decodeTypeDefOrRef
  , maxTypeSigDepth
  , decodeTypeSigExact
  , checkCanonicalCompressedUInt
  , ResolutionScope (..)
  , encodeResolutionScope
  , decodeResolutionScope
  , MemberRefParent (..)
  , encodeMemberRefParent
  , decodeMemberRefParent
  , maxSigCount
  , encodeSigCount
  , TypeRefResolver
  , TypeRefUnresolver
  , encodeTypeSig
  , decodeTypeSig
  , encodeMethodDefSig
  , decodeMethodDefSig
  , encodeMethodRefSig
  , decodeMethodRefSig
  , encodeFieldSig
  , decodeFieldSig
  , encodePropertySig
  , decodePropertySig
  , encodeLocalVarSig
  , decodeLocalVarSig
  , encodeCustomAttributeString
  , encodeCustomAttributeTypeArray
  , encodeUtf8
  , encodeUtf16LE
  , concatBlobsB7
  , spliceBytesB7
  , encodeTypeSigListB7
  , encodeUtf8B7
  , encodeUtf16LEB7
  , dedupBlobsB3
  , canonicalBlobsB3
  , blobSavingsB3
  , verifyTypeSigRoundtrip
  , verifyMethodSigRoundtrip
  , verifyFieldSigRoundtrip
  , verifyLocalSigRoundtrip
  , verifyPropertySigRoundtrip
  ) where

import CilAst
  ( CilLocal (..)
  , CilType (..)
  , CilTypeRef (..)
  )
import Data.Bits ((.&.), (.|.), shiftL, shiftR)
import Data.Char (ord)
import Data.Int (Int32)
import Data.List (sort)
import Data.Word (Word8, Word32)
import qualified Data.Set as Set

-- ------------------------------------------------- compressed integers

-- | ECMA-335 II.23.2 compressed unsigned integer: 1 byte for values
-- @<= 0x7F@, 2 bytes for @<= 0x3FFF@, 4 bytes for @<= 0x1FFFFFFF@.
-- Larger values use a 5-byte @0xFF@-prefixed little-endian form
-- (writer extension: II.23.2 only defines the 29-bit range).
encodeCompressedUInt :: Word32 -> [Word8]
encodeCompressedUInt v
  | v <= 0x7F = [fromIntegral v]
  | v <= 0x3FFF =
      [ 0x80 .|. fromIntegral (v `shiftR` 8)
      , fromIntegral (v .&. 0xFF)
      ]
  | v <= 0x1FFFFFFF =
      [ 0xC0 .|. fromIntegral (v `shiftR` 24)
      , fromIntegral ((v `shiftR` 16) .&. 0xFF)
      , fromIntegral ((v `shiftR` 8) .&. 0xFF)
      , fromIntegral (v .&. 0xFF)
      ]
  | otherwise = 0xFF : word32LE v

-- | Decode II.23.2 compressed unsigned integer, returning the value
-- and the unconsumed tail. Only the canonical (minimal) encoding is
-- accepted: a 2-byte form below @0x80@, a 4-byte form below
-- @0x4000@, or a 5-byte form at or below @0x1FFFFFFF@ is
-- non-canonical and refuses fail-closed, matching the byte-exact
-- canonical re-encode 'PeCliVerifier' requires of signature blobs.
decodeCompressedUInt :: [Word8] -> Either String (Word32, [Word8])
decodeCompressedUInt bytes = case bytes of
  [] -> Left "blob: truncated compressed integer"
  (b0 : rest)
    | b0 .&. 0x80 == 0 -> Right (fromIntegral b0, rest)
    | b0 .&. 0xC0 == 0x80 -> case rest of
        (b1 : rest1) ->
          let v = (fromIntegral (b0 .&. 0x3F) `shiftL` 8)
                .|. fromIntegral b1
          in if v <= 0x7F
            then Left "blob: non-canonical compressed integer"
            else Right (v, rest1)
        [] -> Left "blob: truncated 2-byte compressed integer"
    | b0 .&. 0xE0 == 0xC0 -> case rest of
        (b1 : b2 : b3 : rest3) ->
          let v = (fromIntegral (b0 .&. 0x1F) `shiftL` 24)
                .|. (fromIntegral b1 `shiftL` 16)
                .|. (fromIntegral b2 `shiftL` 8)
                .|. fromIntegral b3
          in if v <= 0x3FFF
            then Left "blob: non-canonical compressed integer"
            else Right (v, rest3)
        _ -> Left "blob: truncated 4-byte compressed integer"
    | b0 == 0xFF -> case rest of
        (b1 : b2 : b3 : b4 : rest4) ->
          let v = fromIntegral b1
                .|. (fromIntegral b2 `shiftL` 8)
                .|. (fromIntegral b3 `shiftL` 16)
                .|. (fromIntegral b4 `shiftL` 24)
          in if v <= 0x1FFFFFFF
            then Left "blob: non-canonical compressed integer"
            else Right (v, rest4)
        _ -> Left "blob: truncated 5-byte compressed integer"
    | otherwise -> Left "blob: invalid compressed integer prefix"

-- | ECMA-335 II.23.2 compressed signed integer: 1 byte for
-- @-64..63@, 2 bytes for @-8192..8191@, 4 bytes for
-- @-2^28..2^28-1@. Values outside the 29-bit range refuse.
encodeCompressedInt :: Int32 -> Either String [Word8]
encodeCompressedInt v
  | -64 <= v && v <= 63 = Right [fromIntegral (v .&. 0x7F)]
  | -8192 <= v && v <= 8191 =
      let w = v .&. 0x3FFF
      in Right [ 0x80 .|. fromIntegral (w `shiftR` 8)
               , fromIntegral (w .&. 0xFF)
               ]
  | -0x10000000 <= v && v <= 0x0FFFFFFF =
      let w = v .&. 0x1FFFFFFF
      in Right [ 0xC0 .|. fromIntegral (w `shiftR` 24)
               , fromIntegral ((w `shiftR` 16) .&. 0xFF)
               , fromIntegral ((w `shiftR` 8) .&. 0xFF)
               , fromIntegral (w .&. 0xFF)
               ]
  | otherwise = Left "blob: signed integer out of compressible range"

-- | Decode II.23.2 compressed signed integer. Non-canonical signed
-- forms (a 2-byte value in @-64..63@ or a 4-byte value in
-- @-8192..8191@) refuse fail-closed, as for 'decodeCompressedUInt'.
decodeCompressedInt :: [Word8] -> Either String (Int32, [Word8])
decodeCompressedInt bytes = case bytes of
  [] -> Left "blob: truncated compressed integer"
  (b0 : rest)
    | b0 .&. 0x80 == 0 ->
        let w = fromIntegral b0 :: Int32
        in Right (if b0 .&. 0x40 /= 0 then w - 0x80 else w, rest)
    | b0 .&. 0xC0 == 0x80 -> case rest of
        (b1 : rest1) ->
          let w = (fromIntegral (b0 .&. 0x3F) `shiftL` 8)
                .|. fromIntegral b1 :: Int32
              s = if w .&. 0x2000 /= 0 then w - 0x4000 else w
          in if -64 <= s && s <= 63
            then Left "blob: non-canonical compressed integer"
            else Right (s, rest1)
        [] -> Left "blob: truncated 2-byte compressed integer"
    | b0 .&. 0xE0 == 0xC0 -> case rest of
        (b1 : b2 : b3 : rest3) ->
          let w = (fromIntegral (b0 .&. 0x1F) `shiftL` 24)
                .|. (fromIntegral b1 `shiftL` 16)
                .|. (fromIntegral b2 `shiftL` 8)
                .|. fromIntegral b3 :: Int32
              s = if w .&. 0x10000000 /= 0 then w - 0x20000000 else w
          in if -8192 <= s && s <= 8191
            then Left "blob: non-canonical compressed integer"
            else Right (s, rest3)
        _ -> Left "blob: truncated 4-byte compressed integer"
    | otherwise -> Left "blob: invalid compressed integer prefix"

-- ------------------------------------------------------- coded indexes

-- | ECMA-335 II.24.2.6 @TypeDefOrRef@ coded index (2-bit tag):
-- @TypeDef@ = 0, @TypeRef@ = 1, @TypeSpec@ = 2. Arguments are 1-based
-- row indexes; row 0 is reserved for nil (never encoded here).
data TypeDefOrRef
  = TDORTypeDef Word32
  | TDORTypeRef Word32
  | TDORTypeSpec Word32
  deriving (Eq, Ord, Show)

-- | Largest encodable signature count under ECMA-335 II.23.2: counts
-- and coded indexes ride compressed UInt, whose 4-byte form tops at
-- @0x1FFFFFFF@. Larger values would need the 5-byte writer extension
-- that 'PeCliVerifier' refuses, so they fail closed here.
maxSigCount :: Word32
maxSigCount = 0x1FFFFFFF

-- | Encode a signature count (parameter count, generic arity, local
-- count, coded index, @MVAR@ number) fail-closed.
encodeSigCount :: Word32 -> Either String [Word8]
encodeSigCount n
  | n > maxSigCount =
      Left "blob: signature count exceeds 29-bit compressed range"
  | otherwise = Right (encodeCompressedUInt n)

-- | Fail closed on a decoded count wider than 'maxSigCount'. Every
-- encoder routes signature counts through 'encodeSigCount', so a
-- wider value arrived via the non-standard 5-byte
-- 'encodeCompressedUInt' extension (which 'decodeCompressedUInt'
-- still accepts for heap lengths) and is corrupt input in signature
-- position.
checkSigCount :: Word32 -> Either String ()
checkSigCount n
  | n > maxSigCount =
      Left "blob: signature count exceeds 29-bit compressed range"
  | otherwise = Right ()

-- | Fail closed on a decoded @TypeDefOrRef@ coded index wider than
-- 'maxSigCount'. Coded indexes ride the same compressed-UInt channel
-- as counts (II.24.2.6), so a value above the 29-bit range arrived
-- via the non-standard 5-byte extension and is corrupt in signature
-- position even when the caller's unresolver would accept the row.
checkCodedCount :: Word32 -> Either String ()
checkCodedCount n
  | n > maxSigCount =
      Left "blob: TypeDefOrRef coded index exceeds 29-bit compressed range"
  | otherwise = Right ()

-- | Day-1 method calling conventions: ECMA-335 II.23.2.1 @DEFAULT@
-- (@0x00@) with optional @HASTHIS@ (@0x20@) and @GENERIC@ (@0x10@).
-- Anything else (@VARARG@, @EXPLICITTHIS@, @FIELD@, native calling
-- conventions, ...) is outside the emitted shape and refuses
-- fail-closed instead of decoding under the wrong convention.
checkMethodCallConv :: Word8 -> Either String ()
checkMethodCallConv conv
  | conv == 0x00 || conv == 0x10 || conv == 0x20 || conv == 0x30 =
      Right ()
  | otherwise = Left "blob: unsupported method calling convention"

-- | A set @GENERIC@ bit with a zero arity is corrupt: the encoder
-- sets @GENERIC@ if and only if the arity is positive. An arity above
-- 'maxSigCount' is likewise corrupt (see 'checkSigCount').
checkGenericArity :: Bool -> Word32 -> Either String ()
checkGenericArity genericBit arity
  | genericBit && arity == 0 =
      Left "blob: GENERIC method signature needs a positive arity"
  | arity > maxSigCount =
      Left "blob: signature count exceeds 29-bit compressed range"
  | otherwise = Right ()

-- | Pack a 'TypeDefOrRef' into its coded-index value
-- (@rowIndex << 2 | tag@). Row 0 refuses, as does any coded value
-- that would exceed the 29-bit compressed range.
encodeTypeDefOrRef :: TypeDefOrRef -> Either String Word32
encodeTypeDefOrRef tdor = case tdor of
  TDORTypeDef r -> pack 0 r
  TDORTypeRef r -> pack 1 r
  TDORTypeSpec r -> pack 2 r
  where
    pack :: Word32 -> Word32 -> Either String Word32
    pack tag row
      | row == 0 = Left "blob: nil TypeDefOrRef cannot be encoded"
      | row > (maxSigCount `shiftR` 2) =
          Left "blob: TypeDefOrRef coded index exceeds 29-bit compressed range"
      | otherwise = Right coded
      where
        coded :: Word32
        coded = (row `shiftL` 2) .|. tag

-- | ECMA-335 II.24.2.6 @ResolutionScope@ coded index (2-bit tag):
-- @ModuleDef@ = 0, @ModuleRef@ = 1, @AssemblyRef@ = 2, @TypeRef@ = 3.
-- Cross-module @TypeRef@ rows carry an @AssemblyRef@ (or @ModuleRef@)
-- scope; the writer resolves the scope row through this encoding so
-- the tag assignment lives in exactly one place.
data ResolutionScope
  = RSModuleDef Word32
  | RSModuleRef Word32
  | RSAssemblyRef Word32
  | RSTypeRef Word32
  deriving (Eq, Ord, Show)

-- | ECMA-335 II.24.2.6 @MemberRefParent@ coded index (3-bit tag):
-- @TypeDef@ = 0, @TypeRef@ = 1, @ModuleRef@ = 2, @MethodDef@ = 3,
-- @TypeSpec@ = 4. Tags 5-7 are unassigned and refuse on decode.
data MemberRefParent
  = MRPTypeDef Word32
  | MRPTypeRef Word32
  | MRPModuleRef Word32
  | MRPMethodDef Word32
  | MRPTypeSpec Word32
  deriving (Eq, Ord, Show)

-- | Pack a coded index (@row << tagBits | tag@), fail-closed on the
-- nil row and on any coded value above the 29-bit compressed range
-- (see 'maxSigCount').
packCodedIndex :: String -> Int -> Word32 -> Word32 -> Either String Word32
packCodedIndex what tagBits tag row
  | row == 0 = Left (what ++ ": nil coded index cannot be encoded")
  | row > (maxSigCount `shiftR` tagBits) =
      Left (what ++ ": coded index exceeds 29-bit compressed range")
  | otherwise = Right coded
  where
    coded :: Word32
    coded = (row `shiftL` tagBits) .|. tag

-- | Fail closed on a coded index wider than 'maxSigCount'.
checkCodedRange :: String -> Word32 -> Either String ()
checkCodedRange what coded
  | coded > maxSigCount =
      Left (what ++ ": coded index exceeds 29-bit compressed range")
  | otherwise = Right ()

-- | Split a coded index into (tag, row), refusing a nil row.
splitCodedIndex
  :: String -> Int -> Word32 -> Either String (Word32, Word32)
splitCodedIndex what tagBits coded = do
  _ <- checkCodedRange what coded
  let tag = coded .&. ((1 `shiftL` tagBits) - 1)
      row = coded `shiftR` tagBits
  if row == 0
    then Left (what ++ ": nil coded index cannot be decoded")
    else Right (tag, row)

-- | Encode a @ResolutionScope@ coded index.
encodeResolutionScope :: ResolutionScope -> Either String Word32
encodeResolutionScope scope = case scope of
  RSModuleDef r -> packCodedIndex "ResolutionScope" 2 0 r
  RSModuleRef r -> packCodedIndex "ResolutionScope" 2 1 r
  RSAssemblyRef r -> packCodedIndex "ResolutionScope" 2 2 r
  RSTypeRef r -> packCodedIndex "ResolutionScope" 2 3 r

-- | Decode a @ResolutionScope@ coded index (every 2-bit tag valid).
decodeResolutionScope :: Word32 -> Either String ResolutionScope
decodeResolutionScope coded = do
  (tag, row) <- splitCodedIndex "ResolutionScope" 2 coded
  case tag of
    0 -> Right (RSModuleDef row)
    1 -> Right (RSModuleRef row)
    2 -> Right (RSAssemblyRef row)
    3 -> Right (RSTypeRef row)
    _ -> Left "ResolutionScope: unassigned coded-index tag"

-- | Encode a @MemberRefParent@ coded index.
encodeMemberRefParent :: MemberRefParent -> Either String Word32
encodeMemberRefParent parent = case parent of
  MRPTypeDef r -> packCodedIndex "MemberRefParent" 3 0 r
  MRPTypeRef r -> packCodedIndex "MemberRefParent" 3 1 r
  MRPModuleRef r -> packCodedIndex "MemberRefParent" 3 2 r
  MRPMethodDef r -> packCodedIndex "MemberRefParent" 3 3 r
  MRPTypeSpec r -> packCodedIndex "MemberRefParent" 3 4 r

-- | Decode a @MemberRefParent@ coded index; unassigned tags 5-7 and
-- nil or over-wide coded values refuse fail-closed.
decodeMemberRefParent :: Word32 -> Either String MemberRefParent
decodeMemberRefParent coded = do
  (tag, row) <- splitCodedIndex "MemberRefParent" 3 coded
  case tag of
    0 -> Right (MRPTypeDef row)
    1 -> Right (MRPTypeRef row)
    2 -> Right (MRPModuleRef row)
    3 -> Right (MRPMethodDef row)
    4 -> Right (MRPTypeSpec row)
    _ -> Left "MemberRefParent: unassigned coded-index tag"

-- | Maps a 'CilTypeRef' to its resolved coded index.
type TypeRefResolver = CilTypeRef -> Either String TypeDefOrRef

-- | Inverse of resolution, applied to a decoded 'TypeDefOrRef'.
type TypeRefUnresolver = TypeDefOrRef -> Either String CilTypeRef

-- ------------------------------------------------------------ type sigs

-- | Maximum @Type@ signature nesting depth (@SZARRAY@, @BYREF@, and
-- @GENERICINST@ argument nesting) accepted by the encoder and the
-- decoder. ECMA-335 does not bound nesting, but a hostile blob of
-- 10^6 nested @SZARRAY@ prefixes would otherwise drive the recursive
-- decoder (and the recursive encoder over a programmatically built
-- type) into unbounded stack growth before any byte is consumed
-- productively. 64 levels is far above every emitted shape (the
-- writer nests at most a handful of levels) and keeps both
-- traversals' stack bounded; flat parameter lists do not count
-- against it because each parameter restarts at depth zero.
maxTypeSigDepth :: Int
maxTypeSigDepth = 64

-- | Fail closed when a signature traversal has nested beyond
-- 'maxTypeSigDepth'.
checkTypeSigDepth :: Int -> Either String ()
checkTypeSigDepth depth
  | depth > maxTypeSigDepth =
      Left "blob: type signature nesting exceeds maximum depth"
  | otherwise = Right ()

-- | Fail closed on a @SZARRAY@ element type that cannot appear in
-- value position (ECMA-335 II.23.2.12): @VOID@ is the absence of a
-- type, so an array of @VOID@ is corrupt input, never an empty
-- array. The encoder and decoder share this gate, so a blob the
-- encoder refuses can never arrive through the decoder either.
checkSzArrayElem :: CilType -> Either String ()
checkSzArrayElem TVoid =
  Left "blob: SZARRAY of VOID is not a valid type signature"
checkSzArrayElem _otherElem = Right ()

-- | Fail closed on a @BYREF@ pointee that cannot appear in value
-- position (ECMA-335 II.23.2.12): @BYREF@ to @VOID@ takes the
-- address of nothing, and a nested @BYREF@ (a managed pointer to a
-- managed pointer) is not a CLI type. Shared by the encoder and
-- the decoder so the accepted @Type@ language stays identical in
-- both directions.
checkByRefPointee :: CilType -> Either String ()
checkByRefPointee TVoid =
  Left "blob: BYREF to VOID is not a valid type signature"
checkByRefPointee (TByRef _nested) =
  Left "blob: BYREF to BYREF is not a valid type signature"
checkByRefPointee _otherPointee = Right ()

-- | ECMA-335 II.23.2.12 @Type@ signature (@ELEMENT_TYPE_*@ codes).
encodeTypeSig :: TypeRefResolver -> CilType -> Either String [Word8]
encodeTypeSig resolve ty = encodeTypeSigAt resolve 0 ty

-- | Depth-counted @Type@ encoder: nested element types advance the
-- depth by one per level, so at most 'maxTypeSigDepth' nested
-- @SZARRAY@\/@BYREF@\/@GENERICINST@ levels encode.
encodeTypeSigAt :: TypeRefResolver -> Int -> CilType -> Either String [Word8]
encodeTypeSigAt resolve depth ty = do
  _ <- checkTypeSigDepth depth
  case ty of
    TVoid -> Right [0x01]
    TBool -> Right [0x02]
    TChar -> Right [0x03]
    TUInt8 -> Right [0x05]
    TInt32 -> Right [0x08]
    TInt64 -> Right [0x0A]
    -- ECMA-335 II.23.1.16 @ELEMENT_TYPE_I@: the delegate
    -- @.ctor(object, native int)@ second parameter.
    TNativeInt -> Right [0x18]
    TFloat32 -> Right [0x0C]
    TFloat64 -> Right [0x0D]
    TString -> Right [0x0E]
    -- ECMA-335 II.23.1.16: @FNPTR@ is 0x1B, @OBJECT@ is 0x1C,
    -- @SZARRAY@ is 0x1D.
    TObject -> Right [0x1C]
    TClass ref -> do
      coded <- resolve ref >>= encodeTypeDefOrRef
      countBytes <- encodeSigCount coded
      Right (0x12 : countBytes)
    TValueType ref -> do
      coded <- resolve ref >>= encodeTypeDefOrRef
      countBytes <- encodeSigCount coded
      Right (0x11 : countBytes)
    TSzArray elemTy -> do
      _ <- checkSzArrayElem elemTy
      (0x1D :) <$> encodeTypeSigAt resolve (depth + 1) elemTy
    -- ECMA-335 II.23.2.12 @ELEMENT_TYPE_BYREF@ is 0x10, followed by
    -- the pointed-to @Type@.
    TByRef pointeeTy -> do
      _ <- checkByRefPointee pointeeTy
      (0x10 :) <$> encodeTypeSigAt resolve (depth + 1) pointeeTy
    TGenericInst headTy args -> case headTy of
      TClass _ -> genericInst 0x12
      TValueType _ -> genericInst 0x11
      _ -> Left "blob: GENERICINST head must be class or valuetype"
      where
        genericInst :: Word8 -> Either String [Word8]
        genericInst code = do
          _ <- checkArgs
          _ <- checkCount
          headBytes <- encodeTypeSigAt resolve (depth + 1) headTy
          argDiff <- encodeTypeSigListAt resolve (depth + 1) args
          countBytes <- encodeSigCount (fromIntegral (length args))
          case headBytes of
            (_ : codedBytes) -> Right
              ([0x15, code] ++ codedBytes ++ countBytes ++ argDiff [])
            [] -> Left "blob: empty generic head encoding"
        checkCount :: Either String ()
        checkCount
          | fromIntegral (length args) > maxSigCount =
              Left "blob: signature count exceeds 29-bit compressed range"
          | otherwise = Right ()
    TMVar idx -> do
      idxBytes <- encodeSigCount idx
      Right (0x1E : idxBytes)
  where
    checkArgs :: Either String ()
    checkArgs = case ty of
      TGenericInst _ args
        | null args -> Left "blob: GENERICINST needs at least one argument"
        | otherwise -> Right ()
      _ -> Right ()

-- | Decode a @Type@ signature, returning the type and the tail.
decodeTypeSig
  :: TypeRefUnresolver -> [Word8] -> Either String (CilType, [Word8])
decodeTypeSig unresolve bytes = decodeTypeSigAt unresolve 0 bytes

-- | Depth-counted @Type@ decoder (see 'maxTypeSigDepth'): nested
-- element types advance the depth by one per level, so a blob with
-- more than 'maxTypeSigDepth' nested @SZARRAY@\/@BYREF@\/
-- @GENERICINST@ levels refuses fail-closed instead of recursing
-- without bound on hostile input.
decodeTypeSigAt
  :: TypeRefUnresolver -> Int -> [Word8] -> Either String (CilType, [Word8])
decodeTypeSigAt unresolve depth bytes = case bytes of
  [] -> Left "blob: truncated type signature"
  (code : rest)
    | depth > maxTypeSigDepth ->
        Left "blob: type signature nesting exceeds maximum depth"
    | otherwise -> case code of
    0x01 -> Right (TVoid, rest)
    0x02 -> Right (TBool, rest)
    0x03 -> Right (TChar, rest)
    0x05 -> Right (TUInt8, rest)
    0x08 -> Right (TInt32, rest)
    0x0A -> Right (TInt64, rest)
    0x18 -> Right (TNativeInt, rest)
    0x0C -> Right (TFloat32, rest)
    0x0D -> Right (TFloat64, rest)
    0x0E -> Right (TString, rest)
    0x1C -> Right (TObject, rest)
    0x11 -> classOrValue TValueType rest
    0x12 -> classOrValue TClass rest
    0x1D -> do
      (elemTy, rest1) <- decodeTypeSigAt unresolve (depth + 1) rest
      _ <- checkSzArrayElem elemTy
      Right (TSzArray elemTy, rest1)
    0x10 -> do
      (pointeeTy, rest1) <- decodeTypeSigAt unresolve (depth + 1) rest
      _ <- checkByRefPointee pointeeTy
      Right (TByRef pointeeTy, rest1)
    0x15 -> case rest of
      (code2 : rest2) | code2 == 0x11 || code2 == 0x12 -> do
        (coded, rest3) <- decodeCompressedUInt rest2
        _ <- checkCodedCount coded
        (count, rest4) <- decodeCompressedUInt rest3
        -- Fail closed on the degenerate instantiation: the encoder
        -- refuses empty argument lists, so a zero-count blob is
        -- corrupt input, never an empty instantiation. Counts above
        -- 'maxSigCount' are likewise corrupt (see 'checkSigCount').
        _ <- checkSigCount count
        (headTy, args, rest5) <- if count == 0
          then Left "blob: GENERICINST needs at least one argument"
          else genericArgs code2 coded (fromIntegral count) rest4
        Right (TGenericInst headTy args, rest5)
      _ -> Left "blob: GENERICINST needs CLASS or VALUETYPE head"
    0x1E -> do
      (idx, rest1) <- decodeCompressedUInt rest
      _ <- checkSigCount idx
      Right (TMVar idx, rest1)
    _ -> Left "blob: unsupported ELEMENT_TYPE code"
  where
    classOrValue
      :: (CilTypeRef -> CilType) -> [Word8]
      -> Either String (CilType, [Word8])
    classOrValue con restBytes = do
      (coded, rest1) <- decodeCompressedUInt restBytes
      -- Coded indexes ride the same compressed-UInt channel as counts:
      -- a value above 'maxSigCount' arrived via the non-standard 5-byte
      -- extension and is corrupt in signature position (see
      -- 'checkSigCount').
      _ <- checkCodedCount coded
      tdor <- splitTypeDefOrRef coded
      ref <- unresolve tdor
      Right (con ref, rest1)
    genericArgs
      :: Word8 -> Word32 -> Int -> [Word8]
      -> Either String (CilType, [CilType], [Word8])
    genericArgs code2 coded count restBytes = do
      tdor <- splitTypeDefOrRef coded
      ref <- unresolve tdor
      let headTy = if code2 == 0x12 then TClass ref else TValueType ref
      (args, restFinal) <- decodeTypesAt (depth + 1) count restBytes
      Right (headTy, args, restFinal)
    -- Flat argument lists decode in one iterative accumulator pass:
    -- the count can be as large as the blob itself, and a recursive
    -- descent would grow the stack with the argument count.
    decodeTypesAt
      :: Int -> Int -> [Word8] -> Either String ([CilType], [Word8])
    decodeTypesAt argDepth count restBytes =
      go count restBytes []
      where
        go :: Int -> [Word8] -> [CilType] -> Either String ([CilType], [Word8])
        go 0 restTail acc = Right (reverse acc, restTail)
        go n restTail acc = do
          (ty, rest1) <- decodeTypeSigAt unresolve argDepth restTail
          go (n - 1) rest1 (ty : acc)

-- | Decode exactly one @Type@ signature and refuse any trailing
-- bytes: the exact-consumption gate verifiers apply to a standalone
-- signature blob (a method-signature tail is decoded by its own
-- composite decoder first, never by this entry point).
decodeTypeSigExact
  :: TypeRefUnresolver -> [Word8] -> Either String CilType
decodeTypeSigExact unresolve bytes = do
  (ty, tailBytes) <- decodeTypeSig unresolve bytes
  if null tailBytes
    then Right ty
    else Left "blob: trailing bytes after type signature"

-- | Decode a flat list of @Type@ signatures in one iterative
-- accumulator pass. The count can be as large as the blob itself;
-- each element restarts at nesting depth zero, so flat parameter
-- lists never count against 'maxTypeSigDepth'.
decodeTypeList
  :: TypeRefUnresolver -> Int -> [Word8] -> Either String ([CilType], [Word8])
decodeTypeList unresolve count restBytes = go count restBytes []
  where
    go :: Int -> [Word8] -> [CilType] -> Either String ([CilType], [Word8])
    go 0 restTail acc = Right (reverse acc, restTail)
    go n restTail acc = do
      (ty, rest1) <- decodeTypeSig unresolve restTail
      go (n - 1) rest1 (ty : acc)

-- | Decode a compressed unsigned integer in signature position and
-- prove its encoding is the canonical minimal ECMA-335 form by
-- re-encoding: the bytes consumed by 'decodeCompressedUInt' must be
-- exactly @encodeCompressedUInt v@, and @v@ must fit the 29-bit
-- range ('maxSigCount'). 'decodeCompressedUInt' already refuses
-- non-canonical forms; this gate additionally pins the consumed
-- prefix so a future decoder change cannot silently widen the
-- accepted encoding language, and refuses the 5-byte writer
-- extension outright: a value above @0x1FFFFFFF@ is canonical as a
-- heap length but corrupt wherever a signature count or coded
-- index is expected, so this signature-position gate fails closed
-- on it instead of round-tripping it through the extension.
checkCanonicalCompressedUInt :: [Word8] -> Either String Word32
checkCanonicalCompressedUInt bytes = do
  (v, tailBytes) <- decodeCompressedUInt bytes
  let consumed = take (length bytes - length tailBytes) bytes
  if encodeCompressedUInt v /= consumed
    then Left "blob: non-canonical compressed integer encoding"
    else if v > maxSigCount
      then Left "blob: signature count exceeds 29-bit compressed range"
      else Right v

-- | Split a coded @TypeDefOrRef@ value into table and row, refusing
-- coded values wider than the 29-bit compressed range (see
-- 'checkCodedCount') and nil rows fail-closed.
splitTypeDefOrRef :: Word32 -> Either String TypeDefOrRef
splitTypeDefOrRef coded = do
  _ <- checkCodedCount coded
  case coded .&. 0x03 of
    0 -> nonNil TDORTypeDef
    1 -> nonNil TDORTypeRef
    2 -> nonNil TDORTypeSpec
    _ -> Left "blob: invalid TypeDefOrRef tag"
  where
    nonNil :: (Word32 -> TypeDefOrRef) -> Either String TypeDefOrRef
    nonNil con =
      let row = coded `shiftR` 2
      in if row == 0
        then Left "blob: nil TypeDefOrRef in signature"
        else Right (con row)

-- | Decode a packed @TypeDefOrRef@ coded index, the exact inverse of
-- 'encodeTypeDefOrRef': nil rows, the unassigned tag 3, and coded
-- values wider than the 29-bit compressed range refuse fail-closed.
decodeTypeDefOrRef :: Word32 -> Either String TypeDefOrRef
decodeTypeDefOrRef = splitTypeDefOrRef

-- ---------------------------------------------------------- method sigs

-- | ECMA-335 II.23.2.1 @MethodDefSig@: calling convention
-- (@DEFAULT@ 0x00, @HASTHIS@ 0x20, @GENERIC@ 0x10), generic arity,
-- parameter count, return type, parameter types.
encodeMethodDefSig
  :: TypeRefResolver -> Bool -> Word32 -> CilType -> [CilType]
  -> Either String [Word8]
encodeMethodDefSig resolve hasThis genArity ret params = do
  _ <- checkCounts
  let convByte = (if hasThis then 0x20 else 0x00)
        .|. (if genArity > 0 then 0x10 else 0x00)
  genBytes <- if genArity > 0 then encodeSigCount genArity else Right []
  countBytes <- encodeSigCount (fromIntegral (length params))
  retBytes <- encodeTypeSig resolve ret
  paramDiff <- encodeTypeSigListB7 resolve params
  Right ([convByte] ++ genBytes ++ countBytes ++ retBytes ++ paramDiff [])
  where
    checkCounts :: Either String ()
    checkCounts
      | genArity > maxSigCount =
          Left "blob: signature count exceeds 29-bit compressed range"
      | fromIntegral (length params) > maxSigCount =
          Left "blob: signature count exceeds 29-bit compressed range"
      | otherwise = Right ()

-- | Decode a @MethodDefSig@: @(hasThis, genericArity, return, params,
-- tail)@.
decodeMethodDefSig
  :: TypeRefUnresolver -> [Word8]
  -> Either String (Bool, Word32, CilType, [CilType], [Word8])
decodeMethodDefSig unresolve bytes = case bytes of
  [] -> Left "blob: truncated method signature"
  (conv : rest0) -> do
    _ <- checkMethodCallConv conv
    (genArity, rest1) <-
      if conv .&. 0x10 /= 0
        then decodeCompressedUInt rest0
        else Right (0, rest0)
    _ <- checkGenericArity (conv .&. 0x10 /= 0) genArity
    (count, rest2) <- decodeCompressedUInt rest1
    _ <- checkSigCount count
    (ret, rest3) <- decodeTypeSig unresolve rest2
    (params, rest4) <- decodeParams (fromIntegral count) rest3
    Right (conv .&. 0x20 /= 0, genArity, ret, params, rest4)
  where
    decodeParams :: Int -> [Word8] -> Either String ([CilType], [Word8])
    decodeParams = decodeTypeList unresolve

-- | ECMA-335 II.23.2.2 @MethodRefSig@ for an open generic method
-- reference: @GENERIC@ (0x10) plus arity, then the @MethodDefSig@
-- shape with @MVAR@ placeholders.
encodeMethodRefSig
  :: TypeRefResolver -> Bool -> Word32 -> CilType -> [CilType]
  -> Either String [Word8]
encodeMethodRefSig = encodeMethodDefSig

-- | Decode a @MethodRefSig@ (same shape as @MethodDefSig@).
decodeMethodRefSig
  :: TypeRefUnresolver -> [Word8]
  -> Either String (Bool, Word32, CilType, [CilType], [Word8])
decodeMethodRefSig = decodeMethodDefSig

-- ------------------------------------------------------- field/property

-- | ECMA-335 II.23.2.4 @FieldSig@: @FIELD@ (0x06) plus the type.
encodeFieldSig :: TypeRefResolver -> CilType -> Either String [Word8]
encodeFieldSig resolve ty = (0x06 :) <$> encodeTypeSig resolve ty

-- | Decode a @FieldSig@.
decodeFieldSig
  :: TypeRefUnresolver -> [Word8] -> Either String (CilType, [Word8])
decodeFieldSig unresolve bytes = case bytes of
  (0x06 : rest) -> decodeTypeSig unresolve rest
  _ -> Left "blob: FieldSig must start with FIELD (0x06)"

-- | ECMA-335 II.23.2.5 @PropertySig@: @PROPERTY@ (0x08, plus
-- @HASTHIS@), parameter count, return type, parameter types.
encodePropertySig
  :: TypeRefResolver -> Bool -> CilType -> [CilType]
  -> Either String [Word8]
encodePropertySig resolve hasThis ret params = do
  _ <- checkCounts
  countBytes <- encodeSigCount (fromIntegral (length params))
  retBytes <- encodeTypeSig resolve ret
  paramDiff <- encodeTypeSigListB7 resolve params
  Right ([0x08 .|. (if hasThis then 0x20 else 0x00)]
    ++ countBytes ++ retBytes ++ paramDiff [])
  where
    checkCounts :: Either String ()
    checkCounts
      | fromIntegral (length params) > maxSigCount =
          Left "blob: signature count exceeds 29-bit compressed range"
      | otherwise = Right ()

-- | Decode a @PropertySig@: @(hasThis, return, params, tail)@.
decodePropertySig
  :: TypeRefUnresolver -> [Word8]
  -> Either String (Bool, CilType, [CilType], [Word8])
decodePropertySig unresolve bytes = case bytes of
  (tag : rest0)
    | tag == 0x08 || tag == 0x28 -> do
        (count, rest1) <- decodeCompressedUInt rest0
        _ <- checkSigCount count
        (ret, rest2) <- decodeTypeSig unresolve rest1
        (params, rest3) <- decodeParams (fromIntegral count) rest2
        Right (tag .&. 0x20 /= 0, ret, params, rest3)
  _ -> Left "blob: PropertySig must start with PROPERTY (0x08)"
  where
    decodeParams :: Int -> [Word8] -> Either String ([CilType], [Word8])
    decodeParams = decodeTypeList unresolve

-- -------------------------------------------------------------- locals

-- | ECMA-335 II.23.2.6 @LocalVarSig@: @LOCAL_SIG@ (0x07), count,
-- then each local type with the @PINNED@ (0x45) prefix when pinned.
encodeLocalVarSig
  :: TypeRefResolver -> [CilLocal] -> Either String [Word8]
encodeLocalVarSig resolve locals = do
  _ <- checkCounts
  partDiff <- concatBlobsB7 <$> mapM encodeLocal locals
  countBytes <- encodeSigCount (fromIntegral (length locals))
  Right ([0x07] ++ countBytes ++ partDiff [])
  where
    checkCounts :: Either String ()
    checkCounts
      | fromIntegral (length locals) > maxSigCount =
          Left "blob: signature count exceeds 29-bit compressed range"
      | otherwise = Right ()
    encodeLocal :: CilLocal -> Either String [Word8]
    encodeLocal loc = do
      tyBytes <- encodeTypeSig resolve (locType loc)
      Right ((if locPinned loc then [0x45] else []) ++ tyBytes)

-- | Decode a @LocalVarSig@.
decodeLocalVarSig
  :: TypeRefUnresolver -> [Word8] -> Either String ([CilLocal], [Word8])
decodeLocalVarSig unresolve bytes = case bytes of
  (0x07 : rest0) -> do
    (count, rest1) <- decodeCompressedUInt rest0
    _ <- checkSigCount count
    decodeLocals (fromIntegral count) rest1
  _ -> Left "blob: LocalVarSig must start with LOCAL_SIG (0x07)"
  where
    -- Iterative accumulator pass: the local count can be as large
    -- as the blob itself, so flat locals must not grow the stack.
    decodeLocals :: Int -> [Word8] -> Either String ([CilLocal], [Word8])
    decodeLocals count restBytes = go count restBytes []
      where
        go :: Int -> [Word8] -> [CilLocal] -> Either String ([CilLocal], [Word8])
        go 0 restTail acc = Right (reverse acc, restTail)
        go n restTail acc = case restTail of
          (0x45 : rest1) -> do
            (ty, rest2) <- decodeTypeSig unresolve rest1
            go (n - 1) rest2 (CilLocal ty True : acc)
          _ -> do
            (ty, rest1) <- decodeTypeSig unresolve restTail
            go (n - 1) rest1 (CilLocal ty False : acc)

-- ----------------------------------------------------- custom attributes

-- | Custom-attribute blob (ECMA-335 II.23.3) for a single-string
-- constructor such as @AssemblyTitleAttribute(string)@: @0x0001@
-- prolog, @SerString@, @NumNamed = 0@.
encodeCustomAttributeString :: String -> [Word8]
encodeCustomAttributeString title =
  spliceBytesB7 [0x01, 0x00] (serString title) [0x00, 0x00]
  where
    serString :: String -> [Word8]
    serString s =
      let bs = encodeUtf8 s
      in spliceBytesB7
        (encodeCompressedUInt (fromIntegral (length bs))) bs []

-- | Custom-attribute blob (ECMA-335 II.23.3) for a constructor taking a
-- single @System.Type[]@ fixed argument (such as
-- @UnmanagedCallersOnlyAttribute(Type[])@): @0x0001@ prolog, the
-- element count as a 4-byte little-endian unsigned integer, one
-- @SerString@ per assembly-qualified type name, @NumNamed = 0@.
encodeCustomAttributeTypeArray :: [String] -> [Word8]
encodeCustomAttributeTypeArray typeNames =
  spliceBytesB7 [0x01, 0x00] middle [0x00, 0x00]
  where
    middle =
      concatBlobsB7 (u32le (length typeNames) : map serString typeNames) []
    u32le :: Int -> [Word8]
    u32le n =
      [ fromIntegral n
      , fromIntegral (n `shiftR` 8)
      , fromIntegral (n `shiftR` 16)
      , fromIntegral (n `shiftR` 24)
      ]
    serString :: String -> [Word8]
    serString s =
      let bs = encodeUtf8 s
      in spliceBytesB7
        (encodeCompressedUInt (fromIntegral (length bs))) bs []

-- ---------------------------------------------------------- text codecs

-- | Encode a 'String' as UTF-8 bytes (for the @#Strings@ heap and
-- @SerString@ values). Lone surrogate code points have no valid
-- UTF-8 encoding (the former 3-byte CESU-8 form is rejected by
-- strict UTF-8 readers, including this project's own decoder), so
-- they encode as U+FFFD REPLACEMENT CHARACTER, matching the .NET
-- default replacement fallback; astral characters use 4-byte
-- sequences.
encodeUtf8 :: String -> [Word8]
encodeUtf8 s = encodeUtf8B7 s []

-- | Encode a 'String' as little-endian UTF-16 code units (for the
-- @#US@ heap). Astral characters become surrogate pairs.
encodeUtf16LE :: String -> [Word8]
encodeUtf16LE s = encodeUtf16LEB7 s []

-- -------------------------------------------------------------- helpers

-- | Little-endian 16-bit encoding.
word16LE :: Word32 -> [Word8]
word16LE v = [fromIntegral (v .&. 0xFF), fromIntegral ((v `shiftR` 8) .&. 0xFF)]

-- | Little-endian 32-bit encoding.
word32LE :: Word32 -> [Word8]
word32LE v =
  [ fromIntegral (v .&. 0xFF)
  , fromIntegral ((v `shiftR` 8) .&. 0xFF)
  , fromIntegral ((v `shiftR` 16) .&. 0xFF)
  , fromIntegral ((v `shiftR` 24) .&. 0xFF)
  ]

-- ------------------------------------------------------------ B3 packing
--
-- Note [B3 Blob Dedup]
-- B3 signature packing deduplicates identical CIL signature blobs
-- before heap interning: repeated method/field signatures across a
-- large assembly intern once, so heap offsets stay dense. Two orders
-- are provided, both fail-closed and deterministic:
--
-- * 'dedupBlobsB3' keeps first-occurrence order (byte-identical to
--   the un-deduplicated traversal: interning assigns on first
--   encounter, so surviving offsets match);
-- * 'canonicalBlobsB3' additionally sorts the survivors
--   deterministically for tables whose row order is free
--   (@TypeSpec@, @StandAloneSig@), where the writer sorts rows
--   ECMA-335 II.22 anyway.
--
-- 'blobSavingsB3' reports saved blob entries
-- (@length blobs - length (dedupBlobsB3 blobs)@, never negative);
-- the 'verify*Roundtrip' family proves @decode . encode == id@ with
-- an empty remainder for every valid signature and fails closed on
-- corrupt input (nil coded indexes, empty GENERICINST argument
-- lists, truncated integers).

-- | First-occurrence-order blob deduplication (deterministic,
-- byte-identical interning: surviving offsets match the
-- un-deduplicated traversal).
dedupBlobsB3 :: [[Word8]] -> [[Word8]]
dedupBlobsB3 = go Set.empty
  where
    go :: Set.Set [Word8] -> [[Word8]] -> [[Word8]]
    go _ [] = []
    go seen (b : rest)
      | Set.member b seen = go seen rest
      | otherwise = b : go (Set.insert b seen) rest

-- | Canonical blob-table order for row-order-free tables
-- (@TypeSpec@, @StandAloneSig@): deduplicate, then sort
-- deterministically with 'Data.List.sort' (@O(N log N)@ mergesort:
-- total, no partial functions; See Note [B3 CLR Emit Perf] in
-- 'CilDllWriter' for the perf contract).
canonicalBlobsB3 :: [[Word8]] -> [[Word8]]
canonicalBlobsB3 = sort . dedupBlobsB3

-- | Saved blob entries from deduplication (never negative).
blobSavingsB3 :: [[Word8]] -> Int
blobSavingsB3 blobs = length blobs - length (dedupBlobsB3 blobs)

-- | Prove @decodeTypeSig . encodeTypeSig == id@ with no leftover bytes.
verifyTypeSigRoundtrip
  :: TypeRefResolver -> TypeRefUnresolver -> CilType -> Either String ()
verifyTypeSigRoundtrip resolve unresolve ty = do
  blob <- encodeTypeSig resolve ty
  (back, tailBytes) <- decodeTypeSig unresolve blob
  if back == ty && null tailBytes
    then Right ()
    else Left "blob: type signature roundtrip mismatch"

-- | Prove @decodeMethodDefSig . encodeMethodDefSig == id@.
verifyMethodSigRoundtrip
  :: TypeRefResolver -> TypeRefUnresolver
  -> Bool -> Word32 -> CilType -> [CilType] -> Either String ()
verifyMethodSigRoundtrip resolve unresolve hasThis genArity ret params = do
  blob <- encodeMethodDefSig resolve hasThis genArity ret params
  (hasThis2, genArity2, ret2, params2, tailBytes) <-
    decodeMethodDefSig unresolve blob
  if hasThis2 == hasThis && genArity2 == genArity
    && ret2 == ret && params2 == params && null tailBytes
    then Right ()
    else Left "blob: method signature roundtrip mismatch"

-- | Prove @decodeFieldSig . encodeFieldSig == id@.
verifyFieldSigRoundtrip
  :: TypeRefResolver -> TypeRefUnresolver -> CilType -> Either String ()
verifyFieldSigRoundtrip resolve unresolve ty = do
  blob <- encodeFieldSig resolve ty
  (back, tailBytes) <- decodeFieldSig unresolve blob
  if back == ty && null tailBytes
    then Right ()
    else Left "blob: field signature roundtrip mismatch"

-- | Prove @decodeLocalVarSig . encodeLocalVarSig == id@.
verifyLocalSigRoundtrip
  :: TypeRefResolver -> TypeRefUnresolver -> [CilLocal] -> Either String ()
verifyLocalSigRoundtrip resolve unresolve locals = do
  blob <- encodeLocalVarSig resolve locals
  (back, tailBytes) <- decodeLocalVarSig unresolve blob
  if back == locals && null tailBytes
    then Right ()
    else Left "blob: locals signature roundtrip mismatch"

-- | Prove @decodePropertySig . encodePropertySig == id@.
verifyPropertySigRoundtrip
  :: TypeRefResolver -> TypeRefUnresolver
  -> Bool -> CilType -> [CilType] -> Either String ()
verifyPropertySigRoundtrip resolve unresolve hasThis ret params = do
  blob <- encodePropertySig resolve hasThis ret params
  (hasThis2, ret2, params2, tailBytes) <-
    decodePropertySig unresolve blob
  if hasThis2 == hasThis && ret2 == ret && params2 == params
    && null tailBytes
    then Right ()
    else Left "blob: property signature roundtrip mismatch"

-- ------------------------------------------------------------ Tier7 builders

-- Note [Tier7 B3 Blob Builders]
-- Tier7 replaces per-element intermediate-list concatenation on the
-- hot signature, codec, and heap-splice paths with single-pass
-- difference-list builders, so emission allocates the output spine
-- once with no per-character or per-chunk intermediate lists:
--
-- * 'concatBlobsB3' fuses a chunk list in one right-nested pass
--   (the old @concat@ over per-type signature chunks is gone from
--   'encodeTypeSig', 'encodeMethodDefSig', 'encodePropertySig',
--   'encodeLocalVarSig', and 'encodeCustomAttributeTypeArray');
-- * 'spliceBytesB7' fuses @prefix <> body <> suffix@ heap splices
--   (the old @prefix ++ body ++ suffix@ chains are gone from the
--   custom-attribute encoders and the @#Strings@\/@#US@\/@#Blob@
--   heap entries in 'CilDllWriter');
-- * 'encodeUtf8B7' \/ 'encodeUtf16LEB7' emit each character directly
--   onto the output spine (the old per-character @concatMap@
--   intermediates are gone from 'encodeUtf8' \/ 'encodeUtf16LE').
--
-- All three are total and semantics-preserving by construction: the
-- legacy entry points are thin wrappers over the builders, and the
-- Tier7 triad proves byte-identity on the full signature corpus plus
-- boundary code points and multi-kilobyte inputs.

-- | Fuse byte chunks in one right-nested pass (no intermediate list
-- beyond the output spine).
concatBlobsB7 :: [[Word8]] -> [Word8] -> [Word8]
concatBlobsB7 [] out = out
concatBlobsB7 (b : rest) out = prependChunk b (concatBlobsB7 rest out)
  where
    prependChunk :: [Word8] -> [Word8] -> [Word8]
    prependChunk [] tailBs = tailBs
    prependChunk (x : xs) tailBs = x : prependChunk xs tailBs

-- | Fuse a @prefix <> body <> suffix@ splice in one pass.
spliceBytesB7 :: [Word8] -> [Word8] -> [Word8] -> [Word8]
spliceBytesB7 prefix body suffix =
  concatBlobsB7 [prefix, body, suffix] []

-- | Encode each type and fuse the chunks into one builder output.
encodeTypeSigListB7
  :: TypeRefResolver -> [CilType] -> Either String ([Word8] -> [Word8])
encodeTypeSigListB7 resolve tys = encodeTypeSigListAt resolve 0 tys

-- | Depth-counted list encoder: every element is encoded at the
-- given base nesting depth (see 'encodeTypeSigAt'), so nested
-- @GENERICINST@ arguments count against 'maxTypeSigDepth' instead
-- of restarting the depth budget per element.
encodeTypeSigListAt
  :: TypeRefResolver -> Int -> [CilType] -> Either String ([Word8] -> [Word8])
encodeTypeSigListAt resolve depth tys =
  concatBlobsB7 <$> mapM (encodeTypeSigAt resolve depth) tys

-- | Single-pass UTF-8 builder: each character is emitted directly
-- onto the output spine.
encodeUtf8B7 :: String -> [Word8] -> [Word8]
encodeUtf8B7 [] out = out
encodeUtf8B7 (c : cs) out = emitUtf8 c (encodeUtf8B7 cs out)

-- | Emit one UTF-8 character onto a builder output. Lone
-- surrogates (@U+D800..U+DFFF@) emit U+FFFD instead of the invalid
-- 3-byte CESU-8 sequence (see 'encodeUtf8').
emitUtf8 :: Char -> [Word8] -> [Word8]
emitUtf8 c tailBs =
  let n = ord c
  in if 0xD800 <= n && n <= 0xDFFF then
      0xEF : 0xBF : 0xBD : tailBs
    else if n <= 0x7F then fromIntegral n : tailBs
    else if n <= 0x7FF then
      fromIntegral (0xC0 .|. (n `shiftR` 6))
        : fromIntegral (0x80 .|. (n .&. 0x3F)) : tailBs
    else if n <= 0xFFFF then
      fromIntegral (0xE0 .|. (n `shiftR` 12))
        : fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
        : fromIntegral (0x80 .|. (n .&. 0x3F)) : tailBs
    else
      fromIntegral (0xF0 .|. (n `shiftR` 18))
        : fromIntegral (0x80 .|. ((n `shiftR` 12) .&. 0x3F))
        : fromIntegral (0x80 .|. ((n `shiftR` 6) .&. 0x3F))
        : fromIntegral (0x80 .|. (n .&. 0x3F)) : tailBs

-- | Single-pass UTF-16LE builder: each character is emitted directly
-- onto the output spine.
encodeUtf16LEB7 :: String -> [Word8] -> [Word8]
encodeUtf16LEB7 [] out = out
encodeUtf16LEB7 (c : cs) out = emitUtf16 c (encodeUtf16LEB7 cs out)

-- | Emit one UTF-16LE character (or surrogate pair) onto a builder output.
emitUtf16 :: Char -> [Word8] -> [Word8]
emitUtf16 c tailBs =
  let n = ord c
  in if n < 0x10000
    then concatBlobsB7 [word16LE (fromIntegral n)] tailBs
    else let v = n - 0x10000
             hi = 0xD800 + (v `shiftR` 10)
             lo = 0xDC00 + (v .&. 0x3FF)
         in concatBlobsB7
           [word16LE (fromIntegral hi), word16LE (fromIntegral lo)] tailBs
