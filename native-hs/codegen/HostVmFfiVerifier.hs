-- SPDX-License-Identifier: Apache-2.0
-- | Security and invariant verifier for managed host-VM FFI
-- (ADR 0032 §1 and §3). Three layers:
--
-- 1. Default-closed capability gates ('HostFfiPolicy').
-- 2. Package\/class (JVM) and assembly\/type (CLR) allowlists.
-- 3. Unconditional 'INV-HEAP-005' \/ 'INV-COMP-005' raw-'Closure'
--    escape rejection at both AST and binary ('.class' constant pool
--    and '.dll' 'MemberRef'\/'MethodDef' signature) levels, plus
--    'INV-HEAP-002' non-semantic reachability and 'INV-RTS-003'
--    zero-@\<clinit\>@\/@.cctor@ checks.
module HostVmFfiVerifier
  ( verifyManifest
  , verifyManifestB3
  , verifyJvmClassBytes
  , verifyJvmClassBytesB3
  , verifyClrDllBytes
  , verifyWasmHostBytes
  , verifyWasmHostBytesB3
  , countJvmClinit
  , countClrCctor
  , checkHostRefShapeJvm
  , JvmClassInfo (..)
  , parseJvmClass
  , parseJvmClassB3
  , poolIndexB3
  , forbiddenClosureTokens
  , matchJavaAllowlist
  , matchClrAllowlist
  , matchJsAllowlist
  , AllowlistB3 (..)
  , compileAllowlistB3
  , matchCompiledJavaB3
  , matchCompiledJsB3
  , compileClrAllowlistB3
  , matchCompiledClrB3
  ) where

import Data.Bits ((.&.), shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import qualified Data.IntMap.Strict as IM
import Data.List (intercalate, isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Set as Set
import Data.Word (Word8, Word16, Word32)
import HostVmFfiAst
import PeCliVerifier
  ( DllSummary (..)
  , verifyDllWithExts
  )

-- | Internal runtime closure types that must never appear in any host
-- signature, descriptor, field, or member name (INV-HEAP-005,
-- INV-COMP-005). Full path-qualified tokens only, so framework names
-- such as @ConcurrentHashMap@ never trip the gate.
forbiddenClosureTokens :: [String]
forbiddenClosureTokens =
  [ "ghcjvm/rts/Closure"
  , "ghcjvm/rts/Thunk"
  , "ghcjvm/rts/Pap"
  , "ghcjvm/rts/Con"
  , "ghcjvm/rts/Fiber"
  , "ghcjvm/rts/Info"
  , "bridge/rt/Closure"
  , "GhcClr.Rts.Closure"
  , "GhcClr.Rts.Thunk"
  , "GhcClr.Rts.Pap"
  , "GhcClr.Rts.Fiber"
  , "HTRawClosureForbidden"
  ]

-- | Short member-name tokens rejected in binary member scans.
forbiddenMemberTokens :: [String]
forbiddenMemberTokens = ["Closure", "Thunk", "Pap", "Fiber"]

-- | Total list index: 'Nothing' for negative or out-of-bounds
-- positions (replaces partial '(!!)' at constant-pool lookups).
indexMay :: [a] -> Int -> Maybe a
indexMay [] _ = Nothing
indexMay (x : _) 0 = Just x
indexMay (_ : xs) n
  | n > 0 = indexMay xs (n - 1)
  | otherwise = Nothing

-- | Verify imports\/exports against the policy and build the audited
-- manifest. Refusals name the offending declaration and rule.
verifyManifest
  :: HostFfiPolicy -> [HostImportDecl] -> [HostExportDecl]
  -> Either String HostFfiManifest
verifyManifest pol imps exps = do
  mapM_ (checkImport pol) imps
  mapM_ (checkExport pol) exps
  let owners = sort (nub (map hidOwner imps ++ map hedOwner exps))
      roots = sort (nub (map hedOwner exps))
      caps = manifestCapabilities pol
      digest = manifestHash imps exps
  Right HostFfiManifest
    { hfmImports = imps
    , hfmExports = exps
    , hfmHash = digest
    , hfmCapabilities = caps
    , hfmHostRefs = owners
    , hfmExportRoots = roots
    }

checkImport :: HostFfiPolicy -> HostImportDecl -> Either String ()
checkImport pol d = do
  checkCapability pol (hidTarget d) ("import " ++ hidHsName d)
  checkAllowlist pol (hidTarget d) (hidOwner d) ("import " ++ hidHsName d)
  checkSigTypes pol (hidTarget d) ("import " ++ hidHsName d) (hidSig d)
  checkText (hidOwner d) ("import " ++ hidHsName d)
  checkMember (hidMember d) ("import " ++ hidHsName d)
  checkShortMember (memberName (hidMember d)) ("import " ++ hidHsName d)

checkExport :: HostFfiPolicy -> HostExportDecl -> Either String ()
checkExport pol d = do
  checkCapability pol (hedTarget d) ("export " ++ hedHsName d)
  checkAllowlist pol (hedTarget d) (hedOwner d) ("export " ++ hedHsName d)
  checkText (hedOwner d) ("export " ++ hedHsName d)
  checkText (hedMethod d) ("export " ++ hedHsName d)
  checkShortMember (hedMethod d) ("export " ++ hedHsName d)

-- | Member name carried by an import kind (constructors name no member).
memberName :: HostMemberKind -> String
memberName HMKConstructor = ""
memberName (HMKStaticMethod m) = m
memberName (HMKVirtualMethod m) = m
memberName (HMKInterfaceMethod m) = m
memberName (HMKGetField f) = f
memberName (HMKSetField f) = f

checkCapability :: HostFfiPolicy -> HostTarget -> String -> Either String ()
checkCapability pol HostJvm what
  | hfpAllowJavaFfi pol = Right ()
  | otherwise = Left ("host-vm-ffi: " ++ what ++ " requires -fallow-java-ffi"
      ++ " (Java host FFI is default-closed)")
checkCapability pol HostClr what
  | hfpAllowClrFfi pol = Right ()
  | otherwise = Left ("host-vm-ffi: " ++ what ++ " requires -fallow-clr-ffi"
      ++ " (CLR host FFI is default-closed)")
checkCapability pol HostJs what
  | hfpAllowJsFfi pol = Right ()
  | otherwise = Left ("host-vm-ffi: " ++ what ++ " requires -fallow-js-ffi"
      ++ " (JavaScript host FFI is default-closed)")

checkAllowlist :: HostFfiPolicy -> HostTarget -> String -> String -> Either String ()
checkAllowlist pol HostJvm owner what =
  case hfpJavaAllowlist pol of
    [] -> Right ()
    allow
      | matchJavaAllowlist allow owner -> Right ()
      | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
          ++ owner ++ "' outside --java-allowlist")
checkAllowlist pol HostClr owner what =
  case hfpClrAllowlist pol of
    [] -> Right ()
    allow
      | matchClrAllowlist allow owner -> Right ()
      | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
          ++ owner ++ "' outside --clr-allowlist")
checkAllowlist pol HostJs owner what =
  case hfpJsAllowlist pol of
    [] -> Right ()
    allow
      | matchJsAllowlist allow owner -> Right ()
      | otherwise -> Left ("host-vm-ffi: " ++ what ++ " references '"
          ++ owner ++ "' outside --js-allowlist")

-- | Java allowlist: exact class (@java.lang.StringBuilder@, either
-- @.@ or @\/@ spelling) or @pkg.*@ prefix globs.
matchJavaAllowlist :: [String] -> String -> Bool
matchJavaAllowlist allow owner = any match allow
  where
    slashed = dotToSlash owner
    match entry
      | ".*" `isSuffixOf` entry =
          let prefix = dotToSlash (take (length entry - 2) entry)
          in prefix `isPrefixOf` slashed
            && length slashed > length prefix
            && take 1 (drop (length prefix) slashed) == "/"
      | otherwise = dotToSlash entry == slashed
    dotToSlash = map (\c -> if c == '.' then '/' else c)

-- | JavaScript allowlist: exact JS owner path (@Math@, @console@,
-- @globalThis.Array@) or @prefix.*@ globs (@globalThis.*@ admits
-- @globalThis.Array@ but not @globalThisX@ or bare @globalThis@).
matchJsAllowlist :: [String] -> String -> Bool
matchJsAllowlist allow owner = any match allow
  where
    match entry
      | ".*" `isSuffixOf` entry =
          let prefix = take (length entry - 2) entry
          in prefix `isPrefixOf` owner
            && length owner > length prefix
            && take 1 (drop (length prefix) owner) == "."
      | otherwise = entry == owner

-- | CLR allowlist: exact assembly (@System.Runtime@) or
-- @Assembly.Namespace.*@ prefix globs over @[Assembly]Namespace.Type@.
matchClrAllowlist :: [String] -> String -> Bool
matchClrAllowlist allow owner = any match allow
  where
    (asm, rest) = splitClrOwner owner
    match entry
      | ".*" `isSuffixOf` entry =
          let prefix = take (length entry - 2) entry
              full = asm ++ "." ++ rest
          in prefix `isPrefixOf` full
      | otherwise = asm == entry

-- | Split @[Assembly]Namespace.Type[.member]@ into assembly and rest.
splitClrOwner :: String -> (String, String)
splitClrOwner s = case s of
  ('[' : rest) -> case break (== ']') rest of
    (asm, ']' : after) -> (asm, dropWhile (== '.') after)
    _ -> ("", s)
  _ -> ("", s)

checkSigTypes
  :: HostFfiPolicy -> HostTarget -> String -> HostSig -> Either String ()
checkSigTypes pol tgt what (HostSig ps r) = do
  mapM_ (checkHostType pol tgt what) ps
  checkHostType pol tgt what r

checkHostType
  :: HostFfiPolicy -> HostTarget -> String -> HostType -> Either String ()
checkHostType pol tgt what t = case t of
  HTRawClosureForbidden c ->
    Left ("host-vm-ffi: " ++ what ++ " mentions raw closure type '"
      ++ c ++ "' (INV-HEAP-005: unconditional rejection)")
  HTAsync inner -> checkHostType pol tgt what inner
  HTObject c
    | c == "" -> Right ()
    | otherwise -> do
        checkText c what
        checkAllowlist pol tgt c what
  HTHsHandle _ -> Right ()
  HTJSVal -> Right ()
  HTInt32 -> Right ()
  HTInt64 -> Right ()
  HTDouble -> Right ()
  HTBool -> Right ()
  HTString -> Right ()
  HTVoid -> Right ()

checkMember :: HostMemberKind -> String -> Either String ()
checkMember HMKConstructor what = checkText "" what
checkMember (HMKStaticMethod m) what = checkText m what
checkMember (HMKVirtualMethod m) what = checkText m what
checkMember (HMKInterfaceMethod m) what = checkText m what
checkMember (HMKGetField f) what = checkText f what
checkMember (HMKSetField f) what = checkText f what

-- | Reject any text mentioning a forbidden closure token.
checkText :: String -> String -> Either String ()
checkText s what = case filter (`isInfixOf` s) forbiddenClosureTokens of
  [] -> Right ()
  (bad : _) ->
    Left ("host-vm-ffi: " ++ what ++ " mentions runtime-private type '"
      ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Reject a host member\/export name mentioning a forbidden short
-- closure token (mirrors the binary member-name scan).
checkShortMember :: String -> String -> Either String ()
checkShortMember m what =
  case filter (`isInfixOf` m) forbiddenMemberTokens of
    [] -> Right ()
    (bad : _) ->
      Left ("host-vm-ffi: " ++ what ++ " member name mentions '"
        ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- ---------------------------------------------------------------
-- Binary-level verification
-- ---------------------------------------------------------------

-- | Minimal JVM class view: internal name, @(name, descriptor)@
-- fields\/methods, and every constant-pool UTF8 string.
data JvmClassInfo = JvmClassInfo
  { jciName :: String
  , jciFields :: [(String, String)]
  , jciMethods :: [(String, String)]
  , jciPoolUtf8 :: [String]
  } deriving (Eq, Show)

-- | Verify one emitted @.class@ file: well-formed class, zero
-- forbidden closure tokens in the constant pool, and zero bare
-- closure member names. Returns its structural view.
verifyJvmClassBytes :: ByteString -> Either String JvmClassInfo
verifyJvmClassBytes bs = do
  ci <- parseJvmClass bs
  case filter (`isInfixOf` concatMap (++ "\n") (jciPoolUtf8 ci))
       forbiddenClosureTokens of
    [] -> Right ()
    (bad : _) -> Left ("host-vm-ffi: .class constant pool mentions '"
      ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
  let members = map fst (jciFields ci) ++ map fst (jciMethods ci)
  case filter (\tok -> any (tok `isInfixOf`) members) forbiddenMemberTokens of
    [] -> Right ci
    (bad : _) -> Left ("host-vm-ffi: .class member mentions '" ++ bad
      ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Count @\<clinit\>@ methods (must be 0 for guest modules,
-- INV-RTS-003).
countJvmClinit :: ByteString -> Either String Int
countJvmClinit bs = do
  ci <- parseJvmClass bs
  Right (length (filter (\(nm, _) -> nm == "<clinit>") (jciMethods ci)))

-- | 'HostRef' shape check (INV-HEAP-002): exactly the single
-- @public final Object target@ payload field, hence zero semantic
-- Haskell 'Closure' child slots.
checkHostRefShapeJvm :: JvmClassInfo -> Either String ()
checkHostRefShapeJvm ci =
  case jciFields ci of
    [("target", "Ljava/lang/Object;")] -> Right ()
    fields -> Left ("host-vm-ffi: HostRef must declare exactly"
      ++ " 'public final Object target' (weakTraceSemanticChildren == 0),"
      ++ " found " ++ show fields)

-- | Verify one emitted @.dll@: full 'verifyDllWithExts' structural
-- checks, AssemblyRef allowlist gate, zero forbidden closure tokens
-- in raw bytes and member names.
verifyClrDllBytes :: [String] -> ByteString -> Either String DllSummary
verifyClrDllBytes exts bs = do
  ds <- verifyDllWithExts exts bs
  let names = [nm | (_, _, _, nm) <- dsMemberRefs ds]
        ++ [nm | (_, _, _, nm) <- dsMethodDefs ds]
        ++ [nm | (_, nm) <- dsMethodParents ds]
  case filter (\tok -> any (tok `isInfixOf`) names) forbiddenMemberTokens of
    [] -> Right ()
    (bad : _) -> Left ("host-vm-ffi: .dll member mentions '" ++ bad
      ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
  let raw = bsToChars bs
  case filter (`isInfixOf` raw) forbiddenClosureTokens of
    [] -> Right ds
    (bad : _) -> Left ("host-vm-ffi: .dll blob mentions '" ++ bad
      ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Count @.cctor@ methods (must be 0, INV-RTS-003). The caller
-- passes the same admitted external-assembly set it verified with:
-- AssemblyRef allowlisting and the zero-@.cctor@ gate are independent.
countClrCctor :: [String] -> ByteString -> Either String Int
countClrCctor exts bs = do
  ds <- verifyDllWithExts exts bs
  Right (length (filter (\(_, _, _, nm) -> nm == ".cctor") (dsMethodDefs ds)))

-- | Verify one emitted @.wasm@ module's raw bytes: zero forbidden
-- closure tokens anywhere in the binary (export\/import\/custom-section
-- names included), so no raw @Closure@\/@Thunk@\/@Pap@\/@Con@\/@Fiber@
-- reference can escape into untyped JavaScript (INV-HEAP-005 \/
-- INV-COMP-005). Structural validation is 'WasmGcVerifier''s job;
-- this scan is the unconditional text-level tamper gate.
verifyWasmHostBytes :: ByteString -> Either String ()
verifyWasmHostBytes bs =
  case filter (`isInfixOf` raw) forbiddenClosureTokens of
    [] -> Right ()
    (bad : _) -> Left ("host-vm-ffi: .wasm blob mentions '"
      ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
  where
    raw = bsToChars bs

bsToChars :: ByteString -> String
bsToChars = map (toEnum . fromEnum) . BS.unpack

-- ---------------------------------------------------------------
-- Minimal JVM classfile parser (structural; total; Left on malformed)
-- ---------------------------------------------------------------

data CpEntry
  = CpUtf8 String
  | CpClass Word16
  | CpString Word16
  | CpRef Word16 Word16
  | CpNameAndType Word16 Word16
  | CpInt Word32
  | CpFloat Word32
  | CpLong Word32 Word32
  | CpDouble Word32 Word32
  | CpHandle Word8 Word16
  | CpType Word16
  | CpDynamic Word16 Word16
  | CpPad
  deriving (Eq, Show)

parseJvmClass :: ByteString -> Either String JvmClassInfo
parseJvmClass bs = do
  magic <- getU32 bs 0
  if magic /= 0xCAFEBABE
    then Left "host-vm-ffi: bad .class magic (expected 0xCAFEBABE)"
    else Right ()
  cpCount <- getU16 bs 8
  if cpCount < 1
    then Left "host-vm-ffi: bad constant_pool_count"
    else Right ()
  (pool, afterPool) <- parsePool bs 10 (fromIntegral cpCount - 1)
  -- access_flags (u2) precedes this_class (JVMS §4.1).
  thisIdx <- getU16 bs (afterPool + 2)
  let nameOf i = case lookupCp pool i of
        Just (CpUtf8 s) -> Right s
        _ -> Left ("host-vm-ffi: bad constant pool index " ++ show i)
  thisNameRef <- case lookupCp pool thisIdx of
    Just (CpClass n) -> Right n
    _ -> Left "host-vm-ffi: bad this_class"
  clsName <- nameOf thisNameRef
  let p1 = afterPool + 4
  superIdx <- getU16 bs p1
  _ <- case lookupCp pool superIdx of
    Just (CpClass _) -> Right ()
    _ -> Left "host-vm-ffi: bad super_class"
  ifaceCount <- getU16 bs (p1 + 2)
  let p2 = p1 + 4 + fromIntegral ifaceCount * 2
  fieldCount <- getU16 bs p2
  (fields, p3) <- parseMembers bs pool p2 fieldCount
  methodCount <- getU16 bs p3
  (methods, _) <- parseMembers bs pool p3 methodCount
  let utf8s = [s | CpUtf8 s <- pool]
  Right JvmClassInfo
    { jciName = clsName
    , jciFields = fields
    , jciMethods = methods
    , jciPoolUtf8 = utf8s
    }
  where
    lookupCp :: [CpEntry] -> Word16 -> Maybe CpEntry
    lookupCp pool i = indexMay pool (fromIntegral i - 1)

parsePool :: ByteString -> Int -> Int -> Either String ([CpEntry], Int)
parsePool bs off count = go off count []
  where
    go :: Int -> Int -> [CpEntry] -> Either String ([CpEntry], Int)
    go o 0 acc = Right (reverse acc, o)
    go o n acc = do
      tag <- getU8 bs o
      case tag of
        1 -> do
          len <- getU16 bs (o + 1)
          raw <- getSlice bs (o + 3) (fromIntegral len)
          s <- decodeUtf8 raw
          go (o + 3 + fromIntegral len) (n - 1) (CpUtf8 s : acc)
        7 -> do
          i <- getU16 bs (o + 1)
          go (o + 3) (n - 1) (CpClass i : acc)
        8 -> do
          i <- getU16 bs (o + 1)
          go (o + 3) (n - 1) (CpString i : acc)
        9 -> do
          a <- getU16 bs (o + 1)
          b <- getU16 bs (o + 3)
          go (o + 5) (n - 1) (CpRef a b : acc)
        10 -> do
          a <- getU16 bs (o + 1)
          b <- getU16 bs (o + 3)
          go (o + 5) (n - 1) (CpRef a b : acc)
        11 -> do
          a <- getU16 bs (o + 1)
          b <- getU16 bs (o + 3)
          go (o + 5) (n - 1) (CpRef a b : acc)
        12 -> do
          a <- getU16 bs (o + 1)
          b <- getU16 bs (o + 3)
          go (o + 5) (n - 1) (CpNameAndType a b : acc)
        3 -> do
          v <- getU32 bs (o + 1)
          go (o + 5) (n - 1) (CpInt v : acc)
        4 -> do
          v <- getU32 bs (o + 1)
          go (o + 5) (n - 1) (CpFloat v : acc)
        -- Long/Double occupy two slots (JVMS §4.4.5): the second
        -- slot is unusable padding that still consumes an index.
        5 -> do
          hi <- getU32 bs (o + 1)
          lo <- getU32 bs (o + 5)
          wideSlots n 5 (CpLong hi lo) (o + 9) acc
        6 -> do
          hi <- getU32 bs (o + 1)
          lo <- getU32 bs (o + 5)
          wideSlots n 6 (CpDouble hi lo) (o + 9) acc
        15 -> do
          k <- getU8 bs (o + 1)
          i <- getU16 bs (o + 2)
          go (o + 4) (n - 1) (CpHandle k i : acc)
        16 -> do
          i <- getU16 bs (o + 1)
          go (o + 3) (n - 1) (CpType i : acc)
        18 -> do
          a <- getU16 bs (o + 1)
          b <- getU16 bs (o + 3)
          go (o + 5) (n - 1) (CpDynamic a b : acc)
        _ -> Left ("host-vm-ffi: unsupported constant pool tag "
          ++ show tag ++ " at offset " ++ show o)
    -- | Record a wide entry plus its unusable second slot. A wide
    -- entry straddling the end of the pool is malformed.
    wideSlots :: Int -> Word8 -> CpEntry -> Int -> [CpEntry]
      -> Either String ([CpEntry], Int)
    wideSlots n tag entry o acc
      | n < 2 = Left ("host-vm-ffi: truncated wide constant pool tag "
          ++ show tag ++ " at offset " ++ show (o - 9))
      | otherwise = go o (n - 2) (CpPad : entry : acc)

parseMembers
  :: ByteString -> [CpEntry] -> Int -> Word16
  -> Either String ([(String, String)], Int)
parseMembers bs pool off count = go (off + 2) (fromIntegral count) []
  where
    go :: Int -> Int -> [(String, String)] -> Either String ([(String, String)], Int)
    go o 0 acc = Right (reverse acc, o)
    go o n acc = do
      _flags <- getU16 bs o
      nameI <- getU16 bs (o + 2)
      descI <- getU16 bs (o + 4)
      attrN <- getU16 bs (o + 6)
      nm <- cpUtf8 nameI
      dp <- cpUtf8 descI
      o' <- skipAttrs (o + 8) (fromIntegral attrN)
      go o' (n - 1) ((nm, dp) : acc)
    cpUtf8 :: Word16 -> Either String String
    cpUtf8 i = case poolAt i of
      Just (CpUtf8 s) -> Right s
      _ -> Left ("host-vm-ffi: bad member name/descriptor index "
        ++ show i)
    poolAt :: Word16 -> Maybe CpEntry
    poolAt i = indexMay pool (fromIntegral i - 1)
    skipAttrs :: Int -> Int -> Either String Int
    skipAttrs o 0 = Right o
    skipAttrs o k = do
      _nameI <- getU16 bs o
      len <- getU32 bs (o + 2)
      skipAttrs (o + 6 + fromIntegral len) (k - 1)

decodeUtf8 :: ByteString -> Either String String
decodeUtf8 raw = go (BS.unpack raw)
  where
    go :: [Word8] -> Either String String
    go [] = Right []
    go (b : rest)
      | b < 0x80 = (toEnum (fromIntegral b) :) <$> go rest
      | b >= 0xC0 && b < 0xE0 = case rest of
          (b2 : rest2)
            | b2 .&. 0xC0 == 0x80 ->
                (toEnum (((fromIntegral b .&. 0x1F) `shiftL` 6)
                  .|. (fromIntegral b2 .&. 0x3F)) :) <$> go rest2
          _ -> Left "host-vm-ffi: malformed modified UTF-8"
      | b >= 0xE0 = case rest of
          (b2 : b3 : rest3)
            | b2 .&. 0xC0 == 0x80 && b3 .&. 0xC0 == 0x80 ->
                (toEnum (((fromIntegral b .&. 0x0F) `shiftL` 12)
                  .|. ((fromIntegral b2 .&. 0x3F) `shiftL` 6)
                  .|. (fromIntegral b3 .&. 0x3F)) :) <$> go rest3
          _ -> Left "host-vm-ffi: malformed modified UTF-8"
      | otherwise = Left "host-vm-ffi: malformed modified UTF-8"

getU8 :: ByteString -> Int -> Either String Word8
getU8 bs o
  | o < 0 || o >= BS.length bs =
      Left ("host-vm-ffi: unexpected end of .class at offset " ++ show o)
  | otherwise = Right (BS.index bs o)

getU16 :: ByteString -> Int -> Either String Word16
getU16 bs o = do
  b0 <- getU8 bs o
  b1 <- getU8 bs (o + 1)
  Right ((fromIntegral b0 `shiftL` 8) .|. fromIntegral b1)

getU32 :: ByteString -> Int -> Either String Word32
getU32 bs o = do
  b0 <- getU8 bs o
  b1 <- getU8 bs (o + 1)
  b2 <- getU8 bs (o + 2)
  b3 <- getU8 bs (o + 3)
  Right ((fromIntegral b0 `shiftL` 24) .|. (fromIntegral b1 `shiftL` 16)
    .|. (fromIntegral b2 `shiftL` 8) .|. fromIntegral b3)

getSlice :: ByteString -> Int -> Int -> Either String ByteString
getSlice bs o n
  | o < 0 || n < 0 || o + n > BS.length bs =
      Left ("host-vm-ffi: bad slice offset=" ++ show o
        ++ " length=" ++ show n)
  | otherwise = Right (BS.take n (BS.drop o bs))

isSuffixOf :: String -> String -> Bool
isSuffixOf suf s = reverse suf `isPrefixOf` reverse s

-- Note [B3 BcoV2 HostVm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCOv2/HostVm slice walks (register census, pool/site indexing,
-- artifact framing, linking, dataflow verification, interpreter
-- root/heap scans, class-pool parsing, cabal condition evaluation,
-- and the ARM64 assembler) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, rebuilt
-- strict bytes per section, and concatenated subtrees with '(++)':
-- quadratic in the instruction, site, export, pool-entry, and
-- declaration counts. The B3 entry points keep every order, encoding,
-- and refusal byte-identical while running fused single-pass
-- traversals: strict 'Set'/'Map'/'IntMap' membership replaces the
-- seen-list scans, difference-list accumulators replace the '(++)'
-- spines, and 'Builder' framing replaces repeated strict
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 BcoV2 HostVm Perf]).
--
-- This module contributes the verifier side: 'verifyManifest'
-- deduplicates owners with 'nub' (O(N^2)); 'parseJvmClass' resolves
-- every constant-pool and member reference with 'indexMay' (O(P) per
-- reference, O(P*R) per class); 'verifyJvmClassBytes' rebuilds the
-- pool haystack with @concatMap (++ "\n")@ (O(H^2)); and the
-- allowlist matchers re-split and re-normalize the owner per entry
-- (O(A) splits per lookup). The B3 entry points deduplicate with
-- 'orderedNubB3', index the pool once in an 'IntMap', frame haystacks
-- with 'intercalate', and match against precompiled allowlists, with
-- manifests, views, and refusals identical to the legacy paths.

-- | Manifest verification with O(N log N) sorted de-duplication;
-- the manifest (and every refusal) equals 'verifyManifest' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
verifyManifestB3
  :: HostFfiPolicy -> [HostImportDecl] -> [HostExportDecl]
  -> Either String HostFfiManifest
verifyManifestB3 pol imps exps = do
  mapM_ (checkImport pol) imps
  mapM_ (checkExport pol) exps
  let owners = orderedNubB3 (map hidOwner imps ++ map hedOwner exps)
      roots = orderedNubB3 (map hedOwner exps)
      caps = manifestCapabilities pol
      digest = manifestHash imps exps
  Right HostFfiManifest
    { hfmImports = imps
    , hfmExports = exps
    , hfmHash = digest
    , hfmCapabilities = caps
    , hfmHostRefs = owners
    , hfmExportRoots = roots
    }

-- | Precompiled allowlist: glob prefixes plus the exact-entry set.
-- The normalizer maps entries to the compared spelling ('dotToSlash'
-- for JVM owners, identity for JS owners)
-- (See Note [B3 BcoV2 HostVm Perf]).
data AllowlistB3 = AllowlistB3 ![String] !(Set.Set String)
  deriving (Eq, Show)

-- | Split an allowlist once into glob prefixes and exact entries
-- (See Note [B3 BcoV2 HostVm Perf]).
compileAllowlistB3 :: (String -> String) -> [String] -> AllowlistB3
compileAllowlistB3 norm allow = AllowlistB3
  [norm (take (length e - 2) e) | e <- allow, ".*" `isSuffixOf` e]
  (Set.fromList [norm e | e <- allow, not (".*" `isSuffixOf` e)])

-- | Boundary-checked prefix match shared by the compiled matchers
-- (See Note [B3 BcoV2 HostVm Perf]).
prefixMatchB3 :: String -> String -> String -> Bool
prefixMatchB3 sep pre s =
  pre `isPrefixOf` s
    && length s > length pre
    && take 1 (drop (length pre) s) == sep

-- | Java owner match against a precompiled allowlist; equals
-- 'matchJavaAllowlist' on every allowlist and owner
-- (See Note [B3 BcoV2 HostVm Perf]).
matchCompiledJavaB3 :: AllowlistB3 -> String -> Bool
matchCompiledJavaB3 (AllowlistB3 prefixes exacts) owner
  | Set.member slashed exacts = True
  | otherwise = any (\pre -> prefixMatchB3 "/" pre slashed) prefixes
  where
    slashed = dotToSlashB3 owner
    dotToSlashB3 = map (\c -> if c == '.' then '/' else c)

-- | JavaScript owner match against a precompiled allowlist; equals
-- 'matchJsAllowlist' on every allowlist and owner
-- (See Note [B3 BcoV2 HostVm Perf]).
matchCompiledJsB3 :: AllowlistB3 -> String -> Bool
matchCompiledJsB3 (AllowlistB3 prefixes exacts) owner
  | Set.member owner exacts = True
  | otherwise = any (\pre -> prefixMatchB3 "." pre owner) prefixes

-- | CLR allowlist compiled once: exact assembly names plus raw
-- prefix globs (See Note [B3 BcoV2 HostVm Perf]).
compileClrAllowlistB3 :: [String] -> AllowlistB3
compileClrAllowlistB3 = compileAllowlistB3 id

-- | CLR owner match against a precompiled allowlist; equals
-- 'matchClrAllowlist' on every allowlist and owner
-- (See Note [B3 BcoV2 HostVm Perf]).
matchCompiledClrB3 :: AllowlistB3 -> String -> Bool
matchCompiledClrB3 (AllowlistB3 prefixes exacts) owner
  | Set.member asm exacts = True
  | otherwise = any (`isPrefixOf` full) prefixes
  where
    (asm, rest) = splitClrOwner owner
    full = asm ++ "." ++ rest

-- | Constant-pool index: 1-based positions in an 'IntMap', so every
-- reference resolves in O(log P) instead of the O(P) 'indexMay'
-- rescan (See Note [B3 BcoV2 HostVm Perf]).
poolIndexB3 :: [CpEntry] -> IM.IntMap CpEntry
poolIndexB3 = IM.fromList . zip [(1 :: Int) ..]

-- | Class view with indexed pool resolution; the view and every
-- refusal equal 'parseJvmClass' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
parseJvmClassB3 :: ByteString -> Either String JvmClassInfo
parseJvmClassB3 bs = do
  magic <- getU32 bs 0
  if magic /= 0xCAFEBABE
    then Left "host-vm-ffi: bad .class magic (expected 0xCAFEBABE)"
    else Right ()
  cpCount <- getU16 bs 8
  if cpCount < 1
    then Left "host-vm-ffi: bad constant_pool_count"
    else Right ()
  (pool, afterPool) <- parsePool bs 10 (fromIntegral cpCount - 1)
  let idx = poolIndexB3 pool
  thisIdx <- getU16 bs (afterPool + 2)
  let nameOf i = case IM.lookup (fromIntegral i) idx of
        Just (CpUtf8 s) -> Right s
        _ -> Left ("host-vm-ffi: bad constant pool index " ++ show i)
  thisNameRef <- case IM.lookup (fromIntegral thisIdx) idx of
    Just (CpClass n) -> Right n
    _ -> Left "host-vm-ffi: bad this_class"
  clsName <- nameOf thisNameRef
  let p1 = afterPool + 4
  superIdx <- getU16 bs p1
  _ <- case IM.lookup (fromIntegral superIdx) idx of
    Just (CpClass _) -> Right ()
    _ -> Left "host-vm-ffi: bad super_class"
  ifaceCount <- getU16 bs (p1 + 2)
  let p2 = p1 + 4 + fromIntegral ifaceCount * 2
  fieldCount <- getU16 bs p2
  (fields, p3) <- parseMembersB3 idx bs p2 fieldCount
  methodCount <- getU16 bs p3
  (methods, _) <- parseMembersB3 idx bs p3 methodCount
  let utf8s = [s | CpUtf8 s <- pool]
  Right JvmClassInfo
    { jciName = clsName
    , jciFields = fields
    , jciMethods = methods
    , jciPoolUtf8 = utf8s
    }
  where
    parseMembersB3
      :: IM.IntMap CpEntry -> ByteString -> Int -> Word16
      -> Either String ([(String, String)], Int)
    parseMembersB3 idx b off count = go (off + 2) (fromIntegral count) []
      where
        go :: Int -> Int -> [(String, String)] -> Either String ([(String, String)], Int)
        go o 0 acc = Right (reverse acc, o)
        go o n acc = do
          _flags <- getU16 b o
          nameI <- getU16 b (o + 2)
          descI <- getU16 b (o + 4)
          attrN <- getU16 b (o + 6)
          nm <- cpUtf8 nameI
          dp <- cpUtf8 descI
          o' <- skipAttrs (o + 8) (fromIntegral attrN)
          go o' (n - 1) ((nm, dp) : acc)
        cpUtf8 :: Word16 -> Either String String
        cpUtf8 i = case IM.lookup (fromIntegral i) idx of
          Just (CpUtf8 s) -> Right s
          _ -> Left ("host-vm-ffi: bad member name/descriptor index "
            ++ show i)
        skipAttrs :: Int -> Int -> Either String Int
        skipAttrs o 0 = Right o
        skipAttrs o k = do
          _nameI <- getU16 b o
          len <- getU32 b (o + 2)
          skipAttrs (o + 6 + fromIntegral len) (k - 1)

-- | Classfile gate with fused 'intercalate' haystacks instead of the
-- @concatMap (++ "\n")@ rebuild; the view and every refusal equal
-- 'verifyJvmClassBytes' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
verifyJvmClassBytesB3 :: ByteString -> Either String JvmClassInfo
verifyJvmClassBytesB3 bs = do
  ci <- parseJvmClassB3 bs
  -- Forbidden tokens contain no newlines, so no token can span the
  -- 'intercalate' separators; the scan matches the legacy haystack.
  case filter (`isInfixOf` intercalate "\n" (jciPoolUtf8 ci))
       forbiddenClosureTokens of
    [] -> Right ()
    (bad : _) -> Left ("host-vm-ffi: .class constant pool mentions '"
      ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
  let members = map fst (jciFields ci) ++ map fst (jciMethods ci)
  case filter (`isInfixOf` intercalate "\n" members) forbiddenMemberTokens of
    [] -> Right ci
    (bad : _) -> Left ("host-vm-ffi: .class member mentions '" ++ bad
      ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")

-- | Wasm-bytes tamper gate with a single materialization of the raw
-- text; equals 'verifyWasmHostBytes' exactly
-- (See Note [B3 BcoV2 HostVm Perf]).
verifyWasmHostBytesB3 :: ByteString -> Either String ()
verifyWasmHostBytesB3 bs =
  case filter (`isInfixOf` raw) forbiddenClosureTokens of
    [] -> Right ()
    (bad : _) -> Left ("host-vm-ffi: .wasm blob mentions '"
      ++ bad ++ "' (INV-HEAP-005 / INV-COMP-005: unconditional rejection)")
  where
    raw = bsToChars bs
