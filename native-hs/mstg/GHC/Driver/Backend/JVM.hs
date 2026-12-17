-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
-- | The @JVM@ bytecode leg of the unified backend graph.
--
-- Total constants describing the @JVM@ leg; the registry in
-- @GHC.Driver.Backend@ is the single source of truth selecting it.
-- The @.class@\/@.jar@ emitter it describes is linked-in Haskell
-- ('MstgToJvmClass'); no external Java compiler subprocess is ever
-- spawned (@INV-COMP-006@).
-- See Note [Unified Backend Registration] in GHC.Driver.Backend.
--
-- Note [W263b Real MSTG JVM Jar Emission]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This module owns the last in-process mile of the real
-- @StgTopBinding -> InTreeMstgPipeline -> MstgToJvmClass@ path: given
-- the lowered @(main-class, class-bytes)@ program the pipeline hands
-- over, 'emitBackendJar' verifies every class structurally
-- ('JvmEmitVerify.verifyEmittedClasses': non-empty, @0xCAFEBABE@
-- magic, minor @0@ \/ major @69@, readable constant-pool count),
-- packs the deterministic STORED archive ('JarWriter.writeJar', no
-- @jar@ tool), and re-verifies the finished archive bytes
-- ('verifyBackendJar': local-header and end-of-central-directory
-- signatures, the main-class entry present under its @.class@ name,
-- at least one class magic). HotSpot @-Xverify:all@ execution of the
-- emitted jar is the live second leg at test time
-- ('INV-QUAL-002'); zero @java@ runs at compile time
-- ('INV-COMP-006'). Entry points fail closed:
-- 'validateBackendEntry' refuses empty or malformed entry names
-- before any lowering, and the pipeline binds the surviving name
-- strictly to a bound top-level binder (see
-- @InTreeMstgPipeline.emitJarBytes@), so a misspelled entry can
-- never silently run a different program.
-- See Note [W263b Real MSTG JVM Jar Emission].
module GHC.Driver.Backend.JVM
  ( backendName
  , backendTriple
  , backendManaged
  , backendDescription
  , backendEmitsSubprocess
  , backendClassMinor
  , backendClassMajor
  , validateBackendEntry
  , verifyBackendClasses
  , emitBackendJar
  , verifyBackendJar
  ) where

import qualified Data.ByteString as BS
import JarWriter (encodeUtf8, writeJar)
import JvmEmitVerify
  ( EmitVerifyReport (..)
  , emitClassMajor
  , emitClassMinor
  , verifyEmittedClasses
  )

-- | Canonical backend name accepted by 'parseBackend'.
backendName :: String
backendName = "jvm"

-- | Canonical emission target label for the @JVM@ leg.
backendTriple :: String
backendTriple = "jvm-unknown-java25"

-- | 'True': the managed leg has no C or assembly product.
backendManaged :: Bool
backendManaged = True

-- | One-line description of the leg for @--info@-style rendering.
backendDescription :: String
backendDescription = "JVM bytecode generator (ClassFile v69)"

-- | 'False': the leg lowers in-process Haskell, never a subprocess.
backendEmitsSubprocess :: Bool
backendEmitsSubprocess = False

-- | Minor version of every emitted class (@ClassFile v69@).
backendClassMinor :: Int
backendClassMinor = emitClassMinor

-- | Major version of every emitted class (@ClassFile v69@, Java 25).
backendClassMajor :: Int
backendClassMajor = emitClassMajor

-- | Fail closed on an empty or malformed entry name: the name must
-- be non-empty, carry only entry-name characters
-- (@[A-Za-z0-9_$.]@), and neither start nor end with @.@. Boundness
-- of the surviving name is the pipeline's strict resolution
-- ('resolveEntryStrict' in @InTreeMstgPipeline@); this leg refuses
-- the shapes no binder can ever carry so they fail here, at the
-- backend boundary, with the leg named in the refusal.
-- See Note [W263b Real MSTG JVM Jar Emission].
validateBackendEntry :: String -> Either String String
validateBackendEntry [] =
  Left "jvm backend: empty entry name (refusing to emit a jar with no entrypoint)"
validateBackendEntry entry@(firstChar : _)
  | not (all validEntryChar entry) || firstChar == '.' || endsDot entry =
      Left ("jvm backend: malformed entry name " ++ show entry)
  | otherwise = Right entry
  where
    validEntryChar c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '.'
    endsDot = \case
      [] -> False
      [c] -> c == '.'
      (_ : rest) -> endsDot rest

-- | Validate one internal class name at this leg's boundary: the
-- same shape 'emitBackendJar' has always required of the main class
-- (non-empty, @[A-Za-z0-9_$][A-Za-z0-9_$\/]*@, no edge slash, no
-- empty @\/@\/@ segment), named by the role the caller passes.
-- See Note [W311 Backend Jar Name Validation].
validateClassName :: String -> String -> Either String ()
validateClassName role name
  | null name =
      Left ("jvm backend: empty " ++ role ++ " class name (refusing to emit a jar with no entrypoint)")
  | not (all validClassChar name) || edgeSlash name || emptySegment name =
      Left ("jvm backend: malformed " ++ role ++ " class name " ++ show name)
  | otherwise = Right ()
  where
    validClassChar c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c == '_' || c == '$' || c == '/'
    edgeSlash ('/' : _) = True
    edgeSlash nm = case reverse nm of
      ('/' : _) -> True
      _ -> False
    emptySegment ('/' : '/' : _) = True
    emptySegment (_ : rest) = emptySegment rest
    emptySegment [] = False

-- Note [W311 Backend Jar Name Validation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Before this slice only 'emitBackendJar' validated the main-class
-- name, and only the main name: 'verifyBackendClasses' and
-- 'verifyBackendJar' accepted an empty or malformed main name (an
-- empty name even verified, since @.class@ is an infix of every
-- entry name), and sibling class names reached the jar writer
-- unvalidated at this boundary. Every door now runs
-- 'validateClassName' over the main name and every class name, and
-- 'verifyBackendJar' additionally refuses a suffix-only entry match
-- (see 'hasExactEntry'): the name must occur as a whole entry name,
-- not as the tail of a longer one.
-- See Note [W311 Backend Jar Name Validation].

-- | Verify one lowered program's classes and return the class
-- count. Every class must clear the per-class emission gate
-- (non-empty, magic, v69 version, pool count) and the main class
-- must be present; an empty program fails closed.
-- See Note [W263b Real MSTG JVM Jar Emission].
verifyBackendClasses :: String -> [(String, BS.ByteString)] -> Either String Int
verifyBackendClasses mainName classes = do
  validateClassName "main" mainName
  mapM_ (\(name, _) -> validateClassName "class" name) classes
  report <- verifyEmittedClasses mainName classes
  Right (evrClasses report)

-- | Pack verified class bytes as a runnable @.jar@: the per-class
-- gate runs first, then the deterministic STORED writer stamps the
-- manifest @Main-Class@ (dotted form of the internal main name),
-- then the finished archive bytes are re-verified. Any refusal
-- returns 'Left' and no jar bytes at all.
-- See Note [W263b Real MSTG JVM Jar Emission].
emitBackendJar :: String -> [(String, BS.ByteString)] -> Either String BS.ByteString
emitBackendJar mainName classes = do
  validateClassName "main" mainName
  mapM_ (\(name, _) -> validateClassName "class" name) classes
  _ <- verifyEmittedClasses mainName classes
  jar <- writeJar (Just (dotName mainName)) entries
  _ <- verifyBackendJar mainName jar
  Right jar
  where
    entries = [(name ++ ".class", bytes) | (name, bytes) <- classes]
    dotName = map (\c -> if c == '/' then '.' else c)

-- | Structural re-verification of finished jar bytes: at least
-- @22@ bytes (the end-of-central-directory record), a local-file
-- header signature at offset @0@, the end-of-central-directory
-- signature in the final record, the main class present under its
-- @.class@ entry name, and at least one @0xCAFEBABE@ class magic
-- (every payload is STORED, so class bytes appear verbatim).
-- Returns the number of class magics found.
-- See Note [W263b Real MSTG JVM Jar Emission].
verifyBackendJar :: String -> BS.ByteString -> Either String Int
verifyBackendJar mainName jar = do
  validateClassName "main" mainName
  checkLength
  checkSignature 0 [0x50, 0x4b, 0x03, 0x04] "local file header"
  checkSignature (BS.length jar - 22) [0x50, 0x4b, 0x05, 0x06]
    "end of central directory"
  entryBytes <- encodeUtf8 (mainName ++ ".class")
  checkPresent (hasExactEntry entryBytes jar)
    ("main class entry " ++ mainName ++ ".class missing from jar")
  let count = countClassMagics jar
  checkPresent (count > 0) "no class magic found in jar"
  Right count
  where
    checkLength
      | BS.length jar < 22 =
          Left "jvm backend: jar too short for an end-of-central-directory record"
      | otherwise = Right ()
    checkSignature offset want what
      | map fromEnum (BS.unpack (BS.take 4 (BS.drop offset jar))) == want =
          Right ()
      | otherwise = Left ("jvm backend: bad " ++ what ++ " signature in jar")
    checkPresent True _ = Right ()
    checkPresent False why = Left ("jvm backend: " ++ why)

-- | 'True' when @needle@ (a whole @.class@ entry name) occurs in
-- the jar at a position that is not immediately preceded by a
-- class-name character, i.e. as a whole entry name rather than the
-- suffix of a longer one (@"ain.class"@ inside @"Main.class"@ must
-- not verify a main class named @ain@). See Note [W311 Backend Jar
-- Name Validation].
hasExactEntry :: BS.ByteString -> BS.ByteString -> Bool
hasExactEntry needle jar = go 0
  where
    len = BS.length jar
    nlen = BS.length needle
    go i
      | i + nlen > len = False
      | BS.take nlen (BS.drop i jar) == needle && exactAt i = True
      | otherwise = go (i + 1)
    exactAt 0 = True
    exactAt i = not (isClassByte (BS.index jar (i - 1)))
    isClassByte b =
      (b >= 97 && b <= 122) || (b >= 65 && b <= 90)
        || (b >= 48 && b <= 57) || b == 95 || b == 36 || b == 47

-- | Count @0xCAFEBABE@ magics anywhere in the archive bytes.
countClassMagics :: BS.ByteString -> Int
countClassMagics jar = go 0
  where
    magic = BS.pack [0xca, 0xfe, 0xba, 0xbe]
    len = BS.length jar
    go i
      | i + 4 > len = 0
      | BS.take 4 (BS.drop i jar) == magic = 1 + go (i + 1)
      | otherwise = go (i + 1)
