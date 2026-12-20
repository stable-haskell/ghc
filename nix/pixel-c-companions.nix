# SPDX-License-Identifier: Apache-2.0
# Pure, offline derivation building the explicit-only, hash-pinned C
# companions for approved upstream testsuite fixtures (currently exactly
# nineteen, in this order: the T23034 ccall companion first, then the
# headerless T22012 companion, then the six headerless PrimFFI
# companions PrimFFIInt8/Word8/Int16/Word16/Int32/Word32 in upstream
# all.T order, then the two w314 headerful/headerless void->void
# companions T7040_c and t25150_c, then the w78 headerless mixed-width
# value companion T18527FFI_c, then the w116 headerless typed-pointer
# companion T16650a_c, then its sibling typed-pointer companion
# UnliftedNewtypesByteArrayOffset_c, then the three headerless
# anonymous pointer-identity companions T16650b_c, T16650c_c and
# T16650d_c, then the headerless signed-void companion T1288_c, then
# the headerful two-symbol pointer-sized-void companion T11983_c, then
# the headerful nullary int64 companion ffi018_c).
# Inputs are only the flake-pinned
# ``ghc-src`` tree, the JVM target header ``include/HsFFI.h`` and
# ``stdenv.cc`` from the pinned nixpkgs; there is no
# fetch, no mutable dependency and no host compiler fallback.
#
# Note [Pixel C companions are provisioned data, not product code]:
# the allowlist below is the only place fixture source names, symbols
# and signatures appear.  The compiler, RTS and testsuite adapter never
# special-case a fixture; they consume the manifest this derivation
# emits (``GHC_JVM_TEST_C_INDEX`` -> ``manifest.json``) and the checked
# binding value derived from it (image sha256, symbol, signature).
#
# Adaptation contract (shared with the compiler/RTS/testsuite lanes):
#   manifest.json is canonical JSON for ``ghcjvm.rts.Json``: compact,
#   every object key sorted, no trailing newline, exactly
#   {"libraries":[{"image":"<basename>.dylib" (".so" on Linux),
#     "sha256":"<lower hex sha256 of final image>",
#     "sources":{...},
#     "symbols":{"<C identifier>":"int64,...,int8->void"}}],"version":1}
# The nested ``sources``/``symbols`` objects are known at eval time and
# are rendered with ``builtins.toJSON`` (key-sorted, compact); the
# outer objects are emitted in sorted key order by ``postFixup`` below
# once the post-fixup image hash is known.  No final newline is written.
# Every ``sources`` entry is a plain basename from the pinned ``ghc-src``
# directory, verified against its allowlisted sha256 before use.  Each
# library has exactly one ``.c`` source, zero or more ``.h`` headers and,
# per symbol, one integral function in one of two distinct grammars.
# Legacy (unsafe, void result, unchanged): either the sole
# zero-parameter spelling ``void->void`` (never ``->void``, never an
# inferred zero) or 1..8 parameters drawn from
# int8/int16/int32/int64/intptr/uintptr with a void result (the
# pointer-sized tokens are void-lane parameters only, full-width
# integer values).  Value-returning (the six
# PrimFFI companions plus the w78 mixed-width companion, called
# ``safe`` by the compiler lane): 1..10 parameters drawn from
# int8/int16/int32/int64/uint8/uint16/uint32 and a single result drawn
# from the same seven tokens, in the exact canonical comma and ``->``
# syntax with no spaces.  ``uintN`` maps to the GHC ``wordN`` lane by
# the consumer; here it maps to the C ``uintN_t`` token, ``int64`` to
# ``int64_t``.  No additional shapes are admitted: a uint64 lane, a
# void result under the value grammar, 11+ parameters, spaced arrows
# and mixed ``void`` tokens all refuse at eval time.  One further
# exact-string shape only (never a general pointer grammar): the
# pinned typed-pointer shape ``uint8*->uint8`` -- a single ``uint8_t *``
# (a ByteArray payload, C ``uint8_t *arr``) parameter and a ``uint8``
# result.  ``uint8*`` in any other position, arity or result, and any
# other pointee (``char *``, bare ``addr``) refuse at eval
# time; admitting the exact string here grants no consumer permission
# (see Note [Checked pointer door] at the entry).  One further
# exact-string shape only (never a general pointer grammar): the
# pinned anonymous pointer-identity shape ``void**->uint8`` -- a
# single ``void **`` parameter and a ``uint8`` result, for the pinned
# sources that only compare the first two array slots for pointer
# equality (``arr[0] == arr[1]``) and never dereference, store or
# escape either slot.  ``void**`` in any other position, arity or
# result, and any other double-pointer spelling refuse at eval time;
# admitting the exact string here grants no consumer permission (see
# Note [Checked pointer-identity door] at the T16650b_c entry).
#
# Note [C ABI is compiler-proven, LP64]: the token mapping
# int64->"signed long", int32->"signed int", int16->"signed short",
# int8->"signed char" matches the CLong/CInt/CShort/CSChar widths of the
# pinned native oracle (ghc-internal include/HsBaseConfig.h platform,
# LP64).  The derivation generates a small ABI probe per symbol from the
# allowlisted signature (no repository C file, no casts): it includes
# the fixture headers, _Static_asserts each parameter type's size, and
# binds the declared function to an exactly-typed function pointer
# under -Werror=incompatible-pointer-types.  A platform or header whose
# declaration ABI differs therefore refuses to build, fail-closed.
# The sole ``void->void`` shape always probes through the definition
# (T22012 and t25150 carry no header; T7040's header declaration is
# unprototyped ``void printx();``), so its probe includes the
# hash-verified staged ``.c``
# itself and binds the actual definition to ``void (*)(void)``; the
# probe is compile-only (``-fsyntax-only``), never linked or run, so a
# symbol that is not exactly ``void test(void)`` refuses fail-closed.
# The six PrimFFI companions likewise carry no header: their ``.c``
# files include only ``<stdint.h>``, so their probes include
# ``<stdint.h>`` plus the hash-verified staged ``.c`` itself (the
# authenticated definition), _Static_assert the ``intN_t``/``uintN_t``
# widths of every parameter and the result, and bind the definition to
# an exactly-typed value-returning pointer such as
# ``int8_t (*)(int8_t, ...)`` under the same ``-Werror`` flags.  No
# repository C file is added and no casts are used.
#
# Note [Image hash is post-fixup]: phase order in the stdenv generic
# builder is installPhase, then fixupPhase (fixup hooks run first:
# strip, Linux patchelf, macOS re-signing; the user ``postFixup`` hook
# runs last in that phase), then installCheckPhase.  ``postFixup``
# therefore hashes and writes the manifest over the final signed image
# bytes actually shipped in the store path, and ``installCheckPhase``
# (after it) re-hashes and refuses on any drift.
{ lib, stdenv, ghc-src }:

let
  # -- Provisioned allowlist (data only) --------------------------------
  # Exact pinned inputs under ghc-src/testsuite/tests/codeGen/should_run
  # for the approved T23034 fixture (foreign import ccall unsafe
  # "T23034.h t_printf" :: CLong -> CInt -> CShort -> CSChar -> IO ()).
  rawLibraries = [
    {
      imageStem = "T23034_c";
      dir = "testsuite/tests/codeGen/should_run";
      sources = {
        "T23034_c.c" = "cb95a961590fdd4033946c240832541ea5671e345d7148101124ae98c7f8c953";
        "T23034.h" = "c6307a84a7602b3aded17f12b81e03e91b45067b8031222d656f7b17b843657c";
      };
      symbols = {
        "t_printf" = "int64,int32,int16,int8->void";
      };
    }
    {
      imageStem = "T22012_c";
      dir = "testsuite/tests/rts";
      sources = {
        "T22012_c.c" = "728c7c70faf90bb594b116d7a072354259d5b66df678dac880080a197768d637";
      };
      symbols = {
        "test" = "void->void";
      };
    }
    # Exact pinned inputs under ghc-src/testsuite/tests/ffi/should_run
    # for the six approved PrimFFI fixtures, listed in upstream all.T
    # order (foreign import ccall "add_all_<t>" :: T# x10 -> T#, the
    # default-safe shape; the payload is 45 for both compiler lanes).
    {
      imageStem = "PrimFFIInt8_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIInt8_c.c" = "fc5ea7d92f4dcfe47571df10f8aa02c9d9df9a278b2918850b0dd9966f38a3b8";
      };
      symbols = {
        "add_all_int8" = "int8,int8,int8,int8,int8,int8,int8,int8,int8,int8->int8";
      };
    }
    {
      imageStem = "PrimFFIWord8_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIWord8_c.c" = "4fd8b636b922bc20f1a52eb8aa55fb48554d70b3820ef17749e2fc3645f29cc2";
      };
      symbols = {
        "add_all_word8" = "uint8,uint8,uint8,uint8,uint8,uint8,uint8,uint8,uint8,uint8->uint8";
      };
    }
    {
      imageStem = "PrimFFIInt16_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIInt16_c.c" = "a394b5b3d954dbc59bd009e6044cd7971496ea3847b18141abe585a9dfde84de";
      };
      symbols = {
        "add_all_int16" = "int16,int16,int16,int16,int16,int16,int16,int16,int16,int16->int16";
      };
    }
    {
      imageStem = "PrimFFIWord16_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIWord16_c.c" = "80233017c3b6f4245570af6f08edb1f44ec2a198e20ff5c9cc0720ee1671a37c";
      };
      symbols = {
        "add_all_word16" = "uint16,uint16,uint16,uint16,uint16,uint16,uint16,uint16,uint16,uint16->uint16";
      };
    }
    {
      imageStem = "PrimFFIInt32_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIInt32_c.c" = "d93edff152d2a10ae711ab1c65d3fd98e92fbc8321a7c149aacdd63d78220b6e";
      };
      symbols = {
        "add_all_int32" = "int32,int32,int32,int32,int32,int32,int32,int32,int32,int32->int32";
      };
    }
    {
      imageStem = "PrimFFIWord32_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "PrimFFIWord32_c.c" = "faa935fe9c660f06c5dda2fe3a72f6d101b4be7194e2f352a76207516d5a5671";
      };
      symbols = {
        "add_all_word32" = "uint32,uint32,uint32,uint32,uint32,uint32,uint32,uint32,uint32,uint32->uint32";
      };
    }
    # w314: exact pinned inputs for rts:T7040 (foreign import ccall
    # "global.h printx" :: IO ()) and driver:t25150 (foreign import
    # ccall "hello" :: IO () in dir/Main.hs, linked via -working-dir).
    # Both definitions are the sole symbol with the legacy
    # ``void->void`` shape.  Fixtures whose signatures leave the
    # integral grammar (T10904lib int*, T16514_c double, T25252_c
    # Stg* via <Rts.h>, hs_try_putmvar002 HsStablePtr) deliberately
    # stay undeclared and refuse fail-closed.
    {
      imageStem = "T7040_c";
      dir = "testsuite/tests/rts";
      sources = {
        "T7040_c.c" = "8430570cea7731ef7d801a1da89b3a24115ea30177bb33df7481582bfeb85e15";
        "T7040_c.h" = "997e78e34ff9e3ee7e6ce3ba75fed2582318ae03262ffc0b3565b25e3c137171";
      };
      symbols = {
        "printx" = "void->void";
      };
    }
    {
      imageStem = "t25150_c";
      dir = "testsuite/tests/driver/t25150/dir";
      sources = {
        "a.c" = "16ad2a0bcd308d509166310acd7daa4e1963b5a972f61e0e1c1366e008c8ad17";
      };
      symbols = {
        "hello" = "void->void";
      };
    }
    # w78: exact pinned input for codeGen:T18527 (foreign import ccall
    # "func" :: Int64 -> Word32 -> Int64 -> Int64 -> IO Int64, the
    # default-safe shape; the C definition is int64_t func(int64_t,
    # uint32_t, int64_t, int64_t) over <stdint.h>, headerless).  Its
    # mixed int64/uint32 lanes are general value-grammar shapes (see
    # the adaptation contract), never a per-fixture special case.
    {
      imageStem = "T18527FFI_c";
      dir = "testsuite/tests/codeGen/should_run";
      sources = {
        "T18527FFI.c" = "daf90726c9e1e99594767a030c09dc00298b7ea521218cebc79f8e5c147c928f";
      };
      symbols = {
        "func" = "int64,uint32,int64,int64->int64";
      };
    }
    # w116: exact pinned input for ffi:T16650a (foreign import ccall
    # unsafe "head_bytearray" :: MutableByteArray# RealWorld -> IO
    # Word8; the C definition is uint8_t head_bytearray(uint8_t *arr)
    # over <stdint.h>, headerless).  The sole entry carrying the
    # pinned pointer shape below.
    # Note [Checked pointer door]: this entry makes the Python/Nix
    # producer emit and validate the exact signature
    # ``uint8*->uint8`` for this exact hash-pinned source, and the
    # Haskell lowering and Java RTS lanes admit the same exact shape
    # through the synchronous ByteArray door.  Producer admission
    # alone grants no consumer permission: each consumer revalidates
    # the manifest sha/symbol/signature exactly and proves rep, pin
    # lifetime and classification for itself.  That door's contract
    # (INV-FFI-002):
    # synchronous ``ccall unsafe`` only (registered masking/lifetime
    # classification, never a callback/upcall), the Haskell argument
    # proved by recorded rep to be an unlifted ByteArray (never a
    # lifted closure, whose identity is wordless), the payload pinned
    # for exactly the call and copied back/unpinned in a finally
    # (roots/lifetime registered for the traversal), C seeing only
    # the machine address of the pinned view at logical offset 0, and
    # the ``uint8`` result read back as Word8.  The ``void**``
    # pointer-identity shape is declared separately below under its
    # own exact-string door: no arbitrary pointer escape either way.
    # The sibling UnliftedNewtypesByteArrayOffset fixture
    # below is the second and last pinned case of the exact shape
    # (same C shape through an erased unlifted newtype, distinct .c
    # bytes/hash/stem).  The two-case policy is enforced name-free
    # over this provisioned data by checkedPinnedPointerCases below
    # (count of the exact shape plus distinct stem/.c-name/.c-hash
    # and the same symbol across the pair; no fixture name matched).
    {
      imageStem = "T16650a_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "T16650a_c.c" = "705659c70f069503442f44ec21db7563f71f5e7af7aaa3e4b604c334812807ce";
      };
      symbols = {
        "head_bytearray" = "uint8*->uint8";
      };
    }
    # Exact pinned input for ffi:UnliftedNewtypesByteArrayOffset
    # (foreign import ccall unsafe "head_bytearray" ::
    # MutableByteArray# RealWorld -> IO Word8 and MyArray# -> IO
    # Word8 through an erased unlifted newtype; the C definition is
    # uint8_t head_bytearray(uint8_t *arr) over <stdint.h>,
    # headerless).  Same symbol and exact signature as T16650a_c,
    # distinct stem, .c basename and .c hash, so selection by the
    # supplied plain .c name plus staged-byte hash is independent:
    # neither entry can launder the other's bytes via basename.
    {
      imageStem = "UnliftedNewtypesByteArrayOffset_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "UnliftedNewtypesByteArrayOffset_c.c" = "2266b811a3538988246150692d032e7b5686f51b1c6510b753c3e6929d2d2724";
      };
      symbols = {
        "head_bytearray" = "uint8*->uint8";
      };
    }
    # Exact pinned inputs for ffi:T16650b, ffi:T16650c and ffi:T16650d
    # (foreign import ccall unsafe "is_doubleton_homogenous" over
    # MutableArrayArray# RealWorld, MutableArray# RealWorld a and
    # SmallMutableArray# RealWorld a respectively, each erased through
    # an unlifted Box; the C definitions are
    # uint8_t is_doubleton_homogenous(void **arr) over <stdint.h>,
    # headerless, returning (arr[0] == arr[1])).
    # Note [Checked pointer-identity door]: these entries make the
    # Python/Nix producer emit and validate the exact signature
    # ``void**->uint8`` for these exact hash-pinned sources.  The
    # pinned C is read-only and anonymous: it compares two slot
    # values for equality and returns the boolean; it never
    # dereferences, stores or escapes either slot, so no slot value
    # is ever a usable guest reference.  Producer admission alone
    # grants no consumer permission: a consumer door may feed it
    # only private anonymous identity tokens (one distinct token per
    # distinct guest object, the same token for the same object)
    # copied into a call-confined native segment -- never a real
    # heap reference, never an invented raw guest address escaping
    # the call -- synchronously (ccall unsafe, no callback/upcall),
    # with the array and its first two slots rooted/pinned for
    # exactly the call and the segment closed/discarded on return
    # (INV-FFI-001/002/005).  A consumer with no such door refuses
    # this shape outright (fail-closed), as every other pointer
    # spelling refuses here.  T16650c_c.c and T16650d_c.c are
    # byte-identical pinned sources (same hash); the three entries
    # stay independently selectable by distinct stem and .c basename
    # (and, on Linux, by the stem-bearing soname, so the identical
    # c/d definitions still yield distinct image hashes).  The
    # three-case policy is enforced name-free over this provisioned
    # data by checkedPinnedIdentityCases below (count of the exact
    # shape plus distinct stem/.c-name and the same symbol across
    # the cases; no fixture name matched, and no distinct-hash
    # requirement, since two pinned sources are identical bytes).
    {
      imageStem = "T16650b_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "T16650b_c.c" = "860fa5e6c3dd9fbce79dc1642066bd914d82ac1731a40ab0ce0050afee004991";
      };
      symbols = {
        "is_doubleton_homogenous" = "void**->uint8";
      };
    }
    {
      imageStem = "T16650c_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "T16650c_c.c" = "46f9f28e4550c5cfe90e6601ac1a0ae13a2ca85753c0eb51af876fb7047b4506";
      };
      symbols = {
        "is_doubleton_homogenous" = "void**->uint8";
      };
    }
    {
      imageStem = "T16650d_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "T16650d_c.c" = "46f9f28e4550c5cfe90e6601ac1a0ae13a2ca85753c0eb51af876fb7047b4506";
      };
      symbols = {
        "is_doubleton_homogenous" = "void**->uint8";
      };
    }
    # w275: exact pinned input for ffi:T1288 (foreign import ccall
    # "test" :: CInt -> IO (), the default-safe shape; the C definition
    # is void test(int arg) over <stdio.h> only, headerless, Allman
    # brace style).  Its shape is the existing legacy signed grammar
    # (1..8 int8/int16/int32/int64 parameters, void result):
    # ``int32->void`` -- no grammar widening and no new trust; the Abi
    # probe for this headerless legacy shape includes the staged .c
    # itself and binds the definition to ``void (*)(signed int)``.
    # The runner's dynamic provisioner (run_upstream_runtests.py,
    # checked_c_signature_for_c_source) derives no signature for the
    # Allman spelling (its prototype regex admits ``;``/``{`` only on
    # the same line), which is why this fixture needs the pinned row;
    # pinned basenames win there, so the dynamic lane can never emit
    # a duplicate for this .c.  The symbol name ``test`` also occurs
    # in T22012_c above (``void->void``): selection is by plain .c
    # basename, staged-byte hash and image sha256 -- never by symbol
    # alone -- and stem/image/.c/digest are all distinct, so the
    # shared name stays unambiguous (uniqueImages/uniqueCSources/
    # uniqueSha256 contain no symbol-uniqueness rule).
    # T1288_ghci_c.c (byte-identical pinned bytes under another
    # basename, staged as a .o by the ghci way) is deliberately not
    # declared: only the compile_and_run .c positional is provisioned.
    {
      imageStem = "T1288_c";
      dir = "testsuite/tests/ffi/should_run";
      sources = {
        "T1288_c.c" = "d410f79d67f6b5fd8825427891e92f532a754c5588641873d9a95cd179083dc4";
      };
      symbols = {
        "test" = "int32->void";
      };
    }
    # ffi:T11983 (two default-safe foreign imports in one module:
    # ``IntPtr -> IO ()`` and ``WordPtr -> IO ()`` over one headerful
    # .c defining ``void intptr_example(intptr_t)`` and
    # ``void uintptr_example(uintptr_t)``).  Its shapes ride the
    # legacy void grammar widened only by the pointer-sized integer
    # tokens ``intptr``/``uintptr`` as parameters of a void result
    # (1..8 parameters, mixed with the signed lanes admitted): no
    # value-lane position, no ``uint64`` lane, and no native pointer
    # crosses the boundary -- the operands are full-width integer
    # values.  This is the first multi-symbol library (two distinct
    # symbols from the one checked .c); every consumer validates
    # every declared symbol, and selection stays by plain .c
    # basename + staged-byte hash + image sha256, never by symbol
    # alone.  The ABI probe binds each definition through the
    # signed/unsigned long spellings below under
    # -Werror=incompatible-pointer-types (LP64 ``intptr_t`` is
    # ``signed long``, ``uintptr_t`` is ``unsigned long``).
    {
      imageStem = "T11983_c";
      dir = "testsuite/tests/ffi/should_compile";
      sources = {
        "T11983.c" = "6a05e9953d910a7db4c8ff9c099dd0554d2b8b3bf8947d135ae72e7fb88ee0c7";
        "T11983.h" = "330c69788bc25ec25c2cf032f79d8ab43e50d2f4f68df1e85d42692796f34d0a";
      };
      symbols = {
        "intptr_example" = "intptr->void";
        "uintptr_example" = "uintptr->void";
      };
    }
    # ffi:ffi018 (one default-safe foreign import: ``IO Int64`` over
    # ``HsInt64 f(void)`` returning a fixed 64-bit constant).  The sole
    # carrier of the exact pinned nullary value shape ``void->int64``:
    # zero Haskell arguments, one ``int64`` result through the existing
    # value grammar's result token.  No other nullary result, no
    # ``uint64`` lane and no ``void`` parameter in any multi-parameter
    # position is admitted (see pinnedVoidInt64Sig below).
    # Use the JVM target's HsFFI.h for this translation unit and its
    # ABI probe. The flake input tracks the header alongside this file.
    # Check both the signed C function type and the byte width before
    # producing the library. No host GHC or private RTS headers enter
    # the build of the companion.
    {
      imageStem = "ffi018_c";
      dir = "testsuite/tests/ffi/should_run";
      withHsFFI = true;
      sources = {
        "ffi018_c.c" = "b7d9a1043b29ee67caef65db44a3f04f97221104c76db18271670d6103f33289";
        "ffi018.h" = "71f6c2e96c600a5f6708ef4bf778ab8b5c92529d3ef807aa38d81811c7250177";
      };
      symbols = {
        "f" = "void->int64";
      };
    }
  ];

  # -- Signature / name validation (eval-time, fail-closed) -------------
  # ``intptr``/``uintptr`` are the pointer-sized integer tokens of
  # the void-result lane only (LP64 ``signed long``/``unsigned
  # long``, i.e. C ``intptr_t``/``uintptr_t``): they enter through
  # cTypes/cSizes below, which feed only the legacy void grammar
  # and its probe tables, so no value-lane shape can spell them.
  cTypes = {
    int8 = "signed char";
    int16 = "signed short";
    int32 = "signed int";
    int64 = "signed long";
    intptr = "signed long";
    uintptr = "unsigned long";
  };
  cSizes = { int8 = 1; int16 = 2; int32 = 4; int64 = 8; intptr = 8; uintptr = 8; };
  # Value-grammar tokens spell through <stdint.h> (the PrimFFI .c files
  # declare intN_t/uintN_t); uintN is the C spelling of the GHC wordN lane.
  stdintTypes = {
    int8 = "int8_t";
    int16 = "int16_t";
    int32 = "int32_t";
    int64 = "int64_t";
    uint8 = "uint8_t";
    uint16 = "uint16_t";
    uint32 = "uint32_t";
  };
  stdintSizes = { int8 = 1; int16 = 2; int32 = 4; int64 = 8; uint8 = 1; uint16 = 2; uint32 = 4; };
  cTypeOf = t: if t == "void" then "void" else cTypes.${t};
  stdintTypeOf = t: stdintTypes.${t};
  paramsOf = sig: lib.splitString "," (builtins.head (lib.splitString "->" sig));
  resultOf = sig: builtins.elemAt (lib.splitString "->" sig) 1;
  # Note: the lib assertion helper returns a Boolean, so it cannot be
  # applied as a function to a value; use an explicit if/throw here so
  # a refused entry fails evaluation with the intended message.
  # The sole pinned pointer shape, admitted as an exact string only
  # (see the adaptation contract and Note [Checked pointer door] at
  # the T16650a_c entry).  It is deliberately NOT folded into
  # stdintTypes, so no general pointer grammar exists to escape
  # through: ``uint8*`` anywhere else refuses below.
  pinnedPointerSig = "uint8*->uint8";
  # The second exact pinned pointer shape, admitted as an exact
  # string only (see Note [Checked pointer-identity door] at the
  # T16650b_c entry).  Like ``uint8*`` it is deliberately NOT folded
  # into stdintTypes, so no general double-pointer grammar exists
  # to escape through: ``void**`` anywhere else refuses below.
  pinnedIdentitySig = "void**->uint8";
  # The sole pinned nullary value shape, admitted as an exact string
  # only (see the ffi018_c entry): zero parameters and an ``int64``
  # result.  It is deliberately NOT folded into the value grammar's
  # 1..10 parameter rule, so ``void`` in any other position or arity
  # and any other nullary result refuse below.
  pinnedVoidInt64Sig = "void->int64";
  checkedSig = sig:
    let
      parts = lib.splitString "->" sig;
      params = paramsOf sig;
      result = resultOf sig;
      legacyVoid = lib.length parts == 2 && result == "void"
        && ((params == [ "void" ])
          || (lib.length params >= 1 && lib.length params <= 8
            && lib.all (p: lib.hasAttr p cTypes) params));
      valueReturn = lib.length parts == 2 && lib.hasAttr result stdintTypes
        && lib.length params >= 1 && lib.length params <= 10
        && lib.all (p: lib.hasAttr p stdintTypes) params;
    in
    if legacyVoid || valueReturn || sig == pinnedPointerSig || sig == pinnedIdentitySig || sig == pinnedVoidInt64Sig
    then sig
    else throw "pixel-c-companions: refusing unsupported C signature '${sig}': want sole void->void, 1..8 parameters from int8/int16/int32/int64/intptr/uintptr and a void result, 1..10 parameters from int8/int16/int32/int64/uint8/uint16/uint32 and a result from the same seven tokens, or the exact pinned uint8*->uint8, void**->uint8 or void->int64";
  # Note [Two pinned pointer cases in provisioned data]: checkedSig
  # above is deliberately shape-only -- it admits the exact pinned
  # string for any symbol, exactly like the Python and Haskell
  # signature validators, because those lanes are data-driven schema
  # checks over provisioned index data (no fixture or symbol name is
  # hardcoded there).  The two-pinned-case policy for the pointer
  # shape lives here, at the provisioning authority that owns the
  # allowlist data: the total count of symbols carrying the exact
  # pinned shape across all provisioned entries must be at most two,
  # each pointer-carrying entry must carry exactly one such symbol,
  # and when two cases are present they must be independently
  # selectable -- distinct image stems, distinct .c basenames and
  # distinct .c hashes -- while naming the same symbol, so an
  # unrelated symbol, a duplicated identity or a cross-paired
  # name/hash refuses at eval time whatever the entries are called,
  # while every scalar shape keeps its existing data-driven
  # admission.  Hash-pinned sources, the ABI probe binding the
  # actual C definition to ``uint8_t (*)(uint8_t *)``, and each
  # consumer's exact sha/symbol/signature revalidation (plus the
  # global image/.c-name/image-sha uniqueness downstream) remain
  # the other gates.
  pointerSymbolsOf = entry:
    lib.filter (s: entry.symbols.${s} == pinnedPointerSig) (builtins.attrNames entry.symbols);
  pointerEntriesOf = entries:
    lib.filter (entry: pointerSymbolsOf entry != [ ]) entries;
  pointerCSourceOf = entry:
    builtins.head (lib.filter (n: lib.hasSuffix ".c" n) (builtins.attrNames entry.sources));
  pinnedPointerCaseCount = entries:
    builtins.foldl' (n: entry: n + builtins.foldl'
      (m: s: m + (if entry.symbols.${s} == pinnedPointerSig then 1 else 0))
      0 (builtins.attrNames entry.symbols)) 0 entries;
  checkedPinnedPointerCases = entries:
    let
      ptrs = pointerEntriesOf entries;
      count = pinnedPointerCaseCount entries;
      distinct = values: lib.length (lib.unique values) == lib.length values;
      pairOk = count < 2 || (
        distinct (map (entry: entry.imageStem) ptrs)
        && distinct (map pointerCSourceOf ptrs)
        && distinct (map (entry: entry.sources.${pointerCSourceOf entry}) ptrs)
        && lib.all (entry: builtins.head (pointerSymbolsOf entry)
          == builtins.head (pointerSymbolsOf (builtins.head ptrs))) ptrs);
    in
    if count <= 2
      && lib.all (entry: lib.length (pointerSymbolsOf entry) == 1) ptrs
      && pairOk
    then entries
    else throw "pixel-c-companions: refusing provisioned 'uint8*->uint8' pointer cases outside the two pinned cases: at most two entries, exactly one such symbol per entry, and a pair must have distinct image stems, .c basenames and .c hashes while naming the same symbol (counted over the data by shape and identity only; no fixture name is matched)";
  # Note [Three pinned pointer-identity cases in provisioned data]:
  # the same shape-only admission and provisioning-authority policy
  # as the uint8* pair above, for the exact ``void**->uint8`` shape:
  # the total count of symbols carrying it across all provisioned
  # entries must be at most three, each such entry must carry
  # exactly one such symbol, and the cases must be independently
  # selectable -- distinct image stems and distinct .c basenames --
  # while naming the same symbol.  No distinct-.c-hash requirement
  # is imposed: two of the pinned sources are byte-identical (same
  # hash under distinct basenames/stems), and selection by
  # basename-plus-staged-hash stays independent because the
  # duplicated hash is declared verbatim under each of those two
  # names only.  An unrelated symbol, a duplicated stem/basename, a
  # fourth case or two symbols in one entry refuse at eval time
  # whatever they are called.
  identitySymbolsOf = entry:
    lib.filter (s: entry.symbols.${s} == pinnedIdentitySig) (builtins.attrNames entry.symbols);
  identityEntriesOf = entries:
    lib.filter (entry: identitySymbolsOf entry != [ ]) entries;
  pinnedIdentityCaseCount = entries:
    builtins.foldl' (n: entry: n + builtins.foldl'
      (m: s: m + (if entry.symbols.${s} == pinnedIdentitySig then 1 else 0))
      0 (builtins.attrNames entry.symbols)) 0 entries;
  checkedPinnedIdentityCases = entries:
    let
      ptrs = identityEntriesOf entries;
      count = pinnedIdentityCaseCount entries;
      distinct = values: lib.length (lib.unique values) == lib.length values;
      casesOk = count < 2 || (
        distinct (map (entry: entry.imageStem) ptrs)
        && distinct (map pointerCSourceOf ptrs)
        && lib.all (entry: builtins.head (identitySymbolsOf entry)
          == builtins.head (identitySymbolsOf (builtins.head ptrs))) ptrs);
    in
    if count <= 3
      && lib.all (entry: lib.length (identitySymbolsOf entry) == 1) ptrs
      && casesOk
    then entries
    else throw "pixel-c-companions: refusing provisioned 'void**->uint8' pointer-identity cases outside the three pinned cases: at most three entries, exactly one such symbol per entry, and the cases must have distinct image stems and .c basenames while naming the same symbol (counted over the data by shape and identity only; no fixture name is matched)";
  # Note [One pinned nullary int64 case in provisioned data]: the
  # same provisioning-authority policy as the pointer cases above, for
  # the exact ``void->int64`` shape: the total count of symbols
  # carrying it across all provisioned entries must be at most one,
  # in an entry carrying exactly one such symbol (the pinned sole
  # nullary ``IO Int64`` import).  Counted over the data by shape
  # only; no fixture or symbol name is matched.
  voidInt64SymbolsOf = entry:
    lib.filter (s: entry.symbols.${s} == pinnedVoidInt64Sig) (builtins.attrNames entry.symbols);
  voidInt64EntriesOf = entries:
    lib.filter (entry: voidInt64SymbolsOf entry != [ ]) entries;
  checkedPinnedVoidInt64Cases = entries:
    let
      carriers = voidInt64EntriesOf entries;
      count = builtins.foldl' (n: entry: n + builtins.foldl'
        (m: s: m + (if entry.symbols.${s} == pinnedVoidInt64Sig then 1 else 0))
        0 (builtins.attrNames entry.symbols)) 0 entries;
    in
    if count <= 1
      && lib.all (entry: lib.length (voidInt64SymbolsOf entry) == 1) carriers
    then entries
    else throw "pixel-c-companions: refusing provisioned 'void->int64' nullary cases outside the one pinned case: at most one such symbol across all entries, exactly one per carrying entry (counted over the data by shape only; no fixture name is matched)";
  # Note [Probe tables follow the signature grammar, never headers]:
  # a void result is the legacy grammar and always probes through the
  # signed cTypes/cSizes spellings (including int64->"signed long", so a
  # headerless legacy companion resolves instead of missing in
  # stdintTypes); a stdintTypes result is the value grammar and always
  # probes through stdintTypes/stdintSizes, headerful or not.  Header
  # presence only decides which declarations the probe includes.
  # The pinned pointer shape alone probes through stdintTypes plus
  # these probe-only entries (never merged into stdintTypes, so
  # checkedSig above keeps admitting the pointer token only as the
  # exact pinned string, and ordinary scalar shapes keep exactly the
  # stdintTypes/stdintSizes tables with no ``uint8*`` entry):
  # ``uint8*`` is ``uint8_t *`` of LP64 pointer width, so the probe's
  # _Static_assert is ``sizeof(uint8_t *) == 8`` and the bind is to
  # ``uint8_t (*)(uint8_t *)`` under
  # -Werror=incompatible-pointer-types -- a ``void *``/``char *``
  # definition refuses fail-closed.  The ``void**`` shape probes
  # analogously: ``void **`` of LP64 pointer width
  # (``sizeof(void **) == 8``), bound to ``uint8_t (*)(void **)`` --
  # a ``uint8_t **``/single-pointer definition refuses fail-closed.
  pointerProbeTypes = { "uint8*" = "uint8_t *"; };
  pointerProbeSizes = { "uint8*" = 8; };
  identityProbeTypes = { "void**" = "void **"; };
  identityProbeSizes = { "void**" = 8; };
  isValueReturn = sig: lib.hasAttr (resultOf sig) stdintTypes;
  probeTypesFor = sig:
    if sig == pinnedPointerSig then stdintTypes // pointerProbeTypes
    else if sig == pinnedIdentitySig then stdintTypes // identityProbeTypes
    else if isValueReturn sig then stdintTypes else cTypes;
  probeSizesFor = sig:
    if sig == pinnedPointerSig then stdintSizes // pointerProbeSizes
    else if sig == pinnedIdentitySig then stdintSizes // identityProbeSizes
    else if isValueReturn sig then stdintSizes else cSizes;
  probeTypeOfFor = sig: t: if t == "void" then "void" else (probeTypesFor sig).${t};
  probeTokensFor = sig: lib.unique (paramsOf sig
    ++ lib.optional (isValueReturn sig) (resultOf sig));
  checkedSource = name: hash:
    if builtins.match "[A-Za-z0-9_.-]+" name != null
        && builtins.match "[0-9a-f]{64}" hash != null
    then hash
    else throw "pixel-c-companions: source '${name}' refuse: plain basename and 64-lowercase-hex sha256 required";
  checkEntry = entry:
    let
      cSources = lib.filterAttrs (n: _: lib.hasSuffix ".c" n) entry.sources;
    in
    if lib.length (lib.attrNames cSources) != 1
    then throw "pixel-c-companions: entry '${entry.imageStem}' must have exactly one .c source"
    else if builtins.match "[A-Za-z0-9_.-]+" entry.imageStem == null
    then throw "pixel-c-companions: imageStem '${entry.imageStem}' is not a plain basename"
    else entry;

  libraries = map (raw:
    let entry = checkEntry raw; in
    entry // {
      sources = lib.mapAttrs checkedSource entry.sources;
      symbols = lib.mapAttrs (_: checkedSig) entry.symbols;
      cSource = builtins.head (lib.attrNames (lib.filterAttrs (n: _: lib.hasSuffix ".c" n) entry.sources));
      headers = lib.attrNames (lib.filterAttrs (n: _: lib.hasSuffix ".h" n) entry.sources);
      image = entry.imageStem
        + (stdenv.hostPlatform.extensions.sharedLibrary
          or (if stdenv.hostPlatform.isDarwin then ".dylib" else ".so"));
    }) (checkedPinnedVoidInt64Cases (checkedPinnedIdentityCases (checkedPinnedPointerCases rawLibraries)));

  # builtins.toJSON renders attrsets with sorted keys, compactly:
  # exactly the canonical nested-object form ghcjvm.rts.Json accepts.
  sourcesJson = entry: builtins.toJSON entry.sources;
  symbolsJson = entry: builtins.toJSON entry.symbols;

  # -- Per-library build fragment: stage, verify hashes, ABI-probe, cc --
  stageEntry = entry: ''
    stage="$NIX_BUILD_TOP/stage-${entry.imageStem}"
    mkdir -p "$stage" "$out"
    ${lib.concatMapStringsSep "\n" (name: ''
      install -m 0444 "${ghc-src}/${entry.dir}/${name}" "$stage/${name}"
      printf '%s  %s\n' "${entry.sources.${name}}" "${name}" > "$stage/${name}.sha256"
      (cd "$stage" && sha256sum -c "${name}.sha256")
    '') (lib.attrNames entry.sources)}
    ${lib.optionalString (entry.withHsFFI or false) ''
      test ! -e "$stage/HsFFI.h"
      install -m 0444 "${../include/HsFFI.h}" "$stage/HsFFI.h"
    ''}
    ${lib.concatMapStringsSep "\n" (symbol:
      let
        sig = entry.symbols.${symbol};
        result = resultOf sig;
        # Probe type tables follow the signature grammar (see
        # Note [Probe tables follow the signature grammar, never
        # headers]); header presence below only chooses the include.
        valueReturn = isValueReturn sig;
        probeTypeOf = probeTypeOfFor sig;
        probeTypes = probeTypesFor sig;
        probeSizes = probeSizesFor sig;
        probeResult = if result == "void" then "void" else probeTypes.${result};
        probeParams = probeTokensFor sig;
      in ''
      {
        ${if sig == "void->void"
          then "printf '#include \"%s\"\\n' '${entry.cSource}'"
          else if entry.headers == [ ] && valueReturn
          then "printf '#include <stdint.h>\\n'\nprintf '#include \"%s\"\\n' '${entry.cSource}'"
          else if entry.headers == [ ]
          then "printf '#include \"%s\"\\n' '${entry.cSource}'"
          else if valueReturn
          then "printf '#include <stdint.h>\\n'\n${lib.concatMapStringsSep "\n" (h: "printf '#include \"%s\"\\n' '${h}'") entry.headers}"
          else lib.concatMapStringsSep "\n" (h: "printf '#include \"%s\"\\n' '${h}'") entry.headers}
        ${lib.concatMapStringsSep "\n" (t:
          "printf '_Static_assert(sizeof(%s) == %s, \"LP64 signed width for %s\");\\n' '${probeTypes.${t}}' '${toString probeSizes.${t}}' '${t}'")
          (lib.filter (t: t != "void") probeParams)}
        ${lib.optionalString (sig == pinnedVoidInt64Sig) "printf '_Static_assert(sizeof(HsInt64) == 8, \"LP64 HsInt64 width\");\\n'"}
        printf 'void pixel_abi_probe_%s(void) {\n  %s (*const pixel_abi_check)(%s) = %s;\n  (void)pixel_abi_check;\n}\n' '${symbol}' '${probeResult}' '${lib.concatMapStringsSep ", " probeTypeOf (paramsOf sig)}' '${symbol}'
      } > "$stage/probe-${symbol}.c"
      $CC -std=c11 -Wall -Wextra -Werror=incompatible-pointer-types -Werror=implicit-function-declaration -fsyntax-only -I"$stage" "$stage/probe-${symbol}.c"
    '') (lib.attrNames entry.symbols)}
    # Each image embeds its own basename (Darwin -install_name above,
    # Linux -soname): the two pinned pointer sources differ only by
    # a comment, so without it their Linux images could be
    # byte-identical and the downstream duplicate-image-sha256
    # refusal would poison the whole manifest.  Genuinely identical
    # images under one basename still refuse downstream.
    $CC -std=c11 -O2 -fPIC -Wall -Wextra -Werror=incompatible-pointer-types -Werror=implicit-function-declaration ${if stdenv.hostPlatform.isDarwin then "-dynamiclib -install_name @rpath/${entry.image} -Wl,-undefined,error" else "-shared -Wl,-soname,${entry.image} -Wl,--no-undefined"} -I"$stage" -o "$out/${entry.image}" "$stage/${entry.cSource}"
  '';

  # -- Post-fixup fragment: hash the final (stripped/re-signed) image --
  hashEntry = i: entry: ''
    pixel_sha_${toString i}=$(sha256sum "$out/${entry.image}" | awk '{print $1}')
  '';
  # Sorted library keys (image, sha256, sources, symbols); the nested
  # objects come from builtins.toJSON above, so every key is sorted.
  manifestEntry = i: entry: ''
    ${lib.optionalString (i > 0) "printf ','"}
    printf '{"image":"%s","sha256":"%s","sources":%s,"symbols":%s}' '${entry.image}' "$pixel_sha_${toString i}" '${sourcesJson entry}' '${symbolsJson entry}'
  '';
in
stdenv.mkDerivation {
  # Exact store-path suffix required by the shared contract:
  # /nix/store/<32 nixhash>-ghc-jvm-pixel-c-companions/manifest.json
  name = "ghc-jvm-pixel-c-companions";
  nativeBuildInputs = [ stdenv.cc ];
  dontUnpack = true;
  installPhase = lib.concatMapStringsSep "\n" stageEntry libraries;
  # Runs last in fixupPhase, after strip/signing hooks (see the
  # post-fixup note above).  Sorted top-level keys (libraries before
  # version) and no trailing newline: printf, never plain printf with \n.
  postFixup = ''
    ${lib.concatStringsSep "\n" (lib.genList (i: hashEntry i (lib.elemAt libraries i)) (lib.length libraries))}
    {
      printf '{"libraries":['
      ${lib.concatStringsSep "\n" (lib.genList (i: manifestEntry i (lib.elemAt libraries i)) (lib.length libraries))}
      printf '],"version":1}'
    } > "$out/manifest.json"
  '';
  # Runs after fixupPhase/postFixup, so the bytes hashed here are final.
  doInstallCheck = true;
  installCheckPhase = lib.concatMapStringsSep "\n" (entry: ''
    pixel_now=$(sha256sum "$out/${entry.image}" | awk '{print $1}')
    grep -Fq "\"sha256\":\"$pixel_now\"" "$out/manifest.json"
    grep -Fq '{"libraries":[{"image":"' "$out/manifest.json"
    test -n "$(tail -c 1 "$out/manifest.json")"
  '') libraries;
}
