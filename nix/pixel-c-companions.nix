# SPDX-License-Identifier: Apache-2.0
# Pure, offline derivation building the explicit-only, hash-pinned C
# companions for approved upstream testsuite fixtures (currently exactly
# ten, in this order: the T23034 ccall companion first, then the
# headerless T22012 companion, then the six headerless PrimFFI
# companions PrimFFIInt8/Word8/Int16/Word16/Int32/Word32 in upstream
# all.T order, then the two headerless T21556 linker companions
# T21556_lib/T21556b_c in upstream all.T order).  Inputs are only the flake-pinned
# ``ghc-src`` tree and ``stdenv.cc`` from the pinned nixpkgs; there is no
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
# int8/int16/int32/int64 with a void result.  Value-returning (the six
# PrimFFI companions, called ``safe`` by the compiler lane): 1..10
# parameters drawn from int8/int16/int32/uint8/uint16/uint32 and a
# single result drawn from the same six tokens, in the exact canonical
# comma and ``->`` syntax with no spaces.  ``uintN`` maps to the GHC
# ``wordN`` lane by the consumer; here it maps to the C ``uintN_t``
# token.  No additional shapes are admitted: uint64/int64 value lanes,
# a void result under the value grammar, 11+ parameters, spaced arrows
# and mixed ``void`` tokens all refuse at eval time.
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
# The sole ``void->void`` shape has no header to include (T22012 carries
# none), so its probe instead includes the hash-verified staged ``.c``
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
    # Exact pinned inputs under ghc-src/testsuite/tests/rts/linker/T21556
    # for the two approved multimod fixtures, listed in upstream all.T
    # order (foreign import ccall unsafe "hello" :: CInt -> IO (); the
    # weak lib definition prints "hello 43" for T21556a and the strong
    # companion definition prints "world 42" for T21556b).  These are
    # the only remaining upstream companions whose C signature, call
    # safety (unsafe, the legacy void lane) and Haskell parameter reps
    # (CInt is the int32 lane) all fit the pinned ABI with exactly one
    # exported symbol and no header; pointer, float/double, multi-
    # symbol, RTS-header and safe-void companions stay undeclared and
    # keep refusing fail-closed at the checked-C door.
    {
      imageStem = "T21556_lib";
      dir = "testsuite/tests/rts/linker/T21556";
      sources = {
        "T21556_lib.c" = "ea3e850a1ac6f423508ec434fb9d9219639a9c4636be6fcbe4907bbea0d8dc2e";
      };
      symbols = {
        "hello" = "int32->void";
      };
    }
    {
      imageStem = "T21556b_c";
      dir = "testsuite/tests/rts/linker/T21556";
      sources = {
        "T21556b_c.c" = "3267237a4a5e60c902baba06f220e44a0793c5e3426c6e38448491e4bc3bd1f1";
      };
      symbols = {
        "hello" = "int32->void";
      };
    }
  ];

  # -- Signature / name validation (eval-time, fail-closed) -------------
  cTypes = {
    int8 = "signed char";
    int16 = "signed short";
    int32 = "signed int";
    int64 = "signed long";
  };
  cSizes = { int8 = 1; int16 = 2; int32 = 4; int64 = 8; };
  # Value-grammar tokens spell through <stdint.h> (the PrimFFI .c files
  # declare intN_t/uintN_t); uintN is the C spelling of the GHC wordN lane.
  stdintTypes = {
    int8 = "int8_t";
    int16 = "int16_t";
    int32 = "int32_t";
    uint8 = "uint8_t";
    uint16 = "uint16_t";
    uint32 = "uint32_t";
  };
  stdintSizes = { int8 = 1; int16 = 2; int32 = 4; uint8 = 1; uint16 = 2; uint32 = 4; };
  cTypeOf = t: if t == "void" then "void" else cTypes.${t};
  stdintTypeOf = t: stdintTypes.${t};
  paramsOf = sig: lib.splitString "," (builtins.head (lib.splitString "->" sig));
  resultOf = sig: builtins.elemAt (lib.splitString "->" sig) 1;
  # Note: the lib assertion helper returns a Boolean, so it cannot be
  # applied as a function to a value; use an explicit if/throw here so
  # a refused entry fails evaluation with the intended message.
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
    if legacyVoid || valueReturn
    then sig
    else throw "pixel-c-companions: refusing unsupported C signature '${sig}': want sole void->void, 1..8 parameters from int8/int16/int32/int64 and a void result, or 1..10 parameters from int8/int16/int32/uint8/uint16/uint32 and a result from the same six tokens";
  # Note [Probe tables follow the signature grammar, never headers]:
  # a void result is the legacy grammar and always probes through the
  # signed cTypes/cSizes spellings (including int64->"signed long", so a
  # headerless legacy companion resolves instead of missing in
  # stdintTypes); a stdintTypes result is the value grammar and always
  # probes through stdintTypes/stdintSizes, headerful or not.  Header
  # presence only decides which declarations the probe includes.
  isValueReturn = sig: lib.hasAttr (resultOf sig) stdintTypes;
  probeTypesFor = sig: if isValueReturn sig then stdintTypes else cTypes;
  probeSizesFor = sig: if isValueReturn sig then stdintSizes else cSizes;
  probeTypeOfFor = sig: if isValueReturn sig then stdintTypeOf else cTypeOf;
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
    }) rawLibraries;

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
        printf 'void pixel_abi_probe_%s(void) {\n  %s (*const pixel_abi_check)(%s) = %s;\n  (void)pixel_abi_check;\n}\n' '${symbol}' '${probeResult}' '${lib.concatMapStringsSep ", " probeTypeOf (paramsOf sig)}' '${symbol}'
      } > "$stage/probe-${symbol}.c"
      $CC -std=c11 -Wall -Wextra -Werror=incompatible-pointer-types -Werror=implicit-function-declaration -fsyntax-only -I"$stage" "$stage/probe-${symbol}.c"
    '') (lib.attrNames entry.symbols)}
    $CC -std=c11 -O2 -fPIC -Wall -Wextra -Werror=incompatible-pointer-types -Werror=implicit-function-declaration ${if stdenv.hostPlatform.isDarwin then "-dynamiclib -install_name @rpath/${entry.image} -Wl,-undefined,error" else "-shared -Wl,--no-undefined"} -I"$stage" -o "$out/${entry.image}" "$stage/${entry.cSource}"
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
