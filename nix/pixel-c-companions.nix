# SPDX-License-Identifier: Apache-2.0
# Pure, offline derivation building the explicit-only, hash-pinned C
# companions for approved upstream testsuite fixtures (currently exactly
# two, in this order: the T23034 ccall companion first, then the
# headerless T22012 companion).  Inputs are only the flake-pinned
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
# per symbol, one unsafe signed-integral function: either the sole
# zero-parameter spelling ``void->void`` (never ``->void``, never an
# inferred zero) or 1..8 parameters drawn from
# int8/int16/int32/int64 with a void result.  Mixed ``void`` tokens
# refuse at eval time.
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
  ];

  # -- Signature / name validation (eval-time, fail-closed) -------------
  cTypes = {
    int8 = "signed char";
    int16 = "signed short";
    int32 = "signed int";
    int64 = "signed long";
  };
  cSizes = { int8 = 1; int16 = 2; int32 = 4; int64 = 8; };
  cTypeOf = t: if t == "void" then "void" else cTypes.${t};
  paramsOf = sig: lib.splitString "," (builtins.head (lib.splitString "->" sig));
  # Note: the lib assertion helper returns a Boolean, so it cannot be
  # applied as a function to a value; use an explicit if/throw here so
  # a refused entry fails evaluation with the intended message.
  checkedSig = sig:
    let
      parts = lib.splitString "->" sig;
      params = paramsOf sig;
    in
    if lib.length parts == 2 && builtins.elemAt parts 1 == "void"
        && ((params == [ "void" ])
          || (lib.length params >= 1 && lib.length params <= 8
            && lib.all (p: lib.hasAttr p cTypes) params))
    then sig
    else throw "pixel-c-companions: refusing unsupported C signature '${sig}': want sole void->void or 1..8 parameters from int8/int16/int32/int64 and a void result";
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
      let sig = entry.symbols.${symbol}; in ''
      {
        ${if sig == "void->void"
          then "printf '#include \"%s\"\\n' '${entry.cSource}'"
          else lib.concatMapStringsSep "\n" (h: "printf '#include \"%s\"\\n' '${h}'") entry.headers}
        ${lib.concatMapStringsSep "\n" (t:
          "printf '_Static_assert(sizeof(%s) == %s, \"LP64 signed width for %s\");\\n' '${cTypes.${t}}' '${toString cSizes.${t}}' '${t}'")
          (lib.filter (t: t != "void") (lib.unique (paramsOf sig)))}
        printf 'void pixel_abi_probe_%s(void) {\n  void (*const pixel_abi_check)(%s) = %s;\n  (void)pixel_abi_check;\n}\n' '${symbol}' '${lib.concatMapStringsSep ", " cTypeOf (paramsOf sig)}' '${symbol}'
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
