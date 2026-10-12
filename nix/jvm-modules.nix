# SPDX-License-Identifier: Apache-2.0
#
# W0.3: pinned-JDK Java module builds for the RTS and compiler.
# Each derivation compiles one module with temurin-bin-25 and emits a
# deterministic JAR plus a class tree for in-process tests.
{ lib
, stdenvNoCC
, jdk
, bcprov
}:

let
  javacFlags = "--release 25 -Xlint:all -Werror";
  jarDate = "2000-01-01T00:00:00Z";

  mkJavaModule = {
    pname
    , version ? "0.1"
    , srcRoot
    , srcFileset
    , classpathDirs ? []
  }:
    stdenvNoCC.mkDerivation {
      inherit pname version;
      src = lib.fileset.toSource {
        root = srcRoot;
        fileset = srcFileset;
      };
      nativeBuildInputs = [ jdk ];
      dontConfigure = true;
      buildPhase = ''
        runHook preBuild
        mkdir -p classes
        mapfile -t sources < <(find . -name '*.java' | LC_ALL=C sort)
        if [ ''${#sources[@]} -eq 0 ]; then
          echo "no Java sources in $pname" >&2
          exit 1
        fi
        cp_args=(${lib.concatStringsSep " " (map (d: ''"${d}"'') classpathDirs)})
        if [ ''${#cp_args[@]} -gt 0 ]; then
          IFS=:
          javac ${javacFlags} -cp "''${cp_args[*]}" -d classes "''${sources[@]}"
          unset IFS
        else
          javac ${javacFlags} -d classes "''${sources[@]}"
        fi
        runHook postBuild
      '';
      installPhase = ''
        runHook preInstall
        mkdir -p "$out/lib" "$out/classes"
        cp -a classes/. "$out/classes/"
        (
          cd classes
          jar --create --no-manifest --date=${jarDate} \
            --file "$out/lib/${pname}.jar" \
            $(find . -name '*.class' | LC_ALL=C sort)
        )
        runHook postInstall
      '';
    };
in
rec {
  ghc-jvm-rts = mkJavaModule {
    pname = "ghc-jvm-rts";
    srcRoot = ../jvm/rts;
    srcFileset = ../jvm/rts/src;
    classpathDirs = [ "${bcprov}" ];
  };

  ghc-jvm-compiler = mkJavaModule {
    pname = "ghc-jvm-compiler";
    srcRoot = ../jvm/compiler;
    srcFileset = ../jvm/compiler/src;
    classpathDirs = [ "${ghc-jvm-rts}/classes" ];
  };

  ghc-jvm-rts-test = mkJavaModule {
    pname = "ghc-jvm-rts-test";
    srcRoot = ../jvm/rts;
    srcFileset = ../jvm/rts/test;
    classpathDirs = [ "${ghc-jvm-rts}/classes" "${bcprov}" ];
  };

  # W0.8: CompilerAbiCheck and siblings under jvm/compiler/test. Wired here so
  # W0.3's Makefile can compile+run them once those sources land (B3R-4).
  ghc-jvm-compiler-test = mkJavaModule {
    pname = "ghc-jvm-compiler-test";
    srcRoot = ../jvm/compiler;
    srcFileset = ../jvm/compiler/test;
    classpathDirs = [
      "${ghc-jvm-rts}/classes"
      "${ghc-jvm-compiler}/classes"
    ];
  };
}
