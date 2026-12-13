# SPDX-License-Identifier: Apache-2.0
{
  description = "GHC Haskell on the JVM — Stable Haskell GHC 9.14 frontend pin";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    ghc-src = {
      url = "github:stable-haskell/ghc/2c2ebfa8a18a017f023d3681efc98e6731281abd";
      flake = false;
    };
    cabal-src = {
      url = "github:stable-haskell/cabal/01d053ac98e93b24f2f93234f0dbf185c63f1a88";
      flake = false;
    };
    hsc2hs-src = {
      url = "github:stable-haskell/hsc2hs/d07eea1260894ce5fe456f881fbc62366c9eb1b7";
      flake = false;
    };
    hackage-security-src = {
      url = "github:stable-haskell/hackage-security/baaad2e189a8203966f7d3f752a348f02eefd1b2";
      flake = false;
    };
    hpc-bin-src = {
      url = "github:stable-haskell/hpc-bin/5923da3fe77993b7afc15b5163cffcaa7da6ecf5";
      flake = false;
    };
  };

  # Optional iohk-nix flake input (INV-FFI-004 Addendum): wire
  # ``iohk-nix = { url = "github:input-output-hk/iohk-nix"; flake = false; };``
  # into ``inputs`` above and thread ``iohk-nix`` through here plus the
  # ``flagshipNative`` call below when network allows a
  # ``nix flake lock`` update.  Until then ``iohkNix = null`` keeps
  # offline evaluation working; see
  # ``nix/flagship-native-deps.nix`` (Note [INV-FFI-004 ...]).
  outputs = { self, nixpkgs, ghc-src, cabal-src, hsc2hs-src, hackage-security-src, hpc-bin-src }:
    let
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
    in
    {
      packages = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          cabalInstall317 = pkgs.callPackage ./nix/cabal-install-317.nix {
            inherit cabal-src;
            bootstrapGhc = pkgs.haskell.compiler.ghc984;
          };
          bcprovJdk18on183 = pkgs.callPackage ./nix/bcprov-1.83.nix { };
          jvmModules = import ./nix/jvm-modules.nix {
            inherit (pkgs) lib stdenvNoCC;
            jdk = pkgs.temurin-bin-25;
            bcprov = bcprovJdk18on183;
          };
          nativeGhc = pkgs.callPackage ./nix/native-ghc.nix {
            inherit ghc-src cabal-src hsc2hs-src hackage-security-src hpc-bin-src cabalInstall317;
            ghcSrcRev = ghc-src.rev;
            bootstrapGhc = pkgs.haskell.compiler.ghc984;
            # Semantic path: hsc2hs OptP diag off (wire 16 was diagnostic-only).
            optpHsc2hsDiagBuild = false;
            # Rev49 host CG argv capture: 132000Z attempt consumed; restored false.
            optpCgArgvCaptureBuild = false;
          };
        in
        {
          ghc-src = ghc-src;
          cabal-src = cabal-src;
          hsc2hs-src = hsc2hs-src;
          hackage-security-src = hackage-security-src;
          hpc-bin-src = hpc-bin-src;
          jdk = pkgs.temurin-bin-25;
          bcprov-jdk18on-1-83 = bcprovJdk18on183;
          ghc-jvm-rts = jvmModules.ghc-jvm-rts;
          ghc-jvm-rts-test = jvmModules.ghc-jvm-rts-test;
          bootstrap-ghc = pkgs.haskell.compiler.ghc984;
          native-ghc = nativeGhc;
          ghc-hackage-offline-tarballs = (pkgs.callPackage ./nix/native-ghc.nix {
            inherit ghc-src cabal-src hsc2hs-src hackage-security-src hpc-bin-src cabalInstall317;
            ghcSrcRev = ghc-src.rev;
            bootstrapGhc = pkgs.haskell.compiler.ghc984;
          }).passthru.hackageTarballs;
          # Explicit-only signed C companions for approved upstream
          # testsuite fixtures, built from flake-pinned ghc-src with
          # nixpkgs stdenv.cc (see nix/pixel-c-companions.nix).  The
          # store path is /nix/store/<hash>-ghc-jvm-pixel-c-companions
          # and carries manifest.json plus the post-fixup-signed image.
          pixel-c-companions = pkgs.callPackage ./nix/pixel-c-companions.nix {
            inherit ghc-src;
          };
          cabal-install-317 = cabalInstall317;
          cabal-317-bootstrap-sources = cabalInstall317.passthru.bootstrapSources;
          d9c-attribution-probe-stimulus = pkgs.callPackage ./nix/d9c-attribution-probe-stimulus.nix { };
          # INV-FFI-004 flagship native-dep manifest (pure eval, no build).
          # ``iohkNix = null`` keeps offline evaluation working; pass the
          # pinned ``iohk-nix`` flake input once ``nix flake lock`` can
          # reach the network (see module header).
          flagship-native-deps-manifest = (pkgs.callPackage ./nix/flagship-native-deps.nix {
            iohkNix = null;
          }).manifestDrv;
          # Pure-eval JSON string of the same manifest (``nix eval --raw``
          # needs no build closure, so this is the offline verification
          # path; materializing ``manifestDrv`` needs a stdenv closure).
          flagship-native-deps-json = (pkgs.callPackage ./nix/flagship-native-deps.nix {
            iohkNix = null;
          }).manifestJson;
        } // (if system == "aarch64-darwin" then {
          # Goal 0022 / ADR 0010. The oracle is the store path bound in
          # artifacts/native-ghc/manifest.json, NOT `native-ghc` above, which
          # no longer evaluates to that path. builtins.storePath is the one
          # reason this output needs `nix build --impure`.
          ghc-jvm-frontend = pkgs.callPackage ./nix/ghc-jvm-frontend.nix {
            oracle = builtins.storePath
              (builtins.fromJSON (builtins.readFile ./artifacts/native-ghc/manifest.json)).nix_output_path;
          };
        } else {
          # Non-Darwin builders (e.g. x86_64-linux-9) build the frontend
          # against their own platform's `native-ghc` oracle derivation.
          ghc-jvm-frontend = pkgs.callPackage ./nix/ghc-jvm-frontend.nix {
            oracle = nativeGhc;
          };
        }));

      devShells = forAllSystems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          flagshipNative = pkgs.callPackage ./nix/flagship-native-deps.nix {
            iohkNix = null;
          };
          pixelCCompanions = pkgs.callPackage ./nix/pixel-c-companions.nix {
            inherit ghc-src;
          };
        in
        {
          # INV-FFI-004 flagship native-dep shell: every native C/C++
          # library flagship apps may link, provisioned via pinned Nix
          # only (cardano crypto per the iohk-nix crypto schema; see
          # ``nix/flagship-native-deps.nix``).  Separate from ``default``
          # so existing ``nix develop`` keeps working unchanged.
          flagship-native = pkgs.mkShell {
            name = "ghc-jvm-flagship-native";
            packages = with pkgs; [
              zlib
              sqlite
              ncurses
              gmp
              libffi
              pkg-config
            ];
            GHC_JVM_FLAGSHIP_NATIVE_MANIFEST = "${flagshipNative.manifestDrv}";
            GHC_JVM_FLAGSHIP_CRYPTO_PROVENANCE = flagshipNative.cryptoProvenance;
          };
          # Hermetic Pixel-runner shell (w254-03): everything a clean
          # fast Pixel run needs, pinned via nixpkgs -- pinned JDK 25,
          # Python, gnumake, coreutils, gnused/findutils, nix itself,
          # and the GHC source-tree tools (bootstrap GHC, autoconf
          # stack, git).  Separate from ``default`` so existing
          # ``nix develop`` keeps working unchanged:
          # ``nix develop --ignore-environment .#pixel-runner``.
          pixel-runner = pkgs.mkShell {
            name = "ghc-jvm-pixel-runner";
            packages = with pkgs; [
              temurin-bin-25
              python312
              python312Packages.jsonschema
              gnumake
              coreutils
              gnused
              findutils
              nix
              git
              haskell.compiler.ghc984
              autoconf
              automake
              libtool
              pkg-config
              gmp
              ncurses
              zlib
            ];
            JAVA_HOME = "${pkgs.temurin-bin-25}";
            GHC0 = "${pkgs.haskell.compiler.ghc984}/bin/ghc";
            GHC_JVM_PROFILE = "stable-ghc-9.14";
            GHC_JVM_SRC = "${ghc-src}";
            # Pinned C-companion index (manifest.json in the immutable
            # pixel-c-companions store path) for Pixel runs only.  This
            # is an explicit index path, never an arbitrary compiler:
            # no CC is exported here or anywhere else.
            GHC_JVM_TEST_C_INDEX = "${pixelCCompanions}/manifest.json";
          };
          default = pkgs.mkShell {
            name = "ghc-jvm";
            packages = with pkgs; [
              git
              gnumake
              # install-tool-runtime-roots shells out to one bounded
              # offline `nix path-info --recursive` query at install
              # time; the recipe canonicalizes the found nix to its
              # /nix/store target and refuses anything else.
              nix
              python312
              python312Packages.jsonschema
              llvmPackages_21.llvm
              temurin-bin-25
              dotnetCorePackages.sdk_10_0
              wasmtime
              nodejs_24
              haskell.compiler.ghc984
              cabal-install
              autoconf
              automake
              libtool
              pkg-config
              gmp
              ncurses
              zlib
            ];
            JAVA_HOME = "${pkgs.temurin-bin-25}";
            DOTNET_ROOT = "${pkgs.dotnetCorePackages.sdk_10_0}/share/dotnet";
            DOTNET_CLI_TELEMETRY_OPTOUT = "1";
            GHC0 = "${pkgs.haskell.compiler.ghc984}/bin/ghc";
            GHC_JVM_PROFILE = "stable-ghc-9.14";
            GHC_JVM_SRC = "${ghc-src}";
          };
        });
    };
}
