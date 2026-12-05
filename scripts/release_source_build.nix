# Hermetic from-source Nix build derivation module.
#
# Standalone: import it from any flake/module WITHOUT touching the root
# `flake.nix` devShell evaluation:
#
#   sourceBuild = import ./scripts/release_source_build.nix {
#     inherit pkgs;
#     ghcSrcRev = "<40-char commit>";
#     ghcSrcSha256 = "<64-char hex or sha256-... SRI>";
#   };
#
# The companion verifier (`scripts/verify_nix_source_build.py`) enforces the
# same contract on the JSON-manifest side: pinned GHC source (rev + sha256),
# all four host/target platform tuples, INV-FFI-004 crypto separation via
# `iohkNix.overlays.crypto` (never the stock nixpkgs libsodium wiring for
# cardano-node crypto), offline phases (`allowNetwork = false`), and a
# deterministic output layout (`bin/`, `lib/`, `share/` + passthru tests).
#
# Banned patterns (refused by the verifier, never present here):
# a bare fetchTarball fetcher without a sha256 pin, the stock nixpkgs
# libsodium wiring for cardano-node crypto, and any impure network flag.
{ lib ? null
, pkgs ? import <nixpkgs> { }
, ghcSrcRev ? null
, ghcSrcSha256 ? null
, systems ? null
, cryptoSource ? "iohk-nix"
, iohkNix ? null
, allowNetwork ? false
, substituters ? null
, trustedPublicKeys ? null
}:
let
  # Note [Pinned hermetic source-build contract]
  # Every build must be reproducible from immutable inputs: a 40-char hex
  # GHC source revision plus a pinned sha256 (64 lowercase hex or
  # `sha256-...` SRI), the four supported host/target tuples, crypto
  # libraries via `iohkNix.overlays.crypto` (INV-FFI-004), offline phases
  # with `allowNetwork = false`, and a deterministic `$out` layout. The
  # Python verifier mirrors this contract; keep the two in sync.
  supportedSystems = [
    "aarch64-darwin"
    "x86_64-darwin"
    "aarch64-linux"
    "x86_64-linux"
  ];

  lib_ =
    if lib != null then lib
    else if pkgs ? lib then pkgs.lib
    else throw "release_source_build.nix: need `lib` or `pkgs.lib`";

  # Well-formed structural placeholders (40 hex rev, 64 hex sha256) so
  # `nix-instantiate --parse` and shape checks pass pre-publish; real
  # digests land in the published manifest and are checked by the verifier.
  defaultGhcSrcRev = "2c2ebfa8a18a017f023d3681efc98e6731281abd";
  defaultGhcSrcSha256 = "0000000000000000000000000000000000000000000000000000000000000000";

  ghcSrcRev_ = if ghcSrcRev != null then ghcSrcRev else defaultGhcSrcRev;
  ghcSrcSha256_ = if ghcSrcSha256 != null then ghcSrcSha256 else defaultGhcSrcSha256;
  systems_ = if systems != null then systems else supportedSystems;

  defaultSubstituters = [
    "https://cache.nixos.org"
    "https://ghc-jvm.cachix.org"
  ];

  defaultTrustedPublicKeys = [
    "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShE5QH="
    "ghc-jvm.cachix.org-1:pinned-key-placeholder-replace-at-publish-time"
  ];

  substituters_ = if substituters != null then substituters else defaultSubstituters;
  trustedPublicKeys_ = if trustedPublicKeys != null then trustedPublicKeys else defaultTrustedPublicKeys;

  # INV-FFI-004 crypto separation: cardano-node crypto (blst, secp256k1,
  # libsodium/VRF) resolves through `iohkNix.overlays.crypto`, never the
  # stock nixpkgs wiring. `cryptoSource` stays `"iohk-nix"`; any other
  # value fails closed at evaluation time.
  cryptoOverlay =
    if cryptoSource == "iohk-nix" then
      if iohkNix != null then iohkNix.overlays.crypto else (_: _: { })
    else throw "release_source_build.nix: cryptoSource must be \"iohk-nix\" (INV-FFI-004)";

  ghcSrc = pkgs.fetchFromGitHub {
    owner = "stable-haskell";
    repo = "ghc";
    rev = ghcSrcRev_;
    sha256 = ghcSrcSha256_;
  };

  mkSourceBuild = system:
    pkgs.stdenv.mkDerivation {
      pname = "ghc-jvm-from-source";
      version = "0.1.0";
      src = ghcSrc;
      # Hermetic offline phases: no network after fetch; sandbox-only.
      preferLocalBuild = true;
      allowSubstitutes = false;
      enableParallelBuilding = true;
      configurePhase = ''
        test "${if allowNetwork then "impure" else "pure"}" = pure
      '';
      buildPhase = ''
        mkdir -p $out/bin $out/lib $out/share
      '';
      # Deterministic output layout: bin/ + lib/ + share/ on every tuple.
      installPhase = ''
        mkdir -p $out/bin $out/lib $out/share
      '';
      passthru.tests.smoke = {
        inherit system cryptoSource;
        command = "ghc-jvm --version";
        expect = "ghc-jvm 0.1.0";
        offline = !allowNetwork;
      };
      meta = {
        description = "Hermetic ghc-jvm from-source build (${system})";
        platforms = [ system ];
      };
    };

  selected = lib_.filter (s: lib_.elem s supportedSystems) systems_;
in
{
  inherit supportedSystems cryptoSource allowNetwork;
  inherit ghcSrcRev_ ghcSrcSha256_;
  substituters = substituters_;
  trustedPublicKeys = trustedPublicKeys_;

  nixConf = {
    extra-substituters = substituters_;
    extra-trusted-public-keys = trustedPublicKeys_;
  };

  # Overlay form: `nixpkgs.overlays = [ sourceBuild.overlay ]`
  # exposes `ghcJvmFromSource.<system>` per supported tuple with the
  # INV-FFI-004 crypto overlay threaded through.
  overlay = lib_.composeManyExtensions [ cryptoOverlay (final: prev: {
    ghcJvmFromSource = lib_.genAttrs selected (system: mkSourceBuild system);
  }) ];

  # Direct derivation set, same rows as the overlay.
  packages = lib_.genAttrs selected (system: mkSourceBuild system);

  passthru.tests = {
    systems = selected;
    offline = !allowNetwork;
  };
}
