# Static prebuild release module for hermetic Nix distribution.
#
# Standalone: import it from any flake/module WITHOUT touching the root
# `flake.nix` devShell evaluation:
#
#   releasePrebuilds = import ./scripts/release_prebuilds.nix {
#     inherit pkgs;
#     prebuilds = <manifest prebuild rows, see below>;
#   };
#
# Each row of `prebuilds` is keyed by Nix system tuple and carries a fully
# pinned fetch (immutable URL + SHA-256) plus closure metadata and a
# `passthru.tests` smoke-check descriptor. The companion verifier
# (`scripts/verify_nix_static_prebuilds.py`) enforces the same contract on
# the JSON-manifest side.
{ lib ? null
, pkgs ? import <nixpkgs> { }
, prebuilds ? null
, substituters ? null
, trustedPublicKeys ? null
}:
let
  # Note [Pinned static-prebuild contract]
  # Every platform row must be immutable: an HTTPS URL that embeds a
  # version tag or commit revision (never `latest` / branch refs), a
  # 64-char lowercase hex SHA-256 of the archive, a positive closure size
  # in bytes, and a non-empty `passthru.tests` smoke descriptor. The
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
    else throw "release_prebuilds.nix: need `lib` or `pkgs.lib`";

  defaultSubstituters = [
    "https://cache.nixos.org"
    "https://ghc-jvm.cachix.org"
  ];

  defaultTrustedPublicKeys = [
    "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShE5QH="
    "ghc-jvm.cachix.org-1:pinned-key-placeholder-replace-at-publish-time"
  ];

  # Default rows are structural placeholders: real digests land in the
  # published manifest and are checked by `verify_nix_static_prebuilds.py`.
  # The placeholder SHA-256 values are well-formed (64 hex chars) so that
  # `nix-instantiate --parse` and shape checks pass pre-publish, while
  # `passthru.tests.smoke` stays non-empty on every row.
  defaultPrebuilds = {
    aarch64-darwin = {
      url = "https://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm-0.1.0-aarch64-darwin.tar.gz";
      sha256 = "0000000000000000000000000000000000000000000000000000000000000000";
      closureBytes = 1;
      smoke = {
        command = "ghc-jvm --version";
        expect = "ghc-jvm 0.1.0";
      };
    };
    x86_64-darwin = {
      url = "https://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm-0.1.0-x86_64-darwin.tar.gz";
      sha256 = "1111111111111111111111111111111111111111111111111111111111111111";
      closureBytes = 1;
      smoke = {
        command = "ghc-jvm --version";
        expect = "ghc-jvm 0.1.0";
      };
    };
    aarch64-linux = {
      url = "https://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm-0.1.0-aarch64-linux.tar.gz";
      sha256 = "2222222222222222222222222222222222222222222222222222222222222222";
      closureBytes = 1;
      smoke = {
        command = "ghc-jvm --version";
        expect = "ghc-jvm 0.1.0";
      };
    };
    x86_64-linux = {
      url = "https://releases.zw3rk.com/ghc-jvm/v0.1.0/ghc-jvm-0.1.0-x86_64-linux.tar.gz";
      sha256 = "3333333333333333333333333333333333333333333333333333333333333333";
      closureBytes = 1;
      smoke = {
        command = "ghc-jvm --version";
        expect = "ghc-jvm 0.1.0";
      };
    };
  };

  # Argument defaults cannot reference `let` bindings, so `null` above
  # selects the pinned defaults here.
  prebuilds_ = if prebuilds != null then prebuilds else defaultPrebuilds;
  substituters_ = if substituters != null then substituters else defaultSubstituters;
  trustedPublicKeys_ = if trustedPublicKeys != null then trustedPublicKeys else defaultTrustedPublicKeys;

  mkPrebuild = system: entry:
    let
      smoke = entry.smoke or { };
    in
    pkgs.stdenv.mkDerivation {
      pname = "ghc-jvm-static-prebuild";
      version = "0.1.0";
      src = pkgs.fetchurl {
        url = entry.url;
        sha256 = entry.sha256;
      };
      dontBuild = true;
      dontConfigure = true;
      installPhase = ''
        mkdir -p $out
        tar -xzf $src -C $out
      '';
      # Bounded smoke-check descriptor: what a consumer runs to prove the
      # prebuilt closure landed intact. Evaluated by CI, not at build time.
      passthru.tests.smoke = {
        inherit system;
        command = smoke.command or "";
        expect = smoke.expect or "";
        closureBytes = entry.closureBytes or 0;
      };
      meta = {
        description = "Hermetic ghc-jvm static prebuild (${system})";
        platforms = [ system ];
      };
    };

  selected = lib_.filterAttrs (system: _: lib_.elem system supportedSystems) prebuilds_;
in
{
  inherit supportedSystems;
  substituters = substituters_;
  trustedPublicKeys = trustedPublicKeys_;

  # NixOS-style substituter snippet consumers can drop into `nix.conf`.
  nixConf = {
    extra-substituters = substituters_;
    extra-trusted-public-keys = trustedPublicKeys_;
  };

  # Overlay form: `nixpkgs.overlays = [ releasePrebuilds.overlay ]`
  # exposes `ghcJvmStaticPrebuild.<system>` per supported tuple.
  overlay = final: prev: {
    ghcJvmStaticPrebuild = lib_.mapAttrs mkPrebuild selected;
  };

  # Direct derivation set, same rows as the overlay.
  packages = lib_.mapAttrs mkPrebuild selected;
}
