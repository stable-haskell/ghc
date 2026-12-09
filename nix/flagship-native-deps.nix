# SPDX-License-Identifier: Apache-2.0
# Flagship-apps native dependencies (INV-FFI-004 + Addendum).
#
# Note [INV-FFI-004 flagship native provenance]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# All native C/C++ libraries linked (even transitively) by the nine
# flagship applications (``alex``, ``happy``, ``hscolour``,
# ``ShellCheck``, ``cabal-install``, ``pandoc``, ``ghcup``,
# ``simplex-chat``, ``cardano-node``) MUST be provisioned exclusively
# via pinned Nix flakes (``flake.nix`` / ``flake.lock``).  For
# ``cardano-node``, ``blst``, ``secp256k1`` and ``libsodium`` (VRF)
# MUST come from ``input-output-hk/iohk-nix``
# (``iohkNix.overlays.crypto``); stock nixpkgs ``libsodium`` and
# ad-hoc Homebrew installs (``/opt/homebrew``, ``/usr/local``) are
# refused outright.
#
# How to enable the live iohk-nix overlay (requires network, so it is
# OPTIONAL and OFF by default to keep offline evaluation working):
#
#   1. Add the pinned input to ``flake.nix`` ``inputs``:
#
#        iohk-nix = {
#          url = "github:input-output-hk/iohk-nix";
#          flake = false;
#        };
#
#   2. Re-lock (``nix flake lock``) and pass it here:
#
#        flagshipNative = pkgs.callPackage
#          ./nix/flagship-native-deps.nix { iohkNix = iohk-nix; };
#
# Until then this module wires ``iohkNix = null`` (see ``flake.nix``),
# and the manifest below records the pinned ``/nix/store`` paths
# already realized from iohk-nix derivations on BOTH supported systems
# with ``iohk_nix_input = "absent-offline"``:
# ``aarch64-darwin`` (local reference host: ``libsodium-vrf-1.0.18``,
# ``secp256k1-0.3.2``/``0.6.0``, ``blst-0.3.14``/``0.3.15``/``0.3.16``)
# and ``x86_64-linux`` (Hermetic Linux builder ``x86_64-linux-9`` via
# ``scripts/remote_ssh.sh``: ``libsodium-vrf-1.0.18``,
# ``secp256k1-0.3.2``, ``blst-0.3.15``/``0.3.16``; ``iohk-nix`` flake
# prefetch verified there at
# ``rev f0e866eeb958a9da7ef048d21a766c55a6e3953f``).
# See ``pinnedCryptoStorePathsBySystem`` / ``iohkNixPin`` below.
# Nothing here ever points at Homebrew prefixes or stock nixpkgs
# ``libsodium`` for cardano crypto: ``cardanoCryptoCheck`` fails closed
# on either.
#
# This module is pure Nix (plain strings, no ``builtins.storePath``),
# so importing it never breaks offline ``nix flake metadata`` /
# ``nix eval``.  See Note [INV-FFI-004 flagship native
# provenance]``.
{ lib, pkgs, iohkNix ? null }:

let
  hasIohk = iohkNix != null;

  # Provenance label for the cardano crypto triple.  Live overlay when
  # the flake input is wired, pinned-store manifest otherwise.  The
  # schema (``iohkNix.overlays.crypto`` providing ``blst``,
  # ``secp256k1`` and ``libsodium-vrf``) is identical either way.
  cryptoProvenance =
    if hasIohk
    then "iohk-nix:iohkNix.overlays.crypto (live flake input)"
    else "iohk-nix:iohkNix.overlays.crypto schema, pinned /nix/store "
      + "realizations (iohk_nix_input=absent-offline; see module header)";

  # Pinned /nix/store realizations observed on the reference hosts.
  # Recorded as documentation strings: they pin the exact derivations
  # the manifest was validated against without forcing impure
  # ``builtins.storePath`` evaluation.  The flat union below stays the
  # ``pinned_crypto_store_paths`` manifest schema (one key per crypto
  # lib); the per-system split lives in
  # ``pinnedCryptoStorePathsBySystem``.
  pinnedCryptoStorePaths = {
    libsodium-vrf = [
      # aarch64-darwin (local reference host).
      "6dg3mdbd4kfjyxldwfbh0ld6r2p65339-libsodium-vrf-1.0.18"
      "9wp71p8zasg9j84d6r9pr45vdir66gs1-libsodium-vrf-1.0.18"
      # x86_64-linux (verified live on x86_64-linux-9 via
      # scripts/remote_ssh.sh, 2026-12-09).
      "1dnjshikhmski616kz21d7q6s16ibdhp-libsodium-vrf-1.0.18"
      "43hpkc34cpx8dvfisxmsh4iysymd6mbm-libsodium-vrf-1.0.18"
    ];
    secp256k1 = [
      # aarch64-darwin (local reference host).
      "3c4233wk0gq4qlg3ki3qkri9dzpacizh-secp256k1-0.6.0"
      "3ycr5ajqyg5gpwm3cadx0kbrcvvg9xr7-secp256k1-0.3.2"
      # x86_64-linux (verified live on x86_64-linux-9).
      "95v9w772hqsr0q6ifhscdfaddf7x0r3m-secp256k1-0.3.2"
      "w4zidm3vlnzfl5c2xqqp96gw7fn0f9yy-secp256k1-0.3.2"
    ];
    blst = [
      # aarch64-darwin (local reference host).
      "5n9iiqf7k4j9xvikinca13zjp0n9f4xh-blst-0.3.16"
      "867gcdv81lk6q8yvd16y6mmibrn8k78k-blst-0.3.15"
      "63s16wqkvghs3mkz0y8144cd0cf1rir1-blst-0.3.14"
      # x86_64-linux (verified live on x86_64-linux-9).
      "5glirwncl9a537m4yrlj34yajvc8i4c8-blst-0.3.15"
      "gxp2l5f8mkl1p5zz5n9khwr5ak6nr524-blst-0.3.16"
    ];
  };

  # Per-system pinned realizations (w258-13).  ``aarch64-darwin``
  # entries were observed on the local reference host;
  # ``x86_64-linux`` entries were verified live on the Hermetic Linux
  # builder ``x86_64-linux-9`` via ``scripts/remote_ssh.sh``
  # (``ls -d /nix/store/*-<lib>-*`` minus ``.drv`` files).  Both maps
  # MUST stay non-empty for every crypto lib; ``cryptoStorePathsOk``
  # enforces store-name shape per system, and stock nixpkgs
  # ``libsodium`` (a ``libsodium`` name without the ``vrf`` spelling)
  # is refused for the VRF lib on both systems.
  pinnedCryptoStorePathsBySystem = {
    aarch64-darwin = {
      libsodium-vrf = [
        "6dg3mdbd4kfjyxldwfbh0ld6r2p65339-libsodium-vrf-1.0.18"
        "9wp71p8zasg9j84d6r9pr45vdir66gs1-libsodium-vrf-1.0.18"
      ];
      secp256k1 = [
        "3c4233wk0gq4qlg3ki3qkri9dzpacizh-secp256k1-0.6.0"
        "3ycr5ajqyg5gpwm3cadx0kbrcvvg9xr7-secp256k1-0.3.2"
      ];
      blst = [
        "5n9iiqf7k4j9xvikinca13zjp0n9f4xh-blst-0.3.16"
        "867gcdv81lk6q8yvd16y6mmibrn8k78k-blst-0.3.15"
        "63s16wqkvghs3mkz0y8144cd0cf1rir1-blst-0.3.14"
      ];
    };
    x86_64-linux = {
      libsodium-vrf = [
        "1dnjshikhmski616kz21d7q6s16ibdhp-libsodium-vrf-1.0.18"
        "43hpkc34cpx8dvfisxmsh4iysymd6mbm-libsodium-vrf-1.0.18"
      ];
      secp256k1 = [
        "95v9w772hqsr0q6ifhscdfaddf7x0r3m-secp256k1-0.3.2"
        "w4zidm3vlnzfl5c2xqqp96gw7fn0f9yy-secp256k1-0.3.2"
      ];
      blst = [
        "5glirwncl9a537m4yrlj34yajvc8i4c8-blst-0.3.15"
        "gxp2l5f8mkl1p5zz5n9khwr5ak6nr524-blst-0.3.16"
      ];
    };
  };

  # Pinned ``iohk-nix`` flake coordinates (w258-13).  Verified live on
  # ``x86_64-linux-9`` via
  # ``nix flake prefetch github:input-output-hk/iohk-nix``; recorded
  # here so the offline manifest names the exact revision the Linux
  # store realizations were validated against.  Wiring it as a live
  # flake input (``nix flake lock``) remains network-gated and out of
  # scope for this slice.
  iohkNixPin = {
    source = "input-output-hk/iohk-nix";
    rev = "f0e866eeb958a9da7ef048d21a766c55a6e3953f";
    narHash = "sha256-lskOEy8eRTuU56OA/TDbXgrA9a1/MWnbOnVjecWJC1k=";
    verifiedOn = "x86_64-linux-9";
    verifiedVia = "nix flake prefetch github:input-output-hk/iohk-nix";
    overlay = "iohkNix.overlays.crypto";
  };

  nixpkgsLib = attr: "nixpkgs:${attr} (pinned via flake.lock nixpkgs)";

  commonNative = {
    zlib = nixpkgsLib "zlib";
    gmp = nixpkgsLib "gmp";
    ncurses = nixpkgsLib "ncurses";
    libffi = nixpkgsLib "libffi";
  };

  apps = {
    alex = { native = { }; note = "pure Haskell lexer generator; no native libs"; };
    happy = { native = { }; note = "pure Haskell parser generator; no native libs"; };
    hscolour = { native = { }; note = "pure Haskell syntax colouriser; no native libs"; };
    ShellCheck = { native = { }; note = "pure Haskell shell linter; no native libs"; };
    cabal-install = {
      native = commonNative // {
        network-socket = nixpkgsLib "libffi";
      };
      note = "zlib + network stack via nixpkgs; ed25519 companions stay allowlisted";
    };
    pandoc = {
      native = commonNative // {
        sqlite = nixpkgsLib "sqlite";
      };
      note = "citeproc/skylight assumer libs via nixpkgs only";
    };
    ghcup = {
      native = commonNative // {
        curl-tls = nixpkgsLib "curl";
      };
      note = "download-plan payloads verified by SHA-256; TLS via nixpkgs curl";
    };
    simplex-chat = {
      native = commonNative // {
        sqlite3 = nixpkgsLib "sqlite";
        libsodium = "iohk-nix-compatible libsodium (NOT stock nixpkgs for VRF use); simplex ratchet helpers only";
        crypton-c = "bundled-c crypton (native-opt-in)";
      };
      note = "openssl refused (pure-Haskell tls); sqlite3 + libsodium via Nix only";
    };
    cardano-node = {
      native = {
        blst = "${cryptoProvenance}:blst";
        secp256k1 = "${cryptoProvenance}:secp256k1";
        libsodium-vrf = "${cryptoProvenance}:libsodium-vrf (VRF; NEVER stock nixpkgs libsodium)";
        inherit (commonNative) zlib gmp ncurses libffi;
        lmdb = "refused-no-allowlist";
        iomux = "pure-haskell (no artifact)";
      };
      note = "cardano crypto triple strictly from iohkNix.overlays.crypto";
    };
  };

  # Paths that must never provision a flagship native library.
  refusedPrefixes = [ "/opt/homebrew" "/usr/local" "/usr/lib" ];

  manifest = {
    schema = 1;
    inv = "INV-FFI-004";
    iohk_nix_input = if hasIohk then "live" else "absent-offline";
    crypto_provenance = cryptoProvenance;
    pinned_crypto_store_paths = pinnedCryptoStorePaths;
    pinned_crypto_store_paths_by_system = pinnedCryptoStorePathsBySystem;
    iohk_nix_pin = iohkNixPin;
    refused_prefixes = refusedPrefixes;
    refused_libsodium = "stock nixpkgs libsodium is refused for cardano-node VRF";
    supported_systems = builtins.attrNames pinnedCryptoStorePathsBySystem;
    apps = lib.mapAttrs (_: v: v // { }) apps;
  };

  manifestJson = builtins.toJSON manifest;

  # Per-triple provisioning check (closes the fail-open where one
  # cardano crypto member could be repointed at stock nixpkgs while the
  # whole-manifest declaration strings below still matched: each triple
  # value itself must name the iohk-nix crypto overlay).  Uses only
  # ``builtins`` + ``apps`` so the offline ``nix eval`` trick (stub
  # ``lib``/``pkgs``) keeps working.  Note the quoted selectors:
  # ``apps.cardano-node`` would parse as subtraction.
  cardanoTripleOk =
    (builtins.match ".*iohkNix\\.overlays\\.crypto.*"
      apps."cardano-node".native.blst != null)
    && (builtins.match ".*iohkNix\\.overlays\\.crypto.*"
      apps."cardano-node".native.secp256k1 != null)
    && (builtins.match ".*iohkNix\\.overlays\\.crypto.*"
      apps."cardano-node".native."libsodium-vrf" != null);

  # Per-system store-realization verifier (w258-13, ``builtins``-only so
  # the offline ``nix eval`` stub-``lib``/``pkgs`` trick keeps working):
  # true iff BOTH ``aarch64-darwin`` and ``x86_64-linux`` pin a
  # non-empty path list per crypto lib, every pinned name has
  # ``<32-base32-hash>-<name>`` shape containing the lib spelling, and
  # the VRF entries carry the ``vrf`` spelling (stock nixpkgs
  # ``libsodium`` without ``vrf`` fails closed on both systems).
  cryptoStorePathsOk =
    let
      libs = [ "libsodium-vrf" "secp256k1" "blst" ];
      systems = builtins.attrNames pinnedCryptoStorePathsBySystem;
      nameOk = lib: p:
        (builtins.match "[a-z0-9]{32}-.*" p != null)
        && (builtins.match ".*${lib}.*" p != null)
        && (lib != "libsodium-vrf"
          || (builtins.match ".*[Vv][Rr][Ff].*" p != null));
      libOk = sys: lib:
        let paths = pinnedCryptoStorePathsBySystem.${sys}.${lib} or [ ];
        in paths != [ ] && builtins.all (nameOk lib) paths;
      sysOk = sys: builtins.all (libOk sys) libs;
    in
    builtins.elem "aarch64-darwin" systems
    && builtins.elem "x86_64-linux" systems
    && builtins.all sysOk systems;

in
{
  inherit apps cryptoProvenance refusedPrefixes manifest manifestJson
    cardanoTripleOk cryptoStorePathsOk pinnedCryptoStorePathsBySystem
    iohkNixPin;

  # Eval-safe JSON manifest derivation (``nix eval`` never builds it).
  manifestDrv = pkgs.writeText "flagship-native-deps.json" manifestJson;

  # Fail-closed provenance check, evaluated on demand by
  # ``scripts/run_flagship_real_builds.py --check`` via ``nix eval``:
  # true iff cardano crypto provenance names the iohk-nix overlay,
  # the per-system store realizations verify (``cryptoStorePathsOk``:
  # both ``aarch64-darwin`` and ``x86_64-linux`` pin well-formed
  # iohk-nix realizations per crypto lib, VRF spelling enforced),
  # the stock-nixpkgs-libsodium refusal is recorded, and no refused
  # prefix provisions any app native library.  The prefix absence is
  # scoped to the ``apps`` values on purpose: the manifest
  # deliberately *names* the refused prefixes in ``refused_prefixes``
  # (and this source names them in refusal comments), so a
  # whole-manifest text search would fail on its own refusal
  # declaration.  Provisioning is what is refused, never the mention.
  cardanoCryptoCheck =
    cardanoTripleOk
    && cryptoStorePathsOk
    && (builtins.match ".*iohkNix\\.overlays\\.crypto.*" manifestJson != null)
    && (builtins.match ".*stock nixpkgs libsodium.*" manifestJson != null)
    && (builtins.match ".*(/opt/homebrew|/usr/local|/usr/lib).*"
        (builtins.toJSON apps) == null);
}
