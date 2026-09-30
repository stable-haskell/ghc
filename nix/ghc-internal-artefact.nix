# SPDX-License-Identifier: Apache-2.0
#
# Goal 0026 (XUNIT remainder), pre-X0 slice: prebuilt ghc-internal
# artefact derivation shell.
#
# One offline instantiation per GHC pin x platform yields the artefact
# programs link against: JSTG, classes, and manifests. While X0 (library
# JSTG production) has not landed, this derivation shells the
# inputs/outputs the packaging slice will fill: $out carries empty
# jstg/ and classes/ trees plus manifests/artefact.json recording the
# pin x platform identity. No library JSTG is packaged here; the X0
# gate stays in force.
#
# Inputs (all pinned, --offline-clean):
#   - nixpkgs stdenvNoCC closure (flake input, locked in flake.lock);
#   - ghcPin: the flake ghc-src revision (40-hex), passed by the caller;
#   - the evaluation platform via stdenvNoCC.hostPlatform.system.
# There is no `src`, no fetcher, and no network access: the output is a
# pure function of (ghcPin, platform) plus the locked toolchain closure.
#
# Determinism: artefact.json contains only pin/platform constants and
# fixed shell markers -- no timestamps, no randomness, no absolute
# store paths. Nix normalizes output mtimes, so two builds from the
# same inputs are byte-identical (verified by
# tests/nix-artefact/two_build_gate.py, including --rebuild).
#
# Standalone evaluation (offline; used by the gate until the governor
# wires a flake output at integration):
#   nix build --offline --impure --expr \
#     'let f = builtins.getFlake (toString ./.); \
#       pkgs = import f.inputs.nixpkgs { system = builtins.currentSystem; }; \
#      in pkgs.callPackage ./nix/ghc-internal-artefact.nix \
#        { ghcPin = f.inputs.ghc-src.rev; }'
# Governor flake wiring (integration-time suggestion, not this slice):
#   ghc-internal-artefact = pkgs.callPackage
#     ./nix/ghc-internal-artefact.nix { ghcPin = ghc-src.rev; };
#
# Budget (measured 2026-09-30, aarch64-darwin, nix 2.35.2, two offline
# builds incl. eval): wall=14.6s peak_rss_child_bytes=99532800
# output_bytes=468 (files=1) nar=sha256-2ixT6cTrA87SoLPk/XhnOvkdHWAuxgKaIhjBYV3lRaw=
# peak_rss_child_bytes is max RSS of direct nix-client children only
# (evaluator + client); daemon-side builder RSS is not captured.
{ lib, stdenvNoCC, ghcPin }:

assert lib.assertMsg (builtins.match "[0-9a-f]{40}" ghcPin != null)
  "ghc-internal-artefact: ghcPin must be a 40-hex commit revision";

stdenvNoCC.mkDerivation {
  pname = "ghc-internal-artefact";
  version = "0.1";

  # No `src`: pre-X0 shell. The packaging slice adds the library JSTG
  # and class-tree inputs after X0 lands; until then the trees ship
  # empty and artefact.json is marked "shell": true.
  dontUnpack = true;
  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    mkdir -p work/jstg work/classes work/manifests
    cat > work/manifests/artefact.json <<'ARTEFACT_EOF'
    {
      "schema": "ghc-internal-artefact/0",
      "shell": true,
      "ghc_pin": "${ghcPin}",
      "ghc_source_profile": "stable-ghc-9.14",
      "platform": "${stdenvNoCC.hostPlatform.system}",
      "jvm_version": "25",
      "machine_model": "64-bit",
      "jstg_abi": null,
      "rts_abi": null,
      "notes": "Shell only (Goal 0026 pre-X0 slice): jstg/ and classes/ are empty; the packaging slice fills them after X0 lands. jstg_abi/rts_abi unassigned until the M4 schema revision."
    }
    ARTEFACT_EOF
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    mkdir -p "$out"
    cp -a work/jstg work/classes work/manifests "$out/"
    runHook postInstall
  '';

  passthru = {
    inherit ghcPin;
    artefactShell = true;
  };

  meta = with lib; {
    description = "Prebuilt ghc-internal artefact shell (Goal 0026 pre-X0 slice: pin x platform identity, empty JSTG/class trees)";
    license = licenses.asl20;
    platforms = platforms.all;
  };
}
