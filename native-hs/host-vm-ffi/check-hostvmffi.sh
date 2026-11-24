#!/bin/sh
# check-hostvmffi.sh — build and run the unified managed host-VM FFI
# (ADR 0032) suite without touching the root Makefile.
#
# Builds with the pinned GHC (`-Wall -Werror`, boot packages only):
#   * `ghc-host-vm-ffi` CLI (native-hs/host-vm-ffi/HostVmFfiMain.hs)
#   * `host-vm-ffi-check`   (native-hs/host-vm-ffi/HostVmFfiCheck.hs)
# then runs the check with `GHC_HOST_VM_FFI` pointed at the fresh CLI,
# so the CLI end-to-end, poisoned-PATH (INV-COMP-006), live Temurin 25,
# live GraalVM 25, live .NET 10.0.302 and live Node.js 24 (V8) legs all
# execute.
#
# Environment overrides:
#   PINNED_GHC     GHC binary (default: repo-pinned GHC 9.14 oracle build)
#   BUILD_ROOT     build output root (default: <repo>/.build, gitignored)
#   JAVA_TEMURIN   Temurin 25 java (default: pinned temurin-bin-25.0.3)
#   JAVA_GRAAL     GraalVM 25 java (default: pinned graalvm-ce-25.0.2)
#   DOTNET         .NET SDK dotnet (default: pinned dotnet-sdk 10.0.302)
#   JSFFI_NODE     Node.js 24 binary (default: pinned nodejs-24.19.0)
#   JSFFI_WASMTIME Wasmtime binary (default: pinned wasmtime-47.0.3)
set -eu
GHC="${PINNED_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-$ROOT/.build}"
CLI_OBJ="$BUILD_ROOT/hostvm-cli-obj"
CHK_OBJ="$BUILD_ROOT/hostvm-chk-obj"
BIN="$BUILD_ROOT/native-cli/bin"
mkdir -p "$CLI_OBJ" "$CHK_OBJ" "$BIN"
cd "$ROOT"
COMMON="-O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers \
  -package directory -package filepath \
  -inative-hs/host-vm-ffi -inative-hs/cil-writer \
  -inative-hs/classfile-writer -inative-hs/jstg-cas \
  -inative-hs/wasmgc-jsffi -inative-hs/wasmgc-writer"
# shellcheck disable=SC2086
timeout -k 10 600 "$GHC" --make $COMMON \
  -main-is Main native-hs/host-vm-ffi/HostVmFfiMain.hs \
  -outputdir "$CLI_OBJ" \
  -o "$BIN/ghc-host-vm-ffi"
# shellcheck disable=SC2086
timeout -k 10 600 "$GHC" --make $COMMON -package process \
  -main-is Main native-hs/host-vm-ffi/HostVmFfiCheck.hs \
  -outputdir "$CHK_OBJ" \
  -o "$BIN/host-vm-ffi-check"
GHC_HOST_VM_FFI="$BIN/ghc-host-vm-ffi" \
JAVA_TEMURIN="${JAVA_TEMURIN:-/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java}" \
JAVA_GRAAL="${JAVA_GRAAL:-/nix/store/zg6f03af8di8cmim0f4jwdzr4yqmdi7k-graalvm-ce-25.0.2/bin/java}" \
DOTNET="${DOTNET:-/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302/bin/dotnet}" \
JSFFI_NODE="${JSFFI_NODE:-/nix/store/7cvylnf8wf3r89hb983binvjb142sgkd-nodejs-24.19.0/bin/node}" \
JSFFI_WASMTIME="${JSFFI_WASMTIME:-/nix/store/95mmkpjf1qzscqlvf47jhq97sb43jhl8-wasmtime-47.0.3/bin/wasmtime}" \
  timeout -k 5 1200 "$BIN/host-vm-ffi-check" +RTS -N2 -M1024m -RTS
