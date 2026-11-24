#!/bin/sh
# check-jsffi.sh — build and run the WasmGC `externref` + zero-table
# `JavaScriptFFI` suite without touching the root Makefile.
#
# Builds with the pinned GHC (`-Wall -Werror`, boot packages only):
#   * `ghc-wasmgc-jsffi` CLI (native-hs/wasmgc-jsffi/WasmGcJsFfiMain.hs)
#   * `wasmgc-jsffi-check`    (native-hs/wasmgc-jsffi/WasmGcJsFfiCheck.hs)
# then runs the check with `WASMGC_JSFFI_BIN` pointed at the fresh CLI,
# so the CLI end-to-end, poisoned-PATH (INV-COMP-006), live Node.js 24
# (V8) and live Wasmtime 47 legs all execute.
#
# Environment overrides:
#   PINNED_GHC     GHC binary (default: repo-pinned GHC 9.14 oracle build)
#   BUILD_ROOT     build output root (default: <repo>/.build, gitignored)
#   JSFFI_NODE     node binary (default: pinned nodejs-24.19.0 from nix)
#   JSFFI_WASMTIME wasmtime binary (default: pinned wasmtime-47.0.3)
set -eu
GHC="${PINNED_GHC:-/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc}"
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-$ROOT/.build}"
CLI_OBJ="$BUILD_ROOT/jsffi-cli-obj"
CHK_OBJ="$BUILD_ROOT/jsffi-chk-obj"
BIN="$BUILD_ROOT/native-cli/bin"
mkdir -p "$CLI_OBJ" "$CHK_OBJ" "$BIN"
cd "$ROOT"
COMMON="-O1 -Wall -Werror -threaded -rtsopts -hide-all-packages \
  -package base -package bytestring -package containers \
  -package directory -package filepath \
  -inative-hs/wasmgc-jsffi -inative-hs/wasmgc-writer -inative-hs/jstg-cas"
# shellcheck disable=SC2086
timeout -k 10 300 "$GHC" --make $COMMON \
  -main-is Main native-hs/wasmgc-jsffi/WasmGcJsFfiMain.hs \
  -outputdir "$CLI_OBJ" \
  -o "$BIN/ghc-wasmgc-jsffi"
# shellcheck disable=SC2086
timeout -k 10 300 "$GHC" --make $COMMON -package process \
  -main-is Main native-hs/wasmgc-jsffi/WasmGcJsFfiCheck.hs \
  -outputdir "$CHK_OBJ" \
  -o "$BIN/wasmgc-jsffi-check"
WASMGC_JSFFI_BIN="$BIN/ghc-wasmgc-jsffi" \
  timeout -k 5 300 "$BIN/wasmgc-jsffi-check" +RTS -N2 -M1024m -RTS
