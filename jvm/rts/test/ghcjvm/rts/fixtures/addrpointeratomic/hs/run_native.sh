#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Native O0/O1 runner for the pointer-CAS Haskell corpus.
#
# Compiles each Atomic*.hs in <corpus-dir> with the pinned GHC at -O0
# and -O1 and captures stdout as the expected outputs for the JVM
# differential driver. Modules keep their own names, so -main-is selects
# the entry point. Contended programs run with +RTS -N4 -RTS (real
# threaded contention); the rest run single-threaded. All compared
# values are tags/booleans, so outputs are identical across opt levels.
#
# Usage: run_native.sh <corpus-dir> <out-dir>   (GHC env override allowed)
# Outputs: <out-dir>/bin/<prog>.<opt>, <out-dir>/expected/<prog>.<opt>.expected,
#          <out-dir>/ghc-version.txt, <out-dir>/expected/SHA256SUMS
set -euo pipefail
CORPUS="${1:?usage: run_native.sh <corpus-dir> <out-dir>}"
OUT="${2:?usage: run_native.sh <corpus-dir> <out-dir>}"
GHC="${GHC:-ghc}"
mkdir -p "$OUT/bin" "$OUT/expected"
"$GHC" --version | tee "$OUT/ghc-version.txt"
for hs in "$CORPUS"/Atomic*.hs; do
  prog="$(basename "$hs" .hs)"
  for opt in O0 O1; do
    bin="$OUT/bin/${prog}.${opt}"
    obj="$OUT/obj-${prog}-${opt}"
    rm -rf "$obj" && mkdir -p "$obj"
    "$GHC" -Wall -Werror -threaded -rtsopts "-$opt" -main-is "$prog" \
      -outputdir "$obj" -o "$bin" "$hs" >&2
    args=()
    case "$prog" in
      *Contended*) args=(+RTS -N4 -RTS) ;;
    esac
    "$bin" "${args[@]}" > "$OUT/expected/${prog}.${opt}.expected"
    echo "native-ok ${prog}.${opt}: $(cat "$OUT/expected/${prog}.${opt}.expected")"
  done
done
sha256sum "$OUT"/expected/*.expected | LC_ALL=C sort | tee "$OUT/expected/SHA256SUMS"
