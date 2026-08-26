# SPDX-License-Identifier: Apache-2.0
# Deterministic sleep-45 probe stimulus for D9c live attribution (113500Z rev2).
# Not the Rev47 native-ghc oracle. Diagnostic-only bounded observation window.
{ pkgs }:
pkgs.runCommand "d9c-attribution-probe-stimulus" { } ''
  set -eu
  sleep 45
  mkdir -p "$out"
  echo probe-stimulus > "$out/probe-stimulus.txt"
''
