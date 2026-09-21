#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Local W0.8 CompilerAbiCheck recipe (development only).
# Makefile check / compiler-test wiring is W0.3-r3 (A8-1).
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
BUILD_ROOT="${BUILD_ROOT:-$ROOT/.build}"
mkdir -p "$BUILD_ROOT/jvm/rts" "$BUILD_ROOT/jvm/compiler" "$BUILD_ROOT/jvm/compiler-test"
javac --release 25 -Xlint:all -Werror -d "$BUILD_ROOT/jvm/rts" \
  $(find "$ROOT/jvm/rts/src" -name '*.java' | LC_ALL=C sort)
javac --release 25 -Xlint:all -Werror -cp "$BUILD_ROOT/jvm/rts" -d "$BUILD_ROOT/jvm/compiler" \
  $(find "$ROOT/jvm/compiler/src" -name '*.java' | LC_ALL=C sort)
javac --release 25 -Xlint:all -Werror \
  -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/compiler" -d "$BUILD_ROOT/jvm/compiler-test" \
  $(find "$ROOT/jvm/compiler/test" -name '*.java' | LC_ALL=C sort)
exec java -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/compiler:$BUILD_ROOT/jvm/compiler-test" \
  ghcjvm.compiler.CompilerAbiCheck
