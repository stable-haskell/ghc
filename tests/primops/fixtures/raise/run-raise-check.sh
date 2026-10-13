#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# Focused runner for RaiseCheck (Goal 0024 P4): pinned limits timeout 120 -Xmx1g.
# Usage:
#   ./run-raise-check.sh <rts-classes-or-jar> <compiler-classes-or-jar> <check-classes>
#   ./run-raise-check.sh --parent   # red-gate vs fixed /tmp/w3-parent-jars + fresh check classes
# The --parent leg expects FAIL (NoSuchMethodError / missing emitters); record hashes.
set -eu
ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"

if [ "${1:-}" = "--parent" ]; then
  P=/tmp/w3-parent-jars
  echo "parent jars:"
  cat "$P/SHA256SUMS"
  CHECK_CLASSES="${2:-/tmp/ka5-p4-raise/check}"
  if [ ! -d "$CHECK_CLASSES" ]; then
    echo "missing check classes: $CHECK_CLASSES (build first)" >&2
    exit 2
  fi
  exec timeout 120 java -Xmx1g -cp "$P/ghc-jvm-rts.jar:$P/ghc-jvm-compiler.jar:$CHECK_CLASSES" \
    ghcjvm.compiler.RaiseCheck
fi

if [ $# -ne 3 ]; then
  echo "usage: $0 <rts> <compiler> <check>  or  $0 --parent [check-classes]" >&2
  exit 2
fi
exec timeout 120 java -Xmx1g -cp "$1:$2:$3" ghcjvm.compiler.RaiseCheck
