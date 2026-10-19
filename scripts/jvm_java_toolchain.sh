#!/bin/sh
# Java-owned experimental toolchain entry (no Python on this path).
# Self-locating: resolves its install prefix from its own path, so the
# installer copies this file verbatim (no substitution step to get wrong).
set -eu
PREFIX=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
export GHC_JVM_HOME="$PREFIX"
JH=$(cat "$PREFIX/libexec/ghc-jvm/jdk-home.txt")
CP="$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-compiler.jar"
CP="$CP:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-rts.jar"
CP="$CP:$PREFIX/libexec/ghc-jvm/jvm/ghc-jvm-validator.jar"
CP="$CP:$PREFIX/libexec/ghc-jvm/deps/bcprov-jdk18on-1.83.jar"
exec "$JH/bin/java" -cp "$CP" ghcjvm.compiler.SourceDriver "$@"
