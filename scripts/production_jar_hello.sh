#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# The Make target exports its inputs. Do not interpolate them into a shell
# recipe or run a recursive Make inside it: even a dry run would execute it.
set -euo pipefail
export LC_ALL=C

fail() { printf 'jar-hello: %s\n' "$*" >&2; exit 2; }
usage() {
  cat <<'EOF'
usage: production_jar_hello.sh [--help]
  No other arguments are accepted; all inputs are environment variables:
  JAR_OUT=<path> JAVA_HOME=<jdk> BUILD_ROOT=<dir> OPT=O0|O1 FIXTURE=<name>
  MAIN_IS=Other.start (only with FIXTURE=othermain), JARHELLO_FIXTURE_DIR=<dir>
  Optional explicit production assets (all four or none): GHC_JVM_RTS_CLASSES,
  GHC_JVM_BCPROV_JAR, GHC_JVM_NATIVE_DIR, GHC_JVM_LICENSES_DIR.
EOF
}
if (( $# )); then
  if [[ $# -eq 1 && ( $1 == -h || $1 == --help ) ]]; then usage; exit 0; fi
  printf 'jar-hello: unexpected argument: %s\n' "$1" >&2
  usage >&2
  exit 2
fi
[[ -n ${JAR_OUT:-} ]] || fail 'JAR_OUT=<path> is required'
[[ $JAR_OUT != -* ]] || fail 'JAR_OUT must not be flag-like'
[[ -n ${JAVA_HOME:-} && -x $JAVA_HOME/bin/java ]] || fail 'JAVA_HOME must name a JDK with bin/java'
[[ ${OPT:-} == O0 || ${OPT:-} == O1 ]] || fail 'OPT must be O0|O1'
[[ ${FIXTURE:-} =~ ^[A-Za-z0-9_][A-Za-z0-9_-]*$ ]] || fail "FIXTURE=${FIXTURE:-} is invalid"
entry=(--entry main)
if [[ -n ${MAIN_IS:-} ]]; then
  [[ $FIXTURE == othermain ]] || fail 'MAIN_IS is only valid with FIXTURE=othermain'
  [[ $MAIN_IS == Other.start ]] || fail 'MAIN_IS must be Other.start'
  entry+=(-main-is "$MAIN_IS")
fi
case "${JARHELLO_FIXTURE_DIR:-}" in
  -*) fail 'fixture dir must not be flag-like' ;;
  ..|../*|*/..|*/../*) fail 'fixture dir must not traverse parent directories' ;;
esac
[[ -d ${JARHELLO_FIXTURE_DIR:-} ]] || fail "missing fixture dir ${JARHELLO_FIXTURE_DIR:-}"
shopt -s nullglob
inputs=("$JARHELLO_FIXTURE_DIR"/*.hs)
((${#inputs[@]})) || fail 'no .hs inputs'
for input in "${inputs[@]}"; do
  [[ -f $input && ! -L $input ]] || fail "expected a regular input file: $input"
done

# Explicit production assets are all-or-none: a partial set fails closed
# here instead of being silently overwritten by prepare_production_assets.sh.
asset_vars=(GHC_JVM_RTS_CLASSES GHC_JVM_BCPROV_JAR GHC_JVM_NATIVE_DIR GHC_JVM_LICENSES_DIR)
missing_assets=()
for asset_var in "${asset_vars[@]}"; do
  [[ -n ${!asset_var:-} ]] || missing_assets+=("$asset_var")
done
if (( ${#missing_assets[@]} > 0 && ${#missing_assets[@]} < 4 )); then
  fail "partial production asset set: ${missing_assets[*]} unset (supply all of ${asset_vars[*]} or none); refusing to override explicit assets"
fi

exe=${GHC_JVM_EXE_GHC:-${GHC_JVM_EXE:-}}
if [[ -n $exe ]]; then
  [[ -f $exe && -x $exe ]] || fail "explicit exe:ghc '$exe' is not executable"
else
  exe=.build/goal0037/stage1/ghc
  # Reuse a current stage only. A checkout may retain an older executable
  # when the linked frontend or native compiler sources have changed.
  if ! ( REPO=$PWD
         # shellcheck source=scripts/_entrypoint_common.sh
         source scripts/_entrypoint_common.sh
         [[ -x $exe ]] && entry_check_stage1_exe_fresh "$exe"
       ); then
    timeout -k 10 1800 make -f mk/goal0037-stage12.mk stage1
  fi
  [[ -f $exe && -x $exe ]] || fail "stage1 build did not produce executable exe:ghc '$exe'"
fi
export GHC_JVM_EXE_GHC="$exe"
[[ -n ${BUILD_ROOT:-} ]] || fail 'empty BUILD_ROOT'
mkdir -p "$BUILD_ROOT"
stage=$(mktemp -d "$BUILD_ROOT/jar-hello.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
if (( ${#missing_assets[@]} == 4 )); then
  bash scripts/prepare_production_assets.sh --build-root "$BUILD_ROOT" > "$stage/assets"
  # Only source the exports after successful validation and staging.
  # shellcheck disable=SC1091
  source "$stage/assets"
  for asset_var in "${asset_vars[@]}"; do
    [[ -n ${!asset_var:-} ]] || fail "prepare_production_assets.sh did not provide $asset_var"
  done
fi
boot=${GHC_JVM_PRODUCTION_BOOT_JAR:-}
if [[ -z $boot ]]; then
  boot="$stage/boot.jar"
  bash scripts/production_boot_jar.sh --out "$boot"
fi
[[ -f $boot && -s $boot ]] || fail "production boot jar missing or empty: $boot"

# Publish only a complete new file. Never erase a previous good jar
# when a flag, the boot assets or compilation fail.
timeout -k 10 1320 "$exe" --target=jvm --rts-abi=production --boot-jar "$boot" \
  "${entry[@]}" "-$OPT" -o "$stage/result.jar" "${inputs[@]}"
[[ -s $stage/result.jar && ! -d $JAR_OUT ]] || fail 'invalid jar output'
mv -f -- "$stage/result.jar" "$JAR_OUT"
