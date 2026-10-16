#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# STAGED HEAVY: native oracle capture for the OffAddr lane-exact sweep
# via the ADOPTED LLVM backend route (NCG panics: see NCG-BLOCKER.md).
# DO NOT RUN during prep. Heavy window only, with VEC_SWEEP_HEAVY=1.
#
# Exact argv mirrors tests/primops/reg_suite.py leg_native (native kind)
# with the adopted LLVM ghc_extra (cf. tests/primops/llvmtrial/):
#   <oracle-ghc> --make -O1 -B<owned-mirror>/lib -fllvm
#     -pgmlo <llvm>/bin/opt -pgmlc <llvm>/bin/llc -pgmlas <clang>/bin/clang
#     -outputdir out -o prog <Main> -L<libiconv>
# run with cwd=<staging tmp holding Entry+Main copies>, then ./prog under
# the declared sandbox. Haskell sources and oracle requirements UNCHANGED.
#
# ENFORCED caps (not comments). Build (oracle toolchain, foreground-only):
# wall = --timeout (default 180s, HEAVY_TIMEOUT; above-max refused) via
# timeout(1) -k 10, credential-stripped ambient env (all
# scripts/agent_env.py deny patterns + NIX_CONFIG/NIX_REMOTE unset),
# observed exit, trap cleanup. The supervisor's no-output/proc-count/
# log-cap/group-cleanup sub-bounds are unenforceable where `ps` is
# sandbox-denied; wall + foreground reaping is the enforced bound there
# (accepted llvmtrial pattern). Native run (generated program): wall 60s +
# CPU 120s + 16MB/stream caps + deny-default sandbox-exec (no network, no
# fork) + fixed minimal env + stdin closed, via scripts/jvm_sandbox.py
# launch (exactly the declared NATIVE_RUN_TIMEOUT/CPU route); fails
# closed where nested sandboxing is denied.
# Usage: capture-lane.sh [--timeout S] OUTROOT
set -eu
if [ "${VEC_SWEEP_HEAVY:-}" != "1" ]; then
  echo "refused: heavy capture; rerun with VEC_SWEEP_HEAVY=1 in the heavy window" >&2
  exit 2
fi
BUILD_TIMEOUT=180
while [ "$#" -gt 0 ]; do
  case "$1" in
    --timeout)
      [ "$#" -ge 2 ] || { echo "usage: $0 [--timeout S] OUTROOT" >&2; exit 2; }
      BUILD_TIMEOUT=$2; shift 2;;
    --timeout=*)
      BUILD_TIMEOUT=${1#--timeout=}; shift;;
    --) shift; break;;
    --*) echo "unknown flag: $1" >&2; exit 2;;
    *) break;;
  esac
done
if [ "$#" -ne 1 ]; then echo "usage: $0 [--timeout S] OUTROOT" >&2; exit 2; fi
case "$BUILD_TIMEOUT" in
  ''|*[!0-9]*) echo "refused: --timeout must be a positive integer (got '$BUILD_TIMEOUT')" >&2; exit 2;;
esac
if [ "$BUILD_TIMEOUT" -le 0 ] || [ "$BUILD_TIMEOUT" -gt 180 ]; then
  echo "refused: --timeout $BUILD_TIMEOUT exceeds fixed 180s HEAVY_TIMEOUT maximum (lower values allowed)" >&2
  exit 2
fi
OUTROOT=$1
ROOT=$(cd "$(dirname "$0")/../../../../.." && pwd)
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
LIBICONV=/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib
LLVM=/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8
OPT=$LLVM/bin/opt
LLC=$LLVM/bin/llc
CLANG=/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang
GHCSTORE=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14
GHCSRC=/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source
FIX=$ROOT/tests/primops/fixtures/vecoffaddr-exact
WANT_GHC=4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483
WANT_OPT=edf045b154d8c01e9b7155b5f9e14cc9e4189aed161d113f987689e57e697236
WANT_LLC=9832d8bd83cd6f2859b75dbdb7a160782811f05300de50142a0283e5014c4842
WANT_CLANG=e9df60878ae974e7c475fd921f33cc819c04e569c2162e38b0070ef31edba68d
WANT_SETTINGS=0c89773c774e59024d774ad65944a2d5f24faeb986060149a8ae1d96c3acea3a
WANT_TARGETS=a98a271b207185a256c9b6336c11b8543f53237dc80b1cb319c1ae636d5648f8
WANT_PASSES=4ce393c809c61d48d7f4771c5e3a4e5d16a4f12a8471c474c359a2f6120ba6fb
GOT_GHC=$(sha256sum "$GHC" | cut -d' ' -f1)
[ "$GOT_GHC" = "$WANT_GHC" ] || { echo "oracle digest mismatch" >&2; exit 1; }
[ "$(sha256sum "$OPT" | cut -d' ' -f1)" = "$WANT_OPT" ] || { echo "opt digest mismatch" >&2; exit 1; }
[ "$(sha256sum "$LLC" | cut -d' ' -f1)" = "$WANT_LLC" ] || { echo "llc digest mismatch" >&2; exit 1; }
[ "$(sha256sum "$CLANG" | cut -d' ' -f1)" = "$WANT_CLANG" ] || { echo "clang digest mismatch" >&2; exit 1; }
[ -d "$LIBICONV" ] || { echo "pinned libiconv dir missing" >&2; exit 1; }
command -v timeout >/dev/null 2>&1 || { echo "timeout(1) missing (wall enforcement)" >&2; exit 1; }
command -v python3 >/dev/null 2>&1 || { echo "python3 missing (declared sandbox route)" >&2; exit 1; }
[ -f "$ROOT/scripts/jvm_sandbox.py" ] || { echo "declared sandbox missing" >&2; exit 1; }
strip_credentials() {
  for _V in $(env | cut -d= -f1); do
    _U=$(printf '%s' "$_V" | tr 'a-z' 'A-Z')
    case "$_U" in
      *API_KEY*|*APIKEY*|*API-KEY*|*ACCESS_TOKEN*|*ACCESSTOKEN*|*ACCESS-TOKEN*|\
*AUTH_TOKEN*|*AUTHTOKEN*|*AUTH-TOKEN*|*SECRET*|*PASSWORD*|*PRIVATE_KEY*|\
*PRIVATEKEY*|*PRIVATE-KEY*|*SSH_AUTH_SOCK*|*SSH_AGENT_PID*|SSH_KEY*|\
*GITHUB_TOKEN*|GH_TOKEN|*GITLAB_TOKEN*|*GITLAB_PRIVATE_TOKEN*|AWS_*|\
*GOOGLE_APPLICATION_CREDENTIALS*|*OPENAI_*|*ANTHROPIC_*|*XAI_API*|*GROK_API*|\
*CACHIX_AUTH*|*NIX_USER_CONF*|*BROWSER*|*CHROME_*|*GNUPGHOME*|NIX_CONFIG|NIX_REMOTE)
        unset "$_V";;
    esac
  done
}
strip_credentials
mkdir -p "$OUTROOT"
MIRROR=$(mktemp -d /tmp/vecsweep-llvm-mirror-XXXXXX)
TMP=$(mktemp -d /tmp/vecsweep-lane-native-XXXXXX)
trap 'rm -rf "$TMP" "$MIRROR"' EXIT INT TERM
ln -s "$GHCSTORE/bin" "$MIRROR/bin"
mkdir -p "$MIRROR/lib"
for E in "$GHCSTORE"/lib/*; do ln -s "$E" "$MIRROR/lib/$(basename "$E")"; done
ln -s "$GHCSRC/llvm-targets" "$MIRROR/lib/llvm-targets"
ln -s "$GHCSRC/llvm-passes" "$MIRROR/lib/llvm-passes"
[ "$(sha256sum "$MIRROR/lib/settings" | cut -d' ' -f1)" = "$WANT_SETTINGS" ] || { echo "mirror settings mismatch" >&2; exit 1; }
[ "$(sha256sum "$MIRROR/lib/llvm-targets" | cut -d' ' -f1)" = "$WANT_TARGETS" ] || { echo "mirror llvm-targets mismatch" >&2; exit 1; }
[ "$(sha256sum "$MIRROR/lib/llvm-passes" | cut -d' ' -f1)" = "$WANT_PASSES" ] || { echo "mirror llvm-passes mismatch" >&2; exit 1; }
[ -z "$(find "$MIRROR" -type f | head -n 1)" ] || { echo "mirror holds regular files" >&2; exit 1; }
cp "$FIX/VecOffAddrLaneEntry.hs" "$FIX/VecOffAddrLaneNativeMain.hs" "$TMP/"
echo "build: ghc -B $MIRROR/lib -fllvm (wall ${BUILD_TIMEOUT}s, timeout -k 10)"
BUILD_RC=0
(cd "$TMP" && timeout -k 10 "$BUILD_TIMEOUT" "$GHC" --make -O1 \
  "-B$MIRROR/lib" -fllvm -pgmlo "$OPT" -pgmlc "$LLC" -pgmlas "$CLANG" \
  -outputdir out -o prog VecOffAddrLaneNativeMain.hs "-L$LIBICONV" \
  >"$OUTROOT/native-lane.build.log" 2>"$OUTROOT/native-lane.build.err") || BUILD_RC=$?
if [ "$BUILD_RC" -eq 124 ]; then
  echo "oracle LLVM build exceeded ${BUILD_TIMEOUT}s wall (see $OUTROOT/native-lane.build.log + .build.err)" >&2
  exit 1
fi
if [ "$BUILD_RC" -ne 0 ]; then
  echo "oracle LLVM build failed rc=$BUILD_RC (see $OUTROOT/native-lane.build.log + .build.err)" >&2
  exit 1
fi
[ -x "$TMP/prog" ] || { echo "oracle build produced no prog" >&2; exit 1; }
echo "run: ./prog sandboxed (wall 60s, cpu 120s)"
if ! python3 - "$ROOT" "$TMP/prog" "$OUTROOT/native-lane.out" "$OUTROOT/native-lane.run.err" <<'PYEOF'
import sys
from pathlib import Path
sys.path.insert(0, str(Path(sys.argv[1]) / "scripts"))
import jvm_sandbox as sb
root, prog, out_p, err_p = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4]
rec = sb.launch([prog], readable=sb.native_inputs(Path(prog)),
                timeout=60.0, cpu_seconds=120, jdk=None, sandbox=True)
Path(out_p).write_bytes(rec.stdout)
Path(err_p).write_bytes(rec.stderr)
sys.stderr.write("native run: status=%r ended=%r stdout=%d stderr=%d\n"
                 % (rec.status, rec.ended, len(rec.stdout), len(rec.stderr)))
if rec.ended is not None or rec.status != 0:
    if b"sandbox_apply" in rec.stderr:
        sys.stderr.write("ENVIRONMENTAL: sandbox-exec denied here; re-run where nested sandboxing works\n")
    sys.exit(1)
PYEOF
then
  echo "native run failed (see $OUTROOT/native-lane.run.err)" >&2
  exit 1
fi
sha256sum "$TMP/prog" >"$OUTROOT/native-lane.prog.sha256"
wc -l "$OUTROOT/native-lane.out"
