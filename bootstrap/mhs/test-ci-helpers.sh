#!/usr/bin/env bash
# Focused regression tests for the CI helpers:
#   * ci-time.sh summary labels the summed durations honestly and
#     reports elapsed wall time across overlapping phases.
#   * darwin-cabal-oneshot.py accepts any -H/-K flag pair in cabal's
#     build-cabal-mhs.sh (e.g. -H350M -K32M), not only -H600M -K64M.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
fail() { echo "FAIL: $*" >&2; exit 1; }

# --- ci-time.sh: overlapping phases -----------------------------------
printf 'a\tA\t2026-01-01T00:00:00Z\t2026-01-01T00:10:00Z\t600\t0\n' > "$TMP/a.tsv"
printf 'b\tB\t2026-01-01T00:05:00Z\t2026-01-01T00:20:00Z\t900\t0\n' > "$TMP/b.tsv"
out="$("$ROOT/bootstrap/mhs/ci-time.sh" summary "t" "$TMP/a.tsv" "$TMP/b.tsv")"
echo "$out" | grep -Fq '**Sum of phase durations:** 25m 0s' || fail "ci-time sum label/value: $out"
echo "$out" | grep -Fq '**Elapsed wall time (first phase start to last phase end):** 20m 0s' || fail "ci-time elapsed: $out"
case "$out" in *"Total wall time"*) fail "ci-time still says Total wall time" ;; esac
echo "ok: ci-time summary labels"

# --- darwin-cabal-oneshot.py: -H350M -K32M fixture ---------------------
cat > "$TMP/fixture.sh" <<'FIXTURE'
MHS_COMMIT="${MHS_COMMIT:-4be0a3cd}"
MHS_VERSION="0.17.3.0"
    git clone https://github.com/stable-haskell/MicroHs.git "$MHS_SRC_DIR"
    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"
git show b8f17c8b:lib/GHC/Generics.hs
    make -C "$MHS_SRC_DIR" MCABAL="$MHS_PREFIX" install
MHSDIR=. ./bin/mhs -z -i -imhs -isrc -i"$stage0_shim" -ilib -ilib/libmhs MicroHs.Main -ogenerated/mhs-patched.c
        src/runtime/main.c src/runtime/eval.c generated/mhs-patched.c \
        -lm -o "$MHS_BIN"
"$MHS_BIN" +RTS -H350M -K32M -RTS "${flags[@]}" -c -o "$MHS_WORK_DIR/${name}.c" "$mod"
git -C "$MHS_SRC_DIR" apply --directory=lib --check "$REPO_ROOT/bootstrap/mhs/base-compat.patch"
git -C "$MHS_SRC_DIR" apply --directory=lib "$REPO_ROOT/bootstrap/mhs/base-compat.patch"
      for pkg in containers parsec filepath time async random; do
        echo "--- Installing $pkg ---"
        CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" -r install "$pkg"
      done
x "$MHS_BIN" +RTS -H350M -K32M -RTS y
x "$MHS_BIN" +RTS -H350M -K32M -RTS y
x "$MHS_BIN" +RTS -H350M -K32M -RTS y
cp "$last_good" "$active_cache"
mv "$active_cache" "$last_good"
rm -f "$active_cache"
  step_mhs stage1 
  step_mhs stage2a 
  step_mhs stage2c 
  step_mhs stage2d 
  step_mhs stage3 
  step_mhs stage4_ciflags 
  step_mhs stage4_pflags 
  step_mhs stage4_pkghash 
  step_mhs stage4_inlib 
  step_mhs stage4_spol 
  step_mhs stage4_pplan 
  step_mhs stage4_cmain 
FIXTURE
python3 "$ROOT/bootstrap/mhs/darwin-cabal-oneshot.py" "$TMP/fixture.sh" >/dev/null \
  || fail "darwin-cabal-oneshot rejected -H350M -K32M fixture"
grep -Fq -- '+RTS -H400M -K8M -g240M -RTS' "$TMP/fixture.sh" || fail "darwin flags missing after rewrite"
if grep -Eq '\+RTS -H[0-9]+M -K[0-9]+M -RTS' "$TMP/fixture.sh"; then
  fail "old heap flag survived the rewrite"
fi
grep -Fq 'src/runtime/eval.c src/runtime/eval_asm.S generated/mhs-patched.c' "$TMP/fixture.sh" || fail "eval_asm.S missing from cc link after rewrite"
grep -Fq -- '-lm -pthread -o "$MHS_BIN"' "$TMP/fixture.sh" || fail "-pthread missing from cc link after rewrite"
echo "ok: darwin-cabal-oneshot accepts -H350M -K32M"
echo "PASS: test-ci-helpers"
