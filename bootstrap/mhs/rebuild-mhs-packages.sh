#!/usr/bin/env bash
# Rebuild the MicroHs stage1 libraries in an isolated mcabal registry.
# Usage: MHS_BIN=... MCABAL_BIN=... MHS_SRC=... PKG_OUT_DIR=... $0
set -euo pipefail

: "${MHS_BIN:?set MHS_BIN to the patched MicroHs compiler}"
: "${MCABAL_BIN:?set MCABAL_BIN to the MicroHs package builder}"
: "${MHS_SRC:?set MHS_SRC to the MicroHs source checkout}"
: "${PKG_OUT_DIR:?set PKG_OUT_DIR to the local packages directory}"

overlay="$(cd "$(dirname "$0")/pkg-overlay" && pwd)"
absolute() {
  (cd "$(dirname "$1")" && printf '%s/%s\n' "$(pwd -P)" "$(basename "$1")")
}
mhs_bin="$(absolute "$MHS_BIN")"
mcabal_bin="$(absolute "$MCABAL_BIN")"
mhs_src="$(cd "$MHS_SRC" && pwd -P)"
version="$("$mhs_bin" --numeric-version)"
if [ "$version" != 0.18.3.0 ]; then
  echo "Package overlay requires MicroHs 0.18.3.0 (found $version)" >&2
  exit 1
fi
if [ "$(basename "$PKG_OUT_DIR")" != packages ] || [ -L "$PKG_OUT_DIR" ]; then
  echo "PKG_OUT_DIR must be a local directory named packages" >&2
  exit 1
fi

mkdir -p "$PKG_OUT_DIR"
registry="$(cd "$PKG_OUT_DIR/.." && pwd -P)"
case "$registry/" in
  "$(cd "$HOME" && pwd -P)"/.mcabal/*)
    echo "The package overlay requires a registry outside ~/.mcabal" >&2
    exit 1
    ;;
esac

scratch="$(mktemp -d "$registry/.stage1-packages.XXXXXXXX")"
trap 'rm -rf "$scratch"' EXIT

apply_overlay() {
  local dir="$1" patch_file
  shift
  for patch_file in "$@"; do
    # The scratch registry can be inside the GHC worktree.
    GIT_CEILING_DIRECTORIES="$scratch" git -C "$dir" apply --check "$patch_file"
    GIT_CEILING_DIRECTORIES="$scratch" git -C "$dir" apply "$patch_file"
  done
}

cp -R "$mhs_src/lib" "$scratch/lib"
mkdir -p "$scratch/lib/Control/Monad" "$scratch/lib/Data/List" "$scratch/bin"
cp "$scratch/lib/Control/Monad.hs" "$scratch/lib/Control/Monad/Internal.hs"
cp "$scratch/lib/Data/List.hs" "$scratch/lib/Data/List/Internal.hs"
apply_overlay "$scratch/lib" "$overlay"/base/*.patch
cp -R "$overlay/base/Control" "$overlay/base/Data" "$scratch/lib/"

# Fail fast when a shim imports a MicroHs base module that stays hidden
# (other-modules): the stage build would otherwise die hours later with
# "error: Module not found".
"$(dirname "$0")/check-shim-visibility.sh" "$scratch/lib" "$mhs_src"

cp -R "$overlay/deepseq" "$scratch/"
mkdir -p "$scratch/deepseq/Control"
mv "$scratch/lib/Control/DeepSeq.hs" "$scratch/deepseq/Control/DeepSeq.hs"
sed 's/import {-# SOURCE #-} Data.Typeable/import Data.Typeable/' \
  "$scratch/deepseq/Control/DeepSeq.hs" > "$scratch/deepseq/Control/DeepSeq.hs.tmp"
mv "$scratch/deepseq/Control/DeepSeq.hs.tmp" "$scratch/deepseq/Control/DeepSeq.hs"
cp "$mhs_src/LICENSE" "$scratch/deepseq/LICENSE"

# mcabal invokes mhs by name. Put the caller's compiler ahead of the tools
# that supplied mcabal and cpphs, and make its dependency registry explicit.
export MHS_OVERLAY_COMPILER="$mhs_bin"
export MHS_OVERLAY_HEAP="${MHS_OVERLAY_HEAP:-120M}"
compat=ghc-compat-0.5.11.0
archive="${CABALDIR:-$HOME/.mcabal}/packages/$compat.tar.gz"
export CABALDIR="$scratch/registry"
export PATH="$scratch/bin:$(dirname "$mhs_bin"):$(dirname "$mcabal_bin"):$PATH"
cat > "$scratch/bin/mhs" <<'WRAPPER'
#!/usr/bin/env sh
exec "$MHS_OVERLAY_COMPILER" +RTS -j -H"$MHS_OVERLAY_HEAP" -K64M -RTS ${MHS_OVERLAY_PKG_FLAGS:-} "$@"
WRAPPER
chmod +x "$scratch/bin/mhs"
unset MHSDIR

if [ ! -f "$archive" ]; then
  archive="$CABALDIR/packages/$compat.tar.gz"
  "$mcabal_bin" update
  "$mcabal_bin" fetch ghc-compat
  if [ ! -f "$archive" ]; then
    echo "Expected $compat.tar.gz from mcabal; use a cache containing that version" >&2
    exit 1
  fi
fi
tar -xzf "$archive" -C "$scratch"
apply_overlay "$scratch/$compat" "$overlay"/ghc-compat/*.patch

# Base must use its boot modules from source. Build deepseq directly with mhs
# because mcabal implicitly requires ghc-compat for non-base packages, while our
# patched ghc-compat depends on deepseq (for NFData Fingerprint). Pin MHSDIR to
# mhs_src (for mhs.conf) and pass -a -a$CABALDIR/mhs-$version via the wrapper so
# mhs never loads the stage-0 upstream generated/base.pkg from ~/.mcabal.
(cd "$scratch/lib" && MHSDIR="$mhs_src" "$mcabal_bin" install)
(
  cd "$scratch/deepseq"
  MHSDIR="$mhs_src" MHS_OVERLAY_PKG_FLAGS="-a -a$CABALDIR/mhs-$version" \
    "$scratch/bin/mhs" -Pdeepseq-1.5.1.0 -i -i. Control.DeepSeq -o deepseq-1.5.1.0.pkg
  MHSDIR="$mhs_src" "$scratch/bin/mhs" -Q deepseq-1.5.1.0.pkg "$CABALDIR/mhs-$version"
)
(cd "$scratch/$compat" && MHSDIR="$mhs_src" MHS_OVERLAY_PKG_FLAGS="-a -a$CABALDIR/mhs-$version" "$mcabal_bin" install)
built="$CABALDIR/mhs-$version"

# Validate the complete set before publishing any artifact. Rename each
# file into place so a pre-existing package symlink is replaced locally.
for package in "base-$version" deepseq-1.5.1.0 "$compat"; do
  test -s "$built/packages/$package.pkg"
done
while IFS= read -r -d '' file; do
  relative="${file#"$built"/}"
  parent="$(dirname "$relative")"
  while [ "$parent" != . ]; do
    if [ -L "$registry/$parent" ]; then
      echo "Package registry contains a symlinked directory: $registry/$parent" >&2
      exit 1
    fi
    parent="$(dirname "$parent")"
  done
done < <(find "$built" -type f -print0)
while IFS= read -r -d '' file; do
  relative="${file#"$built"/}"
  mkdir -p "$(dirname "$registry/$relative")"
  mv -f "$file" "$registry/$relative"
done < <(find "$built" -type f -print0)
