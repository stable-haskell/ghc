#!/usr/bin/env python3
"""Fit cabal's build-cabal-mhs.sh onto the 7GB Darwin runner.

A cell is 16 bytes. +RTS -H600M -K64M reserves 9.6GB and mhs does not
collect until that heap is nearly full, so Phase 5 swap-stalls
macos-latest (run 48402465539). -H400M (6.4GB) does fit, and adding
-g240M (upstream eval.c gc_free_floor hysteresis, soft-GC patch series
absorbed upstream in 0.18.3) keeps live RSS well below
the 7GB runner cap.

Even more importantly, stock build-cabal-mhs.sh runs every checkpoint
stage with `-c -o "$MHS_WORK_DIR/${name}.c"` and then deletes the .c
file, which forces mhs to load ~190MB of combinators into RAM on every
stage reload. Switching the MicroHs checkout to our patched 87e6187127c80ea9e18f5e5812187d9a54f2a2ba
(v0.18.3.0) series (0001..0050, including the append-only combinator sidecar)
and running intermediate checkpoints with `-fno-code` keeps combinators
on disk until the final link, eliminating both swap-stalls and
`ERR: heap exhausted` on Darwin. Linux does not run this script.

cabal's base-compat.patch was written against MicroHs 0.17.3.0 and no
longer applies to v0.18.3.0 (upstream absorbed the System.Directory /
System.Environment.Blank changes). The rewrite below points the apply
at bootstrap/mhs/base-compat-v01830.patch, regenerated against the
patched v0.18.3.0 tree. The manual self-compile link also gains
src/runtime/eval_asm.S and -pthread: upstream unix/config.h defaults
WANT_ASM=1, so eval.c no longer links without the assembly evaluator.
"""

import re
import sys
from pathlib import Path

# Upstream build-cabal-mhs.sh heap flags drift between cabal refs
# (-H600M -K64M in older pins, -H350M -K32M at fb52837edce1). Match any
# -H<N>M -K<N>M pair instead of one literal string so a cabal ref bump
# does not brittle-fail Phase 5 on Darwin.
OLD_RE = re.compile(r"\+RTS -H\d+M -K\d+M -RTS")
DARWIN = "+RTS -H400M -K8M -g240M -RTS"
OLD_COMMIT = 'MHS_COMMIT="${MHS_COMMIT:-4be0a3cd}"\n'
NEW_COMMIT = 'MHS_COMMIT="${MHS_COMMIT:-87e6187127c80ea9e18f5e5812187d9a54f2a2ba}"\n'
OLD_VERSION = 'MHS_VERSION="0.17.3.0"\n'
NEW_VERSION = 'MHS_VERSION="0.18.3.0"\n'
OLD_CLONE = '    git clone https://github.com/stable-haskell/MicroHs.git "$MHS_SRC_DIR"\n'
NEW_CLONE = '    git clone https://github.com/augustss/MicroHs.git "$MHS_SRC_DIR"\n'
OLD_STAGE0_GEN = 'git show b8f17c8b:lib/GHC/Generics.hs'
NEW_STAGE0_GEN = 'git show 87e6187127c80ea9e18f5e5812187d9a54f2a2ba:lib/GHC/Generics.hs'
OLD_INSTALL = '    make -C "$MHS_SRC_DIR" MCABAL="$MHS_PREFIX" install\n'
NEW_INSTALL = (
    '    make -C "$MHS_SRC_DIR" MCABAL="$MHS_PREFIX" install\n'
    '    [ -x "$MHS_PREFIX/libexec/cpphs" ] && ln -sfn "$MHS_PREFIX/libexec/cpphs" "$MHS_PREFIX/bin/cpphs"\n'
)
CHECKOUT = '    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"\n'
APPLY_PATCHES = (
    '    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"\n'
    "    # darwin-oneshot: apply GHC Stage 1 MicroHs patches (soft-GC -g + sidecar cache)\n"
    '    for p in "$GITHUB_WORKSPACE"/bootstrap/mhs/patches/microhs/*.patch; do\n'
    '      git -C "$MHS_SRC_DIR" apply "$p"\n'
    "    done\n"
)
OLD_SELF_CMD = 'MHSDIR=. ./bin/mhs -z -i -imhs -isrc -i"$stage0_shim" -ilib -ilib/libmhs MicroHs.Main -ogenerated/mhs-patched.c'
NEW_SELF_CMD = 'MHSDIR=. ./bin/mhs +RTS -j -H150M -RTS -z -i -imhs -isrc -i"$stage0_shim" -ilib -ilib/libmhs MicroHs.Main -ogenerated/mhs-patched.c'
OLD_CC_LINK = (
    '        src/runtime/main.c src/runtime/eval.c generated/mhs-patched.c \\\n'
    '        -lm -o "$MHS_BIN"\n'
)
NEW_CC_LINK = (
    '        src/runtime/main.c src/runtime/eval.c src/runtime/eval_asm.S generated/mhs-patched.c \\\n'
    '        -lm -pthread -o "$MHS_BIN"\n'
)
STEP_CMD_RE = re.compile(r'"\$MHS_BIN" \+RTS -H\d+M -K\d+M -RTS "\$\{flags\[@\]\}" -c -o "\$MHS_WORK_DIR/\$\{name\}\.c" "\$mod"')
NEW_STEP_CMD = '"$MHS_BIN" +RTS -H400M -K8M -g240M -RTS "${flags[@]}" -fno-code "$mod"'
OLD_BASE_COMPAT = '"$REPO_ROOT/bootstrap/mhs/base-compat.patch"'
NEW_BASE_COMPAT = '"$GITHUB_WORKSPACE/bootstrap/mhs/base-compat-v01830.patch"'
FP_BASE_PATCH = '"$GITHUB_WORKSPACE/bootstrap/mhs/pkg-overlay/base/0004-filepath-type-and-getsearchpath.patch"'
OLD_PKG_LOOP_END = (
    '      for pkg in containers parsec filepath time async random; do\n'
    '        echo "--- Installing $pkg ---"\n'
    '        CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" -r install "$pkg"\n'
    '      done\n'
)
NEW_PKG_LOOP_END = (
    '      for pkg in containers parsec filepath time async random; do\n'
    '        echo "--- Installing $pkg ---"\n'
    '        CABALDIR="$MHS_PREFIX" "$MCABAL_BIN" -r install "$pkg"\n'
    '      done\n'
    '      # darwin-oneshot: rebuild filepath without duplicate System.FilePath so base owns it\n'
    '      fp_dir=\n'
    '      for d in "$MHS_PREFIX"/packages/filepath-*; do\n'
    '        [ -f "$d/filepath.cabal" ] && fp_dir="$d"\n'
    '      done\n'
    '      if [ -n "$fp_dir" ]; then\n'
    '        fp_name="$(basename "$fp_dir")"\n'
    '        (cd "$fp_dir" && \\\n'
    '          "$MHS_BIN" -a -a"$MHS_PREFIX/mhs-$MHS_VERSION" -P"$fp_name" -i -i. -XCPP \\\n'
    '            System.FilePath.Posix System.FilePath.Windows \\\n'
    '            System.OsPath System.OsPath.Encoding System.OsPath.Internal \\\n'
    '            System.OsPath.Posix System.OsPath.Posix.Internal System.OsPath.Types \\\n'
    '            System.OsPath.Windows System.OsPath.Windows.Internal \\\n'
    '            -o "$fp_name.pkg" && \\\n'
    '          "$MHS_BIN" -Q "$fp_name.pkg" "$MHS_PREFIX/mhs-$MHS_VERSION")\n'
    '      fi\n'
    '      printf \'base-%s.pkg\' "$MHS_VERSION" > "$MHS_PREFIX/mhs-$MHS_VERSION/System/FilePath.txt"\n'
)

# Must stay live. Commenting these out folds their modules into the link.
STAGES = (
    "step_mhs stage1 ",
    "step_mhs stage2a ",
    "step_mhs stage2c ",
    "step_mhs stage2d ",
    "step_mhs stage3 ",
    "step_mhs stage4_ciflags ",
    "step_mhs stage4_pflags ",
    "step_mhs stage4_pkghash ",
    "step_mhs stage4_inlib ",
    "step_mhs stage4_spol ",
    "step_mhs stage4_pplan ",
    "step_mhs stage4_cmain ",
)


def die(msg: str) -> None:
    print(f"darwin-cabal-oneshot: {msg}", file=sys.stderr)
    sys.exit(1)


def add_sidecar_copies(text: str) -> str:
    """Every cp/mv/rm of a .mhscache in build-cabal-mhs.sh must also
    handle its append-only <cache>.code sidecar (cacheFormat 6):
    linking a cache whose sidecar was not copied fails loudly, and a
    stale sidecar left behind by an rm would resurrect old records.
    Line-based, so it does not depend on surrounding context."""
    text, n_cp = re.subn(
        r'^([ \t]*)cp "\$last_good" "\$active_cache"$',
        r'\1cp "$last_good" "$active_cache"\n'
        r'\1if [ -f "${last_good}.code" ]; then cp "${last_good}.code" "${active_cache}.code"; '
        r'else rm -f "${active_cache}.code"; fi',
        text, flags=re.M)
    text, n_mv = re.subn(
        r'^([ \t]*)mv "\$active_cache" "\$last_good"$',
        r'\1mv "$active_cache" "$last_good"\n'
        r'\1if [ -f "${active_cache}.code" ]; then mv "${active_cache}.code" "${last_good}.code"; '
        r'else rm -f "${last_good}.code"; fi',
        text, flags=re.M)

    def rm_repl(m: re.Match) -> str:
        line = m.group(0)
        if '"${active_cache}.code"' in line:
            return line
        line = line.replace('"$active_cache"', '"$active_cache" "${active_cache}.code"', 1)
        if '"$last_good"' in line:
            line = line.replace('"$last_good"', '"$last_good" "${last_good}.code"', 1)
        return line

    text, n_rm = re.subn(r'^[ \t]*rm -f [^\n]*"\$active_cache"[^\n]*$', rm_repl, text, flags=re.M)
    if n_cp == 0 or n_mv == 0 or n_rm == 0:
        die(f"sidecar rewrite found no sites: cp={n_cp} mv={n_mv} rm={n_rm}")
    return text


def rewrite(text: str) -> str:
    if OLD_COMMIT not in text:
        die(f"expected {OLD_COMMIT.strip()}")
    if OLD_VERSION not in text:
        die(f"expected {OLD_VERSION.strip()}")
    if OLD_CLONE not in text:
        die(f"expected {OLD_CLONE.strip()}")
    if OLD_STAGE0_GEN not in text:
        die(f"expected {OLD_STAGE0_GEN}")
    if OLD_INSTALL not in text:
        die(f"expected {OLD_INSTALL.strip()}")
    if text.count(CHECKOUT) != 1:
        die(f"expected one MicroHs checkout, found {text.count(CHECKOUT)}")
    if len(STEP_CMD_RE.findall(text)) != 1:
        die(f"expected one step_mhs compile command, found {len(STEP_CMD_RE.findall(text))}")
    if text.count(OLD_SELF_CMD) != 1:
        die(f"expected one self-compile command, found {text.count(OLD_SELF_CMD)}")
    if text.count(OLD_CC_LINK) != 1:
        die(f"expected one self-compile cc link, found {text.count(OLD_CC_LINK)}")
    old_apply_check = f'git -C "$MHS_SRC_DIR" apply --directory=lib --check {OLD_BASE_COMPAT}'
    new_apply_check = f'git -C "$MHS_SRC_DIR" apply --directory=lib --check {NEW_BASE_COMPAT}'
    old_apply = f'git -C "$MHS_SRC_DIR" apply --directory=lib {OLD_BASE_COMPAT}'
    new_apply = (
        f'git -C "$MHS_SRC_DIR" apply --directory=lib {NEW_BASE_COMPAT}\n'
        f'      git -C "$MHS_SRC_DIR" apply --directory=lib {FP_BASE_PATCH}'
    )
    if text.count(old_apply_check) != 1:
        die(f"expected one base-compat --check, found {text.count(old_apply_check)}")
    if text.count(old_apply) != 1:
        die(f"expected one base-compat apply, found {text.count(old_apply)}")
    if text.count(OLD_PKG_LOOP_END) != 1:
        die(f"expected one mcabal pkg loop, found {text.count(OLD_PKG_LOOP_END)}")
    text = text.replace(OLD_COMMIT, NEW_COMMIT, 1)
    text = text.replace(OLD_VERSION, NEW_VERSION, 1)
    text = text.replace(OLD_CLONE, NEW_CLONE, 1)
    text = text.replace(OLD_INSTALL, NEW_INSTALL, 1)
    text = text.replace(OLD_STAGE0_GEN, NEW_STAGE0_GEN, 1)
    text = text.replace(CHECKOUT, APPLY_PATCHES, 1)
    text = text.replace(OLD_SELF_CMD, NEW_SELF_CMD, 1)
    text = text.replace(OLD_CC_LINK, NEW_CC_LINK, 1)
    text = STEP_CMD_RE.sub(NEW_STEP_CMD, text, count=1)
    text = text.replace(old_apply_check, new_apply_check, 1)
    text = text.replace(old_apply, new_apply, 1)
    text = text.replace(OLD_PKG_LOOP_END, NEW_PKG_LOOP_END, 1)
    n = len(OLD_RE.findall(text))
    if n != 3:
        die(f"expected 3 remaining old heap-flag sites, found {n}")
    text = OLD_RE.sub(DARWIN, text)
    if OLD_RE.search(text):
        die("old heap flag survived the rewrite")
    if text.count(DARWIN) != 4 or text.count("-g240M") != 4:
        die("darwin RTS flag is not on all 4 sites")
    for stage in STAGES:
        if f"\n  {stage}" not in f"\n{text}":
            die(f"missing stage call {stage.strip()}")
        if f"# darwin-oneshot:   {stage}" in text:
            die(f"stage was commented out: {stage.strip()}")
    text = add_sidecar_copies(text)
    return text


def main() -> None:
    if len(sys.argv) != 2:
        die(f"usage: {sys.argv[0]} build-cabal-mhs.sh")
    path = Path(sys.argv[1])
    new = rewrite(path.read_text())
    path.write_text(new)
    print(f"darwin-cabal-oneshot: {path} staged -fno-code sidecar build, {DARWIN}")


if __name__ == "__main__":
    main()
