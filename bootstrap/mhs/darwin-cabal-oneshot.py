#!/usr/bin/env python3
"""Fit cabal's build-cabal-mhs.sh onto the 7GB Darwin runner.

A cell is 16 bytes. +RTS -H600M -K64M reserves 9.6GB and mhs does not
collect until that heap is nearly full, so Phase 5 swap-stalls
macos-latest (run 48402465539). -H400M (6.4GB) does fit. Reloading the
194MB stage-3 cache used to die with ERR: alloc_node (run 48461486499)
because the cache parser cannot GCCHECK; patch 0036 collects once when
the free map is empty. Skipping stage 3 and stage 4 and linking Main
from the stage-2 cache at -H500M -g360M did not: that reservation is
8GB, and the link compiled every skipped module with no output until
the 360-minute cap (run 48552697855).

Keep every stage. Rewrite all four +RTS sites to -H400M -K8M -g240M so
compilation collects around 3.84GB instead of sitting on a 6.4GB heap.
The cabal pin's eval.c rejects -g; apply patch 0036 after its checkout.
Linux does not run this script.
"""

import sys
from pathlib import Path

OLD = "+RTS -H600M -K64M -RTS"
DARWIN = "+RTS -H400M -K8M -g240M -RTS"
# cabal's build_toolchain checks this pin out, then compiles eval.c twice
# (stage-0 install and the self-hosted mhs). Both must see patch 0036.
CHECKOUT = '    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"\n'
SOFT_LIMIT = (
    '    git -C "$MHS_SRC_DIR" checkout "$MHS_COMMIT"\n'
    "    # darwin-oneshot: cabal pin eval.c rejects -g; patch 0036 adds it\n"
    '    git -C "$MHS_SRC_DIR" apply \\\n'
    '      "$GITHUB_WORKSPACE/bootstrap/mhs/patches/microhs/'
    '0036-runtime-collect-at-a-soft-cell-limit.patch"\n'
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


def rewrite(text: str) -> str:
    if OLD not in text:
        die(f"expected {OLD}")
    if text.count(CHECKOUT) != 1:
        die(f"expected one MicroHs checkout, found {text.count(CHECKOUT)}")
    text = text.replace(CHECKOUT, SOFT_LIMIT, 1)
    if text.count("0036-runtime-collect-at-a-soft-cell-limit.patch") != 1:
        die("soft-limit patch apply was not unique")
    n = text.count(OLD)
    if n != 4:
        die(f"expected 4 {OLD} sites, found {n}")
    text = text.replace(OLD, DARWIN)
    if "H600M" in text or "K64M" in text or "H500M" in text:
        die("old heap flag survived the rewrite")
    if text.count(DARWIN) != 4 or text.count("-g240M") != 4:
        die("darwin RTS flag is not on all 4 sites")
    for stage in STAGES:
        if f"\n  {stage}" not in f"\n{text}":
            die(f"missing stage call {stage.strip()}")
        if f"# darwin-oneshot:   {stage}" in text:
            die(f"stage was commented out: {stage.strip()}")
    return text


def main() -> None:
    if len(sys.argv) != 2:
        die(f"usage: {sys.argv[0]} build-cabal-mhs.sh")
    path = Path(sys.argv[1])
    new = rewrite(path.read_text())
    path.write_text(new)
    print(f"darwin-cabal-oneshot: {path} staged build, {DARWIN}")


if __name__ == "__main__":
    main()
