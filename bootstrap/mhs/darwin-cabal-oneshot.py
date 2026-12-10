#!/usr/bin/env python3
"""Rewrite cabal's build-cabal-mhs.sh for the 7GB Darwin runner.

Stage 1 and stage 2 fit in a 400M-cell heap and leave a cache that
reloads. The stage-3 cache does not: a fresh mhs dies with
ERR: alloc_node while parsing it (run 48461486499). Skip stage 3 and
stage 4 so last-good stays the stage-2 cache, and link Main once at
-H500M with a -g360M soft limit. The other mhs invocations stay at
-H400M -K8M.

The cabal toolchain clones its own MicroHs pin and links that eval.c.
That pin does not contain patch 0036, so an unpatched mhs rejects -g
(run 48503246000 printed the old eval usage at the link). Apply that
patch after checkout. Linux does not run this script.
"""

import sys
from pathlib import Path

OLD = "+RTS -H600M -K64M -RTS"
SMALL = "+RTS -H400M -K8M -RTS"
LINK = "+RTS -H500M -K8M -g360M -RTS"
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

# Call sites, after indentation is stripped.
SKIP = (
    "step_mhs stage3 ",
    "step_mhs stage4_ciflags ",
    "step_mhs stage4_pflags ",
    "step_mhs stage4_pkghash ",
    "step_mhs stage4_inlib ",
    "step_mhs stage4_spol ",
    "step_mhs stage4_pplan ",
    "step_mhs stage4_cmain ",
)
KEEP = (
    "step_mhs stage1 ",
    "step_mhs stage2a ",
    "step_mhs stage2c ",
    "step_mhs stage2d ",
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
    skipped = 0
    small = 0
    linked = 0
    out = []
    for line in text.splitlines(keepends=True):
        body = line[:-1] if line.endswith("\n") else line
        nl = "\n" if line.endswith("\n") else ""
        stripped = body.lstrip()
        if stripped.startswith(SKIP):
            out.append(f"# darwin-oneshot: {body}{nl}")
            skipped += 1
            continue
        if OLD in body and '"${flags_ro[@]}"' in body:
            body = body.replace(OLD, LINK)
            linked += 1
        elif OLD in body:
            body = body.replace(OLD, SMALL)
            small += 1
        out.append(body + nl)
    if skipped != len(SKIP):
        die(f"skipped {skipped} stage lines, expected {len(SKIP)}")
    if linked != 1:
        die(f"rewrote {linked} link lines, expected 1")
    if small != 3:
        die(f"rewrote {small} small heaps, expected 3 (shims, step, test)")
    new = "".join(out)
    if OLD in new or "H600M" in new:
        die("H600M survived the rewrite")
    if new.count(LINK) != 1 or new.count("-g360M") != 1:
        die("link RTS flag is not unique")
    if new.count(SMALL) != 3:
        die("400M RTS flag count is not 3")
    for keep in KEEP:
        # A kept call is indented and not commented.
        if f"\n  {keep}" not in f"\n{new}":
            die(f"missing kept call {keep.strip()}")
        if f"# darwin-oneshot:   {keep}" in new:
            die(f"kept call was commented: {keep.strip()}")
    for skip in SKIP:
        if f"# darwin-oneshot:" not in new or skip not in new:
            die(f"missing skipped call {skip.strip()}")
    return new


def main() -> None:
    if len(sys.argv) != 2:
        die(f"usage: {sys.argv[0]} build-cabal-mhs.sh")
    path = Path(sys.argv[1])
    new = rewrite(path.read_text())
    path.write_text(new)
    print(f"darwin-cabal-oneshot: {path} stage3+stage4 skipped, link {LINK}")


if __name__ == "__main__":
    main()
