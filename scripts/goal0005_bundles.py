#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0005 freeze §12 in CI form: a reproduction bundle for every failing positive program.

  goal0005_bundles.py --bundles DIR

For every positive program in `oracle/0005/corpus/` at -O0 and -O1 it runs
`ghc_jvm.py bundle` against `oracle/0005/expected/<P><level>.out`. It removes
the bundle of a matching run. A failing run keeps its bundle in
`DIR/<P><level>`, and `ghc_jvm.py replay` replays it from a fresh directory.
Exit status: 0 every program matched; 1 at least one did not, each listed with
its replay result; 2 usage, or DIR is not empty. `make goal0005-bundles
BUNDLES=DIR` runs it, and a CI job keeps DIR as its artifact.
"""
from __future__ import annotations

import argparse
import shutil
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "scripts"))
import procgroup  # noqa: E402  -- a timeout ends the whole process group

DRIVER = ROOT / "scripts" / "ghc_jvm.py"
CORPUS = ROOT / "oracle" / "0005" / "corpus"
EXPECTED = ROOT / "oracle" / "0005" / "expected"
LEVELS = ("-O0", "-O1")
TIMEOUT = 3600


def positives() -> list[Path]:
    return sorted(p for p in CORPUS.iterdir() if p.is_dir() and (p / "CATEGORY").read_text(encoding="utf-8").startswith("P"))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--bundles", required=True)
    bundles = Path(parser.parse_args().bundles)
    if bundles.exists() and any(bundles.iterdir()):
        print(f"goal0005_bundles: {bundles} exists and is not empty", file=sys.stderr)
        return 2
    # Note [B3 shared bundle argv prefix]
    # The driver invocation below used to rebuild the whole argv list,
    # including `sys.executable` and `str(DRIVER)`, per program per level.
    # The frozen prefix is built once and spliced in; every argv byte the
    # driver receives is unchanged.
    prefix = [sys.executable, str(DRIVER), "bundle", "--bundle"]
    failed = []
    for program in positives():
        mods = [str(p) for p in sorted(program.glob("*.hs")) if p.name != "Main.hs"]
        arg = (program / "ARGS").read_text(encoding="utf-8").strip()
        for level in LEVELS:
            target = bundles / f"{program.name}{level}"
            b = procgroup.run([*prefix, str(target), "--entry",
                               f"{program.name}.entry", level, f"--args={arg}", "--expected",
                               str(EXPECTED / f"{program.name}{level}.out"), *mods], timeout=TIMEOUT)
            if b.returncode == 0:
                shutil.rmtree(target)
                print(f"{program.name}{level}: matches")
                continue
            r = procgroup.run([sys.executable, str(DRIVER), "replay", str(target)], timeout=TIMEOUT)
            line = f"{program.name}{level}: bundle exit {b.returncode}; replay exit {r.returncode}: {r.stderr.strip()[-300:]}"
            print(line)
            failed.append(line)
    if failed:
        print(f"goal0005_bundles: {len(failed)} failing; bundles in {bundles}", file=sys.stderr)
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
