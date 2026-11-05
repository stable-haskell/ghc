# SPDX-License-Identifier: Apache-2.0
"""Deterministic acyclic module-graph generator (family compile-module-graph).

Generates N modules with F functions each: strict arithmetic functions,
local ADTs, cross-module references forming a DAG, and a Main module with a
deterministic checksum over module/function indices and a runtime seed.
Sources are frozen before measurement; if Stage 2 cannot compile the graph,
the harness records an unsupported/refused result rather than Hello.
"""
from __future__ import annotations

import argparse
from pathlib import Path


def main_source(nmods: int, per: int, seed: int) -> str:
    imports = "\n".join(f"import qualified Mod{m} as M{m}" for m in range(nmods))
    calls = " + ".join(f"M{m}.f{m}_{f} ({m} * 100 + {f} + {seed})" for m in range(nmods) for f in range(per))
    return (
        "module Main where\n\n" + imports + "\n\n"
        "main :: IO ()\n"
        f"main = print (({calls}) `mod` 2147483647)\n"
    )


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Generate frozen module graph")
    parser.add_argument("--modules", type=int, default=16)
    parser.add_argument("--functions", type=int, default=32)
    parser.add_argument("--seed", type=int, default=0)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    out = args.out
    out.mkdir(parents=True, exist_ok=True)
    for m in range(args.modules):
        # Fix the cross-module reference pattern to a strict DAG: module m
        # only references module m-1, so no cycles are possible.
        lines = [
            f"module Mod{m} where",
            "",
            f"data T{m} = C{m} Int Int deriving (Show)",
            "",
            f"tag{m} :: Int",
            f"tag{m} = {m} * 7919 + {args.seed}",
            "",
        ]
        for f in range(args.functions):
            dep = f" + Mod{m - 1}.f{m - 1}_{f} 0" if m > 0 else ""
            if m > 0 and f == 0:
                lines.insert(1, f"import qualified Mod{m - 1}")
            lines.append(f"f{m}_{f} :: Int -> Int")
            lines.append(
                f"f{m}_{f} x = ((x + {args.seed}) * {1000 + m * 37 + f * 7} "
                f"+ tag{m}) `mod` 2147483647{dep}"
            )
            lines.append("")
        (out / f"Mod{m}.hs").write_text("\n".join(lines), encoding="utf-8")
    (out / "Main.hs").write_text(
        main_source(args.modules, args.functions, args.seed), encoding="utf-8"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
