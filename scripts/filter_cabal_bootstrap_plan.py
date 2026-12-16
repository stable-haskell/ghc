#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drop exe:alex and exe:hsc2hs from a cabal bootstrap.py plan JSON.

Those units are bootstrap *tools*. Compiling them with nixpkgs GHC's
patched Cabal 3.10 omits Paths_*.getDataDir (P-ALEX-TOOL). Fail closed
if either unit is missing from the input or remains in the output.
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

SKIP_COMPONENTS = frozenset({"exe:alex", "exe:hsc2hs"})


# Note [B3 single-pass partition]
# The partition below is one pass over ``plan["dependencies"]``: each row
# is classified once with an O(1) frozenset membership test, and the
# skipped-component set is accumulated inline so no second walk over
# ``skipped`` is needed. The trailing ``leftover`` scan stays as
# fail-closed defense (it is vacuous by construction, O(N) with the
# same O(1) membership) and is never weakened to pass the gate.
def filter_plan(plan: dict) -> dict:
    if not isinstance(plan, dict) \
            or "dependencies" not in plan or "builtin" not in plan:
        raise SystemExit("bootstrap plan must have builtin and dependencies")
    dependencies = plan["dependencies"]
    if not isinstance(dependencies, list):
        raise SystemExit("bootstrap plan dependencies must be a list")
    skipped: list[dict] = []
    kept: list[dict] = []
    skipped_names: set[str] = set()
    for dep in dependencies:
        if not isinstance(dep, dict):
            raise SystemExit(
                f"bootstrap plan dependency must be an object, got {dep!r}")
        component = dep.get("component")
        if component is not None and not isinstance(component, str):
            raise SystemExit(
                f"bootstrap plan component must be a string, got {component!r}")
        if component in SKIP_COMPONENTS:
            skipped.append(dep)
            skipped_names.add(component)
            continue
        kept.append(dep)
    if SKIP_COMPONENTS - skipped_names:
        missing = ", ".join(sorted(SKIP_COMPONENTS - skipped_names))
        raise SystemExit(f"input plan did not contain {missing}")
    leftover = [d.get("component") for d in kept if d.get("component") in SKIP_COMPONENTS]
    if leftover:
        raise SystemExit(f"filtered plan still contains {leftover}")
    out = dict(plan)
    out["dependencies"] = kept
    out["skipped_bootstrap_tools"] = [
        {"package": d.get("package"), "version": d.get("version"), "component": d.get("component")}
        for d in skipped
    ]
    return out


def main(argv: list[str]) -> int:
    if len(argv) != 3:
        print(f"usage: {argv[0]} IN.json OUT.json", file=sys.stderr)
        return 2
    src = Path(argv[1])
    dst = Path(argv[2])
    try:
        plan = json.loads(src.read_text(encoding="utf-8"))
        filtered = filter_plan(plan)
        dst.write_text(json.dumps(filtered, indent=2) + "\n", encoding="utf-8")
    except SystemExit:
        raise
    except (OSError, ValueError) as exc:
        print(f"filter_cabal_bootstrap_plan: cannot filter plan: {exc}",
              file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv))
