#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Replay committed .patch mutants in scratch detached worktrees.

For each ``*.patch`` in the given mutants dir: create a detached worktree of
HEAD, apply the patch, rebuild the JVM modules, run CompilerAbiCheck, and
require a kill (process rc == 1 AND a ``FAIL `` row on stdout). The production
tree is never touched; scratch worktrees are removed afterwards (also on
failure). Usage: ``jvm_patch_mutation_check.py <mutants-dir>``.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

BUILD = "make rts-build-fast compiler-build-fast compiler-test-build-fast"
RUN = ("java -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/compiler-test"
       " ghcjvm.compiler.CompilerAbiCheck")


def run(cmd: list[str], cwd: Path, timeout: int,
        env: dict[str, str] | None = None) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout, env=env)


def main() -> int:
    if len(sys.argv) != 2:
        print("usage: jvm_patch_mutation_check.py <mutants-dir>", file=sys.stderr)
        return 2
    mutants = Path(sys.argv[1])
    patches = sorted(mutants.glob("*.patch"))
    if not patches:
        print(f"no .patch files in {mutants}", file=sys.stderr)
        return 2
    failures: list[str] = []
    for patch in patches:
        work = Path(tempfile.mkdtemp(prefix="jvm-mutant-"))
        shutil.rmtree(work)
        try:
            r = run(["git", "worktree", "add", "--detach", str(work), "HEAD"],
                    Path("."), 120)
            if r.returncode != 0:
                failures.append(f"{patch.name}: worktree failed: {r.stderr.strip()}")
                continue
            with open(patch, "rb") as fh:
                r = subprocess.run(["patch", "-p1", "-d", str(work)],
                                   stdin=fh, capture_output=True, text=True, timeout=60)
            if r.returncode != 0:
                failures.append(f"{patch.name}: patch failed to apply")
                continue
            # Scope BUILD_ROOT to the scratch tree: the outer nix develop exports
            # a BUILD_ROOT inside a different checkout, which the fast-build
            # guard (correctly) refuses.
            scratch_env = {**os.environ, "BUILD_ROOT": str(work / ".build")}
            build = None
            for _attempt in range(2):
                build = run(["bash", "-c", f"timeout 280 bash -c '{BUILD}'"],
                            work, 300, scratch_env)
                if build.returncode == 0:
                    break
            if build.returncode != 0:
                tail = ((build.stdout or "") + (build.stderr or "")).strip()
                tail = "\n".join(tail.splitlines()[-5:])
                failures.append(f"{patch.name}: BUILD-ERROR rc={build.returncode}:\n{tail}")
                continue
            r = run(["bash", "-c", RUN], work, 300)
            out = (r.stdout or "") + (r.stderr or "")
            if r.returncode == 1 and "FAIL " in out:
                print(f"KILLED {patch.name}")
            else:
                failures.append(
                    f"{patch.name}: SURVIVED (rc={r.returncode}, "
                    f"fail_rows={out.count('FAIL ')})")
        finally:
            run(["git", "worktree", "remove", "--force", str(work)], Path("."), 120)
    if failures:
        print("\n".join(failures), file=sys.stderr)
        return 1
    print(f"all {len(patches)} mutants killed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
