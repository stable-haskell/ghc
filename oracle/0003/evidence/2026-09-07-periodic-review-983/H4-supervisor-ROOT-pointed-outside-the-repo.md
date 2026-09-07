<!-- SPDX-License-Identifier: Apache-2.0 -->
# H4 — the realization supervisor's ROOT pointed outside the repository

`scripts/supervise_nix_realization.py:71`

```python
ROOT = HERE.parents[1]  # agent-scratch/<dir> -> repo root
```

The comment was true when the file lived in `agent-scratch/<dir>/`. It now
lives in `scripts/`, so `parents[1]` overshoots by one:

```
HERE       /Users/…/jvm-ghc/scripts
parents[1] /Users/…/zw3rk          <- ROOT, one level ABOVE the repository
repo root  /Users/…/jvm-ghc
```

## What that broke

- `SCRIPTS = ROOT / "scripts"` → `/Users/…/zw3rk/scripts`, **which does not
  exist**. The `sys.path.insert` guarded by it is inert.
- `from nix_realization_evaluate import path_info_ok` (line 76) therefore
  worked **by accident**: a script's own directory is placed on `sys.path`
  automatically, so the import the dead insert existed to enable succeeded
  anyway. That is why nothing noticed.
- `run_build(..., cwd=ROOT, ...)` ran the **nix build with its working
  directory outside the repository**.

A comment describing a path that moved is the whole defect; the code was
consistent with where the file used to be.

## Fix and controls

`ROOT = HERE.parent`, and two tests that assert the **anchor** rather than the
spelling, so a future move fails loudly instead of resolving somewhere else:

- `ROOT` contains `.git` and `Makefile`
- `SCRIPTS` exists and contains `nix_realization_evaluate.py`

```
ROOT reverted to parents[1]  ->  FAILED (failures=2)
ROOT = HERE.parent           ->  Ran 19 tests  OK
```
