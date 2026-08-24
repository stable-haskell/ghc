<!-- SPDX-License-Identifier: Apache-2.0 -->
# host:rts unique_rsp_path FileExistsError — diagnosis (070800Z)

Non-heavy diagnosis of 063400Z `host:rts-1.0.3-threaded-debug` failure.
No native GHC build.

## Preserved production facts (063400Z)

| Field | Value |
|-------|--------|
| Exception | `FileExistsError: [Errno 17] File exists: '…/source/rts/.p-det-optp-out-stable'` |
| Site | `unique_rsp_path` → `shadow.mkdir(parents=True, exist_ok=True)` |
| Helper | `2c780da1…` |
| Sandbox path | `/nix/var/nix/builds/nix-45876-511061997/source/rts/.p-det-optp-out-stable` |
| Incomplete out | `plgjvy5h…` — **no** `.p-det-optp-out-stable` retained under `$out` |
| Sandbox inode | **GONE** (build temp discarded) |

**FACT:** object type of the 063400Z sandbox path **cannot** be read from preserved
store output. Do not invent an inode type for that specific path.

## CPython `Path.mkdir(exist_ok=True)` (FACT)

On `OSError` from `os.mkdir`, raise again if `not exist_ok or not self.is_dir()`.
Errno 17 means the path **existed at `os.mkdir`**. A later raise with
`exist_ok=True` means `is_dir()` was **False** at the check (path absent or
non-directory).

## Wrapper lifecycle (FACT — live `2c780da1…` source)

1. `main()` finally calls `cleanup_created` only (not `cleanup_shadow`).
2. `cleanup_created` unlinks this invocation’s `ghc.*.rsp`, then **`os.rmdir`**
   walks parents while `SHADOW_DIRNAME` is in the path — including the shared
   `.p-det-optp-out-stable` root when empty.
3. Offline check: after `cleanup_created` of a lone rsp, **shadow_exists=False**.

## Verified race sequence (narrow repro — not speculation)

Concurrent threads: one side `cleanup_created` (creates rsp then cleans);
other side `unique_rsp_path`. Observed exceptions from base helper:

- `FileExistsError` (errno 17) — pathlib EEXIST + `is_dir()` false (typically
  **absent** after sibling rmdir; catch-time `lstat` may see recreated dir)
- `FileNotFoundError` / `OSError` (errno 22) on `tempfile.mkstemp` when the
  shadow directory vanishes between successful `mkdir` and `open`

Separate boundary: a **regular file** at `SHADOW_DIRNAME` also yields
`FileExistsError` with `is_file=True` on base helper.

## Classification

| Label | Statement |
|-------|-----------|
| FACT | 063400Z failed at `unique_rsp_path` mkdir with errno 17 |
| FACT | Sandbox inode not preserved; type unknown for that path |
| FACT | Base `cleanup_created` removes empty shared shadow root |
| VERIFIED | That rmdir races concurrent `unique_rsp_path` offline |
| INFERENCE | Concurrent host:rts flavours sharing `source/rts` supply the race context seen in 063400Z |

## Fix (live helper `e7282a3d…`)

1. `cleanup_created`: unlink rsp only — **do not** `rmdir` `SHADOW_DIRNAME`.
2. `unique_rsp_path`: bounded retry on absent-shadow races; fail closed with
   `OptPOutStableError` if `SHADOW_DIRNAME` exists and is not a directory.

Narrow tests verify base still races; live survives concurrent cleanup load.
No heavy build; H2010 production falsifier still unevaluated.

