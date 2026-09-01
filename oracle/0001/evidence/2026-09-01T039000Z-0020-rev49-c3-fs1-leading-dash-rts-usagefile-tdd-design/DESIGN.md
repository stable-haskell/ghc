<!-- SPDX-License-Identifier: Apache-2.0 -->
# DESIGN — O3 rts-1.0.3 UsageFile TDD (039000Z)

## 1. Authorization

| Field | Value |
|---|---|
| Consumed | `2026-09-01T038000Z` |
| Named surface | `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only` |
| This package may | Design + specify failing-first tests (docs/evidence only) |
| This package may not | Edit production/tests/oracles/ADRs/goals; nix-build; Rule-14; AUTHORIZED; AC6; push |

Parent HEAD for red expectation: `0d969a9`.

## 2. Causal facts (037 + 039 probes)

1. All 199 remap seeds embed absolute `$out/.../lib/rts-1.0.3/include/ghcversion.h`.
2. Subsets also embed `ghcautoconf.h` (35), `MachDeps.h` (34), rare `ghcplatform.h` /
   `rts/Signals.h` — all under the same `rts-1.0.3/include` tree; **zero** absolute
   non-rts UsageFiles in the 199 census.
3. Relative SHADOW package-locals (e.g. `cabal_macros.h`) already coexist; they are
   not the locus.
4. L1 `inject_rts_headers_shadow_include` targets `rts-headers-*`, whose include
   tree **lacks** the triple — not this channel.
5. Offline equal-length controls (037): relative copy/`-optP`/cwd-shadow → relative
   probe UsageFile; absolute `-I` → absolute UsageFile + unequal iface across
   equal-length roots; symlink via relative `-I` records **relative link path**
   (does not resolve to abs target).
6. Design-time probes (`probes/option-probe.json`):
   - **O1** `-I` SHADOW only → MachDeps/autoconf relative; **ghcversion still abs**
   - **O2** `-ghcversion-file` SHADOW only → ghcversion relative; **MachDeps/autoconf still abs**
   - **O3** both → **all three relative**
   - **Neg** abs `-ghcversion-file` + rel `-I` → ghcversion stays abs

## 3. Option comparison

| ID | Mechanism | Covers ghcversion | Covers MachDeps/autoconf/nested | Code blast | Decision |
|---|---|---|---|---|---|
| O1 | Materialize `rts-*/include` + inject `-I` (L1 twin) | No | Yes | Small | Insufficient alone |
| O2 | Inject/rebase relative `-ghcversion-file` only | Yes | No | Small | Insufficient alone |
| **O3** | **O1+O2** | **Yes** | **Yes** | **Small (extend L1)** | **Preferred** |
| O4 | Rewrite `package.conf` include-dirs to SHADOW | Partial | Partial | Broad; mutates db | Reject |
| O5 | Equal-length / placeholder `$out` | N/A | N/A | Build-system | Reject |

### O3 accounting checklist

| Concern | Handling |
|---|---|
| Nested includes | Existing recursive `materialize_include_tree` (`os.walk`) |
| File identity/content | `atomic_copy` of regular files; content hash unchanged |
| Permissions | Shadow under writable `rel_base` only; fail closed |
| Collisions | Distinct suffix `…/lib/rts-*/include` vs L1 `…/rts-headers-*/include` |
| Symlinks | Skip at materialize (copy-only); do not record symlink targets as abs |
| Response argv | Inject plain `-I…` and `-ghcversion-file` / rebase; no new `@rsp` form |
| cwd / exec_cwd | Reuse L1 `rel_base` / `exec_cwd` selection |
| Package-conf semantics | **Read-only** parse; never write `.conf` |
| Forced `-include` | Controlled via relative `-ghcversion-file` (GHC emits relative `-include`) |
| Leading-dash / FS1 | New paths are SHADOW-relative without leading `-`; no FS1 interaction |

## 4. Exact production change plan (not implemented here)

**Single allowlisted file:** `nix/optp_out_stable.py`

### 4.1 New helpers (names indicative)

- `RTS_PACKAGE_ID_PREFIXES` / predicate:
  `is_rts_lib_unit(pid) := pid.startswith("rts-") and not pid.startswith("rts-headers-") and not pid.startswith("rts-fs-")`
- `find_rts_out_include_dirs(argv, out) -> list[str]`
  - Collect `-package-db` paths and `-package-id` matching `is_rts_lib_unit`.
  - Additionally, when `-package-db` is present, scan each db for `rts-*.conf`
    whose stem passes `is_rts_lib_unit` (covers wired-in/transitive cases where
    `-package-id rts-…` is absent but conf exists under `$out`).
  - Parse include-dirs; keep only `$out`-rooted paths whose tree contains
    `ghcversion.h` (or keep all `$out`-rooted include-dirs from those confs —
    prefer the ghcversion.h existence check as a safety latch).
- `inject_rts_shadow_include_and_ghcversion_file(argv, out, rel_base, roots, created) -> list[str]`
  - For each include dir: `rel = materialize_include_tree(...)`; inject `-I`+rel
    if absent (insert before first `-package-db`, else append near front).
  - Ensure `ghcversion.h` exists under materialized tree; compute
    `rel_gv = rel + "/ghcversion.h"` (posix).
  - If argv has `-ghcversion-file` / `-ghcversion-file=` with `$out`-rooted abs
    path (or missing): set to relative `rel_gv` (split form
    `-ghcversion-file`, `rel_gv`).
  - If already relative SHADOW path: leave.
  - Never invent abs `$out` paths.

### 4.2 Wire-in

Call from the same loci as L1 inside
`stabilize_out_rooted_includes_and_outdirs` (and the early “no rewrite target
but still inject” branch): after or beside
`inject_rts_headers_shadow_include`, invoke the new injector so both L1 and O3
can apply on the same argv when both package families are present.

### 4.3 Non-goals for the impl slice

- No package.conf writes
- No GHC tree patches
- No broadening to `rts-headers` / `rts-fs` / libffi / ghc-internal includes
- No claim that 34 minorities or 88 stage1 non-hi become equal
- No Rule-14 / nix-build inside the TDD implementation step

## 5. Failing-first tests (to add only when `test_edit_permitted`)

**New file (allowlisted):**
`tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py`

Pattern: load `nix/optp_out_stable.py` via `importlib` (same as L1 134500Z).

### 5.1 Red signatures on parent `0d969a9` (before impl)

| Test | Expected red |
|---|---|
| `test_failing_first_injects_shadow_I_for_rts_lib_unit` | `AttributeError` missing helper **or** stabilize argv lacks `-I…/rts-…/include` SHADOW |
| `test_failing_first_injects_or_rebases_relative_ghcversion_file` | argv still has abs `$out/…/ghcversion.h` as `-ghcversion-file` / no relative file |
| `test_failing_first_materialize_copies_nested_rts_headers` | may reuse existing materialize (already green) — keep as positive boundary once injector exists; on parent, assert helper missing **or** document as shared L1 primitive already green |

Prefer pure argv/FS unit reds that do not require a full GHC UsageFile run in CI:
the 039 probes already prove GHC semantic sufficiency of O3 offline.

### 5.2 Positive (green after O3 impl)

1. **Parse** — `is_rts_lib_unit` true for `rts-1.0.3`, false for
   `rts-headers-1.0.3` / `rts-fs-1.0.0.0`.
2. **Discover** — temp package-db + conf with `$out` include-dir →
   `find_rts_out_include_dirs` returns that dir when `-package-id rts-1.0.3`
   present; also when only `-package-db` present and conf on disk.
3. **Inject -I** — stabilize produces exactly one
   `-I.p-det-optp-out-stable/…/rts-1.0.3/include` (SHADOW), inserted before
   `-package-db`; header bytes copied; nested `rts/Signals.h` present.
4. **Inject -ghcversion-file** — relative SHADOW `…/ghcversion.h`; no abs
   `$out` token in that flag’s path.
5. **Rebase** — pre-existing abs `-ghcversion-file $out/…/ghcversion.h`
   becomes relative SHADOW path after stabilize.
6. **Coexist with L1** — argv with both `rts-headers-*` and `rts-1.0.3`
   receives both shadow `-I`s; distinct destinations; no clobber.

### 5.3 Negative / boundary

1. **No-op** without `$out`-rooted rts include-dirs / without writable
   `rel_base` → argv unchanged (fail closed).
2. **No-op** for `rts-headers-*` / `rts-fs-*` only (L1 owns headers).
3. **Idempotent** — second stabilize / already-present shadow `-I` does not
   duplicate flags.
4. **Skip symlinks** at materialize (pre-existing materialize contract).
5. **Do not rewrite** non-`$out` `-ghcversion-file` paths.
6. **Attached form** `-ghcversion-file=/abs/$out/…` → relative remainder or
   split relative form without creating `…/=/` join bugs (FS1 lesson).

### 5.4 Self-consistency (unit)

- Two equal-length fake `$out` roots: after transform, injected paths are
  SHADOW-relative and **string-equal** across roots (no store-hash token in
  injected UsageFile-facing flags).

## 6. Touched-path allowlist (for later impl / test edit)

| Path | Role |
|---|---|
| `nix/optp_out_stable.py` | O3 helpers + wire-in beside L1 |
| `tests/provenance/test_optp_rts_include_ghcversion_usagefile_039000Z.py` | New failing-first suite |

## 7. Protected paths (must not touch)

- `goals/**`, `docs/adr/**` (accepted), `oracle/**/expected/**`, oracle
  expectations / thresholds / normalizers
- `nix/paths_out_placeholder.py` and Paths_* generators
- GHC / Cabal upstream trees
- Package.conf files (read-only)
- Existing L1 predicates: extend-only; do not weaken rts-headers tests
- Goal 0020 acceptance criteria / AC6 claims

## 8. Rollback

1. Revert the single commit(s) that add O3 helpers/wire-in + the new test file.
2. Confirm L1 rts-headers tests still green.
3. No store / package-db residual (shadow files are build-time only under
   `$NIX_BUILD_TOP` / package cwd).

## 9. Resource budget (TDD impl + unit tests)

| Resource | Soft | Hard |
|---|---:|---:|
| Wall clock (unit suite) | 60 s | 180 s |
| Disk (temp shadow copies) | 20 MiB | 100 MiB |
| Network | disabled | disabled |
| Nix build / Rule-14 | **forbidden** in TDD step | — |
| Subagents | 0 writers beyond coordinator | 1 reviewer max |

Tree size reference: preserved `rts-1.0.3/include` ≈ 816 KiB / ~80 regular files.

## 10. Coverage proof (199 only)

| Claim | Evidence |
|---|---|
| 199 class locus is abs `rts-1.0.3` UsageFiles | 037 `locus-pin.json` census |
| O3 removes abs tokens from that channel | 039 `probes/option-probe.json` O3_combo |
| Design does not address 34 minorities | Explicit; no test names those classes as green targets |
| Design does not address 88 stage1 non-hi | Explicit; no stage1 tool/cabal/db assertions |
| Success of O3 ≠ AC6 | Root frontier remains open; minorities/non-hi remain |

## 11. Implementation gate (for 040 review)

Request the review to set, if design is sound:

- `design_accepted`
- `test_edit_permitted` (add failing-first file only)
- `implementation_permitted` / `fix_permitted` for allowlisted O3 only
- `local_no_nix_tdd_implementation_step_permitted` (unit tests + optp edit;
  **no** nix-build)

Keep false: `rule14_permitted`, `build_permitted`, `retry_permitted`, `ac6`,
`push`, `root_frontier_closed`.
