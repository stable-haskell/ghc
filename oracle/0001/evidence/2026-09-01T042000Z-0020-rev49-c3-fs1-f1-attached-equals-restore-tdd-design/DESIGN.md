<!-- SPDX-License-Identifier: Apache-2.0 -->
# DESIGN — F1 attached-equals restore TDD (042000Z)

## 1. Authorization

| Field | Value |
|---|---|
| Consumed | `2026-09-01T041000Z` (F1 blocks Rule-14; TDD design of wrap-path) |
| Parent HEAD | `8425c8d` (review). Production TDD parent `aac89ba` (O3 impl) |
| This package may | Design + specify failing-first tests (docs/evidence only) |
| This package may not | Edit production/tests/oracles/ADRs/goals; nix-build; Rule-14; AUTHORIZED; AC6; push |

O3 named surface remains:

> `rts-1.0.3 absolute include / forced -include ghcversion UsageFile channel for 199 only`

F1 is a wrap-path defect on that channel. It does not broaden to 34 minorities
or 88 stage1 non-hi.

## 2. Causal facts

**FACT (041 F1 + 042 probe).** `absolutize_non_optp_path_args` attached loop
(`nix/optp_out_stable.py` ~2631–2641):

```
for prefix in attached:
    if arg.startswith(prefix) and len(arg) > len(prefix):
        rem = arg[len(prefix):]
        out.append(prefix + abs_val(rem))   # except -i shorthand
```

**FACT.** For `-ghcversion-file=/abs`:

1. `prefix` = `-ghcversion-file`
2. `rem` = `=/abs`
3. 094800Z `abs_val` strips a leading `=` before an absolute path so remainder
   `=/abs` is not joined to exec_cwd (`…/Cabal-syntax/=/nix/…`)
4. Reconstruction is `prefix + abs_val(rem)` = `-ghcversion-file` + `/abs`
   = `-ghcversion-file/abs` — the `=` is dropped

**FACT (transform order).** When `out_files` is non-empty and
`shadow_exec or branch == "cabal_make"`:

1. `absolutize_non_optp_path_args` (can mangle attached `=`)
2. `stabilize_out_rooted_includes_and_outdirs` (O3 inject)

**FACT (O3 interaction).** O3 `_rebase_or_inject_ghcversion_file` matches
split `-ghcversion-file` VALUE and attached `-ghcversion-file=VALUE`. It does
not match `-ghcversion-file/abs`. Inject-when-missing therefore adds a
relative split pair **and leaves the mangled `$out` token**. Probe wrap-path
at `8425c8d`: two ghcversion-file tokens; `has_mangled` true.

**FACT.** The drop is generic for every attached prefix whose remainder
starts with `=`:

| input | live absolutize at 8425c8d |
|---|---|
| `-ghcversion-file=/abs` | `-ghcversion-file/abs` |
| `-odir=/abs` | `-odir/abs` |
| `-hidir=/abs` | `-hidir/abs` |
| `-outputdir=/abs` | `-outputdir/abs` |
| `-package-db=/abs` | `-package-db/abs` |
| `-I/abs` (no `=`) | `-I/abs` unchanged |
| `-ghcversion-file` `/abs` (split) | unchanged |
| `-package-env=-` | `-package-env=-` unchanged |
| `-foo=/abs` (foreign) | unchanged |

**FACT.** Already-relative attached `-ghcversion-file=.p-det-optp-out-stable/…`
joins cwd because `abs_val` only special-cases `=/` and SHADOW without a
leading `=`. Probe: `-ghcversion-file/<cwd>/=.p-det-optp-out-stable/…`.

**FACT.** 094800Z tests assert the absolute path is present and `/=/` (cwd
join) is absent. They do **not** require the `=` to remain dropped. Restoring
`=` still satisfies 094800Z/101500Z.

## 3. Option comparison

| ID | Mechanism | Fixes F1 leftover | Blast | Decision |
|---|---|---|---|---|
| **O1** | Peel one leading `=` from attached rem; `abs_val(payload)`; rebuild `prefix+sep+resolved` | Yes | One reconstruction site | **Preferred** |
| O2 | Longest-prefix match among `attached` | N/A (no `-odir`/`-outputdir` prefix collision: `-odir` is not a prefix of `-outputdir`) | Extra | Reject as unnecessary |
| O3 | Teach O3 to parse mangled `-ghcversion-file/abs` | Symptom only; other flags stay mangled | Broader; hides reconstruction bug | Reject |
| O4 | Add `-ghcversion-file=` as a distinct attached prefix | Partial; still `prefix+abs_val` without restore | Incomplete | Reject |

### O1 accounting

| Concern | Handling |
|---|---|
| 094800Z cwd-join | `abs_val` still sees a leading `/` after peel; never joins `=/abs` to cwd |
| Sentinel `-package-env=-` | peel → payload `-`; `abs_val("-")` returns `-`; rebuild `prefix+"="+"-"` |
| `-I/abs` (no equals) | sep empty; reconstruction unchanged |
| Split `-ghcversion-file` VALUE | exact prefix match requires `len(arg) > len(prefix)`; split form untouched |
| Already-relative attached with `=` | peel exposes SHADOW payload; `abs_val` keeps SHADOW-relative |
| Foreign `-foo=/abs` | not in `attached`; unchanged |
| O3 inject | sees restored `-ghcversion-file=/abs` and rebases to split relative; no leftover |
| L1 | `-I` reconstruction unchanged; coexist tests required |
| `rebase_relative_path_args` | same `prefix+fn(rem)` shape, but F1 fires **before** stabilize; not this slice |

## 4. Exact production change plan (not implemented here)

**Single allowlisted production file:** `nix/optp_out_stable.py`

In `absolutize_non_optp_path_args` attached branch only:

1. When `arg.startswith(prefix)` and remainder is non-empty, if remainder
   starts with `=`, set `sep="="` and `payload=remainder[1:]`; else `sep=""`
   and `payload=remainder`.
2. Keep the existing `-i` shorthand branch on the **original** remainder
   (`src`, not `=src`).
3. Otherwise `resolved = abs_val(payload)` and emit `prefix + sep + resolved`.
4. Do not change `abs_val` sentinels, `=/` strip (backup), SHADOW preserve,
   or leading-dash preserve.
5. Do not teach O3 to accept mangled `-ghcversion-file/abs`.
6. Do not reorder `attached` prefixes.

Indicative helper name: `_reattach_option(prefix, rem, resolved)` or inline
peel+rebuild at the single emit site.

## 5. Failing-first tests (when `test_edit_permitted`)

**New file (allowlisted):**
`tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py`

Load `nix/optp_out_stable.py` via `importlib` (same as L1/O3).

Parent for red: `aac89ba` / `8425c8d` (identical helper).

### 5.1 Hard reds on parent

| Test | Expected red |
|---|---|
| `test_failing_first_absolutize_restores_equals_on_attached_abs_ghcversion_file` | live token is `-ghcversion-file/abs` (no `=`) |
| `test_failing_first_wrap_path_leaves_no_mangled_out_ghcversion_token` | `absolutize` then `stabilize` has a `-ghcversion-file/$out…` leftover plus relative split |

Prefer argv/FS unit reds. No GHC UsageFile run. No nix-build.

### 5.2 Positive (green after O1)

1. Attached `-ghcversion-file=/abs` → `-ghcversion-file=/abs` (separator restored; path bytes unchanged; no `/=/` cwd join).
2. Split `-ghcversion-file` `/abs` unchanged.
3. Already-relative attached `-ghcversion-file=.p-det-optp-out-stable/…` stays SHADOW-relative with `=` (no cwd join).
4. Wrap-path: after absolutize+stabilize, exactly one ghcversion-file (split relative SHADOW); no mangled `$out` token; O3 `-I` SHADOW rts-lib present.
5. L1 coexist: rts-headers `-I` still injected when both families present on wrap-path.

### 5.3 Negative / boundary

1. `-I/abs` (no `=`) unchanged.
2. Unrelated attached with `=`: `-odir=/abs`, `-hidir=/abs`, `-package-db=/abs` restore `=` and keep the absolute path.
3. `-package-env=-` remains `-package-env=-` (no `==-`).
4. Foreign `-foo=/abs` unchanged.
5. Empty remainder / exact prefix `-ghcversion-file` as a lone flag is not treated as attached payload.
6. Non-`$out` attached `-ghcversion-file=/foreign/ghcversion.h` restores `=` and is **not** rewritten by O3 (existing O3 non-`$out` latch).

### 5.4 Self-consistency

Two equal-length fake `$out` roots: wrap-path injected `-I` / `-ghcversion-file` paths are SHADOW-relative and string-equal; no store-hash token in those flags.

## 6. Touched-path allowlist (for later impl / test edit)

| Path | Role |
|---|---|
| `nix/optp_out_stable.py` | Peel+restore at attached reconstruction only |
| `tests/provenance/test_optp_f1_attached_equals_restore_042000Z.py` | New failing-first wrap-path suite |

Do not edit `tests/provenance/test_optp_stage2_cabal_syntax_h2010_ghcversion_file_equals_abs_094800Z.py` or L1/O3 files; they must remain green.

## 7. Protected paths

- `goals/**`, `docs/adr/**`, `oracle/**/expected/**`
- `nix/paths_out_placeholder.py`, GHC/Cabal trees, package.conf writes
- O3 rts-lib predicates: do not parse mangled tokens; do not weaken L1
- Goal 0020 AC6 / 34 minorities / 88 stage1 non-hi
- `rebase_relative_path_args` (not this slice unless a test proves F1 there)

## 8. Rollback

Revert the commit(s) that add O1 reconstruction + the new test file.
Re-run 094800Z, L1, and O3 039000Z tests.

## 9. Resource budget (TDD impl + unit tests)

| Resource | Soft | Hard |
|---|---:|---:|
| Wall clock (unit suite) | 60 s | 180 s |
| Disk (temp trees) | 20 MiB | 100 MiB |
| Network | disabled | disabled |
| Nix build / Rule-14 | **forbidden** in TDD step | — |
| Subagents | 0 writers beyond coordinator | 1 reviewer max |

## 10. Coverage proof

| Claim | Evidence |
|---|---|
| F1 is `=` drop at attached reconstruction | 041 F1 + 042 `probes/reconstruction-probe.json` |
| O3 leftover is inject-when-missing after mangled token | wrap_path in that probe |
| Design does not address 34 minorities | Explicit; no such tests |
| Design does not address 88 stage1 non-hi | Explicit |
| Success of F1 ≠ AC6 | Root frontier remains open |

## 11. Implementation gate (for 043 review)

Request the review to set, if design is sound:

- `design_accepted`
- `test_edit_permitted` (new failing-first file only)
- `implementation_permitted` / `fix_permitted` for allowlisted O1 only
- `local_no_nix_tdd_permitted` (unit tests + optp reconstruction; **no** nix-build)

Keep false: `rule14_permitted`, `build_permitted`, `retry_permitted`, `ac6`,
`push`, `root_frontier_closed`.
