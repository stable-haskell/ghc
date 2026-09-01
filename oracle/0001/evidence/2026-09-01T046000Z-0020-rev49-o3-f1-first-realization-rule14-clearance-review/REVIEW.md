<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 046000Z Goal 0020 Rule-14 first-realization clearance (O3 + F1)

Author: Moritz Angermann <moritz@zw3rk.com>

## Ask

Decide whether to open permission for **exactly one first realization**
of the stable-ghc-9.14 native oracle bound to:

- semantic implementation commit
  `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1` (O3 + F1)
- reviewed tip
  `46766eee9965614822f435fcc6af223fdf67a4a0` (044000Z F1 impl review;
  helper identical to `7edd4e1`)

Dossier under review (untrusted writer summary; claims re-checked):

`oracle/0001/evidence/2026-09-01T045000Z-0020-rev49-o3-f1-first-realization-rule14-clearance/`

Governing:

1. `Agents.md` Rule 14 and INV-TEST-001 / INV-TEST-002 / INV-TEST-003
2. `docs/operations/RESOURCE-BUDGETS.md`
3. `goals/0020-native-ghc-reproducible-oracle-provenance.md`
4. 044000Z conclusion: `ACCEPT-WITH-ERRATA`; `rule14` / `build` /
   `first_realization` **false**; TDD green is not Rule-14
5. Prior first realization of OLD helper `245a6cf9…` produced drv
   `lpz9ppiv…` / out `6zcyg977…` — that cannot evaluate O3+F1

This reviewer is not the 045000Z dossier writer. Labels: **FACT**,
**INFERENCE**, **HYPOTHESIS**.

This package did **not** run `nix-build` / `nix build`, did **not**
write `AUTHORIZED` / `AUTHORIZED.consumed`, did **not** launch a
supervisor, did **not** push, and does **not** mark Goal 0020 complete.

## Subject chain (conclusions verified)

| Package | Verdict / disposition |
| --- | --- |
| 029000Z clearance | `ACCEPT-WITH-ERRATA`; opened one-shot of NEW (then) drv `lpz9ppiv…` / out `6zcyg977…` (helper `245a6cf9…`) |
| 030000Z standing-auth | Consumed 029; `status=completed_success`; realized `6zcyg977…` with `bin/ghc`; argv used `--option substitute false` **without** `--offline` |
| 031000Z harvest | Valid realization of FS1 helper; `same_drv_check_permitted=false` from harvest; AC6 false |
| 032000Z same-drv check clearance | Separate later clearance of **OLD** drv `lpz9ppiv…` / baseline `6zcyg977…` (helper `245a6cf9…`) — **not** O3+F1 |
| 041000Z O3 impl review | `ACCEPT-WITH-ERRATA` at `aac89ba`; `rule14`/`build`/`first_realization` **false**; wrap-path leftover **blocked Rule-14** on O3-only TDD |
| 044000Z F1 impl review | `ACCEPT-WITH-ERRATA` at `7edd4e1`; wrap-path leftover closed on named surface; `rule14`/`build`/`first_realization` **false**; TDD green is not Rule-14 |
| 045000Z dossier | Identity bind without realizing; permission bits reserved for this review |
| This 046000Z review | Fresh Rule-14 first-realization clearance of NEW drv `q4gx04np…` |

## Independent checks (this review)

| Check | Result | Label |
| --- | --- | --- |
| Live HEAD | `46766eee9965614822f435fcc6af223fdf67a4a0` on `master`; subject `Record F1 O1 TDD implementation review (044000Z).` | FACT |
| Semantic impl | `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1` (`Restore attached '=' after absolutize remainder peel (F1 O1).`); ancestor of HEAD; `HEAD^` == `7edd4e1` | FACT |
| Tip vs impl | `git diff --name-status 7edd4e1 46766ee` is docs/handoff only: `MANIFEST.json`, `SHA256SUMS`, `docs/progress/index.html`, plus the 044000Z review package. No `nix/`, `flake.*`, tests, goals, ADRs, oracles. | FACT |
| Attribution | author/committer `Moritz Angermann <moritz@zw3rk.com>` on `7edd4e1` and `46766ee`; no `Co-authored-by` / generated-by / LLM trailers | FACT |
| Live helper SHA-256 | worktree, `HEAD`, `7edd4e1`, `46766ee` all `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302` | FACT |
| O3-only helper | `aac89ba` / `a77270b` = `4b559e2fd0188c5c977500470308f74ef9e52aa0e106c691b9ca4ededda36550` (distinct) | FACT |
| FS1 helper | `f940e27` = `245a6cf981992ab8fcfd543199d28e49157bc0ad19d46a79d66b81fcf78d9bc4` (distinct) | FACT |
| Store helper | `/nix/store/zxx400dmlyzkxgzy7l9k986qmvp2ljcq-optp_out_stable.py` exists; SHA-256 `92511ff4…`; `cmp` identical to live worktree | FACT |
| Flake pin | `flake.lock` `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd` narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`; `sources/manifest.json` contains both | FACT |
| `native-ghc.nix` / flake blobs | identical at `f940e27`, `aac89ba`, `7edd4e1`, `46766ee` (`native-ghc.nix` `4492440a…`, `flake.nix` `32d25ed9…`, `flake.lock` `e4ba0477…`) | FACT |
| Nix eval (offline, **not** a build) | `nix eval --offline --raw .#native-ghc.drvPath` = `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`; `outPath` = `/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14` | FACT |
| NEW drv exists | `test -e` and `nix path-info --offline` succeed on `q4gx04np…drv` | FACT |
| NEW out absent | `test -e` false; `nix path-info --offline` → not valid / don't know how to build (eval-only; **not** realized here) | FACT |
| NEW out-link | `.cache/native-ghc-standing-auth-rev49-o3-f1-first-realization` absent; `.cache/` exists | FACT |
| Derivation identity | `nix derivation show --offline`: name `ghc-jvm-native-oracle-9.14`; system `aarch64-darwin`; out `frvy7jwa…`; env `GIT_COMMIT_ID=2c2ebfa8…`; install `source.json` `network=disabled`; helper input `zxx400dm…-optp_out_stable.py`; inner `THREADS=1`; src `/nix/store/vxm9dwf6…-source` exists | FACT |
| Distinct from old | `q4gx04np…` ≠ `lpz9ppiv…`; `frvy7jwa…` ≠ `6zcyg977…`; lpz9 drv embeds `/nix/store/xdghjd3ch630knf25pb6v0k6w2r4px11-optp_out_stable.py` (FS1 helper) | FACT |
| Old successful out | `/nix/store/6zcyg977…/bin/ghc` **exists** (~161 MiB). That compiler is the FS1 helper realization. **Cannot** evaluate O3+F1. | FACT |
| Prior residue present | `zklf16vq…` drv, incomplete `4qhwl8n8…`, `6i4sqadh…`, `s2cc547l…`, `mvc4kpfz…` still present; not this attempt | FACT |
| 044000Z bits | `verdict=ACCEPT-WITH-ERRATA`; `impl_accepted=true`; `rule14_permitted=false`; `build_permitted=false`; `first_realization_permitted=false`; `ac6=false`; `push=false`; `explicit_noncoverage` 34 / 88; `n_remap_seeds_in_scope=199` | FACT |
| 041000Z O3 | accepted TDD; Rule-14 blocked until wrap-path F1; no O3-only first realization of helper `4b559e2f…` | FACT |
| Goal 0020 AC6 | checkbox at `goals/0020-…md:144-146` still `[ ]`; Goal 0020 status `active`; `oracle/expected/0001/` not claimed here | FACT |
| Tracked dirt | `git status --porcelain=v1 -uno` empty | FACT |
| Untracked | historical evidence, stale `AUTHORIZED` markers, `.poll-out.txt`, and the uncommitted 045000Z dossier; none are `native-ghc.nix` inputs | FACT |
| 045 SHA256SUMS | `shasum -a 256 -c` all OK | FACT |
| `make doctor` | bootstrap discovery passed | FACT |
| `make review-status` | `review-596`; 26 commits; gate not due (reserve 45 / stop 50) | FACT |
| `make resources` | 32.0 GiB RAM; filesystem ~1009 GiB free; default heavy jobs = 1 | FACT |
| Competing native-oracle `nix-build` | none (host `nix-daemon` pid 63990 only; eval-spawned daemon helper is not a realization) | FACT |
| Alive `supervise.pid` | 0 | FACT |
| Hung `ghc-9.8.4` pid 15311 | still alive; ppid/pgid 15295; RSS 560 KiB; etime 7d+; `@/tmp/t.rsp` diagnostic against store GHC 9.8.4 / hpc-bin source; **not** `nix-build .#native-ghc` | FACT |
| 045 `AUTHORIZED` | absent | FACT |
| This package `AUTHORIZED` | not created | FACT |
| Makefile `native-ghc-nix` | `nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline` (no `substitute false` in that target) | FACT |
| 029/030 successful argv | `nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link …` (**no** `--offline` in argv; caps claimed `offline_substitute_false`) | FACT |
| Rule 14 text | standing operator auth: one attempt at a time; offline mode; `--max-jobs 1`; `--cores 4`; no `--rebuild`; wall 14400; combined-output no-output 3600; process-group cleanup; preserve incomplete evidence; restore temp wiring; post-run gates; **not** push / E6/E7 / weakened tests / changed criteria / bypassed hard caps | FACT |
| Goal 0020 resource text | wall 4 hours; **no-output 20 minutes** (general goal text) | FACT |
| RESOURCE-BUDGETS.md | heavy jobs hard cap 1; wall hard 4 hours; no-output hard 20 minutes (subagent default); log hard 2 GiB | FACT |
| Dossier collection wall-clock | `host-facts/collected-at-utc.txt` = `2026-09-01T02:16:33Z`; package ID `045000Z` is a logical slot, not that wall-clock | FACT |

## Classification of remaining host items

**Hung pid 15311 does not block the heavy-job slot. INFERENCE.**
RESOURCE-BUDGETS hard-cap of one heavy GHC/Nix job means one native-oracle
realization / Hadrian-class build. Pid 15311 is a 560 KiB leftover
response-file diagnostic started 25 Aug 2026, not a `nix-build` of
`.#native-ghc`, and is not a live `supervise.pid`. It must **not** be
swept by the new attempt's process-group cleanup (pgid `15295` is not
the future nix pgid).

**Host compressor is active. FACT.** `vm_stat` shows a large compressor
footprint on this 32 GiB host. **INFERENCE:** this is host-wide (browser
and other agents), not a project native-oracle tree at the 80%/88%
stop. Prior 029/030 realizations ran on this host. Supervisor memory
heartbeats remain required; this is not a P0 clearance blocker.

**`--offline` plus `--option substitute false`. DECISION (FACT +
INFERENCE).**

- FACT: Rule 14 requires offline mode; Makefile `native-ghc-nix` uses
  `--offline`; Goal 0020 AC requires a recorded build with network
  `disabled`; 029/030 argv omitted `--offline` while setting
  `substitute false`.
- FACT: `nix eval --offline` of `.#native-ghc.{drvPath,outPath}`
  succeeds; drv, helper, ghc-src, bootstrap GHC 9.8.4, and
  cabal-install 3.17.0.1 store paths exist.
- INFERENCE: binding **both** flags is the intersection of Rule 14 /
  Makefile (`--offline`) and the 029 envelope (`substitute false`).
  It is stricter, not weaker. Missing inputs would fail closed under
  `--offline` with preserved evidence.
- DECISION: the exact dossier argv is **permitted**. Do not drop
  `--offline`. Do not drop `substitute false`. Do not add `--rebuild`
  or `--check`.

**Standing Rule-14 text does not replace this clearance. FACT.**
044 left `rule14_permitted=false`. Rule 14 still forbids push, E6/E7,
weakened tests, changed criteria, and bypassed hard caps.

**Goal 0020 20-minute no-output vs Rule-14 3600 s. FACT + DECISION.**
The goal file and RESOURCE-BUDGETS default still say 20 minutes. Rule 14
explicitly authorizes a **3600-second combined-output** no-output cap
for Goal 0020 supervised capture retries. 029/030 used 3600 s. This
clearance binds **3600 s combined-output** as the established Rule-14
envelope and does **not** amend the goal text. A silent supervisor
without combined-output heartbeats remains unhealthy.

## Verdict

**ACCEPT-WITH-ERRATA** — open `rule14_permitted`, `build_permitted`,
`first_realization_permitted`, and `launch_permitted` for **exactly
one** supervised first realization of NEW drv `q4gx04np…` only.

| bit | value |
| --- | --- |
| `verdict` | `ACCEPT-WITH-ERRATA` |
| `rule14_permitted` | **true** |
| `build_permitted` | **true** |
| `first_realization_permitted` | **true** |
| `launch_permitted` | **true** (named one-shot; standing-auth package is a later task) |
| `attempts_permitted` | **1** |
| `retry_permitted` | **false** |
| `same_drv_check_permitted` | **false** (this authorization) |
| `ac6` | **false** |
| `push` | **false** |
| `root_frontier_closed` | **false** |
| `did_not_launch` | **true** |
| `did_not_create_authorized_marker` | **true** |
| `did_not_nix_build` | **true** |
| `first_realization_success_is_not_reproducibility` | **true** |

044 TDD green is **not** this permission. This review supplies the
missing Rule-14 clearance after 044 left the bits false.

## Authorized attempt shape

**Bound semantic HEAD:**
`7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`

**Live / reviewed tip (helper-identical):**
`46766eee9965614822f435fcc6af223fdf67a4a0`

**Live helper SHA-256:**
`92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302`

**Derivation target:** `.#native-ghc` → NEW drv
`/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv`
→ expected out
`/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14`

**Exact client argv (required):**

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-o3-f1-first-realization
```

**Caps / envelope:**

- wall 14400 s; combined-output no-output 3600 s
- `--max-jobs 1`; `--cores 4`; `--offline`; `substitute false`
- **no** `--rebuild`; **no** `--check`
- process-group cleanup of **the attempt pgid only**
- credential stripping (`ANTHROPIC_*`, `OPENAI_*`, `SSH_*`,
  `GITHUB_TOKEN`, `AWS_*`, `API_KEY`/`SECRET`/`TOKEN`/`PASSWORD`,
  `CURSOR_*`, `GROK_*` except `NIX`)
- durable supervisor (double-fork) + `reattach_supervise.py <pgid>`
  never a second nix attempt
- preserve incomplete outputs/evidence
- restore temporary wiring
- post-run `make check` / `make ready`
- inner recipe `THREADS=1` (already in `native-ghc.nix`); do not change it
  from this clearance

**Strict success (all required):**

1. supervised nix exit 0
2. `stop_reason` completed
3. out-link resolves to expected out `frvy7jwa…`
4. `nix path-info` valid on that out
5. `EXPECTED_OUT/bin/ghc` exists

Mere store-path / residue existence is **not** success.

**Preflight checklist (required before launch):**

1. `git rev-parse HEAD` is `46766eee9965614822f435fcc6af223fdf67a4a0`
   **or** another commit whose `nix/optp_out_stable.py` SHA-256 is
   `92511ff4…` and whose `nix eval --offline --raw .#native-ghc.drvPath`
   is still `q4gx04np…` (docs-only tip movement is allowed; helper/drv
   movement is **not**)
2. Semantic impl `7edd4e1` remains an ancestor
3. `make doctor`
4. `make review-status` (review gate not due)
5. `make resources` (memory/disk within hard caps; heavy jobs = 1)
6. Confirm no concurrent `nix-build` / supervise / native-ghc oracle
   processes (host `nix-daemon` only)
7. Confirm NEW drv `q4gx04np…` exists; NEW out `frvy7jwa…` **absent**
8. Confirm helper SHA-256 `92511ff4…` at live worktree and store
   `zxx400dm…`
9. Do **not** `--check` / `--rebuild` `lpz9ppiv…` / `6zcyg977…` /
   `zklf16vq…` / `4qhwl8n8…` / `6i4sqadh…` / `s2cc547l…` /
   `mvc4kpfz…` as O3+F1 evaluation
10. `--offline` and `substitute=false`; `--max-jobs 1`; `--cores 4`;
    **no** `--rebuild`; **no** `--check`
11. Wall 14400 s; combined-output no-output 3600 s
12. Process-group cleanup on exit/timeout of the **attempt** pgid;
    do not signal leftover pid 15311 / pgid 15295
13. Preserve incomplete outputs/evidence
14. Restore any temporary wiring after the attempt
15. Post-run gates (`make check` / `make ready`)
16. Do not write `AUTHORIZED` from this review package; standing-auth
    package is a later coordinator task that consumes **this** 046
    clearance

## Explicit noncoverage

- 34 minority seeds
- 88 stage1 non-hi channels
- AC6 / second clean rebuild / same-drv `--check` of NEW drv
- Goal 0020 completion
- Push / force-push / E6 / E7
- Root-frontier closed
- O3 named surface remains 199-only
  (`rts-1.0.3` absolute include / forced `-include ghcversion` UsageFile)

## Errata (non-blocking for this one attempt; must remain true)

1. **First-realization success is not reproducibility / AC6.** A valid
   `frvy7jwa…` out with `bin/ghc` does not tick Goal 0020 AC6. Same-drv
   `--check` of NEW drv `q4gx04np…` needs a **separate later** clearance.
2. **Old `lpz9ppiv…` / `6zcyg977…` `--check` does not evaluate O3+F1.**
   That out is the FS1 helper `245a6cf9…` realization. Do not treat a
   prior 032000Z-class check of `6zcyg977…` as O3+F1 evidence.
3. **34 minority seeds and 88 stage1 non-hi remain uncovered.**
4. **No push.**
5. **This review package did not launch and did not write `AUTHORIZED`.**
   Standing-auth / `AUTHORIZED` is a separate later task **only if**
   the coordinator consumes this exact one-shot.
6. **`retry_permitted=false`.** This clearance authorizes attempt count
   1 only. A failure requires diagnosis and a **new** clearance. Do not
   reuse 029/032/044/045 as this permission.
7. **Argv is not byte-identical to 029/030** because it adds `--offline`
   as well as `substitute false`. That is the intended Rule-14 /
   Makefile bind, not a license to add `--rebuild`/`--check`.
8. **Goal 0020 / RESOURCE-BUDGETS still print no-output 20 minutes.**
   This clearance binds Rule-14 3600 s **combined-output** and does not
   amend the goal.
9. **Hung leftover `ghc-9.8.4` pid 15311** is not a competing
   native-oracle job and is not part of the new attempt pgid.
10. **Untracked historical evidence / stale `AUTHORIZED` markers /
    `.poll-out.txt` / uncommitted 045 dossier** are not nix inputs.
    Do not reuse stale `AUTHORIZED` files.
11. **044 TDD is wrap-path two-helper, not full `transform()`.** First
    realization is the production evaluation of O3+F1 in the live
    helper. Residual `rebase_relative_path_args` `=/abs` join remains
    out of slice (044 F2). 094800Z `LIVE_SHA` pin remains stale
    (044 F5). Optional live O3 UsageFile re-probe from 041 remains
    undone.
12. **Post-commit `make check` / `make ready` were not re-run in this
    clearance.** 044 recorded specified unit tests green (41 tests) on
    helper `92511ff4…` now at tip. Post-run gates are required **after**
    the attempt.
13. **Host compressor is active.** Monitor RSS during the job; do not
    raise memory hard caps from this clearance.
14. **Inner `THREADS=1` vs nix `--cores 4`** is the established recipe
    (P-DET-THREADS E5). Do not retune from this clearance.
15. **O3-only helper `4b559e2f…` was never first-realized.** This
    attempt evaluates the **combined** O3+F1 helper `92511ff4…`.

## Findings

No P0 blockers for opening the named one-shot Rule-14 first
realization.

### P0

None.

### P1 (operational; do not violate)

- Do not conflate first-realization success with AC6, live closure, or
  Goal 0020 completion.
- Same-drv `--check` of NEW drv `q4gx04np…` requires a separate later
  clearance after a **valid** first realization.
- Do not `--check`/`--rebuild` `lpz9`/`6zcyg977` (or older outs) as
  O3+F1 evaluation.
- Do not claim coverage of 34 minorities or 88 stage1 non-hi.
- Do not push. Do not write `AUTHORIZED` from this review.
- Process-group cleanup must target the attempt pgid only.
- Standing-auth package is a later coordinator task consuming this
  046 clearance; do not launch from the 045 dossier alone.

### P2

- Untracked historical evidence / stale `AUTHORIZED` may dirty
  path-info; nix production inputs still evaluate to `q4gx04np…`.
- Leftover pid 15311 remains; not this attempt.
- 044 wrap-path TDD is not full `transform()`.
- Goal-text 20-minute no-output vs Rule-14 3600 s combined-output.
- Host compressor active.
- 045 package ID `045000Z` ≠ host-facts wall-clock `02:16:33Z`
  (logical slot; independently re-checked).

## Forbidden

- push / force-push
- AC6 / `root_frontier_closed=true` / Goal 0020 complete
- more than one attempt under this clearance
- retry under this clearance (`retry_permitted=false`)
- `--rebuild` / `--check` on this attempt
- same-drv `--check` of NEW drv `q4gx04np…` without a new clearance
- `--check`/`--rebuild` of `lpz9ppiv…` / `6zcyg977…` / `zklf16vq…` /
  `4qhwl8n8…` / `6i4sqadh…` / `s2cc547l…` / `mvc4kpfz…` as O3+F1
- reuse of 029/032/044 as this permission
- E6/E7, weakened tests, changed goal criteria, bypassed hard caps
- creating `AUTHORIZED` / standing-auth launch package **from this
  review package itself**
- claiming 34/88 covered
- killing leftover pgid 15295 as if it were the attempt

## Blockers

None.

## This package

- `did_not_launch=true`
- `did_not_create_authorized_marker=true`
- `did_not_nix_build=true`
- `did_not_realize=true`
- `did_not_push=true`
- `did_not_mark_goal_0020_complete=true`
- `did_not_weaken_tests=true`
- `did_not_edit_production=true`
