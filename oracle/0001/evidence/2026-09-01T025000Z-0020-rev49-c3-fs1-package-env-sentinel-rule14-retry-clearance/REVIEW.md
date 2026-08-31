<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 025000Z Goal 0020 Rule-14 first-realization clearance (post-1deac54 package-env sentinel)

## Ask

Decide whether to open `build_permitted` and `rule14_permitted` for **exactly
one** first realization of the **NEW** post-sentinel-fix native-ghc
derivation evaluated at committed HEAD
`1deac54e61665212094a204a8cb135f6f0adcc0e`.

Critical bound:

- NEW drv
  `/nix/store/zklf16vq11rgmbfc8xvbyrymzji0p8v9-ghc-jvm-native-oracle-9.14.drv`
- NEW expected out **absent**
  `/nix/store/4qhwl8n8h6w5lnykply10nqvgas1sin5-ghc-jvm-native-oracle-9.14`
- Do **not** reuse consumed 021000Z clearance or failed drv `4hy3njfy…` /
  incomplete out `mvc4kpfz…`
- Do **not** authorize `--check`/`--rebuild` of `6i4sqadh…` / `s2cc547l…` /
  `mvc4kpfz…` as evaluating this sentinel fix
- Exactly one attempt if accepted
- `ac6=false` always; `push=false` always
- Clearance only — do not launch Nix; do not create AUTHORIZED / standing-auth
  launch package from this clearance alone

## Subject chain (conclusions verified)

| Package | Verdict / disposition |
| --- | --- |
| 021000Z clearance | Consumed by 022000Z attempt; **not reusable** |
| 022000Z standing-auth attempt | Failed; residue incomplete out `mvc4kpfz…`; drv `4hy3njfy…` |
| 023000Z harvest | `ACCEPT-WITH-ERRATA`; attempt consumed; `fix_permitted=true`; `rule14`/`build`/`retry` **false**; `edit_bound` = `_rebase_rel_path` preserve `('-','=-')`; **new Rule-14 clearance required** |
| 024000Z implement | Sentinel preserve + failing-first 024 tests + Makefile; helper SHA `695b915c…` |
| 024500Z fix-review | `ACCEPT-WITH-ERRATA`; `fix_permitted=true`; `rule14`/`build`/`retry` **false**; coordinator may commit only |
| Commit `1deac54` vs parent `f79359f` | Lands `nix/optp_out_stable.py` sentinel preserve + 024 tests + gates evidence; author `Moritz Angermann <moritz@zw3rk.com>`; no forbidden trailers |

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD | `1deac54e61665212094a204a8cb135f6f0adcc0e` — matches bound |
| Attribution | author/committer `Moritz Angermann <moritz@zw3rk.com>`; no Co-authored-by / generated-by / Cursor / LLM trailers |
| Parent | `f79359fcc1d3adaddae5fd350563f5041a5933ea` is `HEAD^` |
| Live helper SHA256 | `695b915cdb79384b7e704579c003b688744cfed20f3f4a85e2be615bbecca4a1` (matches 024000Z / dossier / store embed) |
| Sentinel closed in tip | `_rebase_rel_path` returns early for `('-','=-')` before join/realpath/relpath (mirrors absolutize `abs_val`); FS2 SHADOW skip retained; 024 module present |
| Compose still closed | second absolutize uses package `cwd`; `test_fs1_fs2_full_compose_keeps_shadow_relative_i_and_optp` present |
| Flake pin | `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`; profile `stable-ghc-9.14` |
| Flake eval / host-facts | NEW drv `zklf16vq…` **exists**; NEW out `4qhwl8n8…` **absent**; prior `6i4sqadh…`, `s2cc547l…`, incomplete `mvc4kpfz…` present (not this attempt) |
| NEW drv embeds live optp | `/nix/store/ds3db4wnbghbq96g5f5bcli19b2wfdmh-optp_out_stable.py` byte-identical to tip (`695b915c…`); out path `4qhwl8n8…`; `GIT_COMMIT_ID=2c2ebfa8…` |
| Failed drv embeds prior optp | `4hy3njfy…` embeds `zh9s5ynn…` (prior `e4110479…` helper) — distinct from NEW drv; not this attempt |
| Post-fix gates | 024000Z `serial-gates/post-fix-make-check.log` and `post-fix-make-ready.log` end green (`check: … passed` / `ready: all scaffold gates passed`); tip helper SHA unchanged from that evidence |
| Review gate | `review-596`; 6 commits since; not due |
| Resources | 32 GiB RAM; 1.1 TiB free (71% used); within hard caps for one heavy job |
| Concurrent native-oracle builds | none observed at dossier time / this review |
| Tracked dirt | none on production inputs; untracked historical evidence / stale AUTHORIZED markers only — not `native-ghc.nix` inputs |

## Verdict

**ACCEPT-WITH-ERRATA** — open `build_permitted`, `rule14_permitted`,
`retry_permitted`, and `launch_permitted` for **exactly one** supervised
first realization of NEW drv `zklf16vq…` only.

- `build_permitted`: **true**
- `rule14_permitted`: **true**
- `retry_permitted`: **true** (standing Rule-14 after a tested bounded fix;
  this clearance authorizes **attempt_count=1** only)
- `launch_permitted`: **true** (named attempt only)
- `within_023_bound`: **true**
- `sentinel_closed`: **true**
- `compose_closed`: **true**
- `ac6`: **false**
- `push`: **false**
- `did_not_launch`: **true**

AGENTS.md Rule-14 standing operator authorization exists but does **not**
override the need for this fresh clearance after the consumed 021000Z attempt;
this review supplies it.

## Authorized attempt shape

**Derivation target:** `.#native-ghc` → NEW drv
`/nix/store/zklf16vq11rgmbfc8xvbyrymzji0p8v9-ghc-jvm-native-oracle-9.14.drv`
→ expected out
`/nix/store/4qhwl8n8h6w5lnykply10nqvgas1sin5-ghc-jvm-native-oracle-9.14`

**Exact client argv (recommended):**

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-package-env-sentinel-first-realization
```

**Preflight checklist (required before launch):**

1. `git rev-parse HEAD` == `1deac54e61665212094a204a8cb135f6f0adcc0e`
2. `make doctor`
3. `make review-status` (review gate not due)
4. `make resources` (memory/disk within hard caps; heavy jobs = 1)
5. Confirm no concurrent `nix-build` / supervise / native-ghc oracle processes
6. Confirm NEW drv `zklf16vq…` exists; NEW out `4qhwl8n8…` **absent**
7. Confirm prior outs `6i4sqadh…` / `s2cc547l…` / incomplete `mvc4kpfz…` will **not** be `--check`/`--rebuild`'d
8. Do **not** reuse 021000Z clearance or realize failed drv `4hy3njfy…`
9. Offline / `substitute=false`; `--max-jobs 1`; `--cores 4`; **no** `--rebuild`; **no** `--check`
10. Wall cap 14400 s; combined-output no-output cap 3600 s
11. Process-group cleanup on exit/timeout; preserve incomplete outputs/evidence
12. Restore any temporary wiring after the attempt
13. Post-run gates (`make check` / `make ready` as Goal 0020 requires)

## Errata (non-blocking for this one attempt)

1. **Ambient `native-ghc-recipe` red** remains identical to tip / 024000Z note —
   not introduced by the sentinel fix; first realization must not claim that
   ambient set cured.
2. Working tree may show untracked historical evidence dirs / stale
   `AUTHORIZED` markers / `.poll-out.txt`; none are `native-ghc.nix` inputs.
   Dirty path-info warnings are not nix-input drift of `zklf16vq…` and are
   not AC6.
3. First-realization out alone is **not** reproducibility / AC6. Same-drv
   `--check` of NEW drv `4qhwl8n8…` (after out exists) needs a **separate**
   standing-auth package + launch review. OLD `6i4sqadh…` / `s2cc547l…` /
   incomplete `mvc4kpfz…` `--check`/`--rebuild` remain forbidden as evaluation
   of this sentinel fix.
4. H1 live closure remains false; package-db / non-`$out` absolute `-I`
   residuals from earlier F2 class remain open unless separately closed.
5. Incomplete `mvc4kpfz…` residue directory exists (cabal-store / stage1 /
   stage2) and must not be treated as a successful out or same-drv check
   baseline.
6. Post-commit `make check`/`make ready` were not re-run in this clearance;
   evidence is 024000Z green logs on the same helper SHA now committed at
   `1deac54`.

## Findings

No findings.

No P0/P1/P2 blockers for opening the named one-shot Rule-14 first
realization. Residual risks are listed as errata only.
