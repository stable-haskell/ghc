<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 029000Z Goal 0020 Rule-14 first-realization clearance (post-f940e27 leading-dash)

## Ask

Decide whether to open `build_permitted` and `rule14_permitted` for **exactly
one** first realization of the **NEW** post-leading-dash-fix native-ghc
derivation evaluated at committed HEAD
`f940e27a0cbea46574c0e1b01389cb7d8c17b1f4`.

Critical bound:

- NEW drv
  `/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv`
- NEW expected out **absent**
  `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
- Do **not** reuse consumed 025000Z clearance or realize failed drv
  `zklf16vq…` / incomplete out `4qhwl8n8…` as this fix
- Do **not** authorize `--check`/`--rebuild` of prior outs `6i4sqadh…` /
  `s2cc547l…` / `mvc4kpfz…` / incomplete `4qhwl8n8…` as evaluating this
  leading-dash fix
- Exactly one attempt if accepted
- `ac6=false` always; `push=false` always
- Clearance only — do not launch Nix; do not create AUTHORIZED / standing-auth
  launch package from this clearance alone (standing-auth package is a
  **separate later task**)

## Subject chain (conclusions verified)

| Package | Verdict / disposition |
| --- | --- |
| 025000Z clearance | Consumed by 026000Z attempt; **not reusable** |
| 026000Z standing-auth attempt | Failed; residue incomplete out `4qhwl8n8…`; drv `zklf16vq…` |
| 027000Z harvest | `ACCEPT-WITH-ERRATA`; attempt consumed under 025000Z; `fix_permitted=true`; `rule14`/`build`/`retry` **false**; `edit_bound` = `_rebase_rel_path` preserve `value.startswith('-')` (+ keep `('-','=-')`); **new Rule-14 clearance required** |
| 028000Z implement | Leading-dash preserve + failing-first 028 tests + Makefile; helper SHA `245a6cf9…` |
| 028500Z fix-review | `ACCEPT-WITH-ERRATA`; `fix_accepted=true`; `fix_permitted=true`; `rule14`/`build`/`retry` **false**; coordinator may commit only |
| Commit `f940e27` vs parent `82da743` | Lands `nix/optp_out_stable.py` leading-dash preserve + 028 tests + gates evidence; author `Moritz Angermann <moritz@zw3rk.com>`; no forbidden trailers |

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD | `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4` — matches bound |
| Attribution | author/committer `Moritz Angermann <moritz@zw3rk.com>`; no Co-authored-by / generated-by / Cursor / LLM trailers |
| Parent | `82da7433b0f8b613ae0cfcd1db532080dc6259fc` is `HEAD^` |
| Live helper SHA256 | `245a6cf981992ab8fcfd543199d28e49157bc0ad19d46a79d66b81fcf78d9bc4` (matches 028000Z / 028500Z / dossier / store embed) |
| Leading-dash closed in tip | `_rebase_rel_path` returns early for `value.startswith("-")` before join/realpath/relpath (mirrors absolutize `abs_val`); explicit `('-','=-')` retained; FS2 SHADOW skip retained; 028 module present |
| Flake pin | `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`; profile `stable-ghc-9.14` |
| Flake eval / host-facts | NEW drv `lpz9ppiv…` **exists**; NEW out `6zcyg977…` **absent**; prior `6i4sqadh…`, `s2cc547l…`, `mvc4kpfz…`, incomplete `4qhwl8n8…` present (not this attempt) |
| NEW drv embeds live optp | `/nix/store/xdghjd3ch630knf25pb6v0k6w2r4px11-optp_out_stable.py` byte-identical to tip (`245a6cf9…`); Derive out path `6zcyg977…` |
| Failed prior drv / residue | `zklf16vq…` / incomplete `4qhwl8n8…` are OLD post-sentinel paths — distinct from NEW drv/out; **not this attempt** |
| Post-fix gates | 028000Z `serial-gates/post-fix-make-check.log` and `post-fix-make-ready.log` end green (`check: … passed` / `ready: all scaffold gates passed`); tip helper SHA unchanged from that evidence |
| Fix accept | 028500Z `fix_accepted=true`; `new_rule14_build_clearance_required_before_retry=true` |
| Review gate | `review-596`; 13 commits since; not due |
| Resources | 32 GiB RAM; 1.1 TiB free (71% used); within hard caps for one heavy job |
| Concurrent native-oracle builds | none observed at dossier time / this review (nix-daemon only) |
| Tracked dirt | none on production inputs; untracked historical evidence / stale AUTHORIZED markers / `.poll-out.txt` only — not `native-ghc.nix` inputs |
| This clearance | did **not** launch Nix; did **not** create AUTHORIZED / standing-auth launch package |

## Verdict

**ACCEPT-WITH-ERRATA** — open `build_permitted`, `rule14_permitted`,
`retry_permitted`, and `launch_permitted` for **exactly one** supervised
first realization of NEW drv `lpz9ppiv…` only.

- `build_permitted`: **true**
- `rule14_permitted`: **true**
- `retry_permitted`: **true** (standing Rule-14 after a tested bounded fix;
  this clearance authorizes **attempt_count=1** only)
- `launch_permitted`: **true** (named attempt only; standing-auth package is
  a separate later task)
- `consumed_025000Z_not_reusable`: **true**
- `ac6`: **false**
- `push`: **false**
- `did_not_launch`: **true**
- `did_not_create_authorized_marker`: **true**
- `did_not_create_standing_auth_launch_package`: **true**

AGENTS.md Rule-14 standing operator authorization exists but does **not**
override the need for this fresh clearance after the consumed 025000Z attempt;
this review supplies it.

## Authorized attempt shape

**Derivation target:** `.#native-ghc` → NEW drv
`/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv`
→ expected out
`/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`

**Exact client argv (required):**

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-first-realization
```

**Caps / envelope:**

- wall 14400 s; combined-output no-output 3600 s
- `--max-jobs 1`; `--cores 4`; `substitute false`
- **no** `--rebuild`; **no** `--check`
- process-group cleanup; preserve incomplete outputs/evidence
- restore temporary wiring; post-run gates

**Preflight checklist (required before launch):**

1. `git rev-parse HEAD` == `f940e27a0cbea46574c0e1b01389cb7d8c17b1f4`
2. `make doctor`
3. `make review-status` (review gate not due)
4. `make resources` (memory/disk within hard caps; heavy jobs = 1)
5. Confirm no concurrent `nix-build` / supervise / native-ghc oracle processes
6. Confirm NEW drv `lpz9ppiv…` exists; NEW out `6zcyg977…` **absent**
7. Confirm prior outs `6i4sqadh…` / `s2cc547l…` / `mvc4kpfz…` / incomplete
   `4qhwl8n8…` will **not** be `--check`/`--rebuild`'d
8. Do **not** reuse 025000Z clearance or realize failed drv `zklf16vq…` as
   this leading-dash fix
9. Offline / `substitute=false`; `--max-jobs 1`; `--cores 4`; **no**
   `--rebuild`; **no** `--check`
10. Wall cap 14400 s; combined-output no-output cap 3600 s
11. Process-group cleanup on exit/timeout; preserve incomplete outputs/evidence
12. Restore any temporary wiring after the attempt
13. Post-run gates (`make check` / `make ready` as Goal 0020 requires)

## Errata (non-blocking for this one attempt)

1. **Ambient `native-ghc-recipe` red / LIVE SHA pin asymmetry** remains open
   from 028000Z; first realization must not claim that ambient set cured.
2. Working tree may show untracked historical evidence dirs / stale
   `AUTHORIZED` markers / `.poll-out.txt`; none are `native-ghc.nix` inputs.
   Dirty path-info warnings are not nix-input drift of `lpz9ppiv…` and are
   not AC6.
3. First-realization out alone is **not** reproducibility / AC6. Same-drv
   `--check` of NEW drv `6zcyg977…` (after out exists) needs a **separate**
   standing-auth package + launch review. OLD `zklf16vq…` / incomplete
   `4qhwl8n8…` and prior outs `--check`/`--rebuild` remain forbidden as
   evaluation of this leading-dash fix.
4. H1 live closure remains false; earlier residual classes remain open unless
   separately closed.
5. Incomplete `4qhwl8n8…` residue directory exists and must not be treated as
   a successful out or same-drv check baseline for this attempt.
6. Post-commit `make check`/`make ready` were not re-run in this clearance;
   evidence is 028000Z green logs on the same helper SHA now committed at
   `f940e27`.
7. Standing-auth / AUTHORIZED launch package creation is **not** authorized
   by this clearance alone — it is a separate later task after this clearance.

## Findings

No findings.

No P0/P1/P2 blockers for opening the named one-shot Rule-14 first
realization. Residual risks are listed as errata only.
