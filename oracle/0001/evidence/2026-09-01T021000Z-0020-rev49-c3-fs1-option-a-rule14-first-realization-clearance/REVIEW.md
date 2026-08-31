<!-- SPDX-License-Identifier: Apache-2.0 -->
# Review — 021000Z Goal 0020 Rule-14 first-realization clearance (post-ebb506b FS1 option-a)

## Ask

Decide whether to open `build_permitted` and `rule14_permitted` for **exactly
one** first realization of the **NEW** native-ghc derivation evaluated at
committed HEAD `ebb506b21854e05ca5be740df942e87d9ef9885a` (FS1 option-(a) +
FS2 compose repair).

Critical bound:

- NEW drv
  `/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv`
- NEW expected out **absent**
  `/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14`
- Prior outs `6i4sqadh…` / `s2cc547l…` are **not** this attempt; do not
  authorize `--check`/`--rebuild` of old outs as evaluating FS1
- Exactly one attempt if accepted
- `ac6=false` always; `push=false` always
- Clearance only — do not launch Nix; do not create AUTHORIZED / standing-auth
  launch package

## Subject chain (conclusions verified)

| Package | Verdict / disposition |
| --- | --- |
| 019000Z implement | option-(a) + compose repair WT; live helper SHA `e4110479…`; make check/ready green; native-ghc-recipe ambient red identical to tip |
| 019500Z REJECT | P0 FS2 SHADOW `-I` destroyed; P1 `abs_base=exec_cwd`; P2 missing compose test — **must be closed in tip** |
| 020000Z ACCEPT-WITH-ERRATA | `fix_permitted=true`; `rule14`/`build`/`retry` **false**; prior reject P0/P1/P2 **CLOSED**; coordinator may commit only |
| Commit `ebb506b` vs parent `9ab6499` | Lands `nix/optp_out_stable.py` + 015/017; author `Moritz Angermann <moritz@zw3rk.com>`; no forbidden trailers |

## Independent checks (this review)

| Check | Result |
| --- | --- |
| Live HEAD | `ebb506b21854e05ca5be740df942e87d9ef9885a` — matches bound |
| Attribution | author/committer `Moritz Angermann <moritz@zw3rk.com>`; no Co-authored-by / generated-by / Cursor / LLM trailers |
| Parent | `9ab6499a4899200c0a9df807c4b5895c1cd02be1` is `HEAD^` |
| Live helper SHA256 | `e4110479771feb5855eec7612e8a4403df0ee1937b6c6ad40d5398f5c5d44715` (matches 019000Z / dossier / store embed) |
| Compose closed in tip | second absolutize uses package `cwd` (`absolutize_non_optp_path_args(argv_out, cwd)`); `_is_shadow_relative` / rebase skip / `ensure_shadow_link_at`; `test_fs1_fs2_full_compose_keeps_shadow_relative_i_and_optp` present — 019500Z P0/P1/P2 closed |
| Flake pin | `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`; profile `stable-ghc-9.14` |
| Flake eval / host-facts | NEW drv `4hy3njfy…` **exists**; NEW out `mvc4kpfz…` **absent**; prior `6i4sqadh…` and `s2cc547l…` present (not this attempt) |
| NEW drv embeds live optp | `/nix/store/zh9s5ynn38m68wg654hlg0vn0ghd7h7f-optp_out_stable.py` byte-identical to tip (`e4110479…`); out path `mvc4kpfz…`; `GIT_COMMIT_ID=2c2ebfa8…` |
| Post-fix gates | 019000Z `serial-gates/post-fix-make-check.log` and `post-fix-make-ready.log` end green (`check: … passed` / `ready: all scaffold gates passed`); tip helper SHA unchanged from that WT |
| Review gate | `review-596`; 3 commits since; not due |
| Resources | 32 GiB RAM; 1.1 TiB free (71% used); within hard caps for one heavy job |
| Concurrent native-oracle builds | none observed at dossier time |
| Tracked dirt | none; untracked historical evidence / stale AUTHORIZED markers only — not `native-ghc.nix` inputs |

## Verdict

**ACCEPT-WITH-ERRATA** — open `build_permitted`, `rule14_permitted`,
`retry_permitted`, and `launch_permitted` for **exactly one** supervised
first realization of NEW drv `4hy3njfy…` only.

- `build_permitted`: **true**
- `rule14_permitted`: **true**
- `retry_permitted`: **true** (standing Rule-14 after a tested bounded fix;
  this clearance authorizes **attempt_count=1** only)
- `launch_permitted`: **true** (named attempt only)
- `within_fs1_bound`: **true**
- `compose_closed`: **true**
- `ac6`: **false**
- `push`: **false**
- `did_not_launch`: **true**

AGENTS.md Rule-14 standing operator authorization exists but does **not**
override the need for this fresh clearance; this review supplies it.

## Authorized attempt shape

**Derivation target:** `.#native-ghc` → NEW drv
`/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv`
→ expected out
`/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14`

**Exact client argv (recommended):**

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-c3-fs1-option-a-first-realization
```

**Preflight checklist (required before launch):**

1. `git rev-parse HEAD` == `ebb506b21854e05ca5be740df942e87d9ef9885a`
2. `make doctor`
3. `make review-status` (review gate not due)
4. `make resources` (memory/disk within hard caps; heavy jobs = 1)
5. Confirm no concurrent `nix-build` / supervise / native-ghc oracle processes
6. Confirm NEW drv exists; NEW out **absent**
7. Confirm prior outs `6i4sqadh…` / `s2cc547l…` will **not** be `--check`/`--rebuild`'d
8. Offline / `substitute=false`; `--max-jobs 1`; `--cores 4`; **no** `--rebuild`; **no** `--check`
9. Wall cap 14400 s; combined-output no-output cap 3600 s
10. Process-group cleanup on exit/timeout; preserve incomplete outputs/evidence
11. Restore any temporary wiring after the attempt
12. Post-run gates (`make check` / `make ready` as Goal 0020 requires)

## Errata (non-blocking for this one attempt)

1. **Ambient `native-ghc-recipe` red** remains identical to tip `9ab6499` /
   019000Z note — not introduced by option-(a); first realization must not
   claim that ambient set cured.
2. Working tree may show untracked historical evidence dirs / stale
   `AUTHORIZED` markers / `.poll-out.txt`; none are `native-ghc.nix` inputs.
   Dirty path-info warnings are not nix-input drift of `4hy3njfy…` and are
   not AC6.
3. First-realization out alone is **not** reproducibility / AC6. Same-drv
   `--check` of NEW drv `mvc4kpfz…` (after out exists) needs a **separate**
   standing-auth package + launch review. OLD `6i4sqadh…` / `s2cc547l…`
   `--check`/`--rebuild` remain forbidden as evaluation of this FS1 fix.
4. H1 live closure remains false; package-db / non-`$out` absolute `-I`
   residuals from earlier F2 class remain open unless separately closed.
5. Post-commit `make check`/`make ready` were not re-run in this clearance;
   evidence is 019000Z green logs on the same helper SHA now committed at
   `ebb506b`.

## Findings

No findings.

No P0/P1/P2 blockers for opening the named one-shot Rule-14 first
realization. Residual risks are listed as errata only.
