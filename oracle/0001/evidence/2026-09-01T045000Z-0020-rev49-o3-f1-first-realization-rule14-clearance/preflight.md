<!-- SPDX-License-Identifier: Apache-2.0 -->
# Preflight — O3+F1 first-realization clearance (045000Z)

Clearance only. Did **not** launch. Did **not** write `AUTHORIZED`.

## Identity

- Semantic impl HEAD (bound): `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1`
- Reviewed tip at dossier: `46766eee9965614822f435fcc6af223fdf67a4a0`
- Helper SHA-256: `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302`
- Helper store: `/nix/store/zxx400dmlyzkxgzy7l9k986qmvp2ljcq-optp_out_stable.py` (byte-identical to live)
- NEW drv: `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv` (exists)
- NEW expected out: `/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14` (**absent**)
- Profile: `stable-ghc-9.14`
- `ghc-src` rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- `ghc-src` narHash `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`

## Prior objects that cannot evaluate this helper

- FS1 first realization out `6zcyg977…` / drv `lpz9ppiv…` (helper `245a6cf9…`)
- Failed sentinel drv `zklf16vq…` / incomplete `4qhwl8n8…`
- Older outs `6i4sqadh…`, `s2cc547l…`, `mvc4kpfz…`
- O3-only helper `4b559e2f…` (pre-F1) — not this drv

Do **not** `--check` / `--rebuild` those as O3+F1 evaluation.
Do **not** same-drv `--check` of NEW `q4gx04np…` in this authorization.

## Argv / caps (proposed; reviewer binds exactly)

```
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-o3-f1-first-realization
```

- wall 14400 s
- combined-output no-output 3600 s
- `--max-jobs 1` `--cores 4`
- `--offline` and `--option substitute false`
- no `--rebuild`
- no `--check`
- process-group cleanup
- credential stripping (`ANTHROPIC_*`, `OPENAI_*`, `SSH_*`, `GITHUB_TOKEN`, `AWS_*`, `API_KEY`/`SECRET`/`TOKEN`/`PASSWORD`, `CURSOR_*`, `GROK_*` except `NIX`)
- durable supervisor (double-fork daemonize) + `reattach_supervise.py <pgid>` never a second nix attempt
- preserve incomplete outputs/evidence
- restore temporary wiring (none expected in worktree; policy still bound)
- post-run `make check` / `make ready`
- strict success: nix exit 0 + completed + out-link → expected + `nix path-info` + `bin/ghc`
- incomplete residue is not success

## Resources / process / network

- `make doctor`: bootstrap discovery passed
- `make review-status`: `review-596`; 26 commits; not due (reserve at 45, stop at 50)
- `make resources`: 32.0 GiB RAM; filesystem ~1.0 TiB free; default heavy jobs = 1
- Disk hard cap 40 GiB worktree local-build: Nix store tracked separately; 1.0 TiB free
- Memory: host compressor active; project process tree is not at 80%/88% stop
- Competing native-oracle `nix-build`: **none**
- Alive `supervise.pid` files: **0**
- Host `nix-daemon` only
- Leftover hung `ghc-9.8.4` diagnostic pid 15311 (7d+, RSS ~560 KiB): not a native-oracle realization
- Network: attempt is `--offline`; no fetch/update in this authorization
- Tracked dirt: none

## Rule 14 / standing auth

Standing Rule-14 text in `Agents.md` item 14 authorizes supervised
capture retries **after** a tested bounded fix, one attempt at a time,
with this envelope. It does **not** replace a fresh clearance after
044 left `rule14_permitted=false`. It does **not** permit push,
force-push, E6/E7, weakened tests, changed goal criteria, or bypassed
hard caps. Same-drv `--check` needs a **separate** clearance after a
valid first realization.

## Classification (requested; reviewer decides)

- `rule14_permitted` — reviewer
- `build_permitted` — reviewer
- `first_realization_permitted` — reviewer
- `attempts_permitted=1` — required if granted
- `retry_permitted=false`
- `ac6=false`
- `push=false`
- `same_drv_check_permitted=false` (this authorization)
- first realization success is not reproducibility
- 34 minority seeds and 88 stage1 non-hi remain uncovered

## This package

- `did_not_launch=true`
- `did_not_create_authorized_marker=true`
- `did_not_nix_build=true`
- `did_not_realize=true`
- standing-auth / AUTHORIZED launch is a **later** task **only if** 046
  grants the exact one-shot
