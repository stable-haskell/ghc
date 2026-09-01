<!-- SPDX-License-Identifier: Apache-2.0 -->
# 045000Z — Rule-14 first-realization clearance dossier (O3 + F1)

Docs/evidence-only identity bind for **exactly one** first realization of
the **NEW** stable-ghc-9.14 native oracle derivation after committed
O3 + F1 (semantic implementation `7edd4e1`, reviewed tip `46766ee`).

This package does **not** decide permission bits. Independent review
`2026-09-01T046000Z-0020-rev49-o3-f1-first-realization-rule14-clearance-review`
must set `rule14_permitted`, `build_permitted`,
`first_realization_permitted`, and `attempts_permitted=1`. Keep
`retry_permitted`, `ac6`, and `push` false. Do **not** launch Nix. Do
**not** write `AUTHORIZED` from this dossier.

044000Z accepted F1 O1 TDD (`ACCEPT-WITH-ERRATA`) and left
`rule14` / `build` / `first_realization` **false**. TDD green is not
Rule-14 permission. This dossier is the required fresh clearance.

## Bound identity (without realizing)

| Field | Value |
| --- | --- |
| Semantic impl HEAD | `7edd4e1539e4e0ba8bbdab315b6901287f23a4a1` |
| Reviewed tip | `46766eee9965614822f435fcc6af223fdf67a4a0` |
| Helper SHA-256 | `92511ff42793d579e9008a29a246be9974c9ac39e440a4812a752932f5b34302` |
| Helper store | `/nix/store/zxx400dmlyzkxgzy7l9k986qmvp2ljcq-optp_out_stable.py` |
| NEW drv | `/nix/store/q4gx04npz6l03s8vjag90m3z4ni1vh26-ghc-jvm-native-oracle-9.14.drv` |
| NEW expected out (absent) | `/nix/store/frvy7jwa85z98nyr8hn28nzqxpbchf39-ghc-jvm-native-oracle-9.14` |
| `ghc-src` rev | `2c2ebfa8a18a017f023d3681efc98e6731281abd` |
| `ghc-src` narHash | `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=` |
| Profile | `stable-ghc-9.14` |

Helper bytes at `7edd4e1` and `46766ee` are identical. Tip `46766ee` is
docs-only after the impl commit. The helper is **not** the FS1 helper
`245a6cf9…` (drv `lpz9ppiv…` / out `6zcyg977…`) and **not** the O3-only
helper `4b559e2f…`. Prior outs cannot evaluate O3+F1.

Eval method: `nix eval --offline --raw .#native-ghc.{drvPath,outPath}`
and `nix derivation show --offline`. **No** `nix-build` / `nix build`.

## Proposed one-shot (reviewer must bind exactly)

```
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --option substitute false --out-link .cache/native-ghc-standing-auth-rev49-o3-f1-first-realization
```

Caps: wall 14400 s; combined-output no-output 3600 s; `--max-jobs 1`;
`--cores 4`; offline + `substitute=false`; **no** `--rebuild`; **no**
`--check`; process-group cleanup; credential stripping; durable
supervisor / reattach of the original pgid (never a second nix
attempt); preserve incomplete outputs/evidence; restore temporary
wiring; post-run `make check` / `make ready`.

Strict success (all required): supervised nix exit 0 **and**
`stop_reason` completed **and** out-link resolves to expected out
**and** `nix path-info` valid **and** `EXPECTED_OUT/bin/ghc` exists.
Mere store-path existence is **not** success (incomplete residue).

Same-derivation `--check` is **out of this authorization**. First
realization success is **not** reproducibility / AC6.

## Noncoverage (explicit)

- 34 minority seeds
- 88 stage1 non-hi channels
- AC6 / second clean rebuild
- Goal 0020 completion
- Push / force-push / E6 / E7

O3 named surface remains 199-only
(`rts-1.0.3` absolute include / forced `-include ghcversion` UsageFile).

## Preflight snapshot

- Tracked tree clean at `46766ee`. Untracked historical evidence /
  stale `AUTHORIZED` markers / `.poll-out.txt` are not `native-ghc.nix`
  inputs.
- `make doctor` bootstrap discovery passed.
- `make review-status`: `review-596`; 26 commits; gate not due.
- `make resources`: 32 GiB RAM; ~1.0 TiB free; one heavy job.
- No concurrent `nix-build` / `supervise_nix_build` of `.#native-ghc`.
  Host `nix-daemon` only. Hung 7-day host `ghc-9.8.4` diagnostic
  (pid 15311, RSS ~560 KiB) is **not** a native-oracle realization.
- NEW drv exists; NEW out absent.

## Artifacts

- `dossier.json` — identity bind
- `proposed-attempt.json` — exact argv / caps / success criteria
- `host-facts/` — eval, pins, helper SHA, store presence, processes,
  doctor / resources / review-status, disk
- `preflight.md`

See 046000Z for the independent permission decision.
