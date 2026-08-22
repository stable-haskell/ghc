<!-- SPDX-License-Identifier: Apache-2.0 -->
# First realization after P-DET-OPTP-SHADOW-LIFECYCLE wire — diagnosis

**MUST NOT `--rebuild` until this diagnosis is recorded and the
coordinator accepts next work.** No GC. No sandbox deletion. No push.
Not Goal 0020 completion. Not E6/E7. `oracle/expected/0001/` stays
absent.

## FACT

### State

| Item | Value |
|------|--------|
| HEAD | `c905cd65ff4829f5b0ee9465c5ef2bdc71420d18` |
| `make review-status` | `review-146`; 4 commits since; review gate not yet due |
| drv | `/nix/store/2i7nbiyxsbslqyrlfy6vvvvb05j463vq-ghc-jvm-native-oracle-9.14.drv` |
| intended / incomplete out | `/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14` |
| out-link `.cache/native-ghc-p-det-optp-shadow-lifecycle` | MISSING |
| out-link ls | `ls: cannot access '.cache/native-ghc-p-det-optp-shadow-lifecycle': No such file or directory` |
| incomplete out dirs | `cabal-store/`, `e4-host-ghc/`, `stage1/`, `stage2/` |
| sandbox `nix-79149-2115800269` | GONE (`/nix/var/nix/builds/nix-79149-2115800269` exists=false) |

### Live artifact hashes (FACTS lines 3–10; string slices)

SHA-1:

| Path | SHA-1 |
|------|-------|
| `nix/native-ghc.nix` | `839fa47eba3360790a71afa5a041ea25518de1ed` |
| `nix/optp_out_stable.py` | `0bbe025122544b738ce18299b779392e330037ce` |
| `nix/cabal-e1-storedir-wrapper.py` | `54937886eba45c425d38b5f3c42e4cd1d64373b2` |

SHA-256:

| Path | SHA-256 |
|------|---------|
| `nix/native-ghc.nix` | `33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae` |
| `nix/optp_out_stable.py` | `a7af8e403bbe7baf09783a0f36d175e22830695bc6d9a4c0aab42263c7855b7c` |
| `nix/cabal-e1-storedir-wrapper.py` | `28800b1e835849bf50017bc0ab7bdd98bb97a0b773e8121c550373d02ec2fe39` |

### Supervise / wrapper done

| Field | Value |
|-------|--------|
| started | 2026-08-22T02:40:01Z |
| finished | 2026-08-22T03:13:28Z |
| nix_pid | 79147 |
| wall_s | 2007.8 |
| exit_or_stop | exited |
| stop_reason | exit |
| peak_rss_bytes | 22200320 |
| log_bytes | 6635 |
| sandbox hint | `nix-79149-2115800269` |

### Search counts

| pattern | `nix-log-full.txt` | `nix-build.log` |
|---------|-------------------:|----------------:|
| processArgs | 0 | 0 |
| OptPOutStableError | 0 | 0 |
| OptPArgvShape | 0 | 0 |
| Cabal-7125 | 1 | 0 |
| hp2ps | 6 | 0 |
| unlit | 13 | 1 |
| panic | 0 | 0 |
| Error | 2 | 0 |

### Cabal-7125 stage2 wrap GHC summary

Exact terminal failure (FACTS `=== TAIL FAILURE ===` /
`captured/cabal-7125-terminal-tail.txt` /
`captured/cabal-7125-hp2ps-unlit.txt`):

```
Error: [Cabal-7125]
Failed to build exe:hp2ps from host:hp2ps-0.1-hp2ps. The build process terminated with exit code 2
Failed to build exe:unlit from host:unlit-0.1-unlit. The build process terminated with exit code 2
make: *** [Makefile:728: stage2] Error 1
```

Stage2 cabal invoke used `--project-file cabal.project.stage2.static`, host
compiler `…/stage1/store/host/aarch64-apple-darwin/bin/ghc` (stage1 wrap GHC),
build compiler bootstrap `ghc-9.8.4`, targets include `exe:hp2ps` and
`exe:unlit`. Failure is stage2 host rebuild (`Makefile:728: stage2`).

### OptPOutStableError in package logs (exact FACTS TEXT)

`captured/stage2-cabal-logs/hp2ps-0.1-hp2ps.log` and
`captured/incomplete-out-logs/hp2ps-0.1-hp2ps`:

```
Configuring executable 'hp2ps' for hp2ps-0.1...
OptPOutStableError
Preprocessing executable 'hp2ps' for hp2ps-0.1...
Building executable 'hp2ps' for hp2ps-0.1...
```

`captured/stage2-cabal-logs/unlit-0.1-unlit.log` and
`captured/incomplete-out-logs/unlit-0.1-unlit`:

```
Configuring executable 'unlit' for unlit-0.1...
OptPOutStableError
Preprocessing executable 'unlit' for unlit-0.1...
Building executable 'unlit' for unlit-0.1...
```

Aggregated logs: `OptPOutStableError` count is 0 in `nix-log-full.txt` and
`nix-build.log`; banner appears only in per-package logs under
`captured/stage2-cabal-logs/` and `captured/incomplete-out-logs/`.

### Captured paths (FACTS list; under `$EV/captured`)

- `captured/cabal-7125-hp2ps-unlit.txt`
- `captured/cabal-7125-terminal-tail.txt`
- `captured/stage2-cabal-logs/` (incl. `hp2ps-0.1-hp2ps.log`, `unlit-0.1-unlit.log`)
- `captured/incomplete-out-logs/` (incl. `hp2ps-0.1-hp2ps`, `unlit-0.1-unlit`)
- `nix-log-full.txt`, `nix-build.log`, `wrapper.log`
- incomplete out (do not GC): `/nix/store/izarymsgik0v7f5jgnkbvc7n04gy5ism-ghc-jvm-native-oracle-9.14`

### Lifecycle closed for this run (processArgs)

- FACT: `processArgs` = 0 / 0 in nix-log-full / nix-build.log.
- FACT: `panic` = 0 / 0 in those logs.

## INFERENCE

- **processArgs=0 lifecycle closed for this run:** SHADOW-LIFECYCLE closed the
  processArgs / missing @rsp panic mode for this realization. Not proof that
  all OptP defects are gone.
- **OptP not eliminated:** wrap-path OptP still fail-closes; package logs show
  `OptPOutStableError` on stage2 configure of `exe:hp2ps` and `exe:unlit`. Cabal
  surfaces exit 2 as Cabal-7125 without copying the banner into aggregated nix
  logs.
- **New failure site, same OptPOutStableError class:** prior wires failed earlier
  C-library install sites; this run failed later on stage2 host hp2ps/unlit.

## Lifecycle hypothesis for this run

| Hypothesis | Verdict |
|------------|---------|
| processArgs race closed on this realization | YES (FACT: 0 hits) |
| OptPOutStableError eliminated | NO (FACT: in stage2 package logs) |
| First realization succeeded | NO |

## Next permitted work

1. Coordinator records this diagnosis; **MUST NOT `--rebuild`** until a new
   bounded proposal addresses stage2 wrap-GHC `OptPOutStableError` on
   `hp2ps`/`unlit` configure.
2. Preserve incomplete out and EV; no `nix-collect-garbage`; no sandbox delete.
3. Do not complete Goal 0020; do not unblock Goal 0001; do not start E6/E7; do
   not push.
4. Optional: inspect incomplete-out stage2 `hp2ps*` / `unlit*` trees before any
   new wire.
