<!-- SPDX-License-Identifier: Apache-2.0 -->
# 730000Z falsified wire — bounded investigation (740000Z)

Read-only trace from retained incomplete out `d3402mv6…`, package logs,
`700000Z` v2 capture, `730000Z` wire measurements, stable-ghc-9.14 layout,
and `nix/cabal-e1-storedir-wrapper.py` / `nix/native-ghc.nix` policy.

## Verdict

**No exact second semantic cause is provable from retained evidence alone.**
Prepare **diagnostic-only combined capture** (falsified helper `9fab9f39` +
v2 capture) — not a further semantic rule change in this slice.

## FACT — package log comparison (730000Z, `d3402mv6`)

| Path | Configure | OptP stderr | Module compiles | Outcome |
|------|-----------|-------------|-----------------|---------|
| stage2 **build** `Cabal-syntax-3.17.0.0` | `Configuring library…` | **none** | `[1..140 of 140]` during configure; then Preprocessing/Building/Installing | **Completed** |
| stage2 **host** `Cabal-syntax-3.17.0.0` | `Configuring library…` | `OptPOutStableError` (line 2) | **none** (`[1 of 140]` absent); Preprocessing/Building then stop | **Failed** `[Cabal-7125]` exit 2 |

Pinned SHA-256: build log `8ebdae46…`, host log `9bf3ccec…` (`730000Z/measurements.json`).

## FACT — why build “cleared” is not outputdir-fallback proof

1. **Policy (`native-ghc.nix` line 27):** “Build GHC 9.8.4 is untouched.” OptP
   wrapper is **host-farm only** (`P-DET-HOST-GHC-FARM E4`).
2. **`plan_host_farm` (`cabal-e1-storedir-wrapper.py`):** rewrites
   `--with-compiler` to `$out/e4-host-ghc/bin/ghc` only. It does **not** wrap
   `--with-build-compiler`.
3. **Incomplete out `d3402mv6` cabal-store bins:**
   - `cabal-store/stage1/host/.../bin/ghc` — present (wrap chain).
   - `cabal-store/stage1/build/.../bin/` — **no `ghc`** (alex, happy, … only).
   - `cabal-store/stage2/host/.../bin/` — hp2ps, unlit only (no ghc yet at host
     Cabal-syntax wave).
4. **Embedded helper in incomplete out:** `e4-host-ghc/bin/optp_out_stable.py`
   SHA-256 `9fab9f39…` (wired semantic helper).

**Conclusion (FACT, not inference):** stage2 **build** Cabal-syntax never
exercised the OptP host wrapper on the retained success path (zero
`OptPOutStableError` lines). The writable-`-outputdir` fallback in `9fab9f39`
did **not** “clear” build configure — build configure was already outside the
wrapped host compiler path.

## FACT — host configure still logs OptP after `9fab9f39` wire

- `730000Z` supervised NEW-drv wired `9fab9f39…`; host package log still line 2
  `OptPOutStableError`; falsifier met (`measurements.json`).
- Capture was **off** (`capture_enabled: false`); no `OptPCaptureExc` /
  `OptPArgvCapture v2` / `OptPRspCapture` lines.

## FACT — vs `700000Z` full v2 argv/rsp/exception

| Item | 700000Z (live `de900dd4` + capture) | 730000Z (`9fab9f39` wired, no capture) |
|------|-------------------------------------|----------------------------------------|
| Site | stage2 host Cabal-syntax **Configuring library** | same |
| Stderr head | `OptPOutStableError` | `OptPOutStableError` |
| Exception text | `OptPCaptureExc … msg=source dir is not writable` | **not recorded** |
| v2 argv | `modes=--make leftover=140 rsp=1 n=215 err=other` | **not recorded** |
| rsp expansion | `OptPRspCapture v1 leftover=140 n=215` | **not recorded** |
| After OptP line | Preprocessing + Building (no modules) | Preprocessing + Building (no modules) |
| Overall | `[Cabal-7125]` exit 2 | `[Cabal-7125]` exit 2 |

## Host `OptPOutStableError`: same invocation or distinct?

| Provable | Not provable from retained evidence |
|----------|-------------------------------------|
| Same **package**, same **configure phase** log slot, same **host wrap-ghc** class | Byte-identical argv or rsp between 700000Z and 730000Z |
| Same **post-OptP** Cabal progression (Preprocessing/Building, zero module lines) | Exact `OptPOutStableError` message on 730000Z (wrapper prints label only) |
| 700000Z proved failing class is library `--make` probe (`rsp=1`, `leftover=140`, `n=215`) | Whether 730000Z failure is the **same** ghc subprocess or a **second** host invocation without capture ordering |
| Wired `9fab9f39` was active in `d3402mv6` e4-host-ghc | Which host invocation produced exit 2 before `[1 of 140]` |

**Bounded classification:** same **failure class and log site** as 700000Z host
configure OptP; **message and per-invocation identity UNKNOWN** without capture.

## FACT — configure-only optp probe (offline, read-only replay)

`is_configure_optp_only_probe` on `-optP-include -optP<macros>` with cwd =
package dist: **`source dir is not writable`** for both build and host tree
paths under `d3402mv6` today (`replay/d3402mv6_build_host_comparison.json`).
This probe uses **cwd-only** shadow (no `-outputdir` fallback) in `9fab9f39`.
Whether it ran in-build before the library `--make` probe is **not** logged on
730000Z.

## INFERENCE (explicit)

Host configure may involve **multiple** wrap-ghc calls; 730000Z records at least
one `OptPOutStableError` while Cabal still reaches Preprocessing/Building (also
observed under capture on 700000Z). Exit-2 before first module compile likely
reflects a later host build invocation, but the **causal OptP message and argv
per call** are not retained.

## Next slice (this evidence)

Diagnostic-only **combined capture** proposal: temporarily wire
`proposed_optp_out_stable.py` (`d55edb4a…` = `9fab9f39` + v2 capture) and
capture enablement; one supervised `.#native-ghc-capture` NEW-drv; record **every**
stage2 host `OptPCaptureExc` / `OptPArgvCapture v2` / `OptPRspCapture` and final
exit-2 cause; restore live helper and disable capture afterward.

## MUST NOT (this slice)

Wire, build, `--rebuild` incomplete outs, oracle/expected edits, E6/E7, Goal
completion, push.
