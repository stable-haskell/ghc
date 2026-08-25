<!-- SPDX-License-Identifier: Apache-2.0 -->
# Interface map — stage2 host:hsc2hs OptP path (wires 14–15)

Concise production invocation map for adversarial review. **No helper edit.**

## Invocation path (claimed production control flow)

```
nix build .#native-ghc  (offline, supervised)
  → native-ghc builder / Makefile stage2
    → cabal build … exe:hsc2hs  (stage2 store / host aarch64-apple-darwin)
      → Cabal configure executable 'hsc2hs'
        → GHC argv (via OptP-out-stable wrapper on host ghc)
          cwd / exec_cwd candidate: …/hsc2hs-0.68.10-hsc2hs/build/hsc2hs/hsc2hs-tmp
          branch candidate: cabal_make (order 2), rsp=1
          -i tokens (wire-14 recovery): -isrc ; -i <rel …/-source/src> ; -i <abs autogen>
        → transform / absolutize_non_optp_path_args / discover_hs_source_dir
        → rewritten GHC argv (+ optional @rsp)
      → GHC configure probe → GHC-82272 (modules not found locally)
```

## Fact class legend

| Class | Meaning |
|-------|---------|
| CAPTURED | Present in wire-15 supervision logs, stderr, incomplete out, or Cabal package files without replay |
| REPLAY | Reconstructed by running helper / path math against incomplete-out trees using an assumed argv shape |
| PRIOR | Established on wire-14 post-run (`143500Z`) by replay/fake-ghc capture against `yjjfbykk…` — not re-proven on wire 15 |
| SYNTHETIC | Offline unit-test argv not taken from a production incomplete out |

## Directly CAPTURED (wire 15)

| Fact | Source |
|------|--------|
| Valid supervision, exit 1, wall 2756s | `wrapper.log` / `supervise.stdout` footer |
| Helper SHA `dad2c192…`, parent `0be3306` | wrapper header |
| Incomplete out `794y7zb9…` | nix stderr / out-link |
| `host:hsc2hs` GHC-82272 module-not-found list | `stage2/logs/…/hsc2hs-0.68.10-hsc2hs` + stderr |
| libffi-clib + hpc-bin Completed before fail | stderr |
| Wrapper marker dir under `hsc2hs-tmp/.p-det-optp-out-stable/…` | incomplete out tree |
| Shadow copy of `…/autogen/cabal_macros.h` under that marker | incomplete out file (5875 bytes) |
| `hsc2hs-tmp/src` does **not** exist | incomplete out path probe |
| Registered package root `/nix/store/6qyyjmkl…-source` | `cache/config`, `setup-config` strings |
| Named modules exist under `6qyyjmkl…-source/src/*.hs` | store path listing |
| OptP argv capture **off** (no captured input/rewritten argv dump) | semantic-path policy + empty capture artifacts |

## PRIOR (wire 14 recovery — not re-captured on wire 15)

| Fact | Notes |
|------|--------|
| Input `-i` shape = `-isrc` + separate `-i` + **relative** `…/6qyyjmkl…-source/src` + separate `-i` autogen | From wire-14 incomplete out + wrapper replay; used to design Rev 38 |
| Bare absolute `*-source` root **not** present as a separate `-i` token | Contrasts 131500Z synthetic shape B |
| `argv_import_paths` = `src`, relative `…-source/src`, abs autogen | Wire-14 replay |
| Branch `cabal_make`, order 2, rsp=1 | Wire-14 recovery |
| Rev 37 `discover_hs_source_dir` → null on that shape; `-isrc` → attached `{tmp}/src` | Wire-14 post diagnosis |

## REPLAY (offline against wire-15 paths; not production observation)

| Fact | Notes |
|------|--------|
| `relpath(hsc2hs-tmp → 6qyyjmkl…-source/src)` equals wire-14 relative token | Path arithmetic on wire-15 out |
| Live Rev 38 `discover_hs_source_dir` on PRIOR argv shape → `/nix/store/6qyyjmkl…-source/src` | Offline helper call |
| Live Rev 38 `absolutize_non_optp_path_args` maps `-isrc` → attached nix `/src` | Offline helper call |
| Therefore: **if** production argv matched PRIOR shape, Rev 38 should rewrite successfully offline | Inference from REPLAY + PRIOR |

## SYNTHETIC (do not treat as production)

| Artifact | Notes |
|----------|--------|
| 131500Z shape B (`-isrc` + bare absolute `*-source` root) | Produced different offline error class; production-falsified as the Rev 37 hypothesis |
| Unit-test-only argv without production `hsc2hs-tmp` depth | Insufficient for gate claims |

## Open questions for adversarial review (not answered here)

1. Wire 15 did **not** capture production wrapper input or rewritten argv. Was PRIOR `-i` shape actually present, or did Cabal emit a different form under Rev 38?
2. Marker proves the wrapper ran and shadowed `cabal_macros.h`, but does **not** prove which branch rewrote `-isrc` or whether `discover_hs_source_dir` returned non-null in-process.
3. Why does offline REPLAY of PRIOR shape succeed under Rev 38 while production still yields the same GHC-82272 class?
4. Is the failure still `-i`/`-isrc` resolution, or a distinct configure-probe / response-file / leftover-token class with the same error code?
5. Should the next step be capture-on diagnostic wire, Cabal/GHC invocation forensics, ADR, or a narrowed experiment — not a third unstructured helper edit?
