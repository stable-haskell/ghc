<!-- SPDX-License-Identifier: Apache-2.0 -->
# Identity re-capture report (threaded)

**Method:** compare freshly built+run stdout/status under GHC `-threaded` to
frozen `expected/` without writing. Adapter oracle trees remain protected (no
re-freeze). Any DIFFERENT would be a finding; none observed.

## Primary harness pass (`run_conformance.py --check-native`)

Wiring: tip harness inserts `-threaded` into `native_capture` build argv.

| Corpus | Cases | Levels | Files compared | Same | Different | Findings |
|--------|------:|-------:|---------------:|-----:|----------:|----------|
| `conformance/exception` (at tip base) | 4 | 2 | 8 | 8 | 0 | none |
| adapter `strict` (oracle/0005 **P-case `.out` only**) | 69 | 2 | **138 of 188** | 138 | 0 | none |
| adapter `laziness` (oracle/0006) | 102 | 2 | 204 | 204 | 0 | none |
| adapter `stack` (oracle/0007) | 80 | 2 | 160 | 160 | 0 | none |
| **Harness subtotal** | **255** | | **510** | **510** | **0** | **none** |

Logs (commands recorded at head of each file):

- `identity-exception.log` — tip-base exception 8/8
- `identity-adapters.log` — 502 `: same` lines (exit 0)

`oracle/0005/expected` holds **188** files: 138 P-case `.out` (above) plus
**50** N-case `.status` (25 negatives outside N11 × `-O0`/`-O1`). The harness
adapter does not compare those `.status` files; see RT-2 supplement below.

`conformance/harness/ValuePrint` has no `expected/` yet — not in this identity pass.

## RT-2 supplements (governor integration, 2026-09-23)

### A. oracle/0005 N-case `.status` (50/50) under `-threaded`

**Command (recorded in `identity-0005-status-threaded.log`):**

```text
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
# per case/level:
$GHC --make <level> -threaded -outputdir out -o prog Main.hs
# then sandbox-run ./prog <ARGS>; compare exit status to
# oracle/0005/expected/<CASE><level>.status
```

Result: **same=50 different=0**.

### B. Master's exception N05\* (post-base) under threaded harness

**Command (recorded in `identity-exception-r2.log`):**

```text
python3 scripts/run_conformance.py --check-native --features exception --jobs 1
```

Result: 14/14 `: same` (Catch\* 8 + N05Catch/N05Masking/N05MaskingObserve 6).

### C. oracle/0022 expected (20/20) under `-threaded`

**Command (recorded in `identity-0022-threaded.log`):**

```text
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
# per program/level:
$GHC --make <level> -threaded -outputdir out -o prog Main.hs
# sandbox-run; compare stdout to oracle/0022/expected/<NAME><level>.out
```

Result: **same=20 different=0**.

## Refuse tests (module gate)

`python3 -m unittest tests.conformance.test_harness` — 38 OK (1 skipped).
New `RtsFlavourTests`:

- default `rts` is `threaded`
- non-threaded `rts` refused at validate and at capture
- `runtime_flags` parse for later BoundThread*/RegisterDelay
- transcript records `rts` + `runtime_flags`; build argv contains `-threaded`
