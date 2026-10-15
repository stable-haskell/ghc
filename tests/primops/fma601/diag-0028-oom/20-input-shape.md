<!-- SPDX-License-Identifier: Apache-2.0 -->
# 0028-oomdiag: input-shape correlation (O0 vs O1, read-only)

Method: read-only parse of retained JSTG (pinned Python 3.12.14,
`PYTHONDONTWRITEBYTECODE=1`, no writes to inputs). Sizes are JSON
bytes per `Bind` (approx, includes binder+rhs). Full table in scratch
`stat-analysis.txt` (see `00-commands-and-evidence.md`).

## Doc totals

| Doc | Bytes | SHA (prefix) | Binds | Avg bind bytes |
|---|---:|---|---|---:|
| Entry-O0 | 6362 | 3eda453b | 6 | 635 |
| Slice-O0 | 7227125 | b4dd927d | 103 | 79598 |
| Entry-O1 | 8597 | 13bf95f0 | 7 | 741 |
| Slice-O1 | 6559629 | 4f7d602a | 725 | 10217 |

O0 Slice is 10% larger than O1 but has 7x fewer binds; avg O0 bind
is 7.8x larger (80 KB vs 10 KB). O0 does far less splitting/
inlining; each O0 binding emits a much larger Codegen method/block
group.

## Largest Slice binds (JSON bytes)

O0 Slice top (103 binds):

| Bytes | Binding | Oracle rows |
|---:|---|---|
| 466288 | wMinInt8X64 | 496-499 |
| 466288 | wMaxInt8X64 | 500-503 |
| 259106 | wMinWord8X64 | 528-531 |
| 259106 | wMaxWord8X64 | 532-535 |
| 235527 | wFnmsubFloatX16 | (FMA FloatX16) |
| 235527 | wFnmaddFloatX16 | (FMA FloatX16) |
| 235141 | wFmsubFloatX16 | (FMA FloatX16) |
| 235141 | wFmaddFloatX16 | (FMA FloatX16) |
| 234622 | wMinInt16X32 | (32-lane) |
| 234622 | wMaxInt16X32 | (32-lane) |

O1 Slice top (725 binds):

| Bytes | Binding |
|---:|---|
| 509024 | entry |
| 296022 | $wwMinInt8X64 |
| 296022 | $wwMaxInt8X64 |
| 260308 | $wwMinWord8X64 |
| 260308 | $wwMaxWord8X64 |
| 185442 | wFnmsubFloatX16 |
| 185442 | wFnmaddFloatX16 |

## Correlation

- In both levels, the four 64-lane min/max workers
  (Int8X64, Word8X64 x min/max) are the largest non-entry binds.
- O0's `wMin/wMaxInt8X64` (466 KB each) are 1.57x larger than O1's
  `$wwMin/wMaxInt8X64` (296 KB). O0's Word8X64 (259 KB) matches O1's
  $ww size (260 KB); O0's FloatX16 FMA (235 KB) exceeds O1's (185 KB).
- O1's `entry` (509 KB) is the single largest bind overall, yet O1
  with the RETURN-fallback fix compiles (zero refusals per coordinator;
  this slice did not re-qualify O1). Size alone does not predict OOM;
  O0's unoptimized shape (fewer, denser binds, less worker/wrapper
  splitting) correlates with the `buildClass` blowup.
- Row mapping (from `VecFmaMinMaxSlice.hs` comments + dispatch):
  wMinInt8X64 496-499, wMaxInt8X64 500-503, wMinWord8X64 528-531,
  wMaxWord8X64 532-535. The 16 rows in 496-503 + 528-535 ride the four
  largest O0 binds.
- ENTRY-alone (6 binds, 6 KB) compiles in 0.2s; ENTRY+SLICE (109 binds,
  7.2 MB) OOMs. At doc granularity SLICE is the minimal trigger. At
  bind granularity the prime suspects are the two 466 KB Int8X64
  workers (rows 496-503 first).

No derived JSTG subsets were created (no recapture per lease). Single-
bind isolation would require compiling each large worker alone; that
needs new JSTG docs and is out of scope for this measurement slice.
See `40-reproducer-and-uncertainty.md`.
