<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 .hi population census (hold)

Population: **11367** differing `.hi`/`.dyn_hi` (dyn_hi=0).
Parse OK: **11367** (100.00%). Parse failed/excluded: **0** (retry recovered 1256).

## W19-ADV-P0-01 correction

Version-mismatch or parse-failure show-iface text is never treated as parsed
semantic equality. Only parse_ok pairs enter semantic class rates.

## Primary class rates (n=11367 parse_ok)

| class | count | rate |
|---|---:|---:|
| `flags_fingerprint_class` | 7790 | 0.6853 |
| `abi_or_src_changed` | 3577 | 0.3147 |
| `interface_hash_only` | 0 | 0 |
| `raw_only_layout` | 0 | 0 |
| `parse_failed_excluded` | 0 | 0 |

## Multi-label rates (parse_ok; not mutually exclusive)

| label | count | rate |
|---|---:|---:|
| `flags_fingerprint_only_iface_stable` | 3742 | 0.3292 |
| `flags_fingerprint_and_iface_hash` | 4048 | 0.3561 |
| `other_fields_also` (other header/semantic fields) | 3530 | 0.3105 |

Offset-13 first-diff: **5418/11367 (0.4766)** — not a majority absolute.

## Paths_* (n=23)

All **23/23** parse_ok are primary `abi_or_src_changed`.

## By stage/package location (counts of differing `.hi`)

| location | count | flags_fp | abi_or_src |
|---|---:|---:|---:|
| `cabal-store/stage1` | 1683 | 1678 | 5 |
| `cabal-store/stage2` | 2828 | 1651 | 1177 |
| `lib` | 2215 | 1042 | 1173 |
| `stage1` | 1738 | 1730 | 8 |
| `stage2` | 2903 | 1689 | 1214 |

Population record: `hi-census.ndjson.gz` (one JSON object per path).
