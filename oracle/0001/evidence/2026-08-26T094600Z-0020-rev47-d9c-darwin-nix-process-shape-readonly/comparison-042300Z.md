# Comparison with 042300Z D9b capture evidence

## 042300Z facts (from `measurements.json`, `errata.json`, `wrapper.log`)

| Fact | 042300Z value |
|------|----------------|
| Supervised client | `nix-build` child PID 99546 |
| `peak_nproc` | 1 |
| `peak_nproc_scope` | client PGID only |
| Daemon/builder tree supervised | **no** — errata: builders not in supervised scope |
| Post-run cleanup | no leftover nix-build/supervise |

## 094600Z read-only sample

| Fact | This sample |
|------|-------------|
| Active `nix-build` client | **absent** |
| Idle `nix-daemon` | present (PID 98479, `ppid=1`) |
| Builder processes under daemon | **not observed** (no active build) |
| `peak_nproc` / supervision | not applicable — no build started |

## Alignment

- 042300Z **confirms client-PGID-only peak** during live build; it did **not** capture ps rows for daemon association.
- This sample **confirms idle daemon is externally parented** (`ppid=1`), consistent with 173000Z Darwin fixture — but does **not** validate drv-token argv during an active build.
- **Active-builder attribution: UNAVAILABLE** in both comparisons for complete-tree proof — 042300Z lacked daemon ps evidence; this sample lacks an active builder.
