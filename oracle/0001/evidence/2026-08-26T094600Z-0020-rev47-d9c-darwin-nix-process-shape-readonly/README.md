# 094600Z D9c Darwin Nix process-shape read-only validation

Read-only slice from baseline `88a2507`. **No process or build started.**

## Question

What is the current Darwin Nix process shape, and how does it compare with `nix_tree_attribution.py` and 042300Z evidence?

## Sample result

| Item | Result |
|------|--------|
| Literal exact-comm discovery | 0 processes |
| Idle nix-daemon (store-path comm) | 1 (PID 98479, ppid=1, uid=0) |
| Active nix-build client | absent |
| Active-builder attribution | **UNAVAILABLE** |
| Drv token in idle daemon argv | absent |

## Artifacts

- `process-shape-sample.json` — structured sample
- `attribution-comparison.md` — vs `nix_tree_attribution.py`
- `comparison-042300Z.md` — vs D9b capture evidence
- `limitations-and-next-diagnostic.md`
- `command-transcript.txt`
- `review.json` / `findings.json` — adversarial review (P0=0, P1=4, P2=3, P3=3; 10 findings)
- `consistency-review.json` — reconciled severity counts vs findings array

## Hard false

launch / live proof / implementation change / commit / build / retry / wire20
