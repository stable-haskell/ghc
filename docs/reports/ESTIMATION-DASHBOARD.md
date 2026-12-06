# Estimation Model and Loss Over Time

Generated 2026-12-06 00:57 UTC; walk-forward, zero lookahead.

- Samples: 257 (2026-11-27 to 2026-12-06)
- MAE raw vs calibrated: 23.6m vs 19.6m (17.1% delta)
- R2 raw vs calibrated: 0.16 vs 0.27
- Rolling-20 median |log-ratio| raw vs calibrated: 1.078 vs 0.673
- Overall actual/est P50 / P80: 0.63 / 1.09

## Per-class guarded multipliers (Lane 93)

| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| L | 38 | 0.74 | 13.0 | 10.7 | no | trusted |
| M | 201 | 0.62 | 22.4 | 17.7 | no | trusted |
| H | 7 | 1.00 | 28.0 | 28.0 | yes | only 7 samples (<15); needs more history before trusting a multiplier |
| X | 11 | 1.00 | 79.1 | 79.1 | yes | only 11 samples (<15); needs more history before trusting a multiplier |

Guard rule: a class multiplier != 1.0x applies only with 15+ samples AND calibrated MAE <= raw MAE; otherwise mult = 1.0x (guarded fallback).
