# Estimation Model and Loss Over Time

Generated 2026-12-06 18:46 UTC; walk-forward, zero lookahead.

- Samples: 266 (2026-11-27 to 2026-12-06)
- MAE raw vs calibrated: 24.1m vs 19.8m (17.6% delta)
- R2 raw vs calibrated: 0.15 vs 0.26
- Rolling-20 median |log-ratio| raw vs calibrated: 0.909 vs 0.729
- Overall actual/est P50 / P80: 0.63 / 1.10

## Per-class guarded multipliers (Lane 93)

| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| L | 38 | 0.74 | 13.0 | 10.7 | no | trusted |
| M | 210 | 0.60 | 23.0 | 18.1 | no | trusted |
| H | 7 | 1.00 | 28.0 | 28.0 | yes | only 7 samples (<15); needs more history before trusting a multiplier |
| X | 11 | 1.00 | 79.1 | 79.1 | yes | only 11 samples (<15); needs more history before trusting a multiplier |

Guard rule: a class multiplier != 1.0x applies only with 15+ samples AND calibrated MAE <= raw MAE; otherwise mult = 1.0x (guarded fallback).
