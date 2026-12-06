# Estimation Model and Loss Over Time

Generated 2026-12-06 21:02 UTC; walk-forward, zero lookahead.

- Samples: 269 (2026-11-27 to 2026-12-06)
- MAE raw vs calibrated: 24.2m vs 19.8m (18.1% delta)
- R2 raw vs calibrated: 0.14 vs 0.26
- Rolling-20 median |log-ratio| raw vs calibrated: 1.084 vs 0.870
- Overall actual/est P50 / P80: 0.62 / 1.08

## Per-class guarded multipliers (Lane 93)

| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| L | 38 | 0.74 | 13.0 | 10.7 | no | trusted |
| M | 213 | 0.60 | 23.2 | 18.1 | no | trusted |
| H | 7 | 1.00 | 28.0 | 28.0 | yes | only 7 samples (<15); needs more history before trusting a multiplier |
| X | 11 | 1.00 | 79.1 | 79.1 | yes | only 11 samples (<15); needs more history before trusting a multiplier |

Guard rule: a class multiplier != 1.0x applies only with 15+ samples AND calibrated MAE <= raw MAE; otherwise mult = 1.0x (guarded fallback).
