# Estimation Model and Loss Over Time

Generated 2026-12-12 05:28 UTC; walk-forward, zero lookahead.

- Samples: 295 (2026-11-27 to 2026-12-12)
- MAE raw vs calibrated: 26.7m vs 22.2m (16.8% delta)
- R2 raw vs calibrated: 0.11 vs 0.16
- Rolling-20 median |log-ratio| raw vs calibrated: 1.076 vs 1.320
- Overall actual/est P50 / P80: 0.62 / 1.10

## Per-class guarded multipliers (Lane 93)

| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| L | 38 | 0.74 | 13.0 | 10.7 | no | trusted |
| M | 239 | 0.58 | 26.4 | 21.2 | no | trusted |
| H | 7 | 1.00 | 28.0 | 28.0 | yes | only 7 samples (<15); needs more history before trusting a multiplier |
| X | 11 | 1.00 | 79.1 | 79.1 | yes | only 11 samples (<15); needs more history before trusting a multiplier |

Guard rule: a class multiplier != 1.0x applies only with 15+ samples AND calibrated MAE <= raw MAE; otherwise mult = 1.0x (guarded fallback).
