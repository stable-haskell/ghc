# Estimation Model and Loss Over Time

Generated 2026-11-30 09:38 UTC; walk-forward, zero lookahead.

- Samples: 217 (2026-11-27 to 2026-11-29)
- MAE raw vs calibrated: 21.2m vs 18.4m (13.5% delta)
- R2 raw vs calibrated: 0.24 vs 0.30
- Rolling-20 median |log-ratio| raw vs calibrated: 0.326 vs 0.559
- Overall actual/est P50 / P80: 0.70 / 1.12

## Per-class guarded multipliers (Lane 93)

| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |
| --- | ---: | ---: | ---: | ---: | --- | --- |
| L | 38 | 0.74 | 13.0 | 10.7 | no | trusted |
| M | 161 | 0.67 | 18.9 | 15.6 | no | trusted |
| H | 7 | 1.00 | 28.0 | 28.0 | yes | only 7 samples (<15); needs more history before trusting a multiplier |
| X | 11 | 1.00 | 79.1 | 79.1 | yes | only 11 samples (<15); needs more history before trusting a multiplier |

Guard rule: a class multiplier != 1.0x applies only with 15+ samples AND calibrated MAE <= raw MAE; otherwise mult = 1.0x (guarded fallback).
