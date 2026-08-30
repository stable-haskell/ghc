# T1b allowlist launch review (200500Z)

**VERDICT: ACCEPT-WITH-ERRATA** — `launch_permitted: true`

Coordinator may write `AUTHORIZED` on package 195500Z, then run exactly one
supervised offline `nix build .#native-ghc` (drv `amgpg9ij…` / out `w83jjgvy…`).

Errata: heterogeneous serial-gates markers; keep HEAD at T1b impl through launch.
AC6 false; no push; Option A / L1 untouched.
