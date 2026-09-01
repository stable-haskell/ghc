<!-- SPDX-License-Identifier: Apache-2.0 -->
# 047000Z — Standing-auth first realization (O3 + F1)

Consumes 046000Z `ACCEPT-WITH-ERRATA` for **exactly one** supervised
first realization of NEW drv `q4gx04np…` / expected out `frvy7jwa…`.

Bound semantic impl: `7edd4e1`. Tip at launch: `9db0494` (045/046 docs;
helper SHA and drvPath unchanged).

This package writes `AUTHORIZED` and launches the durable supervisor.
Same-drv `--check` is **not** in this authorization. AC6 false. No push.
34 minority seeds and 88 stage1 non-hi remain uncovered. First
realization success is not reproducibility.

See `AUTHORIZED`, `supervise_nix_build.py`, `reattach_supervise.py`.
