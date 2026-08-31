<!-- SPDX-License-Identifier: Apache-2.0 -->
# FS1 package-env rebase sentinel fix (024000Z)

Bounded fix authorized by 023000Z harvest review.

## Change

`nix/optp_out_stable.py::_rebase_rel_path`: preserve GHC sentinels `-` and `=-`
before any cwd join (mirror absolutize `abs_val`).

## Tests

`tests/provenance/test_optp_fs1_package_env_rebase_sentinel_024000Z.py`

- Parent `f79359f` failing-first (corrupts attached `-package-env=-`)
- Post-fix rebase + full FS1 compose preserve attached/separate sentinels
- Adjacent positive: relative package-env path still rebases
- Negative: empty string unchanged
- 023 binding: fix permitted; rule14/build false

## Bound

- No broader FS1/FS2 change; no Rule-14 launch; AC6 false; no push.
