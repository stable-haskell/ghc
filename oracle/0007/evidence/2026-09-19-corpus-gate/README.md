<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0007 corpus gate

At `1d4c57de`:

- `goal0007-tests.log`: `make goal0007-tests`, `Ran 2 tests in 183.758s`, `OK`, `GATE_DONE exit=0`.
- `native-expected-check.log`: `python3 scripts/goal0007_expected.py --check` over all 80 programs at `-O0` and `-O1`; every line `same`, `GATE_DONE exit=0`.
