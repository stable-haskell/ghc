<!-- SPDX-License-Identifier: Apache-2.0 -->
# R-9/R-10 fix — LR-1 / LR-2 coverage

| Id | Case | Surface | Evidence | Result |
|---|---|---|---|---|
| LR-1 (−) | import `[]` vs binding `["int"]` | SelfCheck | SelfCheck.log | refused |
| LR-1 (+) | import `[]` and binding `[]` | SelfCheck | SelfCheck.log | linked |
| LR-1 (+) | VA→VB.f :: Int# → (# #) compile+link+run | CompilerAbiCheck + void/ | CompilerAbiCheck.log; void/run.log | exit 0, prints 42; import writes `result_reps:[]` |
| LR-2 | version 1 manifest | SelfCheck | SelfCheck.log | refused: not a version 2 link manifest |
