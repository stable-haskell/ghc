<!-- SPDX-License-Identifier: Apache-2.0 -->
# I3-4 seal-order mutation

FACT. The checker is `seal_order_error` in `tests/goal0000/test_cg1_rec_mut_capture.py`. A listing with `lastore` at 2214, `Pap.seal` at 2300, and `aastore` at 2440 is rejected. A listing with the seal after `lastore`, `aastore`, and `bastore` is accepted. Those two cases do not run the compiler.

FACT. Scratch mutation, not committed: `Codegen.localFunValues` emitted `Pap.seal` before the three element-store loops, then the file was restored (`git diff` on `Codegen.java` empty; the call is back after the loops). `make frontend jvm` and `python3 -m unittest tests.goal0000.test_cg1_rec_mut_capture.RecursiveEscapingFun` then failed four times:

- RecMutCapture -O0 and -O1: `Pap.seal at 40 does not follow the last store at 127`
- R3RecFun -O0 and -O1: `Pap.seal at 40 does not follow the last store at 125`

The previous check (`find` plus `min`) would have passed this bytecode, because some store still precedes offset 40. Transcript: `mutation-fail.txt`. The Nix "Git tree is dirty" line was removed from that transcript; it is not part of the test output.
