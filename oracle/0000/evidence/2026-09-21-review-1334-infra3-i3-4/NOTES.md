<!-- SPDX-License-Identifier: Apache-2.0 -->
# I3-4 seal-order mutation

FACT. The checker is `seal_order_error` in `tests/goal0000/test_cg1_rec_mut_capture.py`. A listing with `lastore` at 2214, `Pap.seal` at 2300, and `aastore` at 2440 is rejected. A listing with the seal after `lastore`, `aastore`, and `bastore` is accepted. Those two cases do not run the compiler.

FACT. Scratch mutation, not committed: `Codegen.localFunValues` emitted `Pap.seal` before the three element-store loops, then the file was restored (`git diff` on `Codegen.java` empty; the call is back after the loops). `make frontend jvm` and `python3 -m unittest tests.goal0000.test_cg1_rec_mut_capture.RecursiveEscapingFun` then failed four times:

- RecMutCapture -O0 and -O1: `Pap.seal at 40 does not follow the last store at 127`
- R3RecFun -O0 and -O1: `Pap.seal at 40 does not follow the last store at 125`

The previous check (`find` plus `min`) would have passed this bytecode, because some store still precedes offset 40. Transcript: `mutation-fail.txt`. The Nix "Git tree is dirty" line was removed from that transcript; it is not part of the test output.

The first checker treated every `lastore`/`aastore`/`bastore` in the method as an env store. The correct compiler then failed, because the method continues and stores into other arrays after the fence (seal bytecode 79, a later store at 127). The checker now counts only a store in the window of a `getfield` of `Pap.words`, `Pap.refs`, or `Pap.argReps`. A second scratch emit, same placement, failed that checker: `Pap.seal at 40 does not follow the last store at 81` on all four fixture/level pairs (`mutation-fail-field-stores.txt`). The correct compiler's `RecursiveEscapingFun` run after restoring the source passed in 8.337s.
