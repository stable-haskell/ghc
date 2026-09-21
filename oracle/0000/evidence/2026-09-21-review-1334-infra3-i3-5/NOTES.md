<!-- SPDX-License-Identifier: Apache-2.0 -->
# I3-5 inverted assertion

FACT. `PapUnsafeSharingEnvTest` compared `p.words[0] != 42L` after `words[0] = 42L`. That condition was inverted to `==` and `make jvm` was re-run. `tests.goal0000.test_pap_unsafe_sharing_env` then failed: `AssertionError: unsafeSharingEnv must share the array (no clone)` at `PapUnsafeSharingEnvTest.java:33`, exit 1. The Java source was restored before this commit; `git diff` on that file is empty. Transcript: `invert-fail.txt`.
