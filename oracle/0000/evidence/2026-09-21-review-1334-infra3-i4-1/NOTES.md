# I4-1 — spike_env dropped CC, so `make ready` failed at ffi

FACT. Parent `88767fbe` (before this commit's `spike_env` change) fails
`test_spike_child_cc_matches_parent_and_frozen_toolchain`:

`AssertionError: None != 'clang' : spike_env dropped CC; ffi would record command -v cc`

`Ran 1 test in 0.060s`, `FAILED (failures=1)`. Transcript: `parent-fail.txt`.

FACT. After re-injecting `CC` and `CXX` from the parent when set, the same
module's 10 tests pass, including that one. Transcript: `fixed-pass.txt`.
Nothing under `spikes/*/results` was edited.

## What each spike Makefile reads

- `CC`: `spikes/ffi/Makefile` only (`CC ?= clang`, `command -v $(CC)`).
- `CXX`: no spike Makefile. Kept because make's built-in `CXX` is `c++` with origin `default`, the same trap as `CC`.
- `JAVA`, `JAVAC`: every spike, defaulting to `java` / `javac` on `PATH`. `PATH` is already in `KEEP`.
- `JAVA_HOME`: `spikes/ffi/Makefile` and `spikes/storage/Makefile`. Already in `KEEP`.
- `NIX_CC`, `NIX_CFLAGS_COMPILE`, `NIX_LDFLAGS`: not named by any spike Makefile. The clang wrapper reads them, and they already survive `sanitize_env` via `KEEP_NIX_EXACT`. Wrapper target markers already survive via `KEEP_NIX_MARKER`.
- `AR`, `LD`, `PKG_CONFIG_PATH`: not named by any spike Makefile. Not added.

`CC` and `CXX` are re-applied inside `spike_env` only. `agent_env.KEEP` is unchanged. The child is still built from `sanitize_env()`, not from a full environment copy.
