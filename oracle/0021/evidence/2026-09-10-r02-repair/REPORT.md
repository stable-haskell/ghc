<!-- SPDX-License-Identifier: Apache-2.0 -->
# R02 closed — a prefix is not the property

`sanitize_env` was allowlist-shaped for exact names and **denylist-shaped for
two prefixes**: `KEEP_PREFIXES = ("NIX_", "LC_")` kept any name under either
unless it happened to match a deny pattern. Those patterns cover
`ACCESS_TOKEN`, `AUTH_TOKEN`, `GITHUB_TOKEN` and `GITLAB_TOKEN` — but **not a
bare `TOKEN`**. So `NIX_TOKEN` and `LC_TOKEN` were both inherited by every
child, while the comment beside them promised that *"a NIX_-prefixed name
matching SECRET/API_KEY/TOKEN/PASSWORD is still stripped"*. The promise was
false for exactly the names an attacker would choose.

`NIX_CONFIG` is worse: it carries `access-tokens = ...` in its **value**, which
no name pattern can see at all.

Reproduced with synthetic values only. No real credential was read or printed.

## The repair

Name the two properties instead of the prefixes.

* **`KEEP_LC_EXACT`** — the POSIX locale categories. A closed set defined by the
  standard, so enumerating it **is** the property rather than a proxy for it.
* **`KEEP_NIX_EXACT`** — the toolchain variables actually present in the pinned
  shell, enumerated.
* **`KEEP_NIX_MARKER`** — the wrapper markers are salted with the target triple
  (`NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin`), so no exact set can name
  them. The pattern names their *shape*: a known wrapper family, a known role,
  a triple. That is as narrow as the property allows.

Deny patterns still run first, unchanged.

## The regression risk, measured rather than argued

These variables **are** the pinned toolchain — several libiconv builds exist in
the store at once, so which one `NIX_LDFLAGS` names is a provenance fact.
`test_env_nix_toolchain.py` records that removing them reproduces
`ld: library not found for -liconv`. A narrowed allowlist that silently dropped
one would break the native build without failing a unit test.

Diffed old rule against new over the **live** environment, all 20 `NIX_`/`LC_`
names present:

    newly DROPPED: none
    newly ADDED  : none

Identical behaviour on everything real, and the credential path closed.

## Each retained family is load-bearing — drop-one

    drop KEEP_NIX_EXACT   -> LOSES NIX_LDFLAGS
    drop KEEP_LC_EXACT    -> LOSES LC_TIME
    drop KEEP_NIX_MARKER  -> LOSES NIX_CC_WRAPPER_TARGET_HOST_arm64_apple_darwin

**The first attempt at this control was wrong** and is recorded because it is
the class this repository keeps hitting. It probed `LC_CTYPE`, which is already
in the pre-existing `KEEP` set, so dropping `KEEP_LC_EXACT` lost nothing and the
family looked redundant. The control was reddening — or failing to — for a
reason other than the one it named. `LC_TIME` is provided by `KEEP_LC_EXACT`
alone, and is what makes the drop-one meaningful.

## Coverage

    before repair:  Ran 7 tests ... FAILED (failures=5)
    after repair:   Ran 11 tests ... OK   (with test_env_nix_toolchain)

Four negative controls red before and green after: `NIX_CONFIG`, bare
`NIX_TOKEN`/`LC_TOKEN`, an unknown `NIX_*`, an unknown `LC_*`.
`test_the_toolchain_identity_still_survives` is the positive control and passes
in **both** directions by design, so the suite cannot pass by stripping
everything.
