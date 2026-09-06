<!-- SPDX-License-Identifier: Apache-2.0 -->
# Can the five gated `.cache/`-dependent tests be retargeted?

Analysis only. No test was edited. Worktree
`.worktrees/0004-cache-retarget` at `05b281ade389feec3acd0005f709168c276de7eb`.

Goal 0004 pre-execution gate item 3 (`goals/0004-jvm-bytecode-backend-kernel.md:33`):

> Run `make doctor`, `make review-status`, `make resources`, `make check`,
> and `make ready` from a clean `master` checkout.

H8 (sentinel `test_real_evidence_passes`) is the first `check` failure, not
the last. This measures the five Makefile-named `.cache/` readers that remain
after that decision.

## Result

**None of the three routes is cheap if the operator wants gate item 3 true
and the provenance properties intact.**

Making `check` merely *green* on a git-clean tree is narrower than that, and
still not cheap: after H8, one remaining assertion fails closed. The other
four named modules either already pass without `.cache/` or skip.

## Census at this commit (independent of the task's 22/5)

FACT, `git grep -l '\.cache' -- 'tests/**/test_*.py'`: **20** tracked
`test_*.py` modules mention `.cache`. The task's 22 is not reproduced here;
20 is a floor for the same reason as before (a module that builds the path
only through a variable would be missed).

FACT, intersection with Makefile `tests.*` tokens: **exactly five** named
modules.

| Named in Makefile | In `check` DAG? |
|---|---|
| `tests.provenance.test_e5_threads_forensics` | yes (`native-ghc-recipe`, 16th/last prereq) |
| `tests.provenance.test_stage1_codesign_repair` | yes (`native-ghc-recipe`) |
| `tests.provenance.test_optp_stage2_rev43_build_include_characterization_060000Z` | yes (`native-ghc-recipe`) |
| `tests.provenance.test_optp_stage2_rev43_build_include_materialize_060000Z` | yes (`native-ghc-recipe`) |
| `tests.provenance.test_native_ghc_provenance` | **no** (`native-ghc-provenance` target only) |

FACT: `.cache/` is gitignored (`.gitignore:2:/.cache/`); `git ls-files .cache`
is 0; `make clean` is `rm -rf .cache`. On this machine `.cache/` is **179 G**.

Thirteen further provenance modules also read `.cache/forensics/rev4*-incomplete`
and are **not** Makefile-named (rev44–rev47). They sit outside `check`. Skimmed
only: they `SkipTest` when the tree is absent.

Three foundation modules mention `.cache` and are gated by
`foundation-tests` (`unittest discover`), not by name. They do not require
the directory to exist. Confirmed: `test_host_cache_override_is_rejected`
and the walk prune test pass in this empty worktree.

## Measured on this empty worktree (no `.cache/`)

Command:

```
python3 -m unittest \
  tests.provenance.test_e5_threads_forensics \
  tests.provenance.test_native_ghc_provenance \
  tests.provenance.test_stage1_codesign_repair \
  tests.provenance.test_optp_stage2_rev43_build_include_characterization_060000Z \
  tests.provenance.test_optp_stage2_rev43_build_include_materialize_060000Z -v
```

FACT: `Ran 35 tests in 7.590s` → `FAILED (failures=1, skipped=6)`.

| Module | Without `.cache/` |
|---|---|
| e5 forensics | 8/8 pass |
| native-ghc-provenance | 4/4 pass |
| stage1 codesign repair | 6 pass, **1 fail** (`test_original_copy_tree_preserved`) |
| rev43 characterization | entire class **skip** (`032000Z forensics include dir not preserved`) |
| rev43 materialize | 11 pass (synthetic headers), 5 skip (forensics copy) |

So `native-ghc-recipe` is red on a clean checkout because of **one
fail-closed assertion**, not because five modules all explode, and not
because they need 179 G.

## Table

| Test | What it reads from `.cache/` | Reproducible? | Cost to produce into scratch at test time | Retargetable without loss? |
|---|---|---|---|---|
| `test_e5_threads_forensics` | **Nothing on disk.** `test_inventory_file_list_equal_and_content_differs` asserts a *string* in tracked `oracle/0001/evidence/2026-08-21T071800Z-0020-e5-threads-forensics/inventory.json`: `inv["preserved_copy"] == ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"`. Live reads are that evidence tree. | N/A — no cache I/O | 0 | Already the property, on a clean clone. No retarget needed. |
| `test_native_ghc_provenance` | **Nothing on disk.** `test_committed_manifest_binds_binary` calls `resolve_oracle_ghc(override=ROOT / ".cache/ghc-native/src/_build/dist/bin/ghc")` and asserts `".cache/ghc-native"` in the exception. Refusal is by path. Not a `check` prereq. | N/A | 0 | Already the property. No retarget needed. |
| `test_stage1_codesign_repair` | **A 173 508 272-byte historical `ghc` binary.** `PRESERVED = ROOT / ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"`. `test_original_copy_tree_preserved` does `self.assertTrue(PRESERVED.is_file())` then `_sha256(PRESERVED) == "f1c6474fabb90eb4ddf4fe98afa01fc09b7bd8c8e87711778f92d17ffcfa567d"` (from tracked `duplicate/hashes.json`). Other methods in the class read tracked `oracle/0001/evidence/2026-08-21T095500Z-0020-stage1-codesign-repair` only. | **No.** Historical 2026-08-21 preservation of store path `9zx9g6p3…`, which is **not valid** in the nix DB, has **no deriver**, and is **not** the current bind (`yvg3dxx4…`, stage1 sha256 `c101a2d0…`). `nix build .#native-ghc` cannot emit `f1c6474f…`. | On *this* host: `cp` from leftover `/nix/store/9zx9g6p3…/cabal-store/…/bin/ghc` (hash matches) is seconds / 173 MiB. On a clean clone *without* that invalid leftover: **not producible**. A current native-GHC build is hours (budget hard cap 4 h) and yields the wrong hash. | **No.** Sentinel-style live codesign of `yvg`'s stage1 `ghc` would check the *mechanism* on a different binary. It would not be the 095500Z original-copy chain. Dropping the live `is_file` and trusting tracked `hashes.json` would also drop "the preserved tree still exists". That is hollowing, not a twin of `test_a_fresh_disabled_run_passes_on_a_clean_checkout`. |
| `test_optp_stage2_rev43_build_include_characterization_060000Z` | **A 32 KiB include dir from an incomplete first realization.** `FORENSICS = ROOT / ".cache/forensics/rev42-first-032000Z/qr3aa9a41-incomplete"`. `setUpClass` skips the class unless `FORENSICS / stage2/build/host/aarch64-apple-darwin/ghc-internal-9.1400.0/build/include` is a directory. Assertions: `HsBaseConfig.h` / `EventConfig.h` exist; Rev42 shadow lacks them; Rev43 shadow bytes equal the forensics files; clang `-E` succeeds. | The *event* (rev42 helper SHA `8bfec1bb…`, drv `jcw89klg…`, first realization `done_exit=1` after **1291.6 s**, incomplete out preserved) is historical. The *header bytes* happen to match the current bound oracle. | Regenerating the failed 032000Z tree: ~20 min to the original failure, then an incomplete 3.0 G tree; the drv is still on disk, the out is **not valid**. Copying the three headers (25 502 bytes) from `/nix/store/yvg3dxx4…/…/build/include` into scratch: **seconds, if `yvg` is realized**. A dummy `#define` header is milliseconds and is not a configure product. | **Helper property: yes, if sourced from the pinned oracle.** `HsBaseConfig.h` / `EventConfig.h` / `HsIntegerGmp.h` are byte-identical today across `qr3aa9a41`, `yvg`, and the forensics copy (sha256 prefixes `6ac5e3cc…` / `dd2cfb3e…` / `e859f34f…`). A sentinel-style copy from `yvg` into scratch, fail-closed if that oracle is absent, keeps "real configure headers materialize into SHADOW". It drops "these bytes came from the 032000Z incomplete tree"; that capture is already recorded in tracked `oracle/0001/evidence/2026-08-26T032000Z-0020-rev42-first-realization-standing-auth/measurements.json`. Dummy headers would hollow it. |
| `test_optp_stage2_rev43_build_include_materialize_060000Z` | Same `FORENSICS` path, via `_copy_forensics_include` → `SkipTest` if missing. Five tests skip; eleven already use synthetic `HsBaseConfig.h` in tempfile and pass on a clean clone. | Same as the characterization sibling. | Same as the characterization sibling (seconds from `yvg`, or skip). | **Most of the module already is the sentinel pattern** (live scratch, synthetic inputs). The five forensics-backed tests are the same 25 KiB header question as the sibling. Retargeting those five to `yvg` headers preserves materialize behaviour; inventing dummy headers for `test_build_include_shadow_materializes_exact_header_bytes` would make it verify a header it just wrote. |

Precedent measured: `patches/ghc/sentinel/test_observe.py`
`DisabledEvidenceTests.test_a_fresh_disabled_run_passes_on_a_clean_checkout`
runs `make disabled OUT=… BUILD=…` into tempfile, asserts `check_disabled == 0`,
and fails closed if `ORACLE_GHC` is missing. That works because `Sentinel.hs`
is a tracked three-line program and the pinned oracle compiles it in seconds.
None of the fail/skip cache readers is that cheap **and** historically pinned
except the 25 KiB header copy from an already-bound `yvg`.

## The three routes

**Produce `.cache/` on a clean clone.** The 179 G tree is local debris from
many Goal 0020 captures; it is not a clone artifact and `make clean` deletes
it. The five named modules need at most one 173 MiB binary plus 25 KiB of
headers. Those objects are leftover **invalid** nix outputs (`9zx9g6p3…`,
`qr3aa9a41…`) still sitting on this host. They are not the current
`artifacts/native-ghc/manifest.json` bind (`yvg3dxx4…` /
`4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`). Copying
them here is seconds; treating that copy as the clean-clone procedure is
false. Rebuilding current `native-ghc` is a multi-hour job under a 4 h hard
cap and does not reproduce `f1c6474f…`. Re-running the rev42 first
realization was not attempted; the original wall was 1291 s then *failed*.

**Retarget the five.** Two of five already pass. Two of five skip rather
than fail; they can be pointed at `yvg`'s include dir for seconds, fail-closed
if the bound oracle is missing, without hollowing the helper property (the
bytes match today; that match is not frozen). One of five — the only remaining
`check` failure after H8 — cannot be retargeted without hollowing the
2026-08-21 original-copy chain. Retargeting the skippers does not turn `check`
green. Retargeting the failer into a live codesign of `yvg` would.

**Change what gate item 3 asks for.** That is an operator-owned criterion
change, reserved by the goal file. As written, "from a clean `master`
checkout" cannot be met while `check` fail-closes on a gitignored 173 MiB
historical binary. Softening the item to "git-clean tree on a machine that
already has the bound oracle and/or the 9zx9g6p3 leftover" would describe
how `check` is actually green today. It would not make a stranger's clone
green.

So: **none of them cheaply**, if cheap means "gate item 3 holds on a clean
clone and the provenance assertions still mean what they say." The cheap
slice that exists is narrower: e5 and provenance need no work; rev43 coverage
can follow the sentinel template off `yvg` in seconds; the codesign
preservation assert is the expensive remainder, and it is the one that keeps
`native-ghc-recipe` red.

## Bound

Examined in depth (full file + worktree execution): all five Makefile-named
modules, plus the sentinel precedent.

Skimmed (path + SkipTest pattern only): thirteen ungated rev44–rev47
forensics modules; three foundation discover modules (two methods run).

Not run: `make check`, `make ready`, `nix build .#native-ghc`, a rebuild of
drv `jcw89klg…`.

UNRESOLVED, outside the five but on the same gate item: 
`tests.foundation.test_oracle.OracleSmokeGuardTests.test_resolve_oracle_ghc_uses_committed_manifest`
requires `/nix/store/yvg3dxx4…/bin/ghc` to exist. That passed here because
this host has the bind. A git-clean checkout on a host that has never
realized `native-ghc` is a separate red, independent of `.cache/`.
