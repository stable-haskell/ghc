# W0.3 "build layout" — independent adversarial review

- **Target:** WP W0.3, branch `agent/grok/w0.3-build-layout`, tip `4bdfac43`, base `5e73923e`
- **Worktree:** `/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout` (clean, no `.cache`, no `.build`)
- **Shape:** 1 commit, 17 files, 1293 insertions, 28 deletions
- **Reviewer:** fresh read-only context. No repository tree was modified.

---

## VERDICT: DO-NOT-INTEGRATE

Three mechanically demonstrated blockers, each verified by execution:

1. **B3-1 (CRITICAL).** `export BUILD_ROOT ?= .build` makes `scripts/ghc_jvm.py`'s
   tool paths *relative*. The frontend build step runs with `cwd=<tmp>/src`, so
   `argv[0]` no longer resolves. Every corpus gate that compiles Haskell
   (`goal0005`..`goal0011-tests`, `e2e`, `goal0000-tests`) breaks under `make`.
2. **B3-2 (HIGH).** The commit changes `scripts/ghc_jvm.py`, a LOWERING path,
   with no `Goal-0005-Category:` trailer. `tests.goal0005.test_order` FAILS at
   the tip (run below). That target is inside `check` and inside `gate-goals`.
3. **B3-3 (HIGH).** `make worktree-bootstrap` copies four files and omits the two
   `.cache/forensics` inputs that `native-ghc-recipe` asserts on, so a freshly
   bootstrapped worktree still fails `check` / `gate-provenance`. D10's stated
   purpose is not met.

Plus two that must be resolved before the rebase the READY note calls for:

4. **B3-4 (HIGH).** `scripts/wp_next.py` is an add/add conflict with W0.1 on
   master, and this branch's schema is the wrong one (exit 2 against the real
   `state/goal-state.json`).
5. **B3-5 (MEDIUM).** The `gate-*` decomposition is not the union of `check`'s
   leaves — `backend-tests` is in no gate — while both the Makefile comment and
   the new test's name assert that it is.

The branch is *not* a weakening of any oracle, threshold or expected result, and
it does remove the `rm -rf .build/jvm` hazard it was chartered to remove. The
defects are implementation defects, not integrity defects, with the single
exception of B3-5 and B3-11 (gates that claim coverage they do not have).

### If it returns: what must precede integration

B3-1, B3-2, B3-3, B3-4, B3-5, B3-6, B3-8. B3-7 (per-module manifests) is a
missing deliverable — either implement it or record an explicit scope change in
the wave plan, since section 7 assigns it to W0.3. B3-9..B3-16 may follow.

B3-17 is a governor decision, not a subagent fix: `foundation-tests` requires a
current `MANIFEST.json` and the wave plan forbids WP branches from committing
one, so *no* WP branch in this wave can show a green `foundation-tests`. Decide
that before the next READY line claims a module-gate result.

---

## Findings

### B3-1 (CRITICAL) — `export BUILD_ROOT=.build` makes `ghc_jvm.py`'s tool paths relative; the frontend step then cannot exec

`Makefile:4-5` (tip):

```make
BUILD_ROOT ?= .build
export BUILD_ROOT
```

`scripts/ghc_jvm.py:58-70` (tip):

```python
def _build_root() -> Path:
    raw = os.environ.get("BUILD_ROOT")
    if raw:
        return Path(raw)
    return ROOT / ".build"


FRONTEND = _build_root() / "frontend" / "bin" / "ghc-jvm-frontend"
```

`scripts/ghc_jvm.py:150-152` — the frontend step runs in a temp directory:

```python
    fe = noted_step(args, "frontend", [str(FRONTEND), "--jstg-out", str(jstg), args.opt, *uniques, "-no-link",
                                       "-outputdir", str(out / "ghc"), *names], src)
```

`src` is `out/src` under a per-test `TemporaryDirectory`. Before this branch
`FRONTEND` was `ROOT / ".build" / …`, always absolute, so the cwd did not matter.

**Failure scenario.** `make goal0005-tests` exports `BUILD_ROOT=.build`;
`unittest` inherits it; `tests/goal0005/test_corpus_differential.py:130`
spawns the driver through `procgroup.run(..., env=None)` (inherit); the driver
computes `FRONTEND = '.build/frontend/bin/ghc-jvm-frontend'`; `build_steps`'
existence pre-check at `scripts/ghc_jvm.py:134` passes because the *driver's*
cwd is the repo root; the frontend `Popen` then raises
`FileNotFoundError` instead of the intended "run `make frontend jvm`" message.
Eight of `check`'s leaf targets compile through this driver.

Evidence (VERIFIED-BY-EXECUTION), in the worktree:

```text
$ BUILD_ROOT=.build python3 -c "import sys;sys.path.insert(0,'scripts');import ghc_jvm as g;print(repr(str(g.FRONTEND)), g.FRONTEND.is_absolute())"
'.build/frontend/bin/ghc-jvm-frontend' False
$ env -u BUILD_ROOT python3 -c  ... same ...
'/Users/angerman/.../jvm-ghc-wt-w0.3-build-layout/.build/frontend/bin/ghc-jvm-frontend' True
```

and the subprocess semantics, reproduced with a stand-in executable outside the
repository:

```text
EXCEPTION: FileNotFoundError [Errno 2] No such file or directory: '.build/frontend/bin/ghc-jvm-frontend'   # cwd='work'
rc 0 FRONTEND-RAN                                                                                          # cwd='.'
```

**Confidence:** VERIFIED-BY-EXECUTION (both halves).

**Fix.** Resolve `BUILD_ROOT` against `ROOT` when it is relative, in every
`build_root()` helper: `p = Path(raw); return p if p.is_absolute() else ROOT / p`.
Apply to `scripts/ghc_jvm.py`, `scripts/jvm_module_build_fast.py`,
`scripts/jvm_module_install_nix.py`. Alternatively export an absolute
`BUILD_ROOT` from the Makefile (`BUILD_ROOT ?= $(CURDIR)/.build`) — but the
helper fix is the one that also protects direct `python3 scripts/…` use.

**Tests.** (−) a regression test that sets `BUILD_ROOT=.build`, runs the driver
with a cwd other than the repo root, and asserts the tool paths are absolute;
(+) the same with an absolute `BUILD_ROOT`; (boundary) `BUILD_ROOT` unset.

---

### B3-2 (HIGH) — no `Goal-0005-Category:` trailer on a commit that changes a LOWERING path; `tests.goal0005.test_order` fails at the tip

`tests/goal0005/test_order.py:32-33` defines the rule:

```python
LOWERING = ("jvm/", "frontend/", "jstg2/", "scripts/ghc_jvm.py", "scripts/goal0005_classify.py",
            "scripts/goal0005_audit.py")
```

`scripts/ghc_jvm.py` is in that tuple and is **not** in `TOOLS_ONLY`, so
`order_report` reaches `tests/goal0005/test_order.py:99-101` and records a
failure. The commit body carries no trailers at all.

Run in the worktree (VERIFIED-BY-EXECUTION):

```text
$ timeout 900 nix develop --command python3 -m unittest tests.goal0005.test_order -v
AssertionError: Lists differ: ['4bdfac43: changes scripts/ghc_jvm.py without a Goal-0005-Category trailer'] != []
Ran 7 tests in 657.884s
FAILED (failures=1)
```

**Failure scenario.** After integration, `make check` and `make check-report`
are red at `goal0005-tests`; the wave plan's `gate-goals` unit is red too.

**Fix.** Amend the commit (unpushed branch, no shared history) to add
`Goal-0005-Category: none`, which is the value the rule allows for a
non-corpus change (`test_order.py:106`). Re-run the target after amending.

---

### B3-3 (HIGH) — `worktree-bootstrap` omits the `.cache/forensics` inputs `native-ghc-recipe` requires; a bootstrapped worktree still fails `check`

`scripts/worktree_bootstrap.py:13-18`:

```python
GATE_INPUTS = (
    "patches/ghc/sentinel/build/Sentinel.o",
    "patches/ghc/sentinel/build/Sentinel.hi",
    "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/a/Hub.o",
    "oracle/0001/evidence/2026-08-31T020000Z-0020-rev49-t1b-bootstrap-unique-fix-surface/runs/nondet-pair/b/Hub.o",
)
```

Two members of `native-ghc-recipe` (`Makefile:324`, also `gate-provenance`)
read untracked `.cache` paths that are not in that list:

- `tests/provenance/test_stage1_codesign_repair.py:30-33`
  ```python
  PRESERVED = ROOT / (
      ".cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14"
      "/cabal-store/stage1/host/aarch64-apple-darwin/bin/ghc"
  )
  ```
  asserted at line 96 with `self.assertTrue(PRESERVED.is_file())` — one file.
- `tests/provenance/test_cabal_placeholder_residual_114500Z.py:61-62`
  ```python
          copy = Path(self.char["check_out_preserved_copy"])
          self.assertTrue(copy.is_dir(), copy)
  ```
  where the recorded value is
  `.cache/forensics/rev49-104500Z/0jjr0d6jky965iiivsh20fz94v7j20aj-ghc-jvm-native-oracle-9.14`
  — a *directory*, asserted only for existence.

**Failure scenario.** An agent runs `make worktree-bootstrap DONOR=…` in a new
worktree per D10, gets `worktree-bootstrap: ok`, then `make check` (or
`make gate-provenance`) fails inside `native-ghc-recipe` on a missing `.cache`
path — the exact class of failure the D10 decision was written to remove, and
the reason operators have reached for a `.cache` symlink in the past.

The third named consumer is fine: `test_optp_stage2_rev49_t1b_bootstrap_unique_fix_surface_020000Z.py:74-75`
reads exactly the two `Hub.o` paths the bootstrap copies.

The sentinel consumer is also fine, and for a non-obvious reason worth
recording as a **positive**: `patches/ghc/sentinel/observe.py:286-292` rejects a
product that *postdates* the recorded exit, and the recorded exit
(`observed/disabled.exit`) is git-stamped at checkout. `shutil.copy2`
(`scripts/worktree_bootstrap.py:28`) preserves the donor mtime, so the copied
`Sentinel.o` predates the checkout stamp and the rule holds. A plain `copy`
would have broken it. (CONFIRMED-BY-READING.)

**Fix.** Either extend `GATE_INPUTS` with the two `.cache/forensics` entries
(the second needs recursive directory copy, and the file is ~large — copy only
what the assertion reads, or make the assertion name a specific file), or add a
`--gate-inputs-from` manifest so the list is data rather than a literal. Then
add a test that enumerates every untracked path any `CHECKS` target reads and
asserts the bootstrap list covers it.

**Tests.** (+) a detached-checkout test that bootstraps and runs
`native-ghc-recipe`; (−) the same with one entry removed from `GATE_INPUTS`,
asserting the gate goes red rather than green.

**Confidence:** CONFIRMED-BY-READING for the missing paths (the worktree has no
`.cache`, so executing `native-ghc-recipe` there would prove it but is a heavy
gate I am not permitted to run).

---

### B3-4 (HIGH) — `scripts/wp_next.py` collides with W0.1's file on master, and this branch's schema is the wrong one

W0.1 (`4292b9b0`, already on master) added `scripts/wp_next.py` too. A merge of
the branch onto current master conflicts on exactly that one path
(VERIFIED-BY-EXECUTION):

```text
$ git merge-tree --write-tree --name-only 4292b9b0 4bdfac43
scripts/wp_next.py
Auto-merging scripts/wp_next.py
CONFLICT (add/add): Merge conflict in scripts/wp_next.py
```

The branch's version requires a **list**; master's `state/goal-state.json` has
an **object** with a `packages` array and `state`/`blocks` keys, not
`status`/`depends_on`. `scripts/wp_next.py:64-66` (tip):

```python
    if not isinstance(wps, list):
        print("wp-next: work_packages must be a list", file=sys.stderr)
        return 2
```

Executed against the live master state (VERIFIED-BY-EXECUTION):

```text
$ GHC_JVM_GOAL_STATE=/Users/angerman/Projects/zw3rk/jvm-ghc/state/goal-state.json \
    python3 scripts/wp_next.py      # branch version
wp-next: work_packages must be a list
rc=2
$ python3 scripts/wp_next.py        # master's W0.1 version, master state
ID         STATE        BLOCKS
W0.1       running      -  [UNBLOCKED]
… NEXT W0.1 W0.2 W0.3 W0.5 W0.6 W0.9 W0.10 W1.20
rc=0
```

**Which version should survive:** master's (W0.1's). It matches the committed
schema, and its own docstring already defers the Makefile wiring to W0.3
("Makefile target `wp-next` is owned by W0.3"). W0.3 should keep only the
Makefile target and drop `scripts/wp_next.py` from the branch.

**Consequence for the branch's test.** `tests/foundation/test_wp_next.py` is
written against the branch schema and to `GHC_JVM_GOAL_STATE`, which master's
script does not honour (it hardcodes `ROOT/state/goal-state.json`). The test
must be rewritten against the surviving script, or W0.1 must adopt the env
override. Do not resolve this by keeping the branch's script: that makes
`make wp-next` — the WP's own deliverable — exit 2.

**Paths touched by both W0.1 and W0.3:** exactly one, `scripts/wp_next.py`.
(W0.1 also changed `scripts/next_goal.py`, `state/goal-state.json`,
`MANIFEST.json`, `SHA256SUMS`; W0.3 touched none of those — except `state/`,
see B3-8.)

---

### B3-5 (MEDIUM) — the `gate-*` units are not the union of `check`'s leaves, and the test that claims to check it does not

`Makefile:147-149`:

```make
# Aggregate gates (W0.3). `check` keeps a LITERAL leaf prerequisite list because
# tests/foundation/test_gate_covers_all_suites.py parses that line; the gate-*
# targets are the module units agents run, and their union is that list.
```

The union is not that list. `check` (`Makefile:115`) has 28 leaf prerequisites;
the seven `gate-*` targets (`Makefile:150-156`) name 27 distinct targets between
them. The one in `check` and in no gate is **`backend-tests`**
(VERIFIED-BY-EXECUTION, set difference computed from the tip Makefile).

`tests/foundation/test_build_root_layout.py:72-90` is named
`test_gate_units_exist_and_check_lists_leaf_union` but asserts only that the
seven gate targets exist and that three specific names appear in `check`:

```python
        prereqs = check_line.group(1).split()
        self.assertIn("adapter-tests", prereqs)
        self.assertIn("foundation-tests", prereqs)
        self.assertIn("validate", prereqs)
```

The union property — the one the comment states and the one that makes the
gate decomposition safe — is asserted nowhere.

**Failure scenario.** Per the wave plan, each write subagent is given "its
module gate command" instead of `check`. A change that breaks `backend/` passes
every `gate-*` unit and is only caught at the next FULL gate. Because the
comment asserts the union holds, a later reader will not re-derive it.

**Fix.** Add `backend-tests` to a gate (`gate-infra` is the natural home until
W0.4 retires `backend/`), and replace the weak assertion with the real one:
parse `check`'s leaf list and every `gate-*` prerequisite list and assert set
equality, so the invariant fails the moment a target is added to one side only.

---

### B3-6 (MEDIUM) — `atomic_replace_dir` uses fixed staging names: the `make -j` race IN-11 described is moved, not removed, and the swap has a window with no module root

`scripts/jvm_module_build_fast.py:45-59` (identical copy at
`scripts/jvm_module_install_nix.py:23-36`):

```python
def atomic_replace_dir(content_src: Path, final: Path) -> None:
    """Replace ``final`` with a copy of ``content_src`` via same-FS rename."""
    final.parent.mkdir(parents=True, exist_ok=True)
    building = final.with_name(final.name + ".building")
    old = final.with_name(final.name + ".old")
    if building.exists():
        shutil.rmtree(building)
    shutil.copytree(content_src, building)
    if old.exists():
        shutil.rmtree(old)
    if final.exists():
        final.rename(old)
    building.rename(final)
```

Two problems.

1. **`.building` and `.old` are fixed names.** `jvm` is still invoked by eight
   gate targets through `$(MAKE) --no-print-directory frontend jvm` (verified in
   the `make -n check` transcript below: the `jvm_module_install_nix.py rts`
   line appears once per corpus gate). Under `make -j` over gates, two
   concurrent `rts` installs share `$(BUILD_ROOT)/jvm/rts.building`: one calls
   `shutil.rmtree(building)` while the other is mid-`copytree`, and one calls
   `shutil.rmtree(old)` while the other is renaming into it. That is the same
   destructive class as `rm -rf .build/jvm`, with a smaller blast radius.
2. **The swap is not atomic for a reader.** Between `final.rename(old)` and
   `building.rename(final)` the module root does not exist. A concurrent
   `java -cp "$(BUILD_ROOT)/jvm/rts:…"` (e.g. `goal0000-tests` at
   `Makefile:275`) sees a missing classpath entry.

The docstring and `docs/operations/BUILD-LAYOUT.md:26-28` both claim atomic
rename without stating either limit.

**Fix.** Use `tempfile.mkdtemp(dir=final.parent)` for the staging directory so
the name is unique per process; publish through a **symlink** swap
(`os.symlink` to a content dir + `os.replace` of the link) so the visible path
is never absent; or serialise the module build behind a per-module lock file.
Add `.NOTPARALLEL:` only as a last resort — the WP exists to make `-j` safe.

**Tests.** (−) two concurrent `jvm_module_build_fast.py rts` processes must not
corrupt the output (today they can); (+) a reader thread polling
`$(BUILD_ROOT)/jvm/rts` across a swap never observes it missing.

**Confidence:** CONFIRMED-BY-READING.

---

### B3-7 (MEDIUM) — a chartered deliverable is documented, not implemented: per-module `MANIFEST.json` and the root index

Wave plan section 7, W0.3: "Per-module `MANIFEST.json` with a root index;
evidence trees hashed once at freeze and referenced by digest."

`docs/operations/BUILD-LAYOUT.md:54-63` records it as future work:

```markdown
## Per-module MANIFEST (design toward W0.5)

Target shape (not committed on WP branches; governor refreshes root hashes at
integration):

1. Root index `MANIFEST.index.json`: module id → digest of that module's
   `MANIFEST.json`.
```

No `MANIFEST.index.json` and no per-module manifest exists on the branch. The
only manifest change is the `state/leases/*.json` exclusion (B3-8). The
tree-wide integrity property is therefore *unchanged*, not preserved-under-a-new-scheme:
`scripts/update_hashes.py` and `scripts/validate_handoff.py` still enumerate the
whole tree, still agree with each other (the new `_excluded` helper is mirrored
verbatim in both, VERIFIED by reading `update_hashes.py:30-35` against
`validate_handoff.py:331-336`), and `make hashes` stays deterministic because
`_excluded` is a pure predicate over the path string.

The wave plan is internally inconsistent here — section 4 attributes per-module
manifests to W0.5, section 7 attributes them to W0.3 and gives W0.5 the primop
table. That is a governor question, not the subagent's fault. But the WP cannot
be recorded complete while section 7 stands.

---

### B3-8 (MEDIUM) — the branch writes into `state/`, a W0.1 single-owner path

`state/leases/README.md` is added by this commit. Wave plan section 3: "…
`Makefile`, and everything under `goals/`, `state/`, `docs/adr/` are
single-owner files: exactly one WP at a time may hold each"; W0.1 owns `state/`.

There is no content conflict with master today (W0.1 changed only
`state/goal-state.json`), so the cost is procedural rather than a merge failure.
The file itself is good documentation and its content is accurate.

**Fix.** Move the text into `docs/operations/BUILD-LAYOUT.md` (already W0.3's
file, and it already links to it), or hand the README to W0.1 to commit. Note
that the new test `tests/foundation/test_gate_lease.py:90-95` asserts the README
exists at `state/leases/README.md`, so the two must move together.

---

### B3-9 (MEDIUM) — IN-12 is not fixed: the dev shell still does not provide `coreutils`, and `timeout` now has more call sites

`flake.nix` devShell package list at the tip is unchanged from master:

```nix
            packages = with pkgs; [
              git gnumake python312 python312Packages.jsonschema temurin-bin-25
              haskell.compiler.ghc984 cabal-install autoconf automake libtool
              pkg-config gmp ncurses zlib
            ];
```

(reflowed; the file lists one per line). No `coreutils`. `Makefile:200` still
runs `timeout 1200 nix build …` for `frontend`, and `frontend` is now also
reachable through the new `frontend-build` / `check-frontend` targets. macOS
ships no `/usr/bin/timeout`; today it resolves from the ambient profile, which
is the undeclared-dependency violation of AGENTS.md rule 1 that IN-12 named.

The WP brief listed IN-12 as background for this package. It is untouched.

**Fix.** Add `coreutils` to the devShell packages and, ideally, assert `timeout`
in `scripts/doctor.py` beside `javac`/`java`/`jar`.

---

### B3-10 (MEDIUM) — the new Nix module build has no wall-clock timeout and no process-group supervision, and it is now on the `check` path

`scripts/jvm_module_install_nix.py:39-54`:

```python
def nix_build(attr: str, out_link: Path) -> Path:
    out_link.parent.mkdir(parents=True, exist_ok=True)
    if out_link.exists() or out_link.is_symlink():
        out_link.unlink()
    cmd = [
        "nix", "build", f".#{attr}", "--offline", "--max-jobs", "1",
        "-o", str(out_link),
    ]
    subprocess.run(cmd, cwd=str(ROOT), check=True)
```

`frontend` next to it is `timeout 1200 nix build …`. This one has no timeout, no
`procgroup` use (which the repository has, `scripts/procgroup.py`), and no
`-L`. `make -n check` shows it invoked once per corpus gate. AGENTS.md rule 9
and the global "long builds" rule both require a wall-clock cap on a Nix build.

Related, same call site: `-o "$(BUILD_ROOT)/nix-results/<attr>"` registers
indirect GC roots inside the tree. That is benign for these small derivations
but is new behaviour that `scripts/cache_gcroots.py` does not know about.

**Fix.** Route through `procgroup.run(..., timeout=…)` with a documented cap, or
wrap the invocation in `timeout` in the Makefile as `frontend` does.

**Unverified risk (HYPOTHESIS, stated as such).** `--offline` means the first
`make check` after integration must find `temurin-bin-25` and `stdenvNoCC`'s
closure already in the store. They very likely are (the devShell uses the same
JDK), but I could not confirm it without a build, which the review rules forbid.
I did confirm the flake *evaluates*: `nix eval --raw .#ghc-jvm-rts.pname` →
`ghc-jvm-rts`.

---

### B3-11 (MEDIUM) — `check-compiler` and `check-frontend` are advertised module gates that assert only that a file exists

`Makefile:204-205, 230-231`:

```make
frontend-test: ## Frontend smoke: binary exists under BUILD_ROOT
	@test -x "$(BUILD_ROOT)/frontend/bin/ghc-jvm-frontend"

compiler-test: compiler-build ## Compiler module placeholder (corpus suites live under gate-goals)
	@test -f "$(BUILD_ROOT)/jvm/ghc-jvm-compiler.jar"
```

Per the wave plan each write subagent is handed "its module gate command". An
agent told to run `make check-compiler` after changing `jvm/compiler` gets a
green from a `test -f` on a JAR it just built. That is a gate that cannot fail
for the reason it exists.

Secondary, same area: `check-frontend: frontend-build frontend-test`
(`Makefile:161`) relies on prerequisite ordering that `make -j` does not
guarantee — `frontend-test` has no dependency on `frontend-build`, so
`make -j check-frontend` can run the `test -x` first. `check-rts` and
`check-compiler` are safe because their `*-test` targets carry the build
dependency.

**Fix.** Point `compiler-test` at a real compiler suite (the branch could reuse
one of the `tests/goal0005` classifier suites that does not need a full build),
or rename these to `*-smoke` so nobody mistakes them for module gates. Make
`frontend-test` depend on `frontend-build`.

---

### B3-12 (MEDIUM) — the heavy-gate lease is not mutually exclusive, not machine-wide, has no stale detection, no release-on-failure, and nothing takes it

`scripts/gate_lease.py:46-68`:

```python
def acquire(run_id: str, holder: str, command: str, *, directory: Path | None = None) -> Path:
    directory = directory or lease_dir()
    directory.mkdir(parents=True, exist_ok=True)
    active = _active_leases(directory)
    path = directory / f"{run_id}.json"
    others = [p for p in active if p.resolve() != path.resolve()]
    if others:
        raise SystemExit(f"REFUSE: active gate lease(s) already held: …")
    ...
    tmp = path.with_suffix(".json.tmp")
    tmp.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
    os.replace(tmp, path)
```

Against the five properties the WP brief names:

- **Atomic creation — NO.** This is read-then-write. Two `acquire` calls with
  different `run_id`s that interleave between `_active_leases` and `os.replace`
  both succeed. No `O_EXCL`, no `mkdir` lock. The per-file write *is* atomic
  (`os.replace`), which is a genuine improvement over `agent_leases.py`'s
  truncate-in-place (IN-7) — but atomic writing is not mutual exclusion.
- **Machine-wide — NO.** `lease_dir()` (`gate_lease.py:21-25`) defaults to
  `ROOT / "state" / "leases"`, and `ROOT` is the *worktree*. Every worktree has
  its own `state/`, so two worktrees running `make check-report` never see each
  other's lease — which is precisely the situation the lease exists to prevent
  (wave plan section 3: "run ONE AT A TIME machine-wide"). The plan's own
  section 7 says "under `state/leases/`", so the plan is ambiguous; the branch
  resolved it in the direction that does not serialise anything. The coordination
  directory outside the tree (`…/jvm-ghc-gates/coord/`) is the obvious home.
- **Stale detection — ABSENT.** The record (`gate_lease.py:56-64`) has
  `run_id`, `holder`, `command`, `status`, `acquired_at`, `released_at`. No
  `pid`, no `expires_at`, no host. A run killed by a timeout or a crash leaves
  `status: active` forever, and from then on **every** heavy gate refuses. There
  is no break-lease or `--force` subcommand, so recovery means hand-editing JSON.
- **Release on failure — ABSENT.** `gate-lease-acquire` and
  `gate-lease-release` are separate targets (`Makefile:175-186`); no target or
  script wraps a heavy gate in acquire/`trap`/release.
- **Nothing takes it.** `ready` (`Makefile:165`), `check-report`,
  `spikes-build-check` and the `nix build` sites have no lease dependency. The
  mechanism is documented in `state/leases/README.md` as an instruction to
  humans.

The tests (`tests/foundation/test_gate_lease.py`) are all sequential; there is
no concurrency case and no stale case, so none of the above is covered.

**Fix.** (a) `os.open(path, O_CREAT|O_EXCL)` on a single well-known
`gate.lock` (or `os.mkdir`) for the exclusion, with the per-run JSON written
*after* the lock is held; (b) default the directory to a path outside any
worktree, overridable by `GHC_JVM_GATE_LEASE_DIR`; (c) record `pid` and `host`
and treat a lease whose pid is dead (or older than a stated cap) as stale, with
a loud message; (d) a `make gate-run COMMAND=…` wrapper with `trap … EXIT` so
release happens on failure and on SIGINT.

**Tests.** (−) two concurrent `acquire` processes: exactly one wins; (−) a
lease whose pid is dead does not block a new acquire and is reported as
reclaimed; (+) a normal acquire/release pair; (boundary) release of an already
released lease.

---

### B3-13 (LOW) — `BUILD_ROOT` is honoured by one consumer; ~30 sites still hardcode `.build`, so a non-default value splits state silently

`docs/operations/BUILD-LAYOUT.md:6-10` documents overriding it. Only
`scripts/ghc_jvm.py` (and the two new build scripts) read the variable.
`git grep` at the tip finds `ROOT / ".build"` still literal in, among others:
`scripts/goal0005_negative.py:53-55`, `scripts/goal0005_determinism.py:197`,
`jstg2/make_fixtures.py:58`, `tests/e2e/test_runtime.py:25-26`,
`tests/e2e/test_litmus.py:18-19`, `tests/e2e/test_profile.py:26-27`,
`tests/e2e/test_compiler_regressions.py:33-35`, `tests/e2e/test_frontend.py:34`,
`tests/e2e/test_jstg_export.py:32`, `tests/goal0000/test_pap_unsafe_sharing_env.py:18-19`,
`tests/goal0005/test_audit.py:36-38`, `tests/goal0008/test_async_cases.py:14-15`,
and a dozen more under `tests/goal0005/`.

With `BUILD_ROOT=/elsewhere` the Makefile builds there and the suites look in
`.build`, producing a "missing tool" failure rather than a clean refusal — or,
worse, silently using a *stale* `.build` left over from an earlier run.

**Fix.** Either add a single `scripts/build_root.py` helper that every consumer
imports, or have the Makefile assert `BUILD_ROOT` equals `$(CURDIR)/.build`
until the sweep is done. Document the current limit in `BUILD-LAYOUT.md`.

---

### B3-14 (LOW) — `worktree-bootstrap` overwrites without asking, does not refuse the main tree, and its only record is stdout

`scripts/worktree_bootstrap.py:21-31`:

```python
def copy_file(src: Path, dest: Path) -> None:
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists() or dest.is_symlink():
        if dest.is_dir() and not dest.is_symlink():
            raise SystemExit(f"REFUSE: destination is a directory: {dest}")
        dest.unlink()
    shutil.copy2(src, dest, follow_symlinks=True)
```

The only guard is `dest == donor` (line 82). Pointed at the main tree as
`--dest`, it silently replaces the operator's `Sentinel.o`/`.hi` and the two
`Hub.o` files — the irreplaceable-by-checkout artefacts the memory notes flag.
Nothing is written to disk recording what was copied; the record is the
`copied <rel>` lines on stdout.

Also: the Makefile target requires `DONOR` (`Makefile:169`,
`test -n "$(DONOR)"`) and so the `GHC_JVM_DONOR` fallback its own help text
advertises can never be reached through `make`.

**Fix.** Refuse when `dest` is the main working tree (`git rev-parse
--git-common-dir` equals `--git-dir`), refuse to overwrite an existing
destination unless `--force`, write a small JSON record of what was copied and
from where, and let the Makefile fall through to `GHC_JVM_DONOR`.

---

### B3-15 (LOW) — `rts-test`'s help promises more than the recipe runs

`Makefile:227-228`:

```make
rts-test: rts-test-build ## Run RTS Java harnesses (SelfCheck + LitmusCheck when present)
	@java -cp "$(BUILD_ROOT)/jvm/rts:$(BUILD_ROOT)/jvm/rts-test" ghcjvm.rts.SelfCheck
```

`jvm/rts/test/ghcjvm/rts/LitmusCheck.java` exists and is never invoked.
`make help` prints the claim. Either run it or reword the help line.

---

### B3-16 (LOW) — one commit carries at least six distinct concerns

AGENTS.md rule 2 and the git policy ("one architectural concern per commit").
`4bdfac43` contains: the `BUILD_ROOT` variable and the per-module target set;
the Nix Java derivations; the `*-fast` host-javac path; the `gate-*`
decomposition and `ready`→`check-report`; `worktree-bootstrap`; the gate lease;
`wp-next`; the manifest exclusion change; and the documentation. A reviewer
cannot revert one of these without reverting the rest, and the failing-first
discipline for each is not visible in history.

---

### B3-17 (MEDIUM) — `make foundation-tests`, the branch's own module gate, is RED at the tip: the wave plan's "no hashes on WP branches" rule collides with `tests/foundation/test_manifest.py`

Full run in the worktree (VERIFIED-BY-EXECUTION):

```text
$ python3 -m unittest discover -s tests/foundation
Ran 231 tests in 1142.539s
FAILED (failures=4)
```

Two of the four are the branch's own consequence:

```text
FAIL: test_manifest.ManifestContractTests.test_handoff_validate_passes
AssertionError: 1 != 0 : … handoff validation FAILED
  - manifest missing file docs/operations/BUILD-LAYOUT.md … (23 lines)
FAIL: test_manifest.ManifestContractTests.test_flake_nix_hash_matches_handoff_manifest
AssertionError: '4ee06c9c…' != 'd9f91bcd…'
```

`tests/foundation/test_manifest.py:26` and `:64` require `MANIFEST.json` to
match the working tree. Wave plan section 4 forbids a WP branch from committing
`MANIFEST.json` or `SHA256SUMS`. **Both cannot hold at once**: every WP branch
that adds or edits a tracked file is red in `foundation-tests`, which is a leaf
of `check` and the whole of `gate-infra`'s first prerequisite. So the READY
line's "module gate: … = result" can only ever be a partial run for any WP in
this wave, and the governor's integration step ("run … `make foundation-tests`")
only passes after the hash-refresh commit.

This is a governor-level protocol defect that W0.3 surfaced rather than caused,
but W0.3 is the build-layout WP and is the right place to fix it: either exempt
manifest drift when `git status` shows the tree is ahead of the manifest by
tracked-but-unhashed files only, or split `foundation-tests` so the manifest
contract lives in `gate-records` (where `validate` already is) and not in the
gate every agent is told to run.

The other two failures are **not** attributable to this branch (INFERENCE, stated
as such): `test_procgroup.test_subprocess_run_leaves_the_grandchild`
("the grandchild never started") and
`test_supervisor.test_sigterm_handler_pattern_reaps_child` (`-15 != 143`) are
process/timing controls; the branch touches neither `scripts/procgroup.py` nor
`scripts/agent_supervisor.py`, and the host was running several agents
concurrently. They should be re-run on a quiet machine before anyone treats them
as real.

Housekeeping note: the run left an untracked `agent/grok/t-…` branch deletion
message and the worktree gained an untracked `TASK-N10-1-ADDENDUM.md` at 09:28
during the review — placed there out of band by the coordination side, not by
this review and not by the commit. The tip reviewed is `4bdfac43` exactly.

---

### B3-18 (INFO, not a defect) — `make validate` is red at the tip, as the wave plan requires

Run in the worktree (VERIFIED-BY-EXECUTION), `timeout 300`:

```text
handoff validation FAILED
- manifest size mismatch Makefile
- manifest missing file docs/operations/BUILD-LAYOUT.md
… 23 lines …
- manifest file_count mismatch
make: *** [Makefile:19: validate] Error 1
```

This is the expected consequence of wave-plan section 4 ("WP branches NEVER
commit `MANIFEST.json` or `SHA256SUMS`"), and the branch correctly does not
commit either file. The integration commit **must** run `make hashes`. See
B3-17 for the part that is *not* benign: the same staleness also makes
`foundation-tests` red, and that one is a `check` leaf and a module gate.

---

## ALWAYS-CHECK results

| Check | Result |
|---|---|
| (a) author and committer exactly `Moritz Angermann <moritz@zw3rk.com>` | **PASS** — `4bdfac43`, both fields exact |
| (a) no `Co-authored-by` / `cursoragent` / "generated by" / tool attribution | **PASS** — commit body has no trailers at all |
| (b) does not touch `MANIFEST.json` / `SHA256SUMS` | **PASS** |
| (b) does not touch `goals/` | **PASS** |
| (b) does not touch `state/` | **FAIL** — adds `state/leases/README.md` (B3-8) |
| (b) does not touch `docs/adr/`, `docs/testing/*FREEZE*`, AC-STATUS, `oracle/*/expected`, thresholds, allowlists, NORMATIVE_DOCS | **PASS** — none in the name-status |
| (c) new `.py` carry SPDX Apache-2.0 | **PASS** — 8/8 new `.py` |
| (c) new `.nix` carries SPDX | **PASS** — `nix/jvm-modules.nix:1` |
| (c) new `.md` carry the SPDX comment | **PASS** — both new `.md` carry `<!-- SPDX-License-Identifier: Apache-2.0 -->` |
| (d) every new test module reachable from `check` | **PASS** — the four new `tests/foundation/test_*.py` are picked up by `foundation-tests` (`discover -s tests/foundation`), which is in `check` and in `gate-infra`; confirmed by execution (they appear in the 231-test discover run) |
| (d) no test skips silently when a build product is missing | **PASS** for the new tests (no `skipTest`/`skipUnless`); but see B3-11 — two *targets* pass on a `test -f`/`test -x` |
| (e) no test hooks in production classes | **PASS** — no `jvm/` file touched |
| (e) case counts are distinct behaviours | **PASS** — 19 cases, no loop padding |
| (f) commits small, coherent, one concern each | **FAIL** — one commit, ≥6 concerns (B3-16) |
| (f) buildable | **QUALIFIED** — `make -n` clean and the flake evaluates, but `goal0005-tests` and the corpus gates break under `make` (B3-1, B3-2) |
| (g) `Goal-0005-Category:` trailer where required | **FAIL** — `scripts/ghc_jvm.py` is a LOWERING path; no trailer; `test_order` red (B3-2) |
| (h) no absolute machine paths or secrets in committed content | **PASS** — no `/Users/` or `/home/` in the added lines |
| (i) stayed inside the WP allowlist | **QUALIFIED** — `Makefile`, `flake.nix`, `nix/`, `scripts/` build parts and `docs/operations/` are in scope; `state/leases/README.md` is not (B3-8); `scripts/wp_next.py` duplicates W0.1 (B3-4); `scripts/update_hashes.py` and `scripts/validate_handoff.py` are records tooling rather than "build parts" but collide with nobody |
| (i) did not do another WP's work | **PASS**, except the `wp_next.py` overlap |
| Extra: `rm -rf .build/jvm` gone from every path | **PASS** — no occurrence anywhere at the tip except the negative assertion in `tests/foundation/test_build_root_layout.py:51` |
| Extra: no `.cache` symlink creation anywhere | **PASS** — no `symlink`/`ln -s`/`os.link` creation in any new script; `--also-cache` fails closed with rc 2 |
| Extra: `.PHONY` covers the new targets | **PASS** — every target in the tip Makefile is in `.PHONY` except `backend-tests`, which was already missing on master |
| Extra: `make help` self-documents the new targets | **PASS** — all 31 new targets carry `##` and appear in `make help` (13 module build/test, 7 `gate-*`, 6 `check-*`, 5 coordination) |
| Extra: `check-report` still no-fail-fast and still fails closed | **PASS** — unchanged; loops over `CHECKS`, prints per-target PASS/FAIL, `exit 1` if any failed |
| Extra: `ready` depends on the report | **PASS** — `ready: spikes-build-check check-report review-status resources` |
| Extra: JDK pinned | **PASS** — `flake.nix:47`, `jdk = pkgs.temurin-bin-25`, the same attribute the devShell uses; the derivation takes `jdk` as an argument and puts it in `nativeBuildInputs`, so no `javac` from `PATH` on the Nix path |
| Extra: javac flags preserved | **PASS** — `nix/jvm-modules.nix:12` `--release 25 -Xlint:all -Werror`, and the same three flags in `scripts/jvm_module_build_fast.py:79-85` |
| Extra: JAR determinism inputs preserved | **PASS** — `--no-manifest`, `--date=2000-01-01T00:00:00Z`, `LC_ALL=C sort`ed entries, in both paths |
| Extra: the `*-fast` path is clearly a developer shortcut gates never use | **PASS** — `jvm` (the gate entry) depends on `rts-build`/`compiler-build`/`rts-test-build`, all Nix; `jvm-fast` is a separate target no gate references (verified in the `make -n check` transcript) |
| Extra: dev shell provides `timeout` (IN-12) | **FAIL** — no `coreutils` (B3-9) |
| Extra: `make hashes` stays deterministic | **PASS by reading** — `_excluded` is a pure path predicate, mirrored identically in `update_hashes.py` and `validate_handoff.py` |
| Extra: `scripts/agent_leases.py` / `state/leases.json` | **UNCHANGED** — the branch does not touch it; agent path leases and gate leases now coexist as `state/leases.json` (file) and `state/leases/` (directory). Overlap detection is untouched; there is no migration, and none is needed since the two serve different purposes. The adjacent names are a readability hazard worth a rename later |

---

## Tests run

All read-only; each under `timeout` inside `nix develop` from
`/Users/angerman/Projects/zw3rk/jvm-ghc-wt-w0.3-build-layout` unless noted.

| Command | Result |
|---|---|
| `python3 -m unittest tests.foundation.test_build_root_layout tests.foundation.test_gate_lease tests.foundation.test_worktree_bootstrap tests.foundation.test_wp_next -v` | **OK, 19 tests, 0.946 s** |
| `python3 -m unittest tests.goal0005.test_order -v` | **FAILED (failures=1), 7 tests, 657.884 s** — missing `Goal-0005-Category` trailer (B3-2) |
| `python3 -m unittest discover -s tests/foundation` | **FAILED (failures=4), 231 tests, 1142.539 s** — 2 branch-caused (`test_manifest`, stale manifest, B3-17), 2 host-timing controls in `test_procgroup` / `test_supervisor` that the branch does not touch |
| `python3 -m unittest tests.foundation.test_goal0022_make_recipes tests.foundation.test_native_build_wall_cap tests.foundation.test_java_test_classes_are_gated tests.foundation.test_gate_covers_all_suites` | **OK, 18 tests, 24.486 s** — the existing Makefile-parsing and Java-gating contracts survive the rewrite |
| `python3 -m unittest tests.foundation.test_goal0022_expected tests.foundation.test_goal_graph tests.foundation.test_goal_status_consistency tests.foundation.test_leases tests.foundation.test_no_test_hides_after_main tests.foundation.test_ungated_provenance_pinned tests.foundation.test_validate_handoff_root_is_unset_in_gates` | **OK, 32 tests, 25.193 s** |
| `make validate` (`timeout 300`) | **FAILED**, 23 manifest errors, expected (B3-17) |
| `make help` | **PASS** — all new targets documented |
| `make -n check` | **rc 0**; transcript shows `jvm_module_install_nix.py {rts,compiler,rts-test}` once per corpus gate, `jvm-fast` never |
| `make -n worktree-bootstrap` and `… DONOR=/tmp/x` | **rc 0**; confirms the `DONOR`-required guard and the absent `GHC_JVM_DONOR` fallthrough (B3-14) |
| `make -n wp-next` | **rc 0** |
| `nix eval --raw .#ghc-jvm-rts.pname` | **`ghc-jvm-rts`** — the new flake outputs evaluate (evaluation only; no realisation) |
| `git merge-tree --write-tree --name-only 4292b9b0 4bdfac43` | **add/add conflict, `scripts/wp_next.py` only** (B3-4) |
| `GHC_JVM_GOAL_STATE=<master state> python3 scripts/wp_next.py` (branch version) | **rc 2**, "work_packages must be a list" (B3-4) |
| `python3 scripts/wp_next.py` (master version, main tree) | **rc 0**, lists 8 unblocked WPs |
| `BUILD_ROOT=.build python3 -c "… import ghc_jvm …"` | **relative** `FRONTEND`; unset → absolute (B3-1) |
| relative-`argv[0]` subprocess repro (outside the repository) | **`FileNotFoundError`** with a differing cwd, rc 0 with cwd `.` (B3-1) |
| `git diff --check 5e73923e..4bdfac43` | **clean** |

No repository tree was modified; no git mutation, no push, no build, no
`make check` / `ready` / `check-report` / `clean`.
