<!-- SPDX-License-Identifier: Apache-2.0 -->
# H8: is a reproducible sentinel product feasible?

HEAD `a218b563`. Investigation only. No test changed. No Nix build.
Worktree `agent/grok/0003-h8-reproducible`, not the main checkout.

## 1. What `check_disabled` requires

`patches/ghc/sentinel/observe.py:223-312`. Fail-closed arms, in order:

1. Dump file unreadable → 2.
2. `exit_file` or `products` missing → 2
   (`--disabled needs --disabled-exit and --disabled-product`).
3. Recorded exit text, stripped, is not exactly `"0"` → 2.
4. Any product path is not a file → 2.
5. **Mtime window** (quoted):

```
    run_mtime = exit_file.stat().st_mtime
    ...
        if source is not None and qm < source.stat().st_mtime:
            bad.append(f"{q.name}(predates source)")
        elif qm > run_mtime:
            bad.append(f"{q.name}(postdates recorded exit)")
```

   So: if `source` is given, `source.mtime <= product.mtime <= exit.mtime`.
   If `source` is omitted, **only** `product.mtime <= exit.mtime`.
   Contents of `.o`/`.hi` are **never hashed**. The comment at 282-284
   states the limit: this does not prove the product came from THIS run;
   it rules out a stale or fabricated *timestamp*.
6. Dump text contains any `DUMP_HEADERS` (`Initial STG:`, `Unarised STG:`,
   `Final STG:`, `GHC-JVM-ADAPTER-STG:`) → 2.

`test_real_evidence_passes` (`test_observe.py:353-357`) calls
`check_disabled(OBSERVED/disabled.txt, OBSERVED/disabled.exit, [BUILD/o, BUILD/hi])`
with **no `source`**. So that test only needs: empty dump, exit `0\n`,
both products exist, each mtime **≤** `disabled.exit` mtime.

Measured on this machine (the passing environment):

| file | mtime | size |
|---|---|---|
| `Sentinel.hs` (source) | 1788602953.915 | 1168 |
| `build/Sentinel.hi` | 1788602964.337 | 1168 |
| `build/Sentinel.o` | 1788602981.663 | 1296 |
| `observed/disabled.txt` | 1788602981.458 | **0** |
| `observed/disabled.exit` | 1788602981.708 | 2 (`0\n`) |

`.o` and `.hi` sit just before the exit file, as the Makefile writes
`disabled.exit` last (`Makefile:61-65`: compile, then `echo $$? > disabled.exit`).

## 2. What produces them, cost, byte-reproducibility

**Producer:** `patches/ghc/sentinel/Makefile` target `disabled` /
`$(OUT)/disabled.txt`. Command:

```
$(ORACLE_GHC) -O0 -c -fforce-recomp \
  -odir $(BUILD) -hidir $(BUILD) $(BUILD)/Sentinel.hs
```

`ORACLE_GHC` is the pinned Goal 0020 **native** oracle
(`/nix/store/yvg3dxx4…/bin/ghc`), not the JVM overlay. **No overlay
compile. No `nix build .#native-ghc`.** Cost is one `ghc -c` of a
30-line module, **if the oracle store path exists**.

Measured here (oracle present; not a Nix realisation):

| run | wall | `Sentinel.o` sha256 | `Sentinel.hi` sha256 |
|---|---|---|---|
| existing `build/` | — | `d1374b3f028e3b1c…` | `aa89e5284d9acb17…` |
| compile 1 | 1.288 s | same | same |
| compile 2 | 0.473 s | same | same |

`.o` and `.hi` were **byte-identical** across two fresh compiles and
matched the machine-local products. Mach-O arm64 object, 1296 bytes.
This is **this host, this oracle, aarch64-darwin only**. Cross-host
not measured.

## 3. Can mtime be satisfied deterministically without losing the defect?

**The defect** (from `observe.py:229-242` and `test_observe.py:294-298`):
an empty dump is not evidence a compiler ran. A 1970-stamped product
beside a fresh exit passed until R4. A product **written after** the
recorded exit did not come from that run — "which is precisely why a
product rebuilt after `git archive` is refused" (H8 Option A).

**Same-run construction works.** The Makefile writes products, then the
exit file. `test_a_fresh_disabled_run_passes_on_a_clean_checkout`
already does `make disabled` into scratch and calls `check_disabled` on
**that** dump/exit/products. Mtimes are consistent by construction.
It already runs on a clean clone (fails closed if the oracle is absent;
does not skip). After the run it asserts tracked `observed/disabled.txt`
and `disabled.exit` bytes were not rewritten.

**Frozen-pair mtimes do not survive git.** Git does not store mtimes.
`git clone` / `git archive` restamps tracked `disabled.exit`. Fresh
products then postdate it — the check is right to refuse. `cp -R`
restamps and fails; `cp -Rp` preserves history and passes. Tracking
`.o`/`.hi` is barred (`tests/provenance/test_no_tracked_build_artifacts.py`
`test_no_object_or_interface_files_outside_evidence`; exception is only
`oracle/0001/evidence/`).

**Pinning timestamps in the test would not still catch the defect.**
If the test (or Makefile) `utime`s products to sit before `disabled.exit`,
`check_disabled` verifies the test's own stamps, not that the products
came from the recorded run. A rebuild-after-archive would be restamped
into compliance. That is the opposite of R4.

**A SHA-256 sidecar is feasible for bytes** (measured identical here) and
does not need mtimes. `check_disabled` does not look at hashes today.
A hash pin belongs next to the live scratch compile, not as a substitute
for frozen mtimes.

## 4. Cost of "reproducible + recorded timestamp"

| piece | cost | risk |
|---|---|---|
| Prove `.o`/`.hi` byte-stable | **Done on this host.** ~1 s, oracle `ghc -c`. Cross-host unknown. | Overlay/Nix not involved. |
| Record hashes beside `disabled.exit` | Small: two hex lines + a test assert on the scratch compile that already exists. | Host-specific Mach-O if another arch appears. |
| Record mtimes and restore on clone | Sidecar + `utime` in the test or a hook. Git will still restamp `disabled.exit`. | **The test then certifies its own timestamps.** R4 goes hollow for this row. |
| Track the products | Blocked by an existing gate. | Turns `make check` green here by making another check red. |
| Point `test_real_evidence_passes` at the scratch compile | One call-site change. **Not done here.** | Overlaps `test_a_fresh_disabled_run_passes_on_a_clean_checkout`. |

Work for a hash pin on the existing live compile: hours, not a goal.
Work for honest frozen mtimes after git: not available with git as it is.

## Which of the three options the evidence favours

The task's third option — "make the products reproducible with a recorded
timestamp" — splits in two once measured:

- **Bytes:** yes, cheap, oracle `ghc -c`, identical on this host.
- **Frozen mtimes:** no honest reconstruction after checkout.

`test_real_evidence_passes` is not the only coverage of AC7's
"a compile happened and emitted no STG dump." That property is already
held on a clean clone by `test_a_fresh_disabled_run_passes_on_a_clean_checkout`.
Retiring the frozen-product row would **not** delete coverage everywhere;
the prompt's framing of retirement is too strong.

`skipUnless` would be the first skip in these suites (`grep` of
`skipUnless`/`skipIf`/`unittest.skip` over `patches/ghc/*/test_*.py`
is empty). It would skip the one test that cannot see products, while
the live twin still runs.

**Favoured by measurement:** do not spend a goal on timestamp sidecars
for gitignored products. That cannot both survive `git clone` and keep
R4's meaning. Prefer treating `test_real_evidence_passes` as a
machine-local extra on top of the live test that already exists, and
if clean-clone `make check` must be green, drop or retarget that one
row to the scratch compile — not `skipUnless`, and not a recorded
mtime. Hash-pinning the cheap rebuild is optional extra, not required
for mtime.

That is an operator decision on a test change. This note does not
implement it.

## Bound

Measured: `check_disabled` source; Makefile `disabled` recipe; live
mtimes; two oracle compiles and SHA-256 of `.o`/`.hi`; presence of the
live H8 twin; no skip decorators; `no-tracked-build-artifacts` `.o`/`.hi`
rule.

Inferred: git checkout restamps tracked files (standard git; the H8
archive failure is the measurement). Cross-host object identity not
measured. Did not run `nix build`. Did not change tests.
