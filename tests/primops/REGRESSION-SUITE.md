# Goal 0024 regression suite

Thin discovery/runner over the EXISTING drivers. It discovers committed
Haskell fixtures, native mains and focused Java checks and runs them through
`scripts/ghc_jvm.py`, `scripts/jvm_sandbox.py`, `scripts/agent_supervisor.py`
and `scripts/jvm_module_build_fast.py`. It adds no fixtures, no oracles and
no orchestration framework.

Runner: [reg_suite.py](reg_suite.py). Manifests: [reg_cases/](reg_cases/).
One case at a time, strictly sequential; nonzero exit on any leg failure.

## Case table

| id | families | status | legs (narrow → heavy) |
|---|---|---|---|
| `word-carry` | word | accepted | direct, registered, native-carry*, febuild-O0*, febuild-O1*, diff-O0*, diff-O1* |
| `float-fma` | float, double | accepted | family, registered, native-fma* (`-mfma`), febuild-O0*, febuild-O1*, diff-O0*, diff-O1* |
| `int-carry` | int, sized | accepted | direct, registered, native-carry*, febuild-O0*, febuild-O1*, diff-O0*, diff-O1* |
| `float-conv` | float, double | accepted | family, registered, native-conv*, febuild-O1*, diff-O1* (5 UNDEF rows) |
| `pdep-pext` | word | accepted | direct, febuild-O1*, program-diff* (`--native-corpus` vs `--program`) |
| `integer-wide` | int, sized | wired-unproven | direct, registered, native-wide*, febuild-O1*, diff-O1* |
| `app-void` | app | accepted+pending | errorcall, oversat, refvoid-field (pending focused JVM leg) |
| `sizedquotrem` | sized | accepted | direct, registered, native-quotrem*, febuild-O0*, febuild-O1*, diff-O0*, diff-O1* |
| `wordadd2` | word | accepted | direct, registered, febuild-O1*, program-diff* |
| `narrowconv` | sized | accepted | direct, registered, native-narrow*, febuild-O0*, febuild-O1*, diff-O0*, diff-O1* |
| `doubleconv` | double | accepted | direct, registered, native-double*, febuild-O0*, febuild-O1*, diff-O0*, diff-O1* (5 declared UNDEF) |
| `md5-fingerprint` | md5 | wired-unproven | md5check, rows-diff (pending link-green) |
| `startup-hello` | startup | wired-unproven | hello-diff (pending link-green) |

`*` = heavy leg: runs only with `--permit-heavy` under a slot grant, else
SKIP. A case with skips and no failures reports `partial` (exit 0).
`pending` legs are declarations of not-yet-landed work; they SKIP, never pass.

PlusWord2 acceptance is the `wideadd` row inside `word-carry` (direct leg
asserts `ok plusWord2#`); the dedicated `wordadd2` manifest covers the
acceptance-only paths (committed 79a4d15b). `sizedquotrem` covers the
12-op acceptance with the fixed fail-closed CLI (committed c359f354).
S6 field fixtures (`RefVoidField*.hs`, native oracle `5edf71a3`) are
in-tree (46758841) with ka7 clearing S6; the `app-void` pending leg
awaits the focused RefVoidField JVM execution/counter run.
`narrowconv` covers the 6 narrow ops (354-row corpus 8df1dc10,
coordinator-reviewed). `doubleconv` covers double2Int#/sqrtDouble#
(38-row corpus, 33 defined + 5 declared UNDEF) per Root review.

## Commands

```sh
# list cases (also validates every manifest strictly)
python3 tests/primops/reg_suite.py --list

# narrow legs only (default: heavy legs SKIP without a slot grant)
python3 tests/primops/reg_suite.py --family word --family float --outroot /tmp/regsuite-own

# focus cases
python3 tests/primops/reg_suite.py --case word-carry --case float-fma --case int-carry

# full run incl. heavy legs (ONE heavy job globally; acknowledge the slot first)
python3 tests/primops/reg_suite.py --permit-heavy --outroot /tmp/regsuite-batch
```

`Makefile` wiring is coordinator-owned; the exact proposed targets are in the
slice report, not here.

## Leg kinds

- `java`: run a committed check class in the sandbox (`-Xmx512m`,
  `-Xverify:all`, wall/CPU/output caps). Exact pinned argv from the manifest;
  any nonzero exit, usage error, timeout, output cap or JVM fatal-error
  report fails the leg. Unknown flags are never improvised: the manifest is
  the CLI contract (cf. the SizedQuotRem `Check.main` fallback defect, fixed
  fail-closed to exact modes `no-args` / `--registered` /
  `--haskell PROGRAM NATIVE`).
- `native`: compile the committed `*NativeMain.hs` with the oracle GHC bound
  in `artifacts/native-ghc/manifest.json` (digest-verified, fail-closed),
  link with the pinned `-L.../libiconv-115.100.1/lib` (literal, no store
  search), run the harness in the sandbox. Wall ≤180s.
- `febuild`: `ghc_jvm.py build` (frontend → validator → compiler → link-only)
  over the committed slice fixtures. Wall ≤180s. Requires packaged
  `frontend` + `ghc-jvm-compiler.jar` + `ghc-jvm-rts.jar` (`make frontend jvm`).
- `haskell-diff`: run `CHECK --haskell program.jar native.out` in the
  sandbox; the check executes compiled Haskell through the fiber protocol and
  the runner independently byte-compares defined lines (see UNDEF policy).
- `program-diff`: retained-corpus pattern: `--native-corpus` reference output
  vs `--program program.jar` output, byte-compared by the runner.
- `pending`: reason string; always SKIP.

Pinned check CLIs consumed (exact argv; anything else is a leg failure):

| check | modes |
|---|---|
| `WordArithmeticCheck` | `[]`, `[--registered]`, `[--haskell P N]` |
| `IntegerArithmeticCheck` | `[]`, `[--registered]`, `[--haskell P N]` |
| `IntegerWideCheck` | `[]`, `[--registered]`, `[--haskell P N]` |
| `FloatingPointOpsCheck` | `[family]`, `[registered]`, `[--haskell P N]` |
| `FloatingConversionsCheck` | `[family]`, `[registered]`, `[--haskell P N]` |
| `PdepPextCheck` | `[]`, `[--native-corpus]`, `[--program P]` |
| `ErrorCallVoidCheck` | `[]` |
| `KnownOversatVoidCheck` | `[failclosed-dir]` |
| `FingerprintMd5Check` | `[]` |

## UNDEF policy

Some primop rows are natively undefined (e.g. `float2Int#` indices 27–31:
the check prints `UNDEF <i> native=... jvm=...` and asserts neither
direction). The runner:

1. records every observed UNDEF row under the leg's `undef` key with native
   and jvm values plus an informational agree flag;
2. NEVER counts UNDEF rows toward pass: an observed UNDEF row not declared in
   the manifest fails the leg; a declared-but-unobserved row fails the leg
   (stale declaration); only exact defined-line agreement passes;
3. keeps UNDEF out of the pass/fail counts (`undef_agree`/`undef_total` are
   reported separately in `case.json`).

## Evidence layout (`OUTROOT`)

```text
OUTROOT/summary.json   # machine-readable: run id, selector, counts, per-case/leg status
OUTROOT/summary.txt    # human one-pager
OUTROOT/builds/<mod>/{stdout.txt,stderr.txt}  # on-demand narrow module builds
OUTROOT/<case>/case.json                      # per-case status, timings, digests, undef rows
OUTROOT/<case>/<leg>.stdout                   # SEPARATE stdout capture per executed leg
OUTROOT/<case>/<leg>.stderr                   # SEPARATE stderr capture per executed leg
OUTROOT/<case>/<leg>.native.out               # retained native oracle output (heavy)
OUTROOT/<case>/<leg>.program.jar              # retained FE artifact (heavy)
```

Every leg record carries UTC start/end, wall seconds, stream digests,
`-Xverify:all` verification note, sandbox flag and cleanup proof
(`group_cleanup_proven` for supervised steps; per-run temp-leak scan in
`summary.json`). Heavy legs additionally print `SLOT <case>/<leg> start`
lines before starting.

## Sandbox note

Default is the `jvm_sandbox` network-off profile. `--no-sandbox` exists only
for environments where `sandbox-exec` itself is unavailable (nested sandboxes
deny it; verified: even `/bin/echo` under an allow-default profile fails
with `sandbox_apply: Operation not permitted`). Such runs are marked
`sandbox: false` per leg and `sandbox_disabled: true` in the summary and are
NOT acceptance-grade; rerun sandboxed at integration.
