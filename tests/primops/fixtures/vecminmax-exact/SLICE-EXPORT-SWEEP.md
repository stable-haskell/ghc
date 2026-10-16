<!-- SPDX-License-Identifier: Apache-2.0 -->
# VecMinMaxExact 30-slice export + sweep (STAGED for the heavy window)

Status: STAGED ONLY. Do NOT run while the heavy lease is held by
`0028-freeexpr-after-take2`. The coordinator runs these commands in the
heavy window after the fpexec slice intake lands. This file stages the
exact commands; nothing here has been executed by fp-regress.

## Preconditions (coordinator checks before running)

- 30 slices + 2 probes present under
  `tests/primops/fixtures/vecminmax-exact/` (fpexec intake).
- Partition gate green:
  `python3 tests/primops/fixtures/vecminmax-exact/test_vecminmaxexact_slice_partition.py`
- `ghc -fno-code` clean on all 32 fixtures with the pinned oracle GHC
  9.14 (`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`).
- Frontend built: `.build/frontend/bin/ghc-jvm-frontend`.
- JVM modules built via committed `scripts/jvm_module_build_fast.py`
  (`rts`, `compiler`, `rts-test`, `compiler-test`), pinned Temurin 25.0.3.
- Offline, serial, `timeout 600` per command, `-Xmx1g`, no heap raise,
  process-group cleanup after each step.

## 1. Slice JSTG export (per level, serial)

Per level (`-O1` first; `-O0` follows only after the O1 sweep verdict):

```sh
SCRATCH=$(mktemp -d /tmp/vecminmaxexact-export-XXXXXX)
mkdir -p "$SCRATCH/src" "$SCRATCH/jstg" "$SCRATCH/ghc-output"
cp tests/primops/fixtures/vecminmax-exact/VecMinMaxExactSl*.hs "$SCRATCH/src/"
cd "$SCRATCH/src"
for NN in $(seq -w 0 29); do
  timeout 600 .build/frontend/bin/ghc-jvm-frontend --jstg-only \
    --jstg-out "$SCRATCH/jstg" -O1 -no-link \
    -outputdir "$SCRATCH/ghc-output" "VecMinMaxExactSl$NN.hs" \
    || { echo "EXPORT FAILED Sl$NN O1"; break; }
done
```

Expected per slice: `wrote 1 document: VecMinMaxExactSlNN`, rc 0.
Copy each emitted document to its durable name before the sweep, e.g.:

```sh
# (exact emitted filename confirmed at runtime; rename pattern:)
for NN in $(seq -w 0 29); do
  cp "$SCRATCH/jstg/VecMinMaxExactSl$NN.jstg.json" \
     "/tmp/slice-jstg/VecMinMaxExactSl$NN-O1.jstg.json"
done
```

## 2. JSTG validation (committed validator, handoff Python)

```sh
timeout 600 python3 -m jstg2 /tmp/slice-jstg/VecMinMaxExactSl*-O1.jstg.json
```

Expected: rc 0, zero findings, zero output bytes. Any finding stops
the window: the export is refused, no sweep starts.

## 3. Full 30-slice JVM sweep (durable runner)

```sh
timeout 1800 python3 tests/primops/fixtures/vecminmax-exact/run_vecminmaxexact_slices.py \
  --jstg-dir /tmp/slice-jstg --level O1 --shapes 0-29
```

The runner executes, per shape `S` (serial, `timeout 600` each):

```sh
timeout 600 /nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java \
  -Xmx1g -Xverify:all \
  -cp .build/jvm/rts:.build/jvm/compiler:.build/jvm/rts-test:.build/jvm/compiler-test \
  ghcjvm.compiler.VecMinMaxExactSliceHaskellCheck \
  --jstg S /tmp/slice-jstg/VecMinMaxExactSlSS-O1.jstg.json
```

Dry run (no JVM, prints the exact 30 commands; runnable any time):

```sh
python3 tests/primops/fixtures/vecminmax-exact/run_vecminmaxexact_slices.py \
  --jstg-dir /tmp/slice-jstg --level O1 --print-only
```

## 4. Verdict contract

- Per slice: stdout lines `0..N` where `N` is the slice slCaseCount
  (last line `N -1` is the committed default-arm probe); the consumer
  fails LOUD inside the sweep on the first mismatch (no PASS trailer).
- Full sweep: 8064 vector rows + 30 default probes, i.e. per-slice
  widths 256/512/1024/128/256/512/64/128/256/32/64/128/256/512/1024/
  128/256/512/64/128/256/32/64/128/128/256/512/64/128/256.
- A refused run (missing registration, OOM, geometry) is NOT a red
  comparison: zero rows compared, zero divergences claimed either way
  (INV-TEST-002). Record exact bytes and stop.
- MINMAX-FP-001 preserved exactly; FP zero/NaN rows are
  target-defined legs, never normalized in the consumer.

## 5. Cleanup

Remove only disposable products (`$SCRATCH`, per-slice ghc-output);
retain the 30 JSTG documents and the runner evidence dir until the
coordinator intakes them. Attest no live procs
(`no-live-authorized-check` semantics) before releasing the window.
