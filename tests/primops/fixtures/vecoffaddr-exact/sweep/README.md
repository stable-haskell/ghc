# OffAddr byte+lane sweep package (turnkey, staged)

STATUS: **prep-complete, staged**. Every heavy step below is parked behind a
`VEC_SWEEP_HEAVY=1` guard and refuses without it. No native capture, JSTG
export, or JVM sweep execution was performed during prep.

Lineage: queue4-offaddr via file copy. This package was prepared by a NEW
agent (not the queue4 author): the two seed files
(`VecOffAddrByteModel.py`, `VecOffAddrByteNativeMain.hs`) were verified
byte-identical to the parent adopt tree (which carries the queue4 retained
bytes modulo the integrator's one-comment-word "sel value" evolution in the
native main); no queue4 worktree content was executed or trusted blindly.

## Contents

| File | Role |
|---|---|
| `byte.jstg.rsp` | Response file: exact byte JSTG set (O0+O1, SHAs) |
| `lane.jstg.rsp` | Response file: exact lane JSTG set (O0+O1, SHAs) |
| `inputs.sha256` | All 10 sweep inputs with SHA-256 |
| `capture-byte.sh` | STAGED exact native capture, byte (241 rows) |
| `capture-lane.sh` | STAGED exact native capture, lane (925 rows) |
| `export-byte.sh` | STAGED exact JSTG re-export, byte O0+O1 |
| `export-lane.sh` | STAGED exact JSTG re-export, lane O0+O1 |
| `jvm-byte.sh` | STAGED exact JVM run, byte direct-JSTG mode |
| `jvm-lane.sh` | STAGED JVM run, lane (BLOCKED: no consumer yet) |
| `compare.py` | Diff/compare procedure (runnable now: `--selftest`) |
| `validate.py` | Prep dry-run validator (runnable now) |
| `README.md` | This file |

## Input manifest (SHA-256, verified by `validate.py`)

Byte JSTG set (`byte.jstg.rsp`, 241 rows, `VecOffAddrByteEntry.entry`):

- `VecOffAddrByteEntry-O0.jstg.json`
  `6f4ac7ea8f6c1dbfbeeb1bb64d017da93326e842831b45445b4545964b7da8bc`
- `VecOffAddrByteEntry-O1.jstg.json`
  `107a438fee23e6ea0ff292940d3c1d36933d418fd6f5015e3e2da9aa435d2c26`

Lane JSTG set (`lane.jstg.rsp`, 925 rows, `VecOffAddrLaneEntry.entry`):

- `VecOffAddrLaneEntry-O0.jstg.json`
  `d43e4d6c1a8914f7dc5ebd9e9a00024bc706aeb96d159a0f1e06860bbf0a6b88`
- `VecOffAddrLaneEntry-O1.jstg.json`
  `d1217c11a0bfb8c95e2f99ce6a009c485811390edaf2e42a966f04c6fa8b211d`

Haskell + model inputs (`inputs.sha256`):

- `VecOffAddrByteEntry.hs`
  `f59b4612e267e516611c6f6726770f7637d8f160f7d90ef7bf0cb2256bdf8888`
- `VecOffAddrByteNativeMain.hs`
  `6bb7a6035894a66292675d2ad22814238a20812d6495f4ec32d12d70e8fcafaa`
- `VecOffAddrLaneEntry.hs`
  `a681d4657500d3692779319ae5f60c6289a19eba8bb843ac5d5e454a1d5b8f75`
- `VecOffAddrLaneNativeMain.hs`
  `9923c5270e9ef6a7a5984bf5e656e17001ced6066db3776c9c3d3bf9701c516a`
- `VecOffAddrByteModel.py`
  `6e57c14d4076b3e23f7bc53d7efba61c867b3bca748e201b31cfa88873dbdc62`
- `../vecoffaddr/VecOffAddrEntry.hs` (model shared-corpus sibling)
  `45fd67591db59032bfbe7d3d449b0268e0d31bfb81f695cd486aad40c8da083b`

Pinned tools (verified during prep; literals embedded in staged scripts):

- Oracle GHC `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
  sha256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`
  (matches `artifacts/native-ghc/manifest.json`).
- libiconv `/nix/store/0iavzb323r97k7sps762r5kj1f2bny0b-libiconv-115.100.1/lib`
  (exists; reg-suite `LIBICONV_LIBDIR` literal).
- Java = `$JAVA_HOME/bin/java`, else PATH `java` (reg-suite `java_exe()`);
  nix pin is `temurin-bin-25` (flake.nix); PATH-resolved today to
  `/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java`
  (Temurin 25.0.3+9-LTS), sha256
  `0a1eea36b7899323b32caab6f1d0e416ad7208792b076391278062efab4b15d8`.

## Heavy-window runbook (exact staged commands)

Prerequisites: heavy slot grant, packaged tools (`make frontend jvm` or
reg-suite `ensure_modules`: `rts`, `compiler`, `compiler-test` under
`BUILD_ROOT`, default `<root>/.build`), and deps D1-D5 below.

```sh
SWEEP=tests/primops/fixtures/vecoffaddr-exact/sweep
OUT=/tmp/vecoffaddr-sweep-out   # integrator-owned outroot
export VEC_SWEEP_HEAVY=1

# 0. Dry-run re-check (non-heavy, must precede every heavy step).
python3 $SWEEP/validate.py --with-ghc --with-jstg2

# 1. Native oracle captures (exact argv = reg_suite leg_native).
sh $SWEEP/capture-byte.sh $OUT   # -> $OUT/native-byte.out (241 rows)
sh $SWEEP/capture-lane.sh $OUT   # -> $OUT/native-lane.out (925 rows)

# 1b. Scalar-model qualification of the byte capture (byte only).
# Lane has no static model (dep D5); see compare step.
python3 tests/primops/fixtures/vecoffaddr-exact/VecOffAddrByteModel.py \
  --outroot $OUT/bytemodel
# byte-compare $OUT/bytemodel/expected-byte.out against $OUT/native-byte.out
cmp $OUT/bytemodel/expected-byte.out $OUT/native-byte.out

# 2. JSTG re-export freshness (exact frontend step = ghc_jvm build_steps;
# jstg2 validation mandatory inside). Informational diff vs committed docs.
sh $SWEEP/export-byte.sh $OUT
sh $SWEEP/export-lane.sh $OUT

# 3. JVM sweep runs (exact argv = reg_suite run_java; direct-JSTG mode
# consumes the response-file docs after sha256sum -c).
sh $SWEEP/jvm-byte.sh $OUT/native-byte.out $OUT   # -> $OUT/jvm-byte.out
sh $SWEEP/jvm-lane.sh $OUT/native-lane.out $OUT   # BLOCKED until D2 lands

# 4. Exact row comparison (see compare.py docstring for meaning).
python3 $SWEEP/compare.py --kind byte \
  --native $OUT/native-byte.out --jvm $OUT/jvm-byte.out
python3 $SWEEP/compare.py --kind lane \
  --native $OUT/native-lane.out --jvm $OUT/jvm-lane.out
```

Expected outputs: `native-byte.out` 241 lines `sel value` (selectors
0-239 dense, `240 -1` default); `native-lane.out` 925 lines (0-923
dense, `924 -1` default); `jvm-*.out` echoes the same N oracle lines (each
printed only after the matching JVM arm result) plus one PASS trailer
(`vecoffaddr-byte PASS 241x2`; lane `vecoffaddr-lane PASS 925x2` by
analogy once the consumer lands).

Alternative reg-suite mode (equivalent legs, program.jar instead of
direct-JSTG): `native` legs as in step 1, `febuild-O0`/`febuild-O1` via
`scripts/ghc_jvm.py build --out ... --entry VecOffAddr{Byte,Lane}Entry.entry
{-O0,-O1} <Entry.hs>`, `haskell-diff` legs via the check class in
`--haskell program.jar native.out` mode. Undef is null (no UNDEF rows).

## Diff/compare procedure (meaning preserved)

`compare.py --kind {byte,lane} --native N --jvm J` enforces, in order:

1. Oracle shape: N rows, `sel value` integers, selectors dense
   0..N-2, last row `N-1 -1`.
2. JVM oracle echo: first N JVM lines byte-equal the N native lines.
3. Trailer: exactly one PASS trailer line, exact match.
4. First mismatch (max 5 shown) is decoded to probe meaning:
   byte `arm=8k+p` -> worker/seed/probe/offset/B/S; lane `sel` ->
   worker/view(ordinary|As)/lane via the pinned base table.

What each row pins: byte-offsets (exact dst/lane positions), alignment
(ordinary B-scaled vs As S-scaled legs fail independently),
span/exact-end plus guard bytes (short/over-long writes and clobbers fail
their own row), lifetime (fresh buffers per arm -> rows independent; the
check is still the stricter line-wise equality since both sides iterate
dense selectors).

## Lane-adoption dependency state (read TODAY, read-only)

- Concrete-name registration: **180/180** vec-offaddr names present in
  `primops/implemented-names.txt` (6 templates x 30 shapes, machine-counted
  during prep; 0 missing).
- Emitter/Spec/family registration: **landed**.
  `jvm/compiler/src/ghcjvm/compiler/VecOffAddrFamily.java` expands the six
  pinned templates over ALL_VECTOR_TYPES into 180 exact emitters into
  `ghcjvm.rts.VecOffAddrOps`, registered via `registerVecOffAddrFamily()`
  in `Primops.java`. (The "Main-owned and pending" note in the
  `VecOffAddrByteEntry.hs` header is stale on this point.)
- JVM consumers: byte `ghcjvm.compiler.VecOffAddrByteCheck` **exists**
  (direct-JSTG + generated-JAR modes, 241 rows). Lane consumer
  `VecOffAddrLaneCheck` **does not exist** (dep D2).
- Packaged tools in THIS prep worktree: `.build` absent (frontend, jars,
  fast modules unbuilt here); the heavy window builds them (dep D3).
- Byte static oracle: `VecOffAddrByteModel.py` 240/240 carried (not rerun
  per prep scope). Lane static oracle: none exists (dep D5).

## Remaining heavy deps

- D1 Native captures (byte 241 + lane 925 rows): integrator heavy slot,
  `--permit-heavy` semantics; scripts staged, guards proven.
- D2 Lane JVM consumer `VecOffAddrLaneCheck` (Main-owned, pending):
  `jvm-lane.sh` fails closed with BLOCKED until it lands with the ByteCheck
  CLI shape over 925 rows.
- D3 Packaged tools: `make frontend jvm` (or `ensure_modules`
  rts/compiler/compiler-test) in the heavy worktree.
- D4 Frontend vec-rep export acceptance of the 180 names: registration is
  present but no export has been proven; `export-*.sh` + febuild legs prove
  it in the heavy window (jstg2 refusal = fail, no skip).
- D5 Lane native-row qualification: no lane static model exists; byte rows
  are scalar-model-qualified (step 1b), lane rows are construction-qualified
  (shared corpus + review) until a lane model is authored (out of prep
  scope; no expected-output fabrication was performed).

## Heavy-window cost estimate (commands x bounds)

Caps from `tests/primops/reg_suite.py` (HEAVY_TIMEOUT=180,
NATIVE_RUN_TIMEOUT=60, JAVA_TIMEOUT=120, JAVA_CPU_SECONDS=240) and
`scripts/ghc_jvm.py` (step default 1800).

| Step | Commands | Bound each | Bound total |
|---|---|---|---|
| native-byte build+run | 1 GHC build + 1 run | 180s + 60s | <=240s |
| native-lane build+run | 1 GHC build + 1 run | 180s + 60s | <=240s |
| byte-model qualification | 1 python + 1 cmp | seconds | negligible |
| export-byte O0+O1 | 2 FE + 2 jstg2 | 180s (suite) / 1800s (raw) | <=360s / <=3600s |
| export-lane O0+O1 | 2 FE + 2 jstg2 | 180s (suite) / 1800s (raw) | <=360s / <=3600s |
| jvm-byte direct | 1 java (241x2 arms) | 120s wall / 240s cpu | <=120s |
| jvm-lane direct | 1 java (925x2 arms) | 120s wall / 240s cpu | <=120s (post-D2) |
| compare byte+lane | 2 python | seconds | negligible |

Worst case (suite caps): 8 heavy commands, <=1440s (~24 min) sequential
plus tool builds (D3). Raw `ghc_jvm.py` FE default (1800s/step) bounds the
export legs at <=7200s if the suite supervisor is bypassed.

## Prep dry-run evidence (this worktree, 2026-10-16)

- `sh -n` on all 6 staged scripts: clean.
- `py_compile` on `compare.py`, `validate.py`, `VecOffAddrByteModel.py`: clean.
- `validate.py --with-ghc --with-jstg2`: PREP-DRYRUN green:
  response-file headers + O0/O1 pairing, 10/10 inputs exist with recorded
  digests, response sets consistent with `inputs.sha256`, staged-script
  guards + pins present, `compare.py --selftest` 7/7 + decode checks green,
  pinned oracle GHC digest match + `-fno-code` clean on all 4 sweep `.hs`
  files and the model sibling, 4/4 JSTG docs structurally green
  (parse + bindings + module/entry markers).
- Guards proven by execution: all 6 staged scripts refuse without the
  grant (rc=2 heavy-refusal; `jvm-lane.sh` rc=3 BLOCKED).
- One environmental deferral: full jstg2 schema validation could not run
  in the prep sandbox (no `jsonschema` module; nix daemon unreachable, and
  prep must not pip-install). It re-runs mandatorily in the heavy window
  (ghc_jvm exit 3 on refusal; `export-*.sh` invoke it).
- No native GHC capture, JSTG export, or JVM sweep execution was run.
  No emitter/registration/source changes, no expected-output fabrication,
  no full model rerun (byte model 240/240 carried).
