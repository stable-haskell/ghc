# sched-io-startup fixtures (Goal 0024)

Two legs, honestly separated:

- `SchedIoMain.jstg.json` — SYNTHETIC link-smoke. Hand-written JSTG
  (producer `synthetic-link-smoke (hand-written, not FE output)`), not
  compiled Haskell and not frontend output. `Main.main` writes
  `Sched IO ok\n` (12 B) through the one H1-allowlisted capi write, then
  returns a lifted PAP. Exercised by `SchedIoExampleCheck` (compile+link+
  attach→run→shutdown, then the same jar through production
  `ghcjvm.rts.Main --io`, exit 0, exact stdout bytes, empty stderr on its
  own stream). Narrow scope only: link shape + `--io` lifecycle plumbing.
- `Main.hs` — REAL pinned-Haskell source for the compiled leg. Pinned GHC
  9.14 (`stable-ghc-9.14`, oracle `ghc` from
  `artifacts/native-ghc/manifest.json`), H1 shape: four sequenced
  allowlisted writes emitting `sched startup|wait|wakeup|exit` markers
  (49 B total). Markers only: the compiler admits no timer/NIO foreign
  op, so wait/wakeup here are marker bytes, not blocking primops. Timer/
  NIO wake behaviour itself is covered at RTS level (`StartupEventsCheck`).

No heavy FE runs inside `SchedIoExampleCheck`. Reproduce the compiled leg
from a checkout root (replace `$ORACLE_GHC` with the manifest binary,
`$FE` with `.build/frontend/bin/ghc-jvm-frontend`, `$BC` with
`.build/deps/bcprov-jdk18on-1.83.jar`; capture stdout/stderr separately):

```sh
cp jvm/compiler/test/ghcjvm/compiler/fixtures/sched-io-startup/Main.hs /tmp/sched/
cd /tmp/sched
$ORACLE_GHC --make -O0 -threaded -o prog Main.hs   # + -optl -L<libiconv> outside nix develop
./prog >native.out 2>native.err                     # expect 49 B / 0 B, exit 0
$FE --jstg-out jstg -O0 -no-link -outputdir ghc Main.hs
python3 -m jstg2 jstg/Main.jstg.json                # inside nix develop
java -Xmx1g -cp <compiler>:<rts>:$BC ghcjvm.compiler.Main --jar program.jar jstg/Main.jstg.json
# NOTE: `:Main.main ... runMainIO ... not in the program` on stderr is
# expected (same for tests/h1/Main.hs): the refused wrapper is skipped,
# exit stays 0, Main.main links at the --io shape.
java -cp <rts>:$BC ghcjvm.rts.Main --link-only --io program.jar Main.main
java -XX:-UsePerfData -Xmx1g -cp <rts>:$BC ghcjvm.rts.Main \
  --io program.jar Main.main >jvm.out 2>jvm.err    # expect exit 0, jvm.out == native.out, jvm.err empty
```

Observed 2026-10-13 (repair lane, OUTROOT `/tmp/sched-repair-own`):
native exit 0, stdout sha256
`e02b5da862fb805c9e0cea8178f75c9605127bf73c847b84d44f75ff4cc67939`
(49 B), stderr empty; JVM exit 0, stdout byte-identical, stderr empty.
Lane caveat: `sandbox-exec` was denied in that environment (probe exit 71,
`sandbox_apply: Operation not permitted`), so both runs were direct with
separate streams; re-run under `scripts/jvm_sandbox.py` at integration.
