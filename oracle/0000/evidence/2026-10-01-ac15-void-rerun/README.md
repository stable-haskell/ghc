<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC15 void re-measure (HELLO-VOID-APPLY cont-5)

Durable copy of the writer's AC15 re-measure after the single-void#
THUNK lowering landed: `/tmp/ac15-void-c5-rerun.sh` plus the full
`/tmp/ac15-void-c5-build/` output, moved verbatim by the HVA-LOW slice
(HVA-8). No existing oracle content was touched.

## Method

`ac15-void-c5-rerun.sh` (kept verbatim; its absolute paths point at the
writer's worktree `jvm-ghc-wt-hello-void-apply` and the census inputs
under `/tmp`, so it is a historical record, not a runnable script) runs
two corpus sets against the HELLO-VOID-APPLY tip:

- Tree: `a4fc1f78dabaa9a91d4026e883e621dbb3cd4ddb` (branch
  `agent/grok/hello-void-apply`), clean (`0 dirty paths`).
- Ran: 2026-10-01T02:14:51Z to 2026-10-01T02:16:33Z.
- Set 164: 164 census JSTG docs; set 203: 203 docs (with
  `GHC.Internal.IO.Handle.Internals`) to name the deeper next refusal.
- Per set: (1) `ghcjvm.compiler.Main --jar combine-<set>.jar` over the
  set; (2) `Main.jstg.json` (census hello export) compiled to
  `main-<set>.jar`, zip-merged with the combine jar into
  `program-<set>.jar`; (3) `ghcjvm.rts.Main --link-only --io
  program-<set>.jar Main.main`.

## Results

| set | combine rc | link rc | entries | collisions |
|-----|------------|---------|---------|------------|
| 164 | 0          | 3       | 330     | 0          |
| 203 | 0          | 3       | 408     | 0          |

Link line, both sets (`link-<set>.log`):

```text
ghc-jvm: link refused: reachable binding Main.main1 is refused: value GHC.Internal.IO.Handle.FD.stdout from unit ghc-internal is not in the program
```

## Named refusal

Root refusal (`combine-203.log:1459`):

```text
ghc-jvm-compiler: GHC.Internal.IO.Handle.FD: refused GHC.Internal.IO.Handle.FD.stdout: primop mkWeak# is not supported
```

The next Hello step after HELLO-VOID-APPLY is `FD.stdout`'s
`mkWeak#`, reached at `Main.main1`. (In the 164 set `FD.stdout` refuses
earlier on `$wmkHandleMVar ... not in the program` because `Internals`
is not in that set -- an artifact of the set, not a second refusal.)

Residual `call of thunk` lines: 164 has 0, 203 has 1
(`combine-203.log:565`: `newControl1` refuses on a call of thunk
`newControl4` applying a zero-width argument; the review read the
`[newControl2, sat, void#]` mixed 3-argument shape in the JSTG -- out
of scope for the single-void lowering). The 203 log holds 2036 refused
lines in total.

## Manifest (sha256 at move time)

```text
e20bc878644e724e2d9f185ffe424bf97a5489e104db4cdeeef2c0c04e1cf659  ac15-void-c5-rerun.sh
2dbaa031e1af8892b1bcf77f779144fb9f391d0c5c75d732f32d439d60807e61  combine-164.jar
46d19e2e8e15ad89c970c23a327d417e17f95b2bac828d9a3871daf69265755c  combine-164.log
e5100899e44d2929aa20b2d9308adf02d94a3b4557b9d064f4ce7d52679293f6  combine-203.jar
5940bf394ff8632f530a648af0c25625017c567f2516ebe033da7629254bf114  combine-203.log
03cc6997b4acfc6a17fe18bef947ab8c1ef81aec125d4ef81107f9f7f8122443  link-164.log
3812ef2b271aedd553122e12332c8af165280c48cda293462a08f201cbc62a08  link-203.log
c31a056c831e5202f535457988eb031b5e3aa6d7f2dec88fb7495fd9178962b6  main-164.jar
c31a056c831e5202f535457988eb031b5e3aa6d7f2dec88fb7495fd9178962b6  main-203.jar
48945ec23bdc72082f53c34eaee01b4c01ab2da14fabc8b24c2bb2031a756675  program-164.jar
754ae13cdfd11816e7b6829bd9fca79e3ba97eeb735689676dd5170b35049a53  program-203.jar
```

## Dropped JARs (verdict HELLO-VOID-APPLY-LOW-17a4331a)

The six `*.jar` files above are NOT tracked: build products
are forbidden under `oracle/` (AGENTS.md). Their SHA-256
values are the manifest lines above (verified at amend
time). Rebuild command (from this directory, with the
census inputs and built jars the script names restored):

```sh
bash ac15-void-c5-rerun.sh
```

The script is a historical record with absolute paths (see
its header); outputs land under `/tmp/ac15-void-c5-build/`.
