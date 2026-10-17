<!-- SPDX-License-Identifier: Apache-2.0 -->

This slice admits the actual `primop ==#` body of one closed, reentrant worker
with two raw `int` formals and an `int` result. It projects the existing
`+#`/`-#`/`*#` arithmetic and strict sats into `MvpSpec`, then uses
`PlanLower.lowerEqualWorker`. The document is never rewritten to less-than.
The existing `PlanAdmission` and less-than lowerer are unchanged.

`EqualProject.projectEqualWorker` has the same argument types as
`PlanAdmission.projectMvpWorker`. Callers must validate pinned JSTG v2 canonical
bytes, schema, header and semantics first, and bound/strictly UTF-8-decode the
input before parsing. This narrow gate does not validate the whole document.
It refuses selected bindings above 16,384 JSON nodes or depth 64 and projected
arithmetic above 128 nodes; `PlanLower` still enforces the unchanged plan limits.
Consumed value identities must be well-formed, retain their ordinals, and may
not carry discarded fields. Object key order does not affect identity.

`synthetic-equal.jstg.json` is a **synthetic projection fixture**, not a frontend
export or full schema-valid document. Its shape was taken from the actual
`$wplanWorker` entry in the read-only pinned document at
`out/native-plan-bound-20261017/producer/jstg/Main.jstg.json`, SHA-256
`ae55452f2c9376f21a24ec166ce9cc10bfc5458bec077ed737473bf4a69e248c`.
Only the selected worker name and comparison were changed, and the surrounding
document was removed. The test's expected arithmetic trees and exact refusal
messages are explicit assertions. Synthetic success is not real equality
qualification. The original unmodified less-than document is a required
negative input to the maintained native check.

`Main.hs` is the fresh real-program input for the next execution. It exercises
`x < y`, `x == y`, `x > y`, zero, negative values, min/max signed Int and
overflow in both arms. There is no invented stdout golden: fresh pinned native
GHC output is the independent exact-byte oracle. No frontend, compiler or JVM
execution is claimed by adding these source files.

The focused check and helper require only the existing base package. From the
repository root, once the shared heavy slot is granted, compile each serially
under the existing strict compiler sandbox and supervisor, with separate output
directories and 120-second wall / 60-second CPU / 24-process / 32-MiB-log caps:

```text
PINNED_GHC --make -Wall -Werror -O0 -fforce-recomp -hide-all-packages -package base
  -inative-hs/jstg-reader -inative-hs/jstg-lowerer -inative-hs/worker-encoder
  -inative-hs/plan-model -inative-hs/plan-equality
  native-hs/plan-equality/EqualProjectCheck.hs -outputdir OWNED/check-build
  -tmpdir OWNED/tmp -o OWNED/EqualProjectCheck
```

Repeat that argv with `EqualEncoderMain.hs`, `encoder-build`, and
`EqualEncoderMain`. The pinned GHC is
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`
(SHA-256 `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`).
Use the already verified SDK environment, both Nix wrapper target-role markers,
and clang/wrapper/original-bintools PATH. The known numeric `/dev/fd` compiler
read rule applies only to compilation. The check/helper runtime uses the
existing network/fork-denying sandbox with exact inputs read-only.

```text
OWNED/EqualProjectCheck native-hs/plan-equality/fixtures/eq ACTUAL_LT_DOC
OWNED/EqualProjectCheck native-hs/plan-equality/fixtures/eq ACTUAL_LT_DOC
  FRESH_ACTUAL_EQ_DOC ORIGINAL_DOC_SHA ORIGINAL_SOURCE_SHA
OWNED/EqualEncoderMain FRESH_ACTUAL_EQ_DOC --worker main Main $wequalWorker v
  --source native-hs/plan-equality/fixtures/eq/Main.hs
  --doc-sha256 ORIGINAL_DOC_SHA --source-sha256 ORIGINAL_SOURCE_SHA
  --method-owner hs/main/Main --method-name COMPILER_RESOLVED_METHOD
```

Quote `$wequalWorker` when invoking from a shell. The helper emits only the
canonical plan JSON without a newline; it carries the unchanged producer
assertions and admission gate. It is not a new installed driver. The integrator
owns wiring `projectEqualWorker`/`lowerEqualWorker` into the existing encoder,
method selection, and the existing fresh installed source-to-JAR route. The
next actual acceptance must retain the original equality export and source,
compare native GHC with the copied standalone JAR under the established strict
sandbox, and bind the source/document/plan/class/receipt bytes. Resource caps
are unchanged: at most 600 seconds for the batch, 4 GiB owned-tree RSS,
24 processes and 32 MiB logs. A refusal or an unrun leg is not acceptance.
