<!-- SPDX-License-Identifier: Apache-2.0 -->
# Static null-address regression

The installed Haskell IO-manager-thread-store acceptance program exposed the
production defect: its public `Foreign.Ptr.nullPtr` is a static Ptr constructor
with `field_reps:["addr"]` and the sole literal `{"l":"null-addr"}`. Parent
`713537d2` refuses it in `Admission.staticArg` with
`literal null-addr is not supported`. Expression/argument literals were already
supported. The original Haskell source in
`tests/e2e/fixtures/source-to-jar-demo/io-manager-thread-store/Main.hs` remains
the integration reproducer and is not changed by this regression.

`NullAddrLiteralCheck` exercises the production compiler, writes and reads a
real jar, links its generated classes, and executes them through the explicit
dispatcher stack. These are small synthetic JSTG 2.0 fixtures under the pinned
stable-ghc-9.14/jvm64 profile, not fresh frontend captures:

- `NullAddrStatic`: Ptr-shaped static constructor with one null-address field;
  its emitted argument must be exactly `{"null_addr":true}`. The runtime
  value must be a `Con.R1` containing the existing PURE-zero `Addr` carrier,
  equal to the expression result. Java null and integer zero cannot pass.
- `NullAddrMixed`: alternating word/address fields preserve `11`, null, `22`,
  null across two word and two reference lanes.
- `NullAddrExpr`: existing expression factory and generated `eqAddr#` control,
  including null equality, nonzero PURE inequality, and mixed StablePtr inequality.
- `NullAddrWordInAddr`: numeric zero still refuses as a word in a reference
  field; it cannot become a null-address marker by inference.
- `NullAddrDataLabel`: the scheduler-bound static data-label refusal remains.
- `NullAddrExtraValue`: intentional schema-negative `{l:null-addr,value:0}`
  document. The parent Reader ignores the extra key; the new strict Reader
  backstop must reject it with its specific canonical-shape diagnostic.

The Java check also plants malformed manifest arguments after compilation:
false/string/integer markers, extra keys, and conflicting word/label/static
forms must reach the malformed-null-marker guard. Markers in lifted, unlifted,
boxed, int, and word fields must reach the exact-address-field guard. A VOID
field refuses earlier at constructor representation parsing (`representation
void`); the test pins that boundary instead of inventing a later marker check.
Reader literal mutations add `type`, `reps`, and `bytes` independently and pin
the exact canonical null-literal shape refusal. No generic loader or unknown
bytecode rejection counts as one of these refusals.

The singleton marker contributes no static target or native address. Only
`Addr.nullAddr()` supplies its one reference lane; ordinary constructor/word
layout and label handling remain separately discriminated by the checks.
Every scratch jar is owned and removed. The original fixtures are never edited
by the runtime check, and its single temporary StablePtr is freed in `finally`.

After compiling the new test against the integrated candidate's pinned RTS
and compiler classes, the focused command is:

```sh
timeout 120 java -Xmx768m -XX:ActiveProcessorCount=4 -Xverify:all \
  -cp "$BUILD_ROOT/jvm/rts:$BUILD_ROOT/jvm/compiler:$BUILD_ROOT/jvm/compiler-test" \
  ghcjvm.compiler.NullAddrLiteralCheck
```

Status: source/schema inspection only; Java compilation and every runtime
check are owed to the integrator's leased batch. The existing actual Haskell
parent RED is retained separately; this branch neither reruns it nor claims
whole-program or native qualification.
