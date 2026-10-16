# allocation-counter fixtures (alloc-charge slice)

Real thread allocation-counter observations. `Entry.hs` holds the
`NOINLINE` unboxed primop entries (tight set/get roundtrips plus real
allocation bracketing); `NativeMain.hs` is the exact/approx-robust
driver; `ConDeltaMain.hs` is the narrow constructor-delta driver
(`con <installed> <n> <c0> <c1> <delta> <checksum>`, every number
observed).

Typecheck only (no codegen, no link, no capture; network-disabled):

```sh
GHC=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc
FIX=tests/primops/fixtures/allocation-counter
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/Entry.hs"
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/NativeMain.hs"
"$GHC" -fno-code -v0 -outputdir /tmp/alloc-counter-tc -i"$FIX" "$FIX/ConDeltaMain.hs"
```

Expect exit 0 on all three (also clean under `-Wall -Werror`).
Native outputs are UNCOOKED: capture happens only under the
integrator-owned lease. No native-vs-JVM equality is claimed here.
Constructor charging on the JVM side is the integrator-owned
`Codegen.allocate` hunk (proposal text lives in the lane report, never in
`Codegen.java`). Allocation LIMITS are refused scope. Thunk/FUN/PAP
headers, array/card formulas, and compact debit stay HELD.
