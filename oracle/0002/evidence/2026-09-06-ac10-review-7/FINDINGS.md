# Goal 0002 AC10 — SEVENTH independent review

Read-only review at `bf67639f`. Verdict: **AC10 cannot be marked satisfied** —
three HIGH, no CRITICAL. All confirmed against real compiler output and fixed.

The streak continued, but **not where it was predicted**. The structural
`SIG_END` claim survived `<=`, `:=`, `Arity=`, `Unf=`, promoted lists, `-O2`
and `-dppr-cols` 20/5000. It failed on one input, and a DIFFERENT clause of the
same predicate failed on ordinary code.

## Finding 1 — HIGH. `rfind("::")` selected the kind's `::`, not the binder's

`_in_type_position` took the LAST `::` in the segment. With a kind signature
that is the KIND's, so `NOT_SIGNATURE` then inspected the TYPE itself — which
legitimately contains `{`, `}` and `->`. Measured:

    T4.f :: forall {k} (a :: k).
              GHC.Internal.Data.Proxy.Proxy a
              -> GHC.Internal.Prim.Array# [GHC.Internal.Types.Int]
    -> REFUSE module=T4 form=Array# reason=unclassified-stg-form

`Array#` is never applied. GHC prints `forall {k}` for EVERY inferred kind
variable, so this hit ordinary `Proxy`/`Typeable`/`PolyKinds` code, and a
rank-2 type reproduces it through `->` instead.

Fix: `seg.find("::")`. The binder's own `::` starts the region; the RHS `=`
still ends it.

## Finding 2 — HIGH. `SIG_END` matched inside a type-level string literal

The structural claim was that an RHS `=` is whitespace-delimited and other
`=`s are not. A `Symbol` literal satisfies the same shape:

    B2.f :: GHC.Internal.Data.Proxy.Proxy "a = b"
              -> GHC.Internal.Prim.Array# [GHC.Internal.Types.Int]
    -> REFUSE module=B2 form=Array#

Review 6 NAMED this case ("a Symbol literal containing `=` reproduces it
independently") and then shipped a rule that it defeats.

Fix: blank string literals, length-preserving, BEFORE the rules run. A lexer
step rather than another exception bolted onto the pattern — which is what all
six previous repairs did.

## Finding 3 — HIGH. The finding-2 repair fixed the producer and broke the consumers

`patches/ghc/corpus/Makefile` still passed `--header "Initial STG:"` on six of
seven `counts` invocations against dumps that are now
`GHC-JVM-ADAPTER-STG:`, so `make check` could not complete. Worse, C5Unar's
`SUM_CON_LEFT/RIGHT/TUPLE_PAT` needles pointed at the POST-unarise dump where
they are absent BY CONSTRUCTION — that absence is the AC8 property — so the
target asserted `min=1` on something guaranteed to be 0.

`compare-c5` used the post-unarise dump as PRE and omitted the now-mandatory
`--witness`.

Fixed: phase-appropriate needles (`SUM_CON*` on `*-stg-initial.txt`), the
adapter header elsewhere, and `compare-c5` rewritten as the AC8 comparison with
its witness. `make -C patches/ghc/corpus check` now exits 0.

**Reproducibility, the underlying question:** the reviewer independently
re-ran the `%-stg.txt` rule into a scratch dir for three modules and got
byte-identical output, matching the supervisor's own 7/7 + 7/7 check.

## Finding 4 — LOW. Pre-banner text still reached the bundle digest

`refuse.classify_module` was fixed to start at the banner; `bundle.body_digest`
was not, so the digest covered compiler diagnostics. Latent — every warning
reproducible today lands before the banner and the committed dumps have no
pre-banner text — but a digest that can move because of an unrelated warning is
not a digest of the STG. Fixed. Bundle hash moves to `2abbdb8d`.

## Finding 5 — LOW. AC-STATUS stale numbers

"10 arms" against 12; AC4 hashes stale; "62 unit tests" against 66; AC10's row
still said "2nd review closed". All corrected.

## Fail-open: the reviewer could not break it

Every STG binding prints ` = ` between signature and body and the region always
terminates there. Probed with real output: `-O2`, `-dppr-cols` 20/200/5000,
`__ffi_static_ccall_unsafe main:strlen ::` inside nested `case`, unboxed-tuple
returns, local `::`. C7Reject REFUSEs in all of them. The `find` fix only
widens the region backwards into the type; the RHS `=` still ends it.

Harness at review time: arms 12/12, `ac4_rerun` 3 paths one hash with the
control moving it, `ac8_rerun` PASS with witness bound in both phases,
`verify-overlay` OK.
