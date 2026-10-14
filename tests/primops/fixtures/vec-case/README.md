# vec-case fixtures: VEC case-dispatch admission discriminators

Each file is one synthetic module (`MVecCase`) whose `vc` binding cases over
a vector-typed scrutinee. `VecCaseCheck` (jvm/compiler/test) admits every
bind and asserts the verdict pinned by the file name. Outside the s2b
fixture scan on purpose: these pin Admission behavior, not emitter bytes.

Refuse (prim/alg over a known vector must refuse per binding, because prim
would word-load a REF slot and alg would checkcast a VecCarrier to Con):

- Direct: prim/alg over a direct `indexInt32X4Array#` result.
- Local: prim/alg over a zero-arg use of a let-bound vector.
- Tick: prim/alg over a tick-wrapped vector op. Ticks are unsupported
  today, so these refuse at the ticks gate; the TickE recursion in
  `knownVecScrutinee` is forward defense that takes over with the vector
  diagnostic if ticks ever wire (fail-loud re-pin, not silent).
- LetWrap: prim/alg over a let-wrapped vector op.
- Callee: prim/alg over a saturated call of a vector-returning callee
  (`mkVec` itself must admit).
- VecBinder: prim/alg with a VEC-typed case binder over a scalar op.
- LiftedBinder: prim/alg with a LIFTED binder over a vector op; the
  producer/binder mismatch stays loud at Admission instead of reaching
  Codegen's authoritative-lifted ENTER.

Admit (preserved positives):

- PolyDirect/PolyLocal, MultiDirect/MultiLocal over vector scrutinees;
  multi binds the vector through a `MkSolo#` data alternative.
- PrimScalar: prim over a scalar op (no false positive).
