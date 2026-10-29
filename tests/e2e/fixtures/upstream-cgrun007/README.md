# Pinned upstream cgrun007

This fixture preserves GHC testsuite case `cgrun007` from revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`:

```python
test('cgrun007', normal, compile_and_run, [''])
```

The upstream source, stdout golden, complete `all.T`, GHC license, and actual
pinned O0 `Main.jstg.json` capture are retained. The maintained official
adapter supplies `-O0` and selects the normal way.

The source defines `Tree a = Leaf a | Branch (Tree a) (Tree a)`, constructs a
closed tree in `main_sat`, and prints `height our_tree`. The captured
`height` closure is a recursive one-argument function over `Tree`: `Leaf`
returns a boxed source `I# 1`; `Branch` creates two lazy recursive-call
thunks and computes `1 + max (...) (...)`. The tree constructor let-chain has
17 singleton source bindings. These facts are tied to the checked-in capture,
not synthesized from the expected output.

The first actual native envelope probe declined with
`envelope recursive group is outside the producer scope`. It did not produce
a JAR or start runtime. The focused source-plan checks describe admitted
source structure only; they do not claim that recursion is runnable until the
actual installed compiler acceptance passes.
