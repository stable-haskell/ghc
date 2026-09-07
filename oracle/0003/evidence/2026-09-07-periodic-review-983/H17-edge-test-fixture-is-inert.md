<!-- SPDX-License-Identifier: Apache-2.0 -->
# H17 — the edge test's fixture is inert, but the test is NOT vacuous

Reported by review 983's validator reviewer as a test that "does not close the
vacuity it names". **Measured, the claim needs narrowing**, and the narrowing is
the finding.

## What is true: the appended fixture contributes nothing

`test_non_corpus_qualified_name_is_not_an_edge` appends
`GHC.Internal.unpack` to C1Prim's dump, then asserts over `edges.items()`.
Measured:

```
edges WITH the poison line     {'C6Xmod': {'C1Prim', 'C2Data'}}
edges WITHOUT it               {'C6Xmod': {'C1Prim', 'C2Data'}}    identical
'C1Prim' is a key at all       False
```

C1Prim never becomes a key, so the assertion inspects only C6Xmod's
destinations and never touches the appended line. The test passes identically
with the poison deleted.

A positive control confirms the mechanism is live and the fixture simply misses
it: appending a **corpus-qualified** call instead yields
`{'C1Prim': {'C2Data'}, 'C6Xmod': {...}}`.

## What is NOT true: it is not vacuous

Against the real defect — removing `and other in identity.MODULES` from
`module_edges` — **both** the old test and my new one fail:

```
FAIL: test_non_corpus_qualified_name_is_not_an_edge
FAIL: test_a_NON_CORPUS_call_reaches_the_assertion_at_all
```

The old test does catch the filter's removal, because **C6Xmod's own dump**
contains non-corpus qualified names that become edges once the filter is gone.
So its protection is real; it just does not come from the fixture the test
builds.

The accurate statement is that the test is **mislabelled, not vacuous**: it
demonstrates the property using incidental corpus content rather than the
fixture it constructs for the purpose, and a reader would reasonably conclude
the appended line is what proves it.

## What was added

`test_a_NON_CORPUS_call_reaches_the_assertion_at_all` asserts over the **union**
of every destination, so a stray edge from any source is seen, and pairs it with
a positive control that an appended corpus-qualified call **does** create the
edge — without which a union over an empty mapping would also pass.

## Note on reviewing agent reports

This is the second finding in this review where the reported severity did not
survive measurement (H16 was the first: one half reproduced, one half not).
Both agents were useful and both were partly wrong, which is the reason the
standing rule requires re-deriving the load-bearing part rather than repeating
it.
