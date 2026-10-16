# compact-graph fixtures (Goal 0028 slice)

`CompactGraph.hs` is a Leaf/Pair program covering the compact-region graph
copy shapes: evaluated sharing (`sharingRoot`), nonsharing
(`nonSharingRoot`), a static scalar (`staticScalar`), and a
pointer-bearing static cycle (`cycPair`, with the bounded `bounded`
observer so it stays printable).

## Typecheck (this slice)

Exact pinned-GHC typecheck command, run from the repository root:

```sh
/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc \
  -fno-code -Wall \
  -outputdir /tmp/compact-graph-hi \
  tests/primops/fixtures/compact-graph/CompactGraph.hs
```

Expected: exit 0, no output (warnings are failures here). Interface
outputs go to `/tmp/compact-graph-hi`, never into the repo.

## Queued behind the heavy lease

Execution of this program (running it natively and comparing evaluated
output/sharing behavior against the JVM compact copy) is NOT part of this
slice: it queues behind the single heavy lease. No oracle file is
weakened or touched here.
