# Risk register

| ID | Risk | Impact | Detection/gate | Mitigation |
|---|---|---|---|---|
| R-001 | GHC seam drifts or leaks internals | Backend tied to one revision | Goal 0002 adapter boundary audit | Versioned JSTG and per-release adapters |
| R-002 | Cmm assumptions enter JSTG | Misdesign/miscompile | Schema/source import checks | Reject Cmm/native fields; ADR required |
| R-003 | Java stack contains unique semantic state | Async/stack capture wrong | Goal 0001/0007/0008 adversarial tests | Explicit frames and bounce invariant |
| R-004 | Direct calls recurse into host overflow | Crash/wrong StackOverflow | Depth-fuel stress | Bounded regions and loops |
| R-005 | Black-hole race wedges fibers | Deadlock | State-machine/race stress | VarHandle protocol and waiter tests |
| R-006 | Async exception replays unsafe effects | Observable semantic bug | `noDuplicate#` oracle suite | Explicit update frames and delivery at bounce |
| R-007 | CAF implemented by class init | Sticky failure/order deadlock | CAF fault tests | RTS CAF cells only |
| R-008 | HRP cannot model ephemerons | Weak semantics wrong/leak | Goal 0001 hard gate | Managed subheap/custom JVM/guest heap ADR alternatives |
| R-009 | HRP misses roots in native/Java frames | Premature clearing | Safepoint/root registration tests | Controlled closure API and foreign frames |
| R-010 | HRP pauses are prohibitive | Unusable runtime | Goal 0012 measurement | Trigger/descriptor optimization or scoped alternatives |
| R-011 | Admin strong refs create unbounded retention | Memory leak | Retention metrics/stress | Pass triggers and release state machine |
| R-012 | Deadlock detection false positives | Live program killed | Reachability cycle corpus | Independent reference model |
| R-013 | JMM ordering incorrect | Rare races | jcstress/litmus and code audit | Field-level order table |
| R-014 | Loom/interrupt semantics substituted | Async mismatch | Forbidden API/static review | RTS fibers and scheduler protocol |
| R-015 | Method/constant-pool limit | Verify/emit failure | Adversarial generated corpus | Deterministic splitting/sharding |
| R-016 | Metaspace/classloader leak | Long-running compiler/TH failure | soak tests/JFR | Module grouping, classloader lifecycle |
| R-017 | TH worker leaks state/credentials | Security/nondeterminism | isolation/cleanup tests | Fresh/controlled workers and sanitized env |
| R-018 | FFI pointer/callback lifetime error | Native crash/UAF | negative ABI tests | owner scopes/root registration |
| R-019 | Native package supply chain compromised | Code execution | hashes/licenses/manifests | Nix-pinned official sources |
| R-020 | `hsc2hs`/C layout mismatch | Silent FFI corruption | C ABI oracle | target-profile generators/tests |
| R-021 | Oracle normalizer hides divergence | False support claim | protected normalizer tests | ownership separation and raw record retention |
| R-022 | Agents edit shared contracts concurrently | Inconsistent ABI | leases/CI validation | coordinator ownership and max concurrency |
| R-023 | Agent prompt injection/scope drift | Security/wrong changes | task/report audit | external text treated as data |
| R-024 | Runaway builds/fuzz/agents | Host disruption | resource supervisor | hard caps and one retry |
| R-025 | Performance optimization weakens semantics | Miscompile | differential test per optimization | correctness-first gates and rollback |
| R-026 | Package overlay becomes an unbounded fork | Maintenance failure | Goal 0016 metrics | minimize patches, upstream, classify FFI |
| R-027 | Version treadmill repeats Eta failure mode | Project stagnation | Goal 0019 adapter drill | stable JSTG, LTS profile, automated diff inventory |
| R-028 | Unsupported native RTS code silently compiles | Runtime corruption | package/source scanner | fail-closed diagnostics/classification |
| R-029 | Host GC behavior assumed stable | Version-specific failure | multi-GC/profile tests | no semantic dependence on GC timing |
| R-030 | JVM/JDK updates alter bytecode/FFM/JMM behavior | Regression | pinned profiles and upgrade goals | qualification before version bump |
