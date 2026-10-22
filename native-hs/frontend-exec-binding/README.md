# Frontend executable dependencies

`SourceToJar` binds the recorded Clang invocation and its interpreter chain.
For the current pinned Nix wrapper it also binds four literal executable
dependencies: response-file creation (`mktemp`), cleanup (`rm`), the underlying
Clang from `nix-support/orig-cc`, and `expand-response-params` from the wrapper's
existing `nix-support/utils.bash`.

The adapter recognizes those call sites, requires their store roots to be in
the installed runtime-read record, and validates each invocation, canonical
target and interpreter before staging the existing frontend sandbox. It does
not grant executable directories or change writes, network access, environment,
resource limits or the generic policy renderer. Other wrapper shapes refuse.
This remains support for the current pinned profile, not arbitrary Nix wrappers.

The failing-first evidence is the 2026-10-23 installed native Hello attempt:
Clang's wrapper failed at line 275 with `mktemp: Operation not permitted`.
The compiler installation passed, but no JAR was produced. The original logs
remain under the owned `jvm-ghc-native-current-acceptance-cont1-20261022` run;
its immutable cleanup and failed assertion must remain part of the record.

Focused maintained checks use the existing target:

```sh
nix develop -c make native-frontend-exec-binding-check-build
```

Run the resulting `frontend-exec-binding-check` binary under the project's
bounded checker route. Its original 14 chain controls remain, with 37 new pure
wrapper controls. They cover literal dependencies, missing/duplicate sites,
metadata mismatches, paired cleanup, unrecorded roots, path injection and the
exact text-size boundary. No test launches a child.

Status at preparation: source reviewed and Make dry-run checked; Haskell
compilation, all 51 controls, actual sandbox enforcement, rebuilt compiler,
fresh external Hello and copied-JAR execution are **UNRUN** for this delta.
The existing Hello regression and independent expectations are unchanged.
Muse retains integration ownership; this source delivery does not change the
already qualified compiler binary or reopen the closed acceptance window.
