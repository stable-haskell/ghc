<!-- SPDX-License-Identifier: Apache-2.0 -->
# The seven MEDIUMs: what is being fixed, what is not, and why

The security-axis review returned seven MEDIUMs. None blocks AC10, which
asks only about critical and high findings. Recording a decision on each
anyway, because the way a MEDIUM hurts a project is not by being wrong — it
is by being forgotten, and then rediscovered as a HIGH two goals later.

Four are being fixed now (M2, M3, M5, M7). Three are not, and each of those
needs a reason better than "it is only a MEDIUM".

## Being fixed now

**M2 — `Admitted` is a forgeable token whose docstring denies it.** A
`lower_admitted` call with a hand-built `Admitted` lowers text that `admit()`
refuses with R1.2. The sibling bypass is declared; this one is not, and the
docstring asserts its impossibility. Either the claim becomes true or the
sentence goes.

**M3 — the export check consults `export` records and never `status`.**
`C7Reject.inspect` lowers despite its module carrying a REFUSE status,
blocked today only by an independent form denial inside `lower()`. An
enumerated set standing in for the property it names.

**M5 — a `continue` target is never checked against the members emitted.**
An unknown target produces a class that verifies and dies at execution with
`NoSuchMethodError`. The only validation today is whatever the JDK happens
to enforce, which is not a check this kernel owns.

**M7 — `indexOf('.') >= 0` standing in for "is a double".** `1e5##`
classifies as `Double#`, stores as `1e5#`, and kills the emitter with a
`NumberFormatException` surfaced as an opaque `Refusal`. Two classifiers for
one concept.

## Not being fixed in Goal 0004

**M1 — the two verification arms have no control that distinguishes them.**
Removing `Loader.check`'s `cf.verify` leaves the suite green, because
`PlantBadVerify` puts its bad `ireturn` in `<clinit>`, so the clinit gate
catches what the verifier no longer does. Measured: `refused=verify-error`
unmutated, `refused=clinit` mutated, and the test asserts neither.

Deferred, not dismissed. The correct fix is a second plant whose bad method
is *not* `<clinit>`, so each arm has a control only it can satisfy. That is
test-only work and cheap, but it lands in `backend/tests/` and
`backend/runtime/`, both of which are leased to in-flight repairs; doing it
now would collide. **It is the first item of the next repair round.**

What is genuinely at risk is narrow: HotSpot backstops execution, so no
unverified code runs. The loss is AC3's stated typed `Loader.Unverified`
degrading to an uncaught `VerifyError`. Real, but a diagnostic-quality
regression, not an escape.

**M4 — the Python/Java block encoding is unescaped.** A newline inside a
`Case` alt tag injects a second block and the emitter produces an extra
method that `emit_class`'s returned member list does not mention. Nothing
binds the reported members to the emitted ones.

Not fixed here, and the reason is a real bound rather than a shrug: no
bundle-derived value reaches an alt tag or a join label. Tags come from
R4.1's admitted literal forms and labels are minted by `lower()`. Reaching
this needs a hand-built IR carrying a newline, which is deliberate
construction. **BOUND, and it should be re-graded the moment any
bundle-derived text reaches a tag or a label** — the reviewer's own note
that `inspect_sizes` and the member list can disagree is the more durable
finding, and it is what makes M2's `methods_count` check worth re-examining.

**M6 — `Loader` is a per-class door, not a classloader door.** It overrides
neither `findClass` nor `loadClass`, so anything a checked class *references*
is resolved by the parent loader with no `check`. Demonstrated: a class
reached transitively from a checked, clinit-free class ran its `<clinit>`
CAF and was never seen by `Loader.check`.

This is the one that matters beyond Goal 0004. It is latent only because the
emitter currently references nothing but `Bank`, `I` and `D`. The naming
design is class-per-module and the corpus already contains
`ref C6Xmod C1Prim.addPrim`, so **cross-module calls are the next thing Goal
0005 builds, and they are exactly what makes this live.**

Fixing it means overriding `findClass`/`loadClass` and deciding what a
checked classloader does with a parent-loader class — a design question about
the loading boundary, not a local bug, and it belongs with the goal that
introduces the calls. **Recorded as a Goal 0005 entry condition: cross-module
emission must not land before the loader guards the loader.** A reviewer
noted a literal reading of freeze §2 grades an undeclared gap HIGH; it is
graded MEDIUM here because making it live requires two emitter changes that
do not exist yet, and that judgement is recorded so it can be disputed.

## The pattern worth naming

Of the seven, five are one defect: an enumerated set, a keyword, a substring,
or a docstring standing in for the property it names. M2 (a docstring for a
check), M3 (an export list for admissibility), M5 (the JDK's legality rules
for the kernel's own), M7 (a substring for a type), and M1 (one plant for two
independent arms).

That is thirteen instances of this class in Goal 0004 alone. The instruments
that catch it are not more tests — several of these shipped *with* tests —
but mutation controls: change the thing the check names and see whether
anything reddens. Every fix in this goal now carries one.
