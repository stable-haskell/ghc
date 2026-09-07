<!-- SPDX-License-Identifier: Apache-2.0 -->
# JVM-axis adversarial review — findings and governor disposition

Read-only review of `40f00f54` on the axis Goal 0004's decomposition assigns
to the reviewer: classfile, verifier, classloader, metaspace, deterministic
naming. A separate security review of trust boundaries ran concurrently and
is recorded separately.

**Reviewer:** grok 4.6 (xhigh), read-only, in its own scratch directory.
Routed here rather than to Fable because this is a slice review on a
mechanical axis, not a goal-completion or gate-relaxing decision.

**Result: 2 HIGH, 2 MEDIUM, 0 LOW, 5 BOUND.**

## HIGH-1 — a case-fold collision silently swaps compiled code

`backend/naming/names.py:40,134`; packaging at `backend/emit/emit.py:152-154`.

`Xml.render` and `XML.render` mint two distinct JVM class names. Written
under `classfile_dir` through `joinpath(*binary.split("."))`, they resolve to
**one inode** on a case-insensitive volume — APFS by default here, and NTFS.
Reproduced independently by the governor:

```
distinct JVM names: True
same file on this volume: True
after writing A then B, A's path contains: b'CLASS-B'
.class files on disk for two distinct classes: 1
```

Loading `Xml.render` executes `XML.render`'s bytecode, with no diagnostic.
`Xml` and `XML` are both legal Haskell module names, so no adversary is
needed — which is what makes this HIGH rather than BOUND. `names.py`
declares an uncovered *length* bound; it declares nothing about case.

`test_names.SAMPLE` compares 11 names for string equality and contains no
case pair. The encoding itself is injective as JVM strings — the reviewer
brute-forced all occ of length ≤2, 3498 strings, 0 collisions. The collision
is not in the encoding; it is in the filesystem the encoding is written to,
which no instrument was looking at.

## HIGH-2 — `methods_count` is a `u2` and nothing bounds it

`backend/split/plan.py:50-52,284-340`; `backend/emit/Emit.java:364-404`.

`check_plan` bounds method code, constant pool, and the 8000-byte split.
The class-level method table is bounded by none of them. `emit_class` of
65536 one-op bindings raises no typed `Refusal`; the Class-File API throws or
writes a class with `methods_count` past `u2`. The overflow is a crash or an
illegal file, not a gate. The module-size instrument is `range(40)`.

Class-per-module is the intended layout, so a large real module plus its
shards reaches this without hostility. `plan.py:26-28` declares class-level
pool renaming out of scope; it does not declare `methods_count`.

## Governor disposition

Both fixes are **refusals**, not capability.

For HIGH-1 the reviewer proposed escaping `A-Z` in the module component to
make names injective under case-fold. Rejected. That churns every existing
name, contradicts the frozen scheme in
`GOAL-0004-NAMING-AND-LINK-MANIFEST.md`, and forces a matching change in
`Loader.identityOf` — a large blast radius for a case that should simply be
refused. The link manifest already refuses `duplicate` and `missing`, and a
case-fold collision is a duplicate in the one namespace that matters at
write time. Refusing there preserves the frozen scheme, changes no name, and
fails closed, which is the posture this project already takes for `Float#`,
`Word#`, and every `requires=` feature.

The cost is stated plainly: a bundle containing both `Xml` and `XML` is
refused rather than compiled. Supporting it is a later goal's work.

## Examined and found clean

CASE merged frames; live join stack maps and parallel-move jump locals; the
`escape`/`$s` delimiter against shard 10 vs occ `foo0`; `Loader.define` as
the only `defineClass`; library verification and HotSpot agreeing on both
planted classes; soak reclamation under a disposable-copy mutation; and no
`<clinit>` on any emitted or runtime skeleton class — `Emit` produces
*absent*, static `SLOTS` is a `ConstantValue`, superclass is `Object`, zero
interfaces, no nest host, no `indy`/`condy` bootstrap. A planted `<clinit>`
CAF was refused on both the `--bytes` and classpath paths.

## Not covered — stated because an unstated scope is itself a defect

HotSpot vs `ClassFile.verify` agreement on shapes other than the two planted
ones (N=2; a bound of ~3/2 is meaningless and no equivalence is claimed); an
actual 65536-method emit (too large to run — the finding is the missing
check, not an observed crash); Windows case-fold, only this APFS volume;
`goto_w` and handler-rich methods the emitter does not produce; metaspace
via MXBean, SoftRefs, and parent-loader classes; and security/sandboxing,
which was out of this remit.

`System.gc` is a hint, not a guarantee, and the soak's N=20 bounds a leak
rate at ~3/20.
