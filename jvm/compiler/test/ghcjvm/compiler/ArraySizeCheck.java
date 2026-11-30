// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.HsArray;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Focused W2-R2 array-size checks plus the copy continuation: {@code
 * sizeofArray#}, {@code sizeofMutableArray#}, {@code sizeofSmallArray#},
 * {@code sizeofSmallMutableArray#} (each {@code 1|1 [UNLIFTED]->[INT]})
 * and {@code getSizeofSmallMutableArray#} ({@code 2|2
 * [UNLIFTED,VOID]->[VOID,INT]}), each emitted, classfile-verified, and
 * executed against the {@link HsArray} logical length; plus {@code
 * copyArray#} / {@code copySmallArray#} (each {@code 6|1
 * [UNLIFTED,INT,UNLIFTED,INT,INT,VOID]->[VOID]}), each emitted,
 * classfile-verified, and executed against {@link HsArray#copyTo}; plus
 * {@code shrinkSmallMutableArray#} ({@code 3|1
 * [UNLIFTED,INT,VOID]->[VOID]}), emitted, classfile-verified, and executed
 * against {@link HsArray#shrink} with shrink-then-length legs.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp}: {@code
 * SizeofArrayOp}, {@code SizeofMutableArrayOp}, {@code SizeofSmallArrayOp},
 * {@code SizeofSmallMutableArrayOp}, {@code GetSizeofSmallMutableArrayOp}):
 * total NoEffect queries returning the number of elements. All four array
 * types share the {@code HsArray} carrier, so one emitter serves all five
 * rows; the getSizeof {@code State#} positions are zero-width and elided
 * from the emitter slot arrays (shape precedent: {@code
 * getSizeofMutableByteArray#} shares the sizeof emitter body in {@code
 * ByteArrayFamily}).
 *
 * <p>Pinned copy semantics ({@code CopyArrayOp} lines 1621-1634, {@code
 * CopySmallArrayOp}): frozen source, offsets, mutable dest, count, {@code
 * State#}; both ranges must be contained (unchecked natively) and the two
 * arrays must not be the same array in different states (unchecked
 * natively; kept outside claims here). The 6-arg/state-only shape maps
 * directly onto the existing {@code copyMutable} emitter body ({@code
 * HsArray.copyTo}, which already documents {@code copyArray#} and supplies
 * memmove overlap semantics). No new helper, SPI, lanes, or ordering.
 *
 * <p>Pinned shrink semantics ({@code ShrinkSmallMutableArrayOp_Char}):
 * shrink to the new size; the new size must be less than or equal to the
 * current size as reported by {@code getSizeofSmallMutableArray#} (can
 * fail on the {@code newSize <= oldSize} requirement). {@link
 * HsArray#shrink} is the direct carrier: logical length moves down only,
 * grow/negative refuse with {@code IndexOutOfBoundsException} (R-11), and
 * the dropped tail is nulled through capacity.
 *
 * <p>Modes (exact; anything else prints usage to stderr and exits 2):
 * direct family-emitter emit/verify/run (default); {@code --registered}
 * proves the five size plus two copy plus one shrink registered Spec
 * shapes and admission (positive plus wrong arity, wrong result count,
 * and wrong representation refusals) and runs the suites through the
 * registered emitters. {@code --registered} fails until the coordinator
 * wires the Spec rows (failing-first red: admission refuses the unknown
 * names).
 */
public final class ArraySizeCheck {
  private ArraySizeCheck() {}

  private record SizeOp(String name, int arity, int results,
      List<Rep> argReps, List<Rep> resultReps) {}

  private static final ArrayFamily FAMILY = new ArrayFamily();

  private static final List<SizeOp> OPS = List.of(
      new SizeOp("sizeofArray#", 1, 1,
          List.of(Rep.UNLIFTED), List.of(Rep.INT)),
      new SizeOp("sizeofMutableArray#", 1, 1,
          List.of(Rep.UNLIFTED), List.of(Rep.INT)),
      new SizeOp("sizeofSmallArray#", 1, 1,
          List.of(Rep.UNLIFTED), List.of(Rep.INT)),
      new SizeOp("sizeofSmallMutableArray#", 1, 1,
          List.of(Rep.UNLIFTED), List.of(Rep.INT)),
      new SizeOp("getSizeofSmallMutableArray#", 2, 2,
          List.of(Rep.UNLIFTED, Rep.VOID), List.of(Rep.VOID, Rep.INT)));

  /** Frozen-source copies (W2-R2 continuation): 6|1 state-only, HsArray carrier. */
  private static final List<SizeOp> COPY_OPS = List.of(
      new SizeOp("copyArray#", 6, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)),
      new SizeOp("copySmallArray#", 6, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)));

  /** Small-array shrink (W2-SHRINK): 3|1 state-only, HsArray carrier. */
  private static final List<SizeOp> SHRINK_OPS = List.of(
      new SizeOp("shrinkSmallMutableArray#", 3, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)));

  /** 0/1/n lengths: empty, singleton, small, and block sizes. */
  private static final int[] LENGTHS = {0, 1, 2, 3, 7, 100, 1024};

  /**
   * The 24 pre-existing rows: the original 18 plus the 6 Luna arrayview
   * rows (cloneArray#, cloneSmallArray#, thawArray#, thawSmallArray#,
   * unsafeThawArray#, unsafeThawSmallArray#); W2-R2 size adds 5, the copy
   * continuation adds 2, and the shrink slice adds 1.
   */
  private static final List<String> PRE_EXISTING = List.of(
      "newArray#", "writeArray#", "readArray#",
      "newSmallArray#", "writeSmallArray#", "readSmallArray#",
      "unsafeFreezeArray#", "unsafeFreezeSmallArray#",
      "freezeArray#", "freezeSmallArray#",
      "copyMutableArray#", "copySmallMutableArray#",
      "cloneMutableArray#", "cloneSmallMutableArray#",
      "cloneArray#", "cloneSmallArray#",
      "thawArray#", "thawSmallArray#",
      "unsafeThawArray#", "unsafeThawSmallArray#",
      "casArray#", "casSmallArray#",
      "indexArray#", "indexSmallArray#");

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  private static Primops.Emitter emitterOf(String name, boolean integrated) {
    if (integrated) {
      return Primops.spec(name).emitter();
    }
    Primops.Emitter emitter = FAMILY.emitters().get(name);
    require(emitter != null, "missing family emitter: " + name);
    return emitter;
  }

  /** Emit one query, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitQuery(
      String name, Primops.Emitter emitter, int resultSlot) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArraySizeStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ConstantDescs.CD_long, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0}, new int[] {resultSlot});
          cb.lload(resultSlot);
          cb.lreturn();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, Object.class));
  }

  private static int checkLength(
      MethodHandle query, String tag, HsArray arr, int want) throws Throwable {
    long got = (long) query.invokeExact((Object) arr);
    require(got == want, tag + " want " + want + " got " + got);
    return 1;
  }

  private static int suite(SizeOp op, boolean integrated) throws Throwable {
    int count = 0;
    // Two result-slot layouts catch hardcoded emitter slots.
    for (int resultSlot : new int[] {1, 3}) {
      MethodHandle query = emitQuery(op.name(), emitterOf(op.name(), integrated), resultSlot);
      String tag = op.name() + "[r" + resultSlot + "]";
      for (int n : LENGTHS) {
        count += checkLength(query, tag, HsArray.newFilled(n, "x"), n);
      }
      // Post-shrink logical length (shrink only moves down; R-11).
      HsArray shrunk = HsArray.newFilled(10, "x");
      shrunk.shrink(3);
      count += checkLength(query, tag + " shrink", shrunk, 3);
      shrunk.shrink(0);
      count += checkLength(query, tag + " shrink", shrunk, 0);
      HsArray edge = HsArray.newFilled(1024, "x");
      edge.shrink(1023);
      count += checkLength(query, tag + " shrink", edge, 1023);
      // Mutable and frozen names query the same closure (MM-8 alias).
      HsArray mut = HsArray.newFilled(5, "x");
      HsArray frozen = mut.unsafeFreeze();
      count += checkLength(query, tag + " frozen", frozen, 5);
      count += checkLength(query, tag + " mutable-alias", mut, 5);
      // Copying freeze/clone paths carry their own logical lengths.
      count += checkLength(
          query, tag + " freezeSlice", HsArray.newFilled(8, "x").freezeSlice(2, 3), 3);
      count += checkLength(
          query, tag + " cloneSlice", HsArray.newFilled(8, "x").cloneSlice(0, 8), 8);
      count += checkLength(
          query, tag + " freezeCopy", HsArray.newFilled(4, "x").freezeCopy(), 4);
      // Invalid-type negative: a non-HsArray carrier must fail the cast.
      for (Object bad : new Object[] {new Object(), "not-an-array"}) {
        boolean refused = false;
        try {
          long dropped = (long) query.invokeExact(bad);
          require(false, tag + " returned " + dropped + " for " + bad.getClass().getName());
        } catch (ClassCastException expected) {
          refused = true;
        }
        require(refused, tag + " accepted " + bad.getClass().getName());
        count++;
      }
    }
    System.out.println("ok " + op.name() + " verified emit/run (" + count + " cases x2 layouts"
        + (integrated ? ", registered" : "") + ")");
    return count;
  }

  /** Emit one frozen-source copy, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitCopy(
      String name, Primops.Emitter emitter, boolean shifted) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArrayCopyStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ConstantDescs.CD_void,
        ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          if (!shifted) {
            // src@0, srcOff@1, dest@3, destOff@4, n@6 (longs take two slots).
            emitter.emit(cb, new int[] {0, 1, 3, 4, 6}, new int[] {});
          } else {
            // Shifted layout catches hardcoded emitter slots.
            cb.aload(0);
            cb.astore(8);
            cb.lload(1);
            cb.lstore(9);
            cb.aload(3);
            cb.astore(11);
            cb.lload(4);
            cb.lstore(12);
            cb.lload(6);
            cb.lstore(14);
            emitter.emit(cb, new int[] {8, 9, 11, 12, 14}, new int[] {});
          }
          cb.return_();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class,
            Object.class, long.class, long.class));
  }

  private static HsArray distinct(int n, String prefix) {
    HsArray a = HsArray.newFilled(n, prefix + "-0");
    for (int i = 0; i < n; i++) {
      a.write(i, prefix + "-" + i);
    }
    return a;
  }

  private static HsArray frozenDistinct(int n, String prefix) {
    return distinct(n, prefix).freezeCopy();
  }

  private static List<Object> snapshot(HsArray a) {
    List<Object> out = new ArrayList<>();
    for (int i = 0; i < a.length(); i++) {
      out.add(a.read(i));
    }
    return out;
  }

  private static int checkCopy(MethodHandle copy, String tag,
      HsArray src, int srcOff, HsArray dest, int destOff, int n) throws Throwable {
    List<Object> srcBefore = snapshot(src);
    List<Object> destBefore = snapshot(dest);
    boolean frozenBefore = src.isFrozen();
    copy.invokeExact((Object) src, (long) srcOff, (Object) dest, (long) destOff, (long) n);
    for (int i = 0; i < n; i++) {
      Object want = srcBefore.get(srcOff + i);
      Object got = dest.read(destOff + i);
      require(got.equals(want), tag + " dest[" + (destOff + i) + "] want " + want + " got " + got);
    }
    for (int i = 0; i < dest.length(); i++) {
      if (i < destOff || i >= destOff + n) {
        require(dest.read(i).equals(destBefore.get(i)),
            tag + " clobbered dest[" + i + "]");
      }
    }
    for (int i = 0; i < src.length(); i++) {
      require(src.read(i).equals(srcBefore.get(i)), tag + " mutated src[" + i + "]");
    }
    require(src.isFrozen() == frozenBefore, tag + " flipped frozen flag");
    return 1;
  }

  private static int checkCopyRefuses(MethodHandle copy, String tag,
      Object src, long srcOff, Object dest, long destOff, long n,
      Class<? extends Throwable> want) throws Throwable {
    try {
      copy.invokeExact(src, srcOff, dest, destOff, n);
    } catch (Throwable t) {
      Throwable c = t;
      while (c.getCause() != null && c.getCause() != c) {
        c = c.getCause();
      }
      require(want.isInstance(t) || want.isInstance(c),
          tag + " want " + want.getSimpleName() + " got " + t);
      return 1;
    }
    require(false, tag + " admitted invalid copy");
    return 0;
  }

  private static int copySuite(SizeOp op, boolean integrated) throws Throwable {
    int count = 0;
    // NOTE: src and dest are always distinct objects (nonalias). The native
    // "must not be the same array in different states" cross-state alias is
    // unchecked UB and stays outside claims (no same-object test here).
    for (boolean shifted : new boolean[] {false, true}) {
      MethodHandle copy = emitCopy(op.name(), emitterOf(op.name(), integrated), shifted);
      String tag = op.name() + (shifted ? "[shifted]" : "[canon]");
      // Valid: full copy from an unsafeFreeze source (MM-8 frozen flag, distinct dest).
      {
        HsArray srcMut = distinct(5, "s");
        HsArray src = srcMut.unsafeFreeze();
        HsArray dest = distinct(5, "d");
        count += checkCopy(copy, tag + " full", src, 0, dest, 0, 5);
      }
      // Valid: slice copy from a frozen defensive copy.
      {
        HsArray src = frozenDistinct(10, "s");
        HsArray dest = distinct(10, "d");
        count += checkCopy(copy, tag + " slice", src, 2, dest, 4, 3);
      }
      // Valid: overlapping-in-spirit nonalias ranges (distinct objects,
      // numerically overlapping windows exercise the same index arithmetic
      // that memmove would handle if aliased; HsArray.copyTo supplies
      // System.arraycopy memmove semantics per its existing contract).
      {
        HsArray src = frozenDistinct(8, "s");
        HsArray dest = distinct(8, "d");
        count += checkCopy(copy, tag + " overlap-fwd", src, 0, dest, 2, 6);
        HsArray dest2 = distinct(8, "d");
        count += checkCopy(copy, tag + " overlap-rev", src, 2, dest2, 0, 6);
      }
      // Valid: zero-length at middle, end, and empty.
      {
        HsArray src = frozenDistinct(3, "s");
        HsArray dest = distinct(3, "d");
        count += checkCopy(copy, tag + " zero-mid", src, 1, dest, 1, 0);
        count += checkCopy(copy, tag + " zero-end", src, 3, dest, 3, 0);
        HsArray emptySrc = HsArray.newFilled(0, "x").freezeCopy();
        HsArray emptyDest = HsArray.newFilled(0, "x");
        count += checkCopy(copy, tag + " zero-empty", emptySrc, 0, emptyDest, 0, 0);
      }
      // Valid: freezeSlice frozen source and a block slice.
      {
        HsArray src = distinct(8, "s").freezeSlice(2, 3);
        require(src.isFrozen(), tag + " freezeSlice not frozen");
        count++;
        HsArray dest = distinct(5, "d");
        count += checkCopy(copy, tag + " freezeSlice", src, 0, dest, 1, 3);
        HsArray bigSrc = frozenDistinct(100, "s");
        HsArray bigDest = distinct(100, "d");
        count += checkCopy(copy, tag + " block", bigSrc, 10, bigDest, 20, 50);
      }
      // Invalid ranges refuse per the existing HsArray.copyTo contract
      // (IndexOutOfBoundsException "copyTo"); verified against the source,
      // never invented.
      count += checkCopyRefuses(copy, tag + " srcOff-neg",
          frozenDistinct(5, "s"), -1L, distinct(5, "d"), 0L, 1L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " destOff-neg",
          frozenDistinct(5, "s"), 0L, distinct(5, "d"), -1L, 1L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " n-neg",
          frozenDistinct(5, "s"), 0L, distinct(5, "d"), 0L, -1L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " src-overrun",
          frozenDistinct(5, "s"), 3L, distinct(5, "d"), 0L, 3L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " dest-overrun",
          frozenDistinct(5, "s"), 0L, distinct(5, "d"), 3L, 3L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " srcOff-past-end",
          frozenDistinct(3, "s"), 4L, distinct(3, "d"), 0L, 0L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " destOff-past-end",
          frozenDistinct(3, "s"), 0L, distinct(3, "d"), 4L, 0L,
          IndexOutOfBoundsException.class);
      count += checkCopyRefuses(copy, tag + " empty-overrun",
          HsArray.newFilled(0, "x").freezeCopy(), 0L, HsArray.newFilled(0, "x"), 0L, 1L,
          IndexOutOfBoundsException.class);
      // Out-of-int lane values fault via Math.toIntExact (AR-7/AS-6).
      count += checkCopyRefuses(copy, tag + " srcOff-ooi",
          frozenDistinct(5, "s"), 4294967299L, distinct(5, "d"), 0L, 1L,
          ArithmeticException.class);
      count += checkCopyRefuses(copy, tag + " destOff-ooi",
          frozenDistinct(5, "s"), 0L, distinct(5, "d"), (1L << 32) + 1L, 1L,
          ArithmeticException.class);
      count += checkCopyRefuses(copy, tag + " n-ooi",
          frozenDistinct(5, "s"), 0L, distinct(5, "d"), 0L, Long.MAX_VALUE,
          ArithmeticException.class);
      count += checkCopyRefuses(copy, tag + " srcOff-min",
          frozenDistinct(5, "s"), Long.MIN_VALUE, distinct(5, "d"), 0L, 1L,
          ArithmeticException.class);
      // Invalid-type negatives: non-HsArray carriers must fail the cast.
      count += checkCopyRefuses(copy, tag + " bad-src",
          new Object(), 0L, distinct(3, "d"), 0L, 0L, ClassCastException.class);
      count += checkCopyRefuses(copy, tag + " bad-dest",
          frozenDistinct(3, "s"), 0L, "not-an-array", 0L, 0L, ClassCastException.class);
      count += checkCopyRefuses(copy, tag + " bad-both",
          new Object(), 0L, "not-an-array", 0L, 0L, ClassCastException.class);
    }
    System.out.println("ok " + op.name() + " verified emit/run (" + count + " cases x2 layouts"
        + (integrated ? ", registered" : "") + ")");
    return count;
  }

  /** Emit one small-array shrink, verify the class, then invoke it through the JVM. */
  private static MethodHandle emitShrink(
      String name, Primops.Emitter emitter, boolean shifted) throws Throwable {
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.ArrayShrinkStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          if (!shifted) {
            // arr@0, n@1 (long takes two slots).
            emitter.emit(cb, new int[] {0, 1}, new int[] {});
          } else {
            // Shifted layout catches hardcoded emitter slots.
            cb.aload(0);
            cb.astore(4);
            cb.lload(1);
            cb.lstore(5);
            emitter.emit(cb, new int[] {4, 5}, new int[] {});
          }
          cb.return_();
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(void.class, Object.class, long.class));
  }

  private static int checkShrink(
      MethodHandle shrink, String tag, int start, int newLen) throws Throwable {
    HsArray arr = distinct(start, "s");
    int cap = arr.capacity();
    List<Object> before = snapshot(arr);
    shrink.invokeExact((Object) arr, (long) newLen);
    require(arr.length() == newLen,
        tag + " length want " + newLen + " got " + arr.length());
    require(arr.capacity() == cap,
        tag + " capacity moved " + cap + " -> " + arr.capacity());
    for (int i = 0; i < newLen; i++) {
      require(arr.read(i).equals(before.get(i)), tag + " clobbered kept[" + i + "]");
    }
    return 1;
  }

  private static int checkShrinkRefuses(MethodHandle shrink, String tag,
      Object arr, long newLen, int keepLen, Class<? extends Throwable> want)
      throws Throwable {
    try {
      shrink.invokeExact(arr, newLen);
    } catch (Throwable t) {
      Throwable c = t;
      while (c.getCause() != null && c.getCause() != c) {
        c = c.getCause();
      }
      require(want.isInstance(t) || want.isInstance(c),
          tag + " want " + want.getSimpleName() + " got " + t);
      if (arr instanceof HsArray kept) {
        require(kept.length() == keepLen,
            tag + " moved length " + keepLen + " -> " + kept.length());
      }
      return 1;
    }
    require(false, tag + " admitted invalid shrink");
    return 0;
  }

  private static int shrinkSuite(SizeOp op, boolean integrated) throws Throwable {
    int count = 0;
    for (boolean shifted : new boolean[] {false, true}) {
      MethodHandle shrink = emitShrink(op.name(), emitterOf(op.name(), integrated), shifted);
      String tag = op.name() + (shifted ? "[shifted]" : "[canon]");
      // Valid: corpus shrink-then-length legs (1024->1023 edge, 10->3, 1->0).
      count += checkShrink(shrink, tag + " edge", 1024, 1023);
      count += checkShrink(shrink, tag + " mid", 10, 3);
      count += checkShrink(shrink, tag + " to-empty", 1, 0);
      // Valid: chained shrink on one closure (10->3->0).
      {
        HsArray arr = distinct(10, "c");
        shrink.invokeExact((Object) arr, 3L);
        require(arr.length() == 3, tag + " chain first got " + arr.length());
        count++;
        shrink.invokeExact((Object) arr, 0L);
        require(arr.length() == 0, tag + " chain second got " + arr.length());
        count++;
      }
      // Valid: shrink to the current size is a no-op (newSize <= oldSize).
      for (int n : LENGTHS) {
        count += checkShrink(shrink, tag + " noop-" + n, n, n);
      }
      // Invalid: shrink-up refuses per the existing HsArray contract
      // (IndexOutOfBoundsException "shrink"); verified against the source,
      // never invented.
      count += checkShrinkRefuses(shrink, tag + " up-by-one",
          distinct(3, "u"), 4L, 3, IndexOutOfBoundsException.class);
      count += checkShrinkRefuses(shrink, tag + " up-from-empty",
          HsArray.newFilled(0, "x"), 1L, 0, IndexOutOfBoundsException.class);
      count += checkShrinkRefuses(shrink, tag + " up-block",
          distinct(10, "u"), 11L, 10, IndexOutOfBoundsException.class);
      // Invalid: negative sizes refuse the same way (HsArray bounds check).
      count += checkShrinkRefuses(shrink, tag + " neg",
          distinct(5, "n"), -1L, 5, IndexOutOfBoundsException.class);
      count += checkShrinkRefuses(shrink, tag + " neg-empty",
          HsArray.newFilled(0, "x"), -1L, 0, IndexOutOfBoundsException.class);
      count += checkShrinkRefuses(shrink, tag + " neg-min-int",
          distinct(5, "n"), (long) Integer.MIN_VALUE, 5,
          IndexOutOfBoundsException.class);
      // Out-of-int lane values fault via Math.toIntExact (AR-7/AS-6).
      count += checkShrinkRefuses(shrink, tag + " n-ooi",
          distinct(5, "n"), 4294967299L, 5, ArithmeticException.class);
      count += checkShrinkRefuses(shrink, tag + " n-min",
          distinct(5, "n"), Long.MIN_VALUE, 5, ArithmeticException.class);
      count += checkShrinkRefuses(shrink, tag + " n-max",
          distinct(5, "n"), Long.MAX_VALUE, 5, ArithmeticException.class);
      // Invalid-type negative: a non-HsArray carrier must fail the cast.
      count += checkShrinkRefuses(shrink, tag + " bad-carrier",
          new Object(), 0L, -1, ClassCastException.class);
      count += checkShrinkRefuses(shrink, tag + " bad-string",
          "not-an-array", 0L, -1, ClassCastException.class);
    }
    System.out.println("ok " + op.name() + " verified emit/run (" + count + " cases x2 layouts"
        + (integrated ? ", registered" : "") + ")");
    return count;
  }

  /**
   * Admission probe over the full Spec arity (void positions are zero-width
   * binders with empty reps); the document lists non-void results only, per
   * the frontend void elision (Admission PR-3).
   */
  private static Admission.Verdict admit(
      String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered(SizeOp op) {
    // Admission first: on an unwired parent this refuses the unknown name
    // (failing-first red); the Spec pin below only runs once admitted.
    List<Rep> docResults = List.of(Rep.INT);
    Admission.Verdict ok = admit(op.name(), op.argReps(), docResults);
    require(ok.refusal() == null, "positive admission refused: " + op.name()
        + (ok.refusal() == null ? "" : " (" + ok.refusal() + ")"));
    Primops.Spec spec = Primops.spec(op.name());
    require(spec.arity() == op.arity() && spec.results() == op.results()
        && spec.argReps().equals(op.argReps())
        && spec.resultReps().equals(op.resultReps()),
        "wrong registered shape: " + op.name());
    // Wrong arity: drop the last argument, then add a surplus one.
    List<Rep> shortArgs = op.argReps().subList(0, op.argReps().size() - 1);
    require(admit(op.name(), shortArgs, docResults).refusal() != null,
        "short arity admitted: " + op.name());
    List<Rep> longArgs = new ArrayList<>(op.argReps());
    longArgs.add(Rep.INT);
    require(admit(op.name(), longArgs, docResults).refusal() != null,
        "surplus arity admitted: " + op.name());
    // Wrong result count and wrong representations.
    require(admit(op.name(), op.argReps(), List.of()).refusal() != null,
        "missing result admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.INT, Rep.INT)).refusal() != null,
        "surplus result admitted: " + op.name());
    List<Rep> wrongArg = new ArrayList<>(op.argReps());
    wrongArg.set(0, Rep.INT);
    require(admit(op.name(), wrongArg, docResults).refusal() != null,
        "wrong carrier rep admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.WORD)).refusal() != null,
        "wrong result rep admitted: " + op.name());
  }

  private static void registeredCopy(SizeOp op) {
    // State-only: the document lists zero results (VOID State# elided, PR-3).
    List<Rep> docResults = List.of();
    Admission.Verdict ok = admit(op.name(), op.argReps(), docResults);
    require(ok.refusal() == null, "positive admission refused: " + op.name()
        + (ok.refusal() == null ? "" : " (" + ok.refusal() + ")"));
    Primops.Spec spec = Primops.spec(op.name());
    require(spec.arity() == op.arity() && spec.results() == op.results()
        && spec.argReps().equals(op.argReps())
        && spec.resultReps().equals(op.resultReps()),
        "wrong registered shape: " + op.name());
    require(spec.argSlots() == 5 && spec.resultSlots() == 0,
        "wrong copy slots: " + op.name());
    List<Rep> shortArgs = op.argReps().subList(0, op.argReps().size() - 1);
    require(admit(op.name(), shortArgs, docResults).refusal() != null,
        "short arity admitted: " + op.name());
    List<Rep> longArgs = new ArrayList<>(op.argReps());
    longArgs.add(Rep.INT);
    require(admit(op.name(), longArgs, docResults).refusal() != null,
        "surplus arity admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.INT)).refusal() != null,
        "surplus result admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.INT, Rep.INT)).refusal() != null,
        "surplus results admitted: " + op.name());
    List<Rep> wrongSrc = new ArrayList<>(op.argReps());
    wrongSrc.set(0, Rep.INT);
    require(admit(op.name(), wrongSrc, docResults).refusal() != null,
        "wrong src carrier admitted: " + op.name());
    List<Rep> wrongDest = new ArrayList<>(op.argReps());
    wrongDest.set(2, Rep.INT);
    require(admit(op.name(), wrongDest, docResults).refusal() != null,
        "wrong dest carrier admitted: " + op.name());
    List<Rep> wrongOff = new ArrayList<>(op.argReps());
    wrongOff.set(1, Rep.WORD);
    require(admit(op.name(), wrongOff, docResults).refusal() != null,
        "wrong offset rep admitted: " + op.name());
  }

  private static void registeredShrink(SizeOp op) {
    // State-only: the document lists zero results (VOID State# elided, PR-3).
    List<Rep> docResults = List.of();
    Admission.Verdict ok = admit(op.name(), op.argReps(), docResults);
    require(ok.refusal() == null, "positive admission refused: " + op.name()
        + (ok.refusal() == null ? "" : " (" + ok.refusal() + ")"));
    Primops.Spec spec = Primops.spec(op.name());
    require(spec.arity() == op.arity() && spec.results() == op.results()
        && spec.argReps().equals(op.argReps())
        && spec.resultReps().equals(op.resultReps()),
        "wrong registered shape: " + op.name());
    require(spec.argSlots() == 2 && spec.resultSlots() == 0,
        "wrong shrink slots: " + op.name());
    List<Rep> shortArgs = op.argReps().subList(0, op.argReps().size() - 1);
    require(admit(op.name(), shortArgs, docResults).refusal() != null,
        "short arity admitted: " + op.name());
    List<Rep> longArgs = new ArrayList<>(op.argReps());
    longArgs.add(Rep.INT);
    require(admit(op.name(), longArgs, docResults).refusal() != null,
        "surplus arity admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.INT)).refusal() != null,
        "surplus result admitted: " + op.name());
    require(admit(op.name(), op.argReps(), List.of(Rep.INT, Rep.INT)).refusal() != null,
        "surplus results admitted: " + op.name());
    List<Rep> wrongCarrier = new ArrayList<>(op.argReps());
    wrongCarrier.set(0, Rep.INT);
    require(admit(op.name(), wrongCarrier, docResults).refusal() != null,
        "wrong carrier rep admitted: " + op.name());
    List<Rep> wrongSize = new ArrayList<>(op.argReps());
    wrongSize.set(1, Rep.WORD);
    require(admit(op.name(), wrongSize, docResults).refusal() != null,
        "wrong size rep admitted: " + op.name());
  }

  public static void main(String[] args) throws Throwable {
    boolean integrated;
    if (args.length == 0) {
      integrated = false;
    } else if (args.length == 1 && args[0].equals("--registered")) {
      integrated = true;
    } else {
      System.err.println("usage: ArraySizeCheck [--registered]");
      System.exit(2);
      return;
    }
    // The size slice adds 5 rows, the copy continuation adds 2, and the
    // shrink slice adds 1; no pre-existing row moves. The 6 Luna
    // arrayview rows are pre-existing (ArrayViewCheck owns their
    // emit/verify/run depth), so they join PRE_EXISTING, not OPS.
    for (String keep : PRE_EXISTING) {
      require(FAMILY.emitters().containsKey(keep), "clobbered family row: " + keep);
    }
    require(FAMILY.emitters().size()
            == PRE_EXISTING.size() + OPS.size() + COPY_OPS.size() + SHRINK_OPS.size(),
        "family emitter drift: " + FAMILY.emitters().size());
    for (SizeOp op : OPS) {
      require(FAMILY.emitters().containsKey(op.name()),
          "missing family emitter: " + op.name());
    }
    for (SizeOp op : COPY_OPS) {
      require(FAMILY.emitters().containsKey(op.name()),
          "missing family emitter: " + op.name());
    }
    for (SizeOp op : SHRINK_OPS) {
      require(FAMILY.emitters().containsKey(op.name()),
          "missing family emitter: " + op.name());
    }
    System.out.println("ok 5 size + 2 copy + 1 shrink emitters present, 24 pre-existing rows intact");
    if (integrated) {
      for (SizeOp op : OPS) {
        registered(op);
      }
      System.out.println("ok 5 registered size Spec shapes + admission");
      for (SizeOp op : COPY_OPS) {
        registeredCopy(op);
      }
      System.out.println("ok 2 registered copy Spec shapes + admission");
      for (SizeOp op : SHRINK_OPS) {
        registeredShrink(op);
      }
      System.out.println("ok 1 registered shrink Spec shape + admission");
    }
    int total = 0;
    for (SizeOp op : OPS) {
      total += suite(op, integrated);
    }
    for (SizeOp op : COPY_OPS) {
      total += copySuite(op, integrated);
    }
    for (SizeOp op : SHRINK_OPS) {
      total += shrinkSuite(op, integrated);
    }
    System.out.println("PASS cases=" + total);
  }
}
