// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/** Focused classfile and runtime check for the 12 16-bit OffAddr emitters. */
public final class OffAddr16Check {
  private OffAddr16Check() {}

  private static int checks;

  private static void check(String label, boolean ok) {
    if (!ok) throw new AssertionError(label);
    checks++;
    System.out.println("ok " + label);
  }

  private static final Set<String> NAMES = Set.of(
      "indexInt16OffAddr#", "indexWord16OffAddr#",
      "readInt16OffAddr#", "readWord16OffAddr#",
      "writeInt16OffAddr#", "writeWord16OffAddr#",
      "indexWord8OffAddrAsInt16#", "indexWord8OffAddrAsWord16#",
      "readWord8OffAddrAsInt16#", "readWord8OffAddrAsWord16#",
      "writeWord8OffAddrAsInt16#", "writeWord8OffAddrAsWord16#");

  private static final Map<String, Primops.Spec> SPECS = buildSpecs();

  private static Map<String, Primops.Spec> buildSpecs() {
    Map<String, Primops.Spec> specs = new LinkedHashMap<>();
    OffAddr16Family family = new OffAddr16Family();
    family.emitters().forEach((name, emitter) -> {
      Rep valueRep = name.toLowerCase().contains("word16") ? Rep.WORD16 : Rep.INT16;
      if (name.startsWith("index")) {
        specs.put(name, new Primops.Spec(2, 1,
            List.of(Rep.ADDR, Rep.INT), List.of(valueRep), emitter));
      } else if (name.startsWith("read")) {
        specs.put(name, new Primops.Spec(3, 2,
            List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, valueRep), emitter));
      } else if (name.startsWith("write")) {
        specs.put(name, new Primops.Spec(4, 1,
            List.of(Rep.ADDR, Rep.INT, valueRep, Rep.VOID), List.of(Rep.VOID), emitter));
      } else {
        throw new AssertionError("unexpected emitter " + name);
      }
    });
    return Map.copyOf(specs);
  }

  private static boolean matchesExpectedRow(String name, Primops.Spec s) {
    Rep valueRep = name.toLowerCase().contains("word16") ? Rep.WORD16 : Rep.INT16;
    if (name.startsWith("index")) {
      return s.arity() == 2 && s.results() == 1
          && s.argReps().equals(List.of(Rep.ADDR, Rep.INT))
          && s.resultReps().equals(List.of(valueRep));
    }
    if (name.startsWith("read")) {
      return s.arity() == 3 && s.results() == 2
          && s.argReps().equals(List.of(Rep.ADDR, Rep.INT, Rep.VOID))
          && s.resultReps().equals(List.of(Rep.VOID, valueRep));
    }
    if (name.startsWith("write")) {
      return s.arity() == 4 && s.results() == 1
          && s.argReps().equals(List.of(Rep.ADDR, Rep.INT, valueRep, Rep.VOID))
          && s.resultReps().equals(List.of(Rep.VOID));
    }
    return false;
  }

  private static void familyAndShapes() {
    OffAddr16Family family = new OffAddr16Family();
    check("family-id", family.id().equals("offaddr16"));
    check("family-exact-emitter-set", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    check("no-invalid-emitter", family.emitters().get("readInt32OffAddr#") == null);
    for (String name : NAMES) {
      Primops.Spec s = SPECS.get(name);
      check("row-reps-valid-" + name, matchesExpectedRow(name, s));
      boolean index = name.startsWith("index");
      boolean read = name.startsWith("read");
      boolean write = name.startsWith("write");
      if (index) {
        check("shape-" + name, s.arity() == 2 && s.results() == 1
            && s.argReps().equals(List.of(Rep.ADDR, Rep.INT))
            && s.resultReps().size() == 1 && s.argSlots() == 2 && s.resultSlots() == 1);
      } else if (read) {
        check("shape-" + name, s.arity() == 3 && s.results() == 2
            && s.argReps().equals(List.of(Rep.ADDR, Rep.INT, Rep.VOID))
            && s.resultReps().equals(List.of(Rep.VOID,
                name.toLowerCase().contains("word16") ? Rep.WORD16 : Rep.INT16))
            && s.argSlots() == 2 && s.resultSlots() == 1);
      } else if (write) {
        check("shape-" + name, s.arity() == 4 && s.results() == 1
            && s.argReps().get(0) == Rep.ADDR && s.argReps().get(1) == Rep.INT
            && s.argReps().get(3) == Rep.VOID && s.resultReps().equals(List.of(Rep.VOID))
            && s.argSlots() == 3 && s.resultSlots() == 0);
      }
    }
  }

  private static MethodHandle emitRead(String tag, String name) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr16ReadStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, clb -> clb.withMethodBody("rd", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0); cb.astore(4);
          cb.lload(1); cb.lstore(6);
          cb.aconst_null(); cb.astore(0);
          cb.ldc(19L); cb.lstore(1);
          cb.ldc(-777L); cb.lstore(10);
          SPECS.get(name).emitter().emit(cb, new int[] {4, 6}, new int[] {10});
          cb.lload(10); cb.lreturn();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) throw new AssertionError("verify read " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  private static MethodHandle emitWrite(String tag, String name) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr16WriteStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, clb -> clb.withMethodBody("wr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0); cb.astore(7);
          cb.lload(1); cb.lstore(9);
          cb.lload(3); cb.lstore(13);
          cb.aconst_null(); cb.astore(0);
          cb.lconst_0(); cb.lstore(1);
          cb.lconst_0(); cb.lstore(3);
          SPECS.get(name).emitter().emit(cb, new int[] {7, 9, 13}, new int[0]);
          cb.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) throw new AssertionError("verify write " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }

  private static long read(MethodHandle mh, Addr addr, long offset) throws Throwable {
    return (long) mh.invokeExact((Object) addr, offset);
  }

  private static void write(MethodHandle mh, Addr addr, long offset, long value) throws Throwable {
    mh.invokeExact((Object) addr, offset, value);
  }

  private static MethodHandle h(String name) throws Exception {
    return name.startsWith("write") ? emitWrite("W" + name.hashCode(), name)
        : emitRead("R" + name.hashCode(), name);
  }

  private static void behavior() throws Throwable {
    Map<String, MethodHandle> handles = new LinkedHashMap<>();
    for (String name : NAMES) handles.put(name, h(name));
    MethodHandle ri = handles.get("readInt16OffAddr#");
    MethodHandle rw = handles.get("readWord16OffAddr#");
    MethodHandle wi = handles.get("writeInt16OffAddr#");
    MethodHandle ww = handles.get("writeWord16OffAddr#");
    MethodHandle ii = handles.get("indexInt16OffAddr#");
    MethodHandle iw = handles.get("indexWord16OffAddr#");
    MethodHandle rai = handles.get("readWord8OffAddrAsInt16#");
    MethodHandle raw = handles.get("readWord8OffAddrAsWord16#");
    MethodHandle wai = handles.get("writeWord8OffAddrAsInt16#");
    MethodHandle waw = handles.get("writeWord8OffAddrAsWord16#");
    MethodHandle iai = handles.get("indexWord8OffAddrAsInt16#");
    MethodHandle iaw = handles.get("indexWord8OffAddrAsWord16#");

    try (NativeSegment seg = new NativeSegment(20)) {
      Addr base = seg.addr(0);
      // Normal helpers scale element indices by two.
      write(wi, base, 1, 0x1234_8001L);
      check("int16-scaled-store", seg.getShort(2) == (short) 0x8001
          && seg.getByte(1) == 0 && seg.getByte(4) == 0);
      check("int16-sign-extend-min", read(ri, base, 1) == -32767L);
      check("int16-index-same-load", read(ii, base, 1) == read(ri, base, 1));
      write(wi, base, 2, -32768L);
      check("int16-min", read(ri, base, 2) == -32768L);
      write(wi, base, 3, 32767L);
      check("int16-max", read(ri, base, 3) == 32767L);

      write(ww, base, 1, 0x1234_ffff_ffff_ffffL);
      check("word16-scaled-store-truncate", seg.getShort(2) == (short) 0xffff);
      check("word16-unsigned-max", read(rw, base, 1) == 65535L
          && read(iw, base, 1) == 65535L);
      write(ww, base, 2, 0L);
      check("word16-zero", read(rw, base, 2) == 0L);

      // Word8As operations use raw byte offsets and support unaligned access.
      write(waw, base, 0, 0xffffL);
      write(wai, base, 5, 0xfeed_8000L);
      check("int16-byte-offset-store", seg.getShort(5) == (short) 0x8000
          && read(rai, base, 5) == -32768L && read(iai, base, 5) == -32768L);
      write(waw, base, 7, 0x1234_ffffL);
      write(waw, base, 1, 0xffffL);
      check("word16-byte-offset-store", seg.getShort(7) == (short) 0xffff
          && read(raw, base, 7) == 65535L && read(iaw, base, 7) == 65535L);
      check("scaled-vs-byte-distinct", seg.getShort(2) == (short) 0xffff
          && seg.getShort(5) == (short) 0x8000 && seg.getShort(7) == (short) 0xffff);

      // A negative element or byte index is valid when its combined address is in-owner.
      check("negative-scaled-in-bounds", read(rw, seg.addr(2), -1) == 65535L);
      check("negative-byte-in-bounds", read(raw, seg.addr(2), -1) == 65535L);
    }

    try (NativeSegment seg = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      for (String name : NAMES) {
        MethodHandle mh = handles.get(name);
        boolean writer = name.startsWith("write");
        long badOffset = name.contains("OffAddrAs") ? 7 : 4;
        try {
          if (writer) write(mh, base, badOffset, 1);
          else read(mh, base, badOffset);
          throw new AssertionError("OOB did not refuse: " + name);
        } catch (IndexOutOfBoundsException expected) {
          check("oob-" + name, true);
        }
      }
      try {
        read(ii, base, Long.MAX_VALUE);
        throw new AssertionError("scaled-overflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("scaled-overflow-refused", true);
      }
    }

    Addr pure = Addr.pure(0);
    Addr stat = Addr.staticBytes(new byte[] {1, 2, 3, 4});
    for (String name : NAMES) {
      MethodHandle mh = handles.get(name);
      boolean writer = name.startsWith("write");
      for (Addr addr : List.of(pure, stat)) {
        try {
          if (writer) write(mh, addr, 0, 1);
          else read(mh, addr, 0);
          throw new AssertionError("profile did not refuse: " + name + " / " + addr.profile());
        } catch (IllegalStateException expected) {
          check("profile-" + name + "-" + addr.profile(), true);
        }
      }
    }
    NativeSegment closedSegment = new NativeSegment(4);
    Addr closed = closedSegment.addr(0);
    closedSegment.close();
    for (String name : NAMES) {
      MethodHandle mh = handles.get(name);
      try {
        if (name.startsWith("write")) write(mh, closed, 0, 1);
        else read(mh, closed, 0);
        throw new AssertionError("closed owner did not refuse: " + name);
      } catch (IllegalStateException expected) {
        check("closed-" + name, true);
      }
    }
  }

  private static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> results) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident id = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(id, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(id));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static List<Rep> documentResults(Primops.Spec spec) {
    return spec.resultReps().stream().filter(rep -> !rep.isVoid()).toList();
  }

  private static void registeredMode() {
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec expected = SPECS.get(name);
      List<Rep> expectedResults = documentResults(expected);
      Admission.Verdict valid = admit(name, expected.argReps(), expectedResults);
      check("admission-valid-" + name, valid.refusal() == null);

      Primops.Spec live = Primops.spec(name);
      check("registered-shape-" + name,
          live.arity() == expected.arity() && live.results() == expected.results()
              && live.argReps().equals(expected.argReps())
              && live.resultReps().equals(expected.resultReps()) && live.emitter() != null);

      List<Rep> validResults = documentResults(live);
      List<Rep> wrongArgs = new ArrayList<>(live.argReps());
      int badArg = name.startsWith("write") ? 2 : 1;
      wrongArgs.set(badArg, Rep.FLOAT);
      Admission.Verdict wrongArgument = admit(name, wrongArgs, validResults);
      check("admission-wrong-arg-rep-" + name, wrongArgument.refusal() != null);

      if (!validResults.isEmpty()) {
        List<Rep> wrongResults = new ArrayList<>(validResults);
        wrongResults.set(0, Rep.ADDR);
        Admission.Verdict wrongResult = admit(name, live.argReps(), wrongResults);
        check("admission-wrong-result-rep-" + name, wrongResult.refusal() != null);
      }
    }
    System.out.println("OffAddr16 registered Specs and Admission PASS");
  }

  /** Run frontend/compiler output per native corpus line (reg_suite haskell-diff). */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("OffAddr16Entry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      silent(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      silent(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      silent(fiber.w[0] == expected, "native/JVM mismatch: " + line + " got " + fiber.w[0]);
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    silent(count == 4, "incomplete native corpus: " + count);
  }

  private static void silent(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    if (args.length == 1 && args[0].equals("--registered")) {
      registeredMode();
      return;
    }
    if (args.length > 1 || (args.length == 1 && !args[0].equals("family"))) {
      throw new IllegalArgumentException("usage: OffAddr16Check [family|--registered]");
    }
    familyAndShapes();
    behavior();
    System.out.println("OffAddr16Check PASS checks=" + checks);
  }
}
