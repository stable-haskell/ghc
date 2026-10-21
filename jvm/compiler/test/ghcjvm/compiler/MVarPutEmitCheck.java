// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.ContinueResume;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.MVar;
import ghcjvm.rts.MVarPutResume;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/** Real family-emitted put/tryPut regression; no planted stale-register witness. */
public final class MVarPutEmitCheck {
  private MVarPutEmitCheck() {}
  private static final MVarFamily FAMILY = new MVarFamily();
  private static final Ident MVAR = id("mvar");
  private static final Ident VALUE = id("value");
  private static final Ident STATE = id("state");
  private static final Ident KEPT = id("kept");
  private static final Ident WORD = id("word");
  private static final ClassDesc FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc WORDS = ConstantDescs.CD_long.arrayType();
  private static final long SENTINEL = 0x123456789abcdef0L;
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++;
  }

  private static Ident id(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name) throws Exception {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void take(CodeBuilder cb, int register, int local) {
    cb.aload(1); cb.ldc(register);
    cb.invokevirtual(FIBER, "takeR", MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int));
    cb.astore(local);
  }

  private static void outer(CodeBuilder cb, boolean tryPut) {
    cb.ldc(tryPut ? 3 : 2); cb.anewarray(ConstantDescs.CD_Object); cb.astore(4);
    cb.aload(4); cb.iconst_0();
    cb.aload(1); cb.iconst_0();
    cb.invokevirtual(FIBER, "takeR", MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_int));
    cb.aastore();
    for (int i = 0; i < (tryPut ? 2 : 1); i++) {
      cb.aload(4); cb.ldc(i + 1);
      cb.aload(1); cb.getfield(FIBER, "w", WORDS); cb.ldc(i); cb.laload();
      cb.invokestatic(ClassDesc.of("java.lang.Long"), "valueOf",
          MethodTypeDesc.of(ClassDesc.of("java.lang.Long"), ConstantDescs.CD_long));
      cb.aastore();
    }
    cb.aload(1); cb.getfield(FIBER, "r", REFS); cb.iconst_0(); cb.aload(4); cb.aastore();
    cb.ldc(Abi.RETURN); cb.ireturn();
  }

  private static Code emit(boolean tryPut, boolean tail) throws Exception {
    String module = "Put" + tryPut + tail;
    Doc doc = new Doc("put-test", module, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    Codegen cg = new Codegen(new Admission(Map.of(module, doc)), doc, Map.of());
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    CodegenCtx ctx = (CodegenCtx) field.get(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "put-entry");
    entry.wordArgs = 1; entry.refArgs = 3; entry.formalArity = 4;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec after = block(cg, Abi.JOIN, "after-put");
      after.wordArgs = tryPut ? 2 : 1; after.refArgs = 1;
      after.body = cb -> outer(cb, tryPut);
      continuation = new Codegen.ToBlock(after.label, List.of(KEPT, WORD),
          tryPut ? List.of(Rep.INT) : List.of());
    }
    entry.body = cb -> {
      take(cb, 0, 4); take(cb, 1, 6); take(cb, 2, 8);
      cb.aload(1); cb.getfield(FIBER, "w", WORDS); cb.iconst_0(); cb.laload(); cb.lstore(10);
      Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
      m.locals.put(MVAR.key(), new Codegen.Local(4, true));
      m.locals.put(VALUE.key(), new Codegen.Local(6, true));
      m.locals.put(KEPT.key(), new Codegen.Local(8, true));
      m.locals.put(WORD.key(), new Codegen.Local(10, false));
      m.zeroWidth.add(STATE.key()); m.next = 12;
      try {
        if (tryPut) {
          Codegen.Local result = m.alloc(false);
          FAMILY.emitters().get("tryPutMVar#").emit(cb, new int[] {4, 6}, new int[] {result.slot()});
          ctx.deliver(List.of(new Codegen.Val(result, null)), continuation, m);
        } else {
          OpE op = new OpE(new Op("primop", "putMVar#", null, null, null, null, null),
              List.of(new VarArg(MVAR), new VarArg(VALUE), new VarArg(STATE)), List.of(Rep.VOID), null);
          FAMILY.handlers().get("putMVar#").lower(op, continuation, m, ctx);
        }
      } catch (Codegen.Failure failed) {
        throw new IllegalStateException(failed);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(ClassDesc.ofInternalName(Codegen.classNameOf("put-test", module)), clb -> {
      try { build.invoke(cg, clb); }
      catch (IllegalAccessException | InvocationTargetException failed) { throw new IllegalStateException(failed); }
    });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    check("emitted class verifies", ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes).isEmpty());
    return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() { super(MVarPutEmitCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static void execution(boolean tryPut, boolean full, boolean tail) throws Exception {
    Code code = emit(tryPut, tail);
    MVar m = new MVar();
    Object old = new Object();
    Object payload = new Object();
    Object kept = new Object();
    if (full) {
      Fiber filler = new Fiber(1000, 1000, true);
      filler.r[1] = old;
      check("setup real put", m.put(filler) == Abi.CONTINUE);
    }
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(tail && tryPut ? 1 : 0, tail ? 0 : 1));
    f.r[0] = m; f.r[1] = payload; f.r[2] = kept; f.w[0] = SENTINEL;
    f.next = code.info(0);
    int status = Dispatcher.run(f);
    Fiber taker = new Fiber(1000, 1000, true);
    taker.next = ContinueResume.frame();
    if (full && !tryPut) {
      check("emitted full put parks with exact two inputs", status == Abi.BLOCK
          && f.next == MVarPutResume.frame() && f.r[0] == m && f.r[1] == payload
          && Arrays.stream(f.r).skip(2).allMatch(value -> value == null));
      check("wake preserves first payload", m.take(taker) == Abi.CONTINUE && taker.r[0] == old);
      check("wake consumed input bank", Arrays.stream(f.r).allMatch(value -> value == null));
      status = Dispatcher.run(f);
    }
    check("emitted checked completion", status == Abi.DONE);
    if (!tail) {
      check("continuation restores ref and word before reset", f.r[0] instanceof Object[] result
          && result[0] == kept && result[result.length - 1].equals(SENTINEL)
          && (!tryPut || result[1].equals(full ? 0L : 1L)));
    } else {
      check("tail result extent", Arrays.stream(f.r).allMatch(value -> value == null)
          && (!tryPut || f.w[0] == (full ? 0 : 1)));
    }
    check("exact conserved cell payload", m.take(taker) == Abi.CONTINUE
        && taker.r[0] == (tryPut && full ? old : payload) && m.isEmpty());
  }

  public static void main(String[] args) throws Exception {
    for (boolean tail : List.of(false, true)) {
      for (boolean full : List.of(false, true)) {
        execution(false, full, tail);
        execution(true, full, tail);
      }
    }
    System.out.println("MVarPutEmitCheck PASS " + checks);
  }
}
