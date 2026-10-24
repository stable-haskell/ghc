// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;

/**
 * Hello tail-call seam-conformance vectors: hand-authored expectations for
 * the five {@code FinishedMethod} documents the Haskell
 * {@code ModuleTailLower} seam produces, replayed mechanically through
 * {@link FinishedModuleReplay}. No STG lowering, no semantic macros:
 * every op, slot, label, owner, name, descriptor, and table index below
 * is pinned literally against the producer source.
 *
 * <p>PROVENANCE. {@code doc_sha256} is the SHA256 of
 * {@code tests/e2e/fixtures-finished-method/hello-main.jstg.json}:
 * {@code 59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5}.
 * {@code source_sha256} is the SHA256 of the ASCII string
 * {@code hello-main-acceptance-test-v1} (no trailing newline;
 * {@code printf '%s' hello-main-acceptance-test-v1 | sha256sum}):
 * {@code 7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03}.
 *
 * <p>Seam contract pinned here (see {@code ModuleTailLower}):
 * owner {@code hs/main/Main}, descriptor {@code (Lghcjvm/rts/Fiber;)I},
 * {@code max_locals} 2, entry label {@code e}, methods {@code b0..b4} in
 * document order, THUNK arity 0 for {@code main2} and FUNCTION arity 1
 * for the rest. Table layout: {@code infos = [main2, main1, Main.main,
 * main4, :Main.main]}, the callable-only {@code imports =
 * [unpackCString#, hPutStr2, runMainIO1]} in document order (value
 * externals {@code stdout} and {@code True} ride {@code statics};
 * {@code void#} is erased and appears in neither table), {@code statics
 * = [main3 addr, stdout, main2, True]}.
 *
 * <p>These vectors are seam-conformance data only, not compiled
 * producer acceptance: no Java here compares fresh Haskell output
 * against these bytes, and the emitted class below is a replay
 * scaffold, not the real module scaffold. Real owner/statics/CAF
 * registration and executable JVM verification remain owed.
 *
 * <p>Run from the repository root:
 * {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/HelloTailMethodsCheck.java
 * && java -cp <classes> ghcjvm.compiler.finished.HelloTailMethodsCheck}.
 * An optional first argument overrides the repository root.
 */
public final class HelloTailMethodsCheck {
  private HelloTailMethodsCheck() {}

  private static int checks;
  private static int failures;

  /** One expected inventory slot: fixture file plus its pinned identity. */
  private record Slot(
      String file, String module, String binder, String method,
      int info, FinishedModuleReplay.InfoKind kind, int arity, int ops) {}

  private static final List<Slot> SLOTS = List.of(
      new Slot("b0", "Main", "main2", "b0", 0,
          FinishedModuleReplay.InfoKind.THUNK, 0, 17),
      new Slot("b1", "Main", "main1", "b1", 1,
          FinishedModuleReplay.InfoKind.FUNCTION, 1, 33),
      new Slot("b2", "Main", "main", "b2", 2,
          FinishedModuleReplay.InfoKind.FUNCTION, 1, 9),
      new Slot("b3", "Main", "main4", "b3", 3,
          FinishedModuleReplay.InfoKind.FUNCTION, 1, 18),
      new Slot("b4", ":Main", "main", "b4", 4,
          FinishedModuleReplay.InfoKind.FUNCTION, 1, 9));

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  /**
   * Mirrors the module assembler's binding-against-tables join for the
   * five-slot Hello inventory (the standalone carrier keeps the binding
   * opaque so the assembler can join it): the decoded binding must be
   * the slot's planned binding and the method name must own the slot.
   * Refusals surface as the carrier refusal type.
   */
  private static void verifyInventorySlot(
      Slot slot, FinishedModuleReplay.FinishedMethod method) {
    FinishedModuleReplay.Binding binding = method.binding();
    if (!binding.entity().equals("binding")
        || !binding.unit().equals("main")
        || !binding.module().equals(slot.module())
        || !binding.name().equals(slot.binder())
        || !binding.ns().equals("v")
        || binding.ord() != null
        || binding.parent() != null) {
      throw new FinishedModuleReplay.FinishedRefused(
          "method binding disagrees with hello inventory slot " + slot.file());
    }
    if (!method.name().equals(slot.method())) {
      throw new FinishedModuleReplay.FinishedRefused(
          "method name disagrees with hello inventory slot " + slot.file());
    }
  }

  private static void expectVerifyRefused(String name, String json) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectSlotRefused(
      String name, Slot slot, String json) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method));
      verifyInventorySlot(slot, method);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    Path base = args.length > 0 ? Paths.get(args[0]) : Paths.get("");
    Path dir = base.resolve(
        "tests/e2e/fixtures-finished-method/hello-tail-methods");

    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (Slot slot : SLOTS) {
      String json = Files.readString(
          dir.resolve(slot.file() + ".json"), StandardCharsets.UTF_8);
      methods.add(FinishedModuleReplay.decode(json));
    }

    // Module-context verification: each method verifies against the
    // full five-method collection, so the b3 Pap operand resolves to
    // b1's declared info rather than any unrelated declaration.
    for (int k = 0; k < SLOTS.size(); k++) {
      Slot slot = SLOTS.get(k);
      FinishedModuleReplay.FinishedMethod method = methods.get(k);
      FinishedModuleReplay.verify(method, methods);
      check(slot.file() + " verifies", true);
      verifyInventorySlot(slot, method);
      check(slot.file() + " joins its inventory slot", true);
      check(slot.file() + " keeps owner hs/main/Main",
          method.owner().equals("hs/main/Main"));
      check(slot.file() + " keeps descriptor",
          method.descriptor().equals("(Lghcjvm/rts/Fiber;)I"));
      check(slot.file() + " keeps max_locals 2", method.maxLocals() == 2);
      check(slot.file() + " keeps doc hash",
          method.docHash().equals(
              "59f0943124b6b91b889c9f42f55036503ce8ff2c9175e27658183824c7f504c5"));
      check(slot.file() + " keeps source hash",
          method.srcHash().equals(
              "7b7f9d2aa18bdea145fe5b31589d5715f5b7f165ebb755d19b422c4bcf65ce03"));
      check(slot.file() + " keeps one info", method.infos().size() == 1);
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      check(slot.file() + " keeps info index " + slot.info(),
          info.index() == slot.info());
      check(slot.file() + " keeps info kind",
          info.kind() == slot.kind());
      check(slot.file() + " keeps formal arity " + slot.arity(),
          info.formalArity() == slot.arity());
      check(slot.file() + " keeps entry name e", info.name().equals("e"));
      check(slot.file() + " keeps " + slot.ops() + " ops",
          method.code().size() == slot.ops());
    }

    // Mechanical replay only: each decoded method replays into its own
    // bN method body; the descriptor travels verbatim from the document.
    // The class carries the real method owner so emitted field references
    // resolve against the owning class; its field/method scaffold and any
    // JVM verification against the real Code module remain owed.
    ClassDesc owner = ClassDesc.of("hs.main.Main");
    MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
        ClassDesc.of("ghcjvm.rts.Fiber"));
    byte[] bytes = ClassFile.of().build(owner, clb -> {
      clb.withMethodBody("<init>",
          MethodTypeDesc.of(ConstantDescs.CD_void), ClassFile.ACC_PUBLIC,
          cb -> {
            cb.aload(0);
            cb.invokespecial(ConstantDescs.CD_Object, "<init>",
                MethodTypeDesc.of(ConstantDescs.CD_void));
            cb.return_();
          });
      for (FinishedModuleReplay.FinishedMethod method : methods) {
        clb.withMethodBody(method.name(), mt, ClassFile.ACC_PRIVATE,
            cb -> FinishedModuleReplay.replay(cb, method, methods));
      }
    });
    List<MethodModel> parsed = ClassFile.of().parse(bytes).methods();
    for (Slot slot : SLOTS) {
      MethodModel found = parsed.stream().filter(
          mm -> mm.methodName().stringValue().equals(slot.method()))
          .findFirst().orElse(null);
      check(slot.file() + " replays",
          found != null
              && found.methodTypeSymbol().descriptorString()
                  .equals("(Lghcjvm/rts/Fiber;)I"));
    }

    // Refuse-shape coverage. An unknown callee triple (the b3
    // Pap.ofFunction call retargeted) refuses at verify with the
    // carrier reason.
    String b3 = Files.readString(
        dir.resolve("b3.json"), StandardCharsets.UTF_8);
    expectVerifyRefused("unknown callee triple refuses",
        b3.replace("\"name\":\"ofFunction\"", "\"name\":\"ofValue\""));

    // A reordered inventory name (the b0 document carrying the b1
    // binding) decodes and verifies standalone, then refuses at the
    // inventory-slot join with the carrier reason.
    String b0 = Files.readString(
        dir.resolve("b0.json"), StandardCharsets.UTF_8);
    expectSlotRefused("reordered inventory name refuses",
        SLOTS.get(0), b0.replace("\"name\":\"main2\"", "\"name\":\"main1\""));

    // Ord/parent discrimination: the slot join requires both absent,
    // matching the producer-minted identities. Copies carrying either
    // refuse at the join; the committed originals are untouched.
    String b1 = Files.readString(
        dir.resolve("b1.json"), StandardCharsets.UTF_8);
    expectSlotRefused("ord present refuses",
        SLOTS.get(1), b1.replace("\"ns\":\"v\",\"unit\"",
            "\"ns\":\"v\",\"ord\":1,\"unit\""));
    expectSlotRefused("parent present refuses",
        SLOTS.get(1), b1.replace("\"ns\":\"v\",\"unit\"",
            "\"ns\":\"v\",\"parent\":\"x\",\"unit\""));

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
