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
 * STM terminal-worker seam-conformance vectors: hand-authored expectations
 * for the three {@code FinishedMethod} documents the Haskell
 * {@code ModuleStmSeq} seam produces, replayed mechanically through
 * {@link FinishedModuleReplay}. No STG lowering, no semantic macros:
 * every op, slot, label, owner, name, descriptor, and table index below
 * is pinned literally against the producer source.
 *
 * <p>PROVENANCE. {@code doc_sha256} is the SHA256 of the production
 * captured frontend input the shapes were verified against:
 * {@code /private/tmp/jvm-ghc-0029-admitted/shell-tmp/production-catch-stm-frontend-capture-1/jstg/CatchStmEntry.jstg.json}
 * ({@code 00f3bcc630685bbb3d42604c818f23c13832781f44d617afa0de25c290b2f248}).
 * {@code source_sha256} is the SHA256 of the protected fixture source
 * {@code tests/primops/fixtures/catch-stm/CatchStmEntry.hs}
 * ({@code 4dd589cae208d8171b3433bf5f71e7c455c8adf7ccb2f3dfe697cd4f74881721}).
 * Binding/owner identities are the synthetic seam-test identities
 * mirroring the native {@code ModuleStmSeqCheck} fixtures, not the
 * production module layout.
 *
 * <p>Seam contract pinned here (see {@code ModuleStmSeq}):
 * owner {@code hs/test-unit/Worker}, descriptor
 * {@code (Lghcjvm/rts/Fiber;)I}, {@code max_locals} 2. The write tail
 * ({@code b7}) is FUNCTION arity 2 over {@code [unlifted, void]} at 0W1R:
 * it reads exactly one bank slot (the TVar), effects
 * {@code Stm.writeTVar} through the module statics window, then ENTERs
 * the canonical CAF cell through {@code Apply.applyVoid} (never a body
 * Info, never {@code Fiber.next}). The raise CAF ({@code b3}) is a
 * nullary THUNK whose Loader-registered static cell callers force. The
 * retry worker ({@code b9}) is FUNCTION arity 1 over {@code [void]} at
 * 0W0R. ADR 0018 counts every post-unarise formal including the erased
 * VOID token; a REF-only application cannot satisfy a 2-formal
 * declaration and stays a PAP at any conforming Apply caller.
 *
 * <p>These vectors are seam-conformance data only, not compiled
 * producer acceptance: no Java here compares fresh Haskell output
 * against these bytes, and the emitted class below is a replay
 * scaffold, not the real module scaffold. Real owner/statics/CAF
 * registration and executable JVM verification remain owed; the CAF
 * cell join itself is exercised by the real helper envelope, and its
 * shape is covered by the existing tampered-manifest link refusal.
 *
 * <p>Run from the repository root:
 * {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/StmSeqMethodsCheck.java
 * && java -cp <classes> ghcjvm.compiler.finished.StmSeqMethodsCheck}.
 * An optional first argument overrides the repository root.
 */
public final class StmSeqMethodsCheck {
  private StmSeqMethodsCheck() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean condition) {
    checks++;
    if (!condition) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private record Slot(String file, String method, int index, String kind,
      int arity, int incomingR, int ops) {}

  private static final List<Slot> SLOTS = List.of(
      new Slot("write.json", "b7", 7, "function", 2, 1, 19),
      new Slot("raise.json", "b3", 3, "thunk", 0, 0, 8),
      new Slot("retry.json", "b9", 9, "function", 1, 0, 4));

  private static void expectVerifyRefusedFragment(
      String name, String json, String fragment) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(json);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = expected.getMessage() != null
          && expected.getMessage().contains(fragment);
    }
    check(name, refused);
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) throws Exception {
    Path base = args.length > 0 ? Paths.get(args[0]) : Paths.get("");
    Path dir = base.resolve(
        "tests/e2e/fixtures-finished-method/stm-seq-methods");
    List<FinishedModuleReplay.FinishedMethod> methods = new ArrayList<>();
    for (Slot slot : SLOTS) {
      String json = Files.readString(
          dir.resolve(slot.file()), StandardCharsets.UTF_8);
      methods.add(FinishedModuleReplay.decode(json));
    }
    for (int i = 0; i < SLOTS.size(); i++) {
      Slot slot = SLOTS.get(i);
      FinishedModuleReplay.FinishedMethod method = methods.get(i);
      FinishedModuleReplay.verify(method, methods);
      check(slot.file() + " owner", method.owner().equals("hs/test-unit/Worker"));
      check(slot.file() + " descriptor",
          method.descriptor().equals("(Lghcjvm/rts/Fiber;)I"));
      check(slot.file() + " max_locals", method.maxLocals() == 2);
      check(slot.file() + " single info", method.infos().size() == 1);
      FinishedModuleReplay.MethodInfo info = method.infos().get(0);
      check(slot.file() + " info index", info.index() == slot.index());
      check(slot.file() + " info kind",
          info.kind().name().toLowerCase().equals(slot.kind()));
      check(slot.file() + " formal arity", info.formalArity() == slot.arity());
      check(slot.file() + " incoming refs", info.incomingR() == slot.incomingR()
          && info.incomingW() == 0);
      check(slot.file() + " op count", method.code().size() == slot.ops());
    }

    // CAF contract: the raise worker declares a nullary THUNK info, so
    // the writer builds the Loader-registered cell and every reference
    // ENTERs the cell instead of jumping at the body.
    FinishedModuleReplay.FinishedMethod raise = methods.get(1);
    check("raise declares THUNK",
        raise.infos().get(0).kind()
            == FinishedModuleReplay.InfoKind.THUNK);

    // CAF-force shape: the write tail loads a statics cell and ENTERs it
    // through Apply.applyVoid; no body-Info load and no Fiber.next
    // putfield may appear in the tail.
    FinishedModuleReplay.FinishedMethod write = methods.get(0);
    boolean hasApplyVoid = false;
    boolean hasInfosLoad = false;
    boolean hasNextPut = false;
    boolean hasStaticsCellLoad = false;
    for (FinishedModuleReplay.Op op : write.code()) {
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.op().equals("invokestatic")
          && call.owner().equals("ghcjvm.rts.Apply")
          && call.name().equals("applyVoid")) {
        hasApplyVoid = true;
      }
      if (op instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield")
          && field.name().equals("infos")) {
        hasInfosLoad = true;
      }
      if (op instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("putfield")
          && field.name().equals("next")) {
        hasNextPut = true;
      }
      if (op instanceof FinishedModuleReplay.FieldOp field
          && field.op().equals("getfield")
          && field.name().equals("statics")) {
        hasStaticsCellLoad = true;
      }
    }
    check("write tail ENTERs through Apply.applyVoid", hasApplyVoid);
    check("write tail loads no body Info", !hasInfosLoad);
    check("write tail never sets Fiber.next", !hasNextPut);
    check("write tail loads the CAF cell from statics", hasStaticsCellLoad);

    // Declaration-order pin on these synthetic vectors only: the
    // single r-bank REF (incomingR 1) against the 2-formal
    // declaration ([unlifted, void]), with the TVar materialization
    // op preceding the VOID completion (Apply.applyVoid) in vector
    // order. This is seam conformance, not PAP execution and not
    // actual emitted bytes: whether REF alone stays a PAP at a
    // conforming Apply caller, and what an actual generated
    // forwarder raises, is executable behavior owed to
    // installed-program qualification. A bounded actual-generated
    // forwarder case (REF-only PAP, then VOID raising the exact
    // payload) remains the changed-ABI discriminator.
    int castAt = -1;
    int applyAt = -1;
    for (int i = 0; i < write.code().size(); i++) {
      FinishedModuleReplay.Op op = write.code().get(i);
      if (op instanceof FinishedModuleReplay.CheckCastOp cast
          && cast.cls().equals("ghcjvm.rts.TVar")) {
        castAt = i;
      }
      if (op instanceof FinishedModuleReplay.InvokeOp call
          && call.owner().equals("ghcjvm.rts.Apply")
          && call.name().equals("applyVoid")) {
        applyAt = i;
      }
    }
    check("write tail vector orders TVar cast before VOID completion",
        write.infos().get(0).formalArity() == 2
            && write.infos().get(0).incomingR() == 1
            && castAt >= 0 && applyAt > castAt);

    // Mechanical replay only: each decoded method replays into its own
    // method body; the descriptor travels verbatim from the document.
    ClassDesc owner = ClassDesc.of("hs.test_unit.Worker");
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

    // Refusal coverage. A retargeted Stm triple refuses at verify with
    // the carrier reason.
    String writeJson = Files.readString(
        dir.resolve("write.json"), StandardCharsets.UTF_8);
    expectVerifyRefusedFragment("unknown Stm.writeTVar triple refuses",
        writeJson.replace(
            "\"name\":\"writeTVar\",\"op\":\"invokestatic\"",
            "\"name\":\"writeTVarBogus\",\"op\":\"invokestatic\""),
        "unlisted static call");
    expectVerifyRefusedFragment("unknown Stm.retry triple refuses",
        Files.readString(dir.resolve("retry.json"), StandardCharsets.UTF_8)
            .replace("\"name\":\"retry\",\"op\":\"invokestatic\"",
                "\"name\":\"retryBogus\",\"op\":\"invokestatic\""),
        "unlisted static call");
    expectVerifyRefusedFragment("unknown Apply.applyVoid triple refuses",
        writeJson.replace(
            "\"name\":\"applyVoid\",\"op\":\"invokestatic\"",
            "\"name\":\"applyVoidBogus\",\"op\":\"invokestatic\""),
        "unlisted static call");

    // A TVar cast to a non-admitted class refuses at the coarse gate.
    expectVerifyRefusedFragment("TVar cast to Object refuses",
        writeJson.replace("\"class\":\"ghcjvm.rts.TVar\"",
            "\"class\":\"java.lang.Object\""),
        "not an admitted constructor");

    // A TVar cast whose bank load reads the receiver off a non-fiber
    // local refuses at the window: the getfield triple stays admitted,
    // so field admission passes and the r-bank feed check fires first,
    // before any transaction state is touched.
    expectVerifyRefusedFragment("TVar cast without r-bank feed refuses",
        writeJson.replace(
            "{\"op\":\"aload\",\"slot\":1},{\"descriptor\":\"[Ljava/lang/Object;\","
                + "\"name\":\"r\",\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"}",
            "{\"op\":\"aload\",\"slot\":0},{\"descriptor\":\"[Ljava/lang/Object;\","
                + "\"name\":\"r\",\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"}"),
        "not fed by Fiber.r array load");

    // A TVar cast that does not feed the exact Stm.writeTVar window
    // (here the post-cast statics load reads the wrong local) refuses
    // at the window.
    expectVerifyRefusedFragment("TVar cast outside writeTVar window refuses",
        writeJson.replace(
            "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},"
                + "{\"op\":\"aload\",\"slot\":0}",
            "{\"class\":\"ghcjvm.rts.TVar\",\"op\":\"checkcast\"},"
                + "{\"op\":\"aload\",\"slot\":1}"),
        "does not feed the exact Stm.writeTVar window");

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
