// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.LinkedHashMap;

/**
 * Focused checks for the scheduling-spine consumer: the caller-supplied
 * {@link FinishedModuleReplay.SpineMethodScope} value plus the exact
 * straight-line resume prologue (optional single leading label, optional
 * exact stable reserve prefix, exactly one incoming bind sextuple abutting
 * the info pop, exactly N dense payload pop triples, N restore sextuples),
 * the Fiber mask read-only row, and the CatchFrame pushCompiled triple
 * with current-mask provenance.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -d <classes>
 * jvm/compiler/src/ghcjvm/compiler/finished/*.java
 * jvm/compiler/test/ghcjvm/compiler/finished/FinishedModuleSpineCheck.java
 * && java -cp <classes>
 * ghcjvm.compiler.finished.FinishedModuleSpineCheck}.
 */
public final class FinishedModuleSpineCheck {
  private FinishedModuleSpineCheck() {}

  private static int checks;
  private static int failures;

  private static final String BINDING =
      "{\"entity\":\"binding\",\"module\":\"M\",\"name\":\"v\",\"ns\":\"v\",\"unit\":\"u\"}";
  private static final String INFO0 =
      "{\"capture_words_full_width\":false,\"formal_arity\":1,"
          + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"thunk\","
          + "\"name\":\"e\",\"saved_r\":0,\"saved_w\":0}";

  /** Single-incoming resume info mirroring the native spine scope entry. */
  private static final String INFO_SPINE =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":1,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
          + "\"name\":\"s\",\"saved_r\":0,\"saved_w\":0}";

  /** Two-saved-REF resume info mirroring the native scopeTwo fixture. */
  private static final String INFO_SPINE2 =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":1,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
          + "\"name\":\"s\",\"saved_r\":2,\"saved_w\":0}";

  /** Single-saved-REF resume info for the legacy generic one-REF lane. */
  private static final String INFO_ONE =
      "{\"capture_words_full_width\":false,\"formal_arity\":0,"
          + "\"incoming_r\":1,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
          + "\"name\":\"s\",\"saved_r\":1,\"saved_w\":0}";

  private static final String BASE = "{\"binding\":%%BINDING%%,"
      + "\"code\":[%%CODE%%],"
      + "\"descriptor\":%%DESC%%,"
      + "\"doc_sha256\":%%DOCHASH%%,"
      + "\"infos\":[%%INFOS%%],"
      + "\"max_locals\":%%LOCALS%%,"
      + "\"method_schema\":%%SCHEMA%%,"
      + "\"name\":%%NAME%%,"
      + "\"owner\":%%OWNER%%,"
      + "\"profile\":%%PROFILE%%,"
      + "\"source_sha256\":%%SRCHASH%%}";

  private static final FinishedModuleReplay.Binding BINDING_REC =
      new FinishedModuleReplay.Binding("binding", "u", "M", "v", "v", null, null);
  private static final FinishedModuleReplay.MethodInfo SPINE_INFO_REC =
      new FinishedModuleReplay.MethodInfo(0,
          FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 0, false);
  private static final FinishedModuleReplay.MethodInfo SPINE_INFO_REC2 =
      new FinishedModuleReplay.MethodInfo(0,
          FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 2, false);

  private static String docWith(String code, String infos, int locals) {
    Map<String, String> m = new LinkedHashMap<>();
    m.put("%%BINDING%%", BINDING);
    m.put("%%CODE%%", code);
    m.put("%%DESC%%", "\"(Lghcjvm/rts/Fiber;)I\"");
    m.put("%%DOCHASH%%", "\"" + "a".repeat(64) + "\"");
    m.put("%%INFOS%%", infos);
    m.put("%%LOCALS%%", Integer.toString(locals));
    m.put("%%SCHEMA%%", "1");
    m.put("%%NAME%%", "\"b0\"");
    m.put("%%OWNER%%", "\"hs/u/M\"");
    m.put("%%PROFILE%%", "\"mplan-method-v1\"");
    m.put("%%SRCHASH%%", "\"" + "b".repeat(64) + "\"");
    String out = BASE;
    for (Map.Entry<String, String> e : m.entrySet()) {
      out = out.replace(e.getKey(), e.getValue());
    }
    return out;
  }

  private static FinishedModuleReplay.SpineMethodScope scopeOf(
      int saved, Integer... live) {
    return FinishedModuleReplay.SpineMethodScope.of(
        BINDING_REC, SPINE_INFO_REC, saved, Set.of(live));
  }

  private static String vc(String owner, String name, String descriptor) {
    return "{\"descriptor\":\"" + descriptor + "\",\"name\":\"" + name
        + "\",\"op\":\"invokevirtual\",\"owner\":\"" + owner + "\"}";
  }

  private static String sc(String owner, String name, String descriptor) {
    return "{\"descriptor\":\"" + descriptor + "\",\"name\":\"" + name
        + "\",\"op\":\"invokestatic\",\"owner\":\"" + owner + "\"}";
  }

  private static String aload(int slot) {
    return "{\"op\":\"aload\",\"slot\":" + slot + "}";
  }

  private static String astore(int slot) {
    return "{\"op\":\"astore\",\"slot\":" + slot + "}";
  }

  private static String ldc(int value) {
    return "{\"op\":\"ldc_int\",\"value\":" + value + "}";
  }

  private static String labelOp(String name) {
    return "{\"name\":\"" + name + "\",\"op\":\"label\"}";
  }

  private static String branch(String op, String target) {
    return "{\"op\":\"" + op + "\",\"target\":\"" + target + "\"}";
  }

  private static String rGet() {
    return "{\"descriptor\":\"[Ljava/lang/Object;\",\"name\":\"r\","
        + "\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  }

  private static String maskGet() {
    return "{\"descriptor\":\"I\",\"name\":\"mask\","
        + "\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  }

  private static String maskPut() {
    return "{\"descriptor\":\"I\",\"name\":\"mask\","
        + "\"op\":\"putfield\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  }

  private static String forgedMaskGet() {
    return "{\"descriptor\":\"J\",\"name\":\"mask\","
        + "\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Fiber\"}";
  }

  private static String castR1() {
    return "{\"class\":\"ghcjvm.rts.Con$R1\",\"op\":\"checkcast\"}";
  }

  private static String r0Get() {
    return "{\"descriptor\":\"Ljava/lang/Object;\",\"name\":\"r0\","
        + "\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Con$R1\"}";
  }

  private static String r1Get() {
    return "{\"descriptor\":\"Ljava/lang/Object;\",\"name\":\"r1\","
        + "\"op\":\"getfield\",\"owner\":\"ghcjvm.rts.Con$R1\"}";
  }

  private static String popR() {
    return vc("ghcjvm.rts.Fiber", "popR", "()Ljava/lang/Object;");
  }

  private static final String PUSH_COMPILED =
      "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)Z";

  private static String pushCompiled(String descriptor) {
    return sc("ghcjvm.rts.CatchFrame", "pushCompiled", descriptor);
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static void expectSpineAccepted(String name, String document,
      FinishedModuleReplay.SpineMethodScope scope) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verifyWithSpineScopes(
          method, List.of(method), List.of(scope));
      ok = true;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, ok);
  }

  private static void expectSpineRefused(String name, String document,
      List<FinishedModuleReplay.SpineMethodScope> scopes) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verifyWithSpineScopes(method, List.of(method), scopes);
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectDocRefused(String name, String document) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verify(method, List.of(method));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  private static void expectDocAccepted(String name, String document) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verify(method, List.of(method));
      ok = true;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, ok);
  }

  /** Replays a doc through the scoped lane; any refusal fails the check. */
  private static void expectSpineReplayAccepted(String name, String document,
      FinishedModuleReplay.SpineMethodScope scope) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      ClassDesc owner = ClassDesc.of("finishedcheck.SpineReplayEcho");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody("b0",
          mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replayWithSpineScopes(
              cb, method, List.of(method), List.of(scope))));
      ok = bytes.length > 0;
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, ok);
  }

  /** Replays a doc through the generic lane and expects a refusal. */
  private static void expectReplayRefused(String name, String document) {
    boolean refused = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      ClassDesc owner = ClassDesc.of("finishedcheck.SpineReplayEcho");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      ClassFile.of().build(owner, clb -> clb.withMethodBody("b0",
          mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, method, List.of(method))));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      refused = true;
    }
    check(name, refused);
  }

  /** Replays a doc and pins exact opcode counts with an IRETURN terminal. */
  private static void expectReplay(
      String name, String document, Opcode opcode, int hits) {
    boolean ok = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(document);
      FinishedModuleReplay.verify(method, List.of(method));
      ClassDesc owner = ClassDesc.of("finishedcheck.SpineMaskEcho");
      MethodTypeDesc mt = MethodTypeDesc.of(ConstantDescs.CD_int,
          ClassDesc.of("ghcjvm.rts.Fiber"));
      byte[] bytes = ClassFile.of().build(owner, clb -> clb.withMethodBody("b0",
          mt, ClassFile.ACC_PRIVATE,
          cb -> FinishedModuleReplay.replay(cb, method, List.of(method))));
      List<String> names = new ArrayList<>();
      int found = 0;
      for (CodeElement e : ClassFile.of().parse(bytes)
          .methods().stream().filter(mm -> mm.methodName().stringValue().equals("b0"))
          .findFirst().orElseThrow().code().orElseThrow().elementList()) {
        if (e instanceof Instruction in) {
          names.add(in.opcode().name());
          if (in.opcode() == opcode) {
            found++;
          }
        }
      }
      ok = found == hits
          && !names.isEmpty() && names.get(names.size() - 1).equals("IRETURN");
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check(name, ok);
  }

  /** Entry point; fails loud with a nonzero exit on any red check. */
  public static void main(String[] args) {
    String bind4 = aload(1) + "," + rGet() + "," + ldc(0) + ","
        + "{\"op\":\"aaload\"}," + astore(4);
    String infoPop = aload(1) + "," + popR() + ",{\"op\":\"pop\"}";
    String pay2 = aload(1) + "," + popR() + "," + astore(2);
    String pay3 = aload(1) + "," + popR() + "," + astore(3);
    String restore0 = aload(1) + "," + rGet() + "," + ldc(0) + ","
        + aload(2) + ",{\"op\":\"aastore\"}";
    String restore1 = aload(1) + "," + rGet() + "," + ldc(1) + ","
        + aload(3) + ",{\"op\":\"aastore\"}";
    String body = ldc(0) + ",{\"op\":\"ireturn\"}";
    String spineTwo = String.join(",",
        List.of(bind4, infoPop, pay2, pay3, restore0, restore1, body));
    String spineDoc = docWith(spineTwo, INFO_SPINE2, 5);
    FinishedModuleReplay.SpineMethodScope two =
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, SPINE_INFO_REC2,
            List.of(2, 3), Set.of(2, 3, 4),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 4)));

    expectSpineAccepted(
        "spine scope binds incoming before two payload pops and restores",
        spineDoc, two);
    expectSpineAccepted(
        "spine scope with no payloads verifies",
        docWith(bind4 + "," + infoPop + "," + body, INFO_SPINE, 5),
        scopeOf(0, 4));

    String reservePrefix = String.join(",",
        List.of(labelOp("b0"), aload(1), ldc(1), ldc(0),
            vc("ghcjvm.rts.Fiber", "reserveCurrentSegment", "(II)Z"),
            branch("ifne", "resume"), aload(1),
            vc("ghcjvm.rts.Fiber", "reserveFailed", "()I"),
            "{\"op\":\"ireturn\"}", labelOp("resume")));
    expectSpineAccepted(
        "spine scope keeps the exact prologue behind the stable prefix",
        docWith(reservePrefix + "," + spineTwo, INFO_SPINE2, 5), two);
    expectDocRefused("default generic verify refuses the two-payload prologue",
        spineDoc);
    expectSpineRefused("empty scope list keeps the generic one-REF refusal",
        spineDoc, List.of());
    FinishedModuleReplay.SpineMethodScope foreignOwner =
        new FinishedModuleReplay.SpineMethodScope(
            "binding(foreign)", two.entryInfo(), 2, Set.of(2, 3, 4),
            List.of(2, 3),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 4)));
    expectSpineRefused("spine scope with a foreign owner refuses",
        spineDoc, List.of(foreignOwner));
    FinishedModuleReplay.SpineMethodScope foreignEntry =
        new FinishedModuleReplay.SpineMethodScope(
            two.owner(), "info(foreign)", 2, Set.of(2, 3, 4),
            List.of(2, 3),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 4)));
    expectSpineRefused("spine scope with a foreign entry refuses",
        spineDoc, List.of(foreignEntry));
    String oneRefDoc = docWith(String.join(",",
        List.of(bind4, infoPop, pay2, restore0, body)), INFO_ONE, 5);
    expectDocAccepted("generic one-REF resume keeps passing", oneRefDoc);
    expectSpineReplayAccepted("scoped replay carries the matching context",
        spineDoc, two);
    expectReplayRefused("generic replay refuses the two-payload prologue",
        spineDoc);

    expectSpineRefused("spine scope with the wrong saved count refuses",
        spineDoc, List.of(scopeOf(3, 2, 3, 4, 5)));
    expectSpineRefused("spine scope with a late bind refuses",
        docWith(String.join(",",
            List.of(bind4, aload(2), infoPop, pay2, pay3, restore0, restore1, body)),
            INFO_SPINE2, 5),
        List.of(two));
    expectSpineRefused("spine scope with an inserted call refuses",
        docWith(String.join(",",
            List.of(bind4, infoPop, pay2, aload(1),
                vc("ghcjvm.rts.Fiber", "clearResultBank", "()V"),
                pay3, restore0, restore1, body)),
            INFO_SPINE2, 6),
        List.of(two));
    expectSpineRefused("spine scope with a payload-local incoming refuses",
        docWith(String.join(",",
            List.of(aload(1), rGet(), ldc(0), "{\"op\":\"aaload\"}", astore(2),
                infoPop, pay2, pay3, restore0, restore1, body)),
            INFO_SPINE2, 5),
        List.of(two));
    FinishedModuleReplay.SpineMethodScope twoDup =
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, SPINE_INFO_REC2,
            List.of(2, 4), Set.of(2, 3, 4),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 4)));
    expectSpineRefused("duplicate spine scopes refuse",
        spineDoc, List.of(two, two));
    expectSpineRefused("duplicate spine scopes with differing vectors refuse",
        spineDoc, List.of(two, twoDup));
    String infoOther =
        "{\"capture_words_full_width\":false,\"formal_arity\":0,"
            + "\"incoming_r\":1,\"incoming_w\":0,\"index\":1,\"kind\":\"return-point\","
            + "\"name\":\"s9\",\"saved_r\":0,\"saved_w\":0}";
    FinishedModuleReplay.MethodInfo otherRec =
        new FinishedModuleReplay.MethodInfo(1,
            FinishedModuleReplay.InfoKind.RETURN_POINT, "s9", 0, 0, 1, 0, 0, false);
    FinishedModuleReplay.SpineMethodScope other =
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, otherRec,
            List.of(), Set.of(4),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 4)));
    expectSpineRefused("ambiguous spine scopes refuse",
        docWith(spineTwo, INFO_SPINE2 + "," + infoOther, 5),
        List.of(two, other));

    String infoSaved1 =
        "{\"capture_words_full_width\":false,\"formal_arity\":0,"
            + "\"incoming_r\":1,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
            + "\"name\":\"s\",\"saved_r\":1,\"saved_w\":0}";
    FinishedModuleReplay.MethodInfo saved1Rec =
        new FinishedModuleReplay.MethodInfo(0,
            FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 1, 0, 1, false);
    String bind7 = aload(1) + "," + rGet() + "," + ldc(0) + ","
        + "{\"op\":\"aaload\"}," + astore(7);
    String pay6 = aload(1) + "," + popR() + "," + astore(6);
    String pay8 = aload(1) + "," + popR() + "," + astore(8);
    expectSpineAccepted("spine scope with a sparse single payload local validates",
        docWith(bind7 + "," + infoPop + "," + pay6 + "," + body, infoSaved1, 8),
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, saved1Rec,
            List.of(6), Set.of(6, 7),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 7))));
    expectSpineAccepted("spine scope with sparse payload locals validates",
        docWith(bind7 + "," + infoPop + "," + pay6 + "," + pay8 + "," + body,
            INFO_SPINE2, 9),
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, SPINE_INFO_REC2,
            List.of(6, 8), Set.of(6, 7, 8),
            List.of(new FinishedModuleReplay.IncomingBinding("ref", 7))));
    String infoVoid =
        "{\"capture_words_full_width\":false,\"formal_arity\":0,"
            + "\"incoming_r\":0,\"incoming_w\":0,\"index\":0,\"kind\":\"return-point\","
            + "\"name\":\"s\",\"saved_r\":1,\"saved_w\":0}";
    FinishedModuleReplay.MethodInfo voidRec =
        new FinishedModuleReplay.MethodInfo(0,
            FinishedModuleReplay.InfoKind.RETURN_POINT, "s", 0, 0, 0, 0, 1, false);
    expectSpineAccepted("spine scope with no incoming lanes binds nothing",
        docWith(infoPop + "," + pay3 + "," + body, infoVoid, 4),
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, voidRec,
            List.of(3), Set.of(3), List.of()));
    expectSpineAccepted("spine scope with a dead incoming lane binds nothing",
        docWith(infoPop + "," + pay8 + "," + body, infoSaved1, 9),
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, saved1Rec,
            List.of(8), Set.of(8), List.of()));
    String mvarBind5 = aload(1) + "," + rGet() + "," + ldc(0) + ","
        + "{\"op\":\"aaload\"}," + castR1() + "," + r0Get() + "," + astore(5);
    FinishedModuleReplay.SpineMethodScope mvarScope =
        FinishedModuleReplay.SpineMethodScope.of(BINDING_REC, saved1Rec,
            List.of(8), Set.of(5, 8),
            List.of(new FinishedModuleReplay.IncomingBinding("mvar", 5)));
    String mvarDoc = docWith(mvarBind5 + "," + infoPop + "," + pay8 + "," + body,
        infoSaved1, 9);
    expectSpineAccepted("spine scope may project its incoming lane through Con$R1",
        mvarDoc, mvarScope);
    expectSpineRefused("scoped projection without its context keeps the generic refusal",
        mvarDoc, List.of());
    expectSpineRefused("spine scope with a forged projection field refuses",
        docWith(aload(1) + "," + rGet() + "," + ldc(0) + ","
            + "{\"op\":\"aaload\"}," + castR1() + "," + r1Get() + "," + astore(5)
            + "," + infoPop + "," + pay8 + "," + body, infoSaved1, 9),
        List.of(mvarScope));

    String maskRead = aload(1) + "," + maskGet() + ",{\"op\":\"pop\"}," + body;
    String maskDoc = docWith(maskRead, INFO0, 2);
    boolean maskRoundtrips = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(maskDoc);
      FinishedModuleReplay.verify(method, List.of(method));
      maskRoundtrips = method.code().contains(new FinishedModuleReplay.FieldOp(
          "getfield", "ghcjvm.rts.Fiber", "mask", "I"));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check("decode mask getfield roundtrips to the exact triple", maskRoundtrips);
    expectReplay("replay reads the Fiber mask with one getfield", maskDoc,
        Opcode.GETFIELD, 1);

    String install = String.join(",",
        List.of(aload(1), aload(2), aload(3), aload(1), maskGet(),
            pushCompiled(PUSH_COMPILED), branch("ifne", "ok"), aload(1),
            vc("ghcjvm.rts.Fiber", "reserveFailed", "()I"),
            "{\"op\":\"ireturn\"}", labelOp("ok"), body));
    String installDoc = docWith(install, INFO0, 4);
    boolean installRoundtrips = false;
    try {
      FinishedModuleReplay.FinishedMethod method =
          FinishedModuleReplay.decode(installDoc);
      FinishedModuleReplay.verify(method, List.of(method));
      installRoundtrips = method.code().contains(new FinishedModuleReplay.InvokeOp(
          "invokestatic", "ghcjvm.rts.CatchFrame", "pushCompiled", PUSH_COMPILED));
    } catch (FinishedModuleReplay.FinishedRefused expected) {
      // Reported by check below.
    }
    check("decode pushCompiled roundtrips to the exact triple", installRoundtrips);
    expectReplay("replay installs the catch frame with one invokestatic",
        installDoc, Opcode.INVOKESTATIC, 1);

    expectDocRefused("constant mask install refuses",
        docWith(String.join(",",
            List.of(aload(1), aload(2), aload(3), ldc(0),
                pushCompiled(PUSH_COMPILED), "{\"op\":\"pop\"}", body)),
            INFO0, 4));
    expectDocRefused("putfield to the Fiber mask refuses",
        docWith(aload(1) + "," + ldc(3) + "," + maskPut() + "," + body, INFO0, 2));
    expectDocRefused("forged pushCompiled descriptor refuses",
        docWith(String.join(",",
            List.of(aload(1), aload(2), aload(3), aload(1), maskGet(),
                pushCompiled(
                    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Info;Ljava/lang/Object;I)I"),
                "{\"op\":\"pop\"}", body)),
            INFO0, 4));
    expectDocRefused("forged mask descriptor refuses",
        docWith(aload(1) + "," + forgedMaskGet() + ",{\"op\":\"pop\"}," + body,
            INFO0, 2));

    System.out.println("checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
