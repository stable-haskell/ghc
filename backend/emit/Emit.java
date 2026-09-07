// SPDX-License-Identifier: Apache-2.0
package ghcjvm.emit;

import java.lang.classfile.Attributes;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.attribute.ConstantValueAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.AccessFlag;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Optional;

/**
 * JDK 25 Class-File API emitter. Reads a Block encoding, writes a classfile.
 * Does not import spikes/classfile. Does not emit SourceFile (paths leak).
 * Does not emit {@code <clinit>}.
 */
public final class Emit {
  // MethodTypeDesc.ofDescriptor must not run in <clinit>: it touches
  // ConstantDescs, which is not safe during our class init (NPE in
  // PrimitiveClassDescImpl). Built lazily, like the classfile spike.
  private static ClassDesc bank() {
    return ClassDesc.of("ghcjvm.runtime.Bank");
  }

  private static ClassDesc boxI() {
    return ClassDesc.of("ghcjvm.runtime.I");
  }

  private static ClassDesc boxD() {
    return ClassDesc.of("ghcjvm.runtime.D");
  }

  private static MethodTypeDesc mt(String d) {
    return MethodTypeDesc.ofDescriptor(d);
  }

  private Emit() {}

  static final class Alt {
    final String tag;
    final List<Op> body;

    Alt(String tag, List<Op> body) {
      this.tag = tag;
      this.body = body;
    }
  }

  static final class Op {
    final String kind;
    final String form;
    final int[] args;
    final int[] dests;
    final int scrut;
    final int dest;
    final String text;
    final String label;
    final List<Alt> alts;

    Op(
        String kind,
        String form,
        int[] args,
        int[] dests,
        int scrut,
        int dest,
        String text,
        String label,
        List<Alt> alts) {
      this.kind = kind;
      this.form = form;
      this.args = args;
      this.dests = dests;
      this.scrut = scrut;
      this.dest = dest;
      this.text = text;
      this.label = label;
      this.alts = alts;
    }
  }

  static final class Join {
    final String label;
    final int[] params;
    final List<Op> body;

    Join(String label, int[] params, List<Op> body) {
      this.label = label;
      this.params = params;
      this.body = body;
    }
  }

  static final class Model {
    String identity;
    String className;
    String member;
    int slots;
    int params;
    List<Op> body = new ArrayList<>();
    List<Join> joins = new ArrayList<>();
    String cont;
  }

  public static void main(String[] args) throws Exception {
    String in = null;
    String out = null;
    String inspect = null;
    String sizes = null;
    for (int i = 0; i < args.length; i++) {
      switch (args[i]) {
        case "--in" -> in = args[++i];
        case "--out" -> out = args[++i];
        case "--inspect" -> inspect = args[++i];
        case "--sizes" -> sizes = args[++i];
        default -> {
          System.err.println(
              "usage: Emit --in BLOCK --out CLASS | --inspect CLASS | --sizes CLASS");
          System.exit(1);
        }
      }
    }
    if (inspect != null) {
      byte[] bytes = Files.readAllBytes(Path.of(inspect));
      System.out.println("clinit=" + inspectClinit(bytes));
      return;
    }
    if (sizes != null) {
      printSizes(Files.readAllBytes(Path.of(sizes)));
      return;
    }
    if (in == null || out == null) {
      System.err.println("usage: Emit --in BLOCK --out CLASS | --inspect CLASS");
      System.exit(1);
    }
    String text = Files.readString(Path.of(in), StandardCharsets.UTF_8);
    List<Model> models = parseAll(text);
    byte[] bytes = emit(models);
    List<VerifyError> verr = ClassFile.of().verify(bytes);
    if (!verr.isEmpty()) {
      System.err.println("library-verify: " + verr.get(0).getMessage());
      System.exit(2);
    }
    Files.write(Path.of(out), bytes);
  }

  static String inspectClinit(byte[] bytes) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel meth : cm.methods()) {
      if (!meth.methodName().equalsString("<clinit>")) {
        continue;
      }
      Optional<CodeAttribute> code = meth.findAttribute(Attributes.code());
      if (code.isEmpty()) {
        return "empty";
      }
      for (var el : code.get()) {
        if (el instanceof InvokeInstruction) {
          return "invoke";
        }
        if (el instanceof Instruction insn) {
          String n = insn.opcode().name();
          if ("RETURN".equals(n) || "NOP".equals(n)) {
            continue;
          }
          return "code";
        }
      }
      return "empty";
    }
    return "absent";
  }

  static void printSizes(byte[] bytes) {
    ClassModel cm = ClassFile.of().parse(bytes);
    System.out.println("pool=" + cm.constantPool().size());
    for (MethodModel meth : cm.methods()) {
      Optional<CodeAttribute> code = meth.findAttribute(Attributes.code());
      int n = 0;
      if (code.isPresent()) {
        n = code.get().codeLength();
      }
      System.out.println("code " + meth.methodName().stringValue() + "=" + n);
    }
  }

  static List<Model> parseAll(String text) {
    String[] raw = text.split("\n", -1);
    List<String> lines = new ArrayList<>();
    for (int i = 0; i < raw.length; i++) {
      if (!raw[i].isEmpty()) {
        lines.add(raw[i]);
      }
    }
    if (lines.isEmpty() || !"GHC-JVM-BLOCK-v0".equals(lines.get(0))) {
      throw new IllegalArgumentException("missing GHC-JVM-BLOCK-v0");
    }
    List<Model> out = new ArrayList<>();
    int i = 0;
    while (i < lines.size()) {
      if (!"GHC-JVM-BLOCK-v0".equals(lines.get(i))) {
        throw new IllegalArgumentException("bad line: " + lines.get(i));
      }
      i++;
      Model m = new Model();
      while (i < lines.size() && !"GHC-JVM-BLOCK-v0".equals(lines.get(i))) {
        String[] p = split(lines.get(i));
        if (p.length == 0) {
          i++;
          continue;
        }
        switch (p[0]) {
          case "identity" -> {
            m.identity = p[1];
            i++;
          }
          case "class" -> {
            m.className = p[1];
            i++;
          }
          case "member" -> {
            m.member = p[1];
            i++;
          }
          case "slots" -> {
            m.slots = Integer.parseInt(p[1]);
            i++;
          }
          case "params" -> {
            m.params = Integer.parseInt(p[1]);
            i++;
          }
          case "continue" -> {
            m.cont = p[1];
            i++;
          }
          case "join" -> {
            String lab = p[1];
            int[] ps = p.length > 2 ? csv(p[2]) : new int[0];
            i++;
            List<Op> body = new ArrayList<>();
            i = parseOps(lines, i, body, "endjoin");
            i++; // consume endjoin
            m.joins.add(new Join(lab, ps, body));
          }
          case "op" -> {
            List<Op> one = new ArrayList<>();
            i = parseOps(lines, i, one, "NO_TERM");
            m.body.addAll(one);
          }
          default -> throw new IllegalArgumentException("bad line: " + lines.get(i));
        }
      }
      if (m.className == null || m.member == null) {
        throw new IllegalArgumentException("block missing class or member");
      }
      out.add(m);
    }
    return out;
  }

  private static int parseOps(List<String> lines, int i, List<Op> out, String term) {
    while (i < lines.size()) {
      String[] p = split(lines.get(i));
      if (p.length == 0) {
        i++;
        continue;
      }
      if (p[0].equals(term) || (term.equals("NO_TERM") && (p[0].equals("join") || p[0].equals("endjoin")))) {
        return i;
      }
      if (p[0].equals("alt") || p[0].equals("endcase") || p[0].equals("endalt")) {
        return i;
      }
      if (!"op".equals(p[0])) {
        return i;
      }
      switch (p[1]) {
        case "APPLY" -> {
          String form = p[2];
          int[] args = new int[0];
          int[] dests = new int[0];
          for (int k = 3; k < p.length; k++) {
            if ("args".equals(p[k]) && k + 1 < p.length) {
              args = csv(p[++k]);
            } else if ("dests".equals(p[k]) && k + 1 < p.length) {
              dests = csv(p[++k]);
            }
          }
          out.add(new Op("APPLY", form, args, dests, 0, 0, null, null, List.of()));
          i++;
        }
        case "UNBOX" -> {
          out.add(new Op("UNBOX", p[2], new int[0], new int[0], Integer.parseInt(p[3]), Integer.parseInt(p[4]), null, null, List.of()));
          i++;
        }
        case "LIT" -> {
          out.add(new Op("LIT", null, new int[0], new int[0], 0, Integer.parseInt(p[3]), p[2], null, List.of()));
          i++;
        }
        case "JUMP" -> {
          String lab = p[2];
          int[] args = new int[0];
          for (int k = 3; k < p.length; k++) {
            if ("args".equals(p[k]) && k + 1 < p.length) {
              args = csv(p[++k]);
            }
          }
          out.add(new Op("JUMP", null, args, new int[0], 0, 0, null, lab, List.of()));
          i++;
        }
        case "RETURN" -> {
          int[] slots = p.length > 2 ? csv(p[2]) : new int[0];
          out.add(new Op("RETURN", null, new int[0], slots, 0, 0, null, null, List.of()));
          i++;
        }
        case "CASE" -> {
          int scrut = Integer.parseInt(p[2]);
          i++;
          List<Alt> alts = new ArrayList<>();
          while (i < lines.size()) {
            String[] q = split(lines.get(i));
            if (q.length > 0 && "endcase".equals(q[0])) {
              i++;
              break;
            }
            if (q.length < 2 || !"alt".equals(q[0])) {
              throw new IllegalArgumentException("expected alt: " + lines.get(i));
            }
            String tag = q[1];
            i++;
            List<Op> body = new ArrayList<>();
            i = parseOps(lines, i, body, "NO_TERM");
            alts.add(new Alt(tag, body));
          }
          out.add(new Op("CASE", null, new int[0], new int[0], scrut, 0, null, null, alts));
        }
        default -> throw new IllegalArgumentException("bad op " + p[1]);
      }
    }
    return i;
  }

  static byte[] emit(List<Model> models) {
    if (models.isEmpty()) {
      throw new IllegalArgumentException("no blocks");
    }
    String className = models.get(0).className;
    int slots = 0;
    List<String> members = new ArrayList<>();
    for (int i = 0; i < models.size(); i++) {
      Model m = models.get(i);
      if (m.className == null || !className.equals(m.className)) {
        throw new IllegalArgumentException("blocks of distinct classes");
      }
      if (m.member == null || m.member.isEmpty()) {
        throw new IllegalArgumentException("missing member");
      }
      if (members.contains(m.member)) {
        throw new IllegalArgumentException("duplicate member " + m.member);
      }
      members.add(m.member);
      if (m.slots > slots) {
        slots = m.slots;
      }
    }
    ClassDesc thisClass = ClassDesc.of(className);
    final int nslots = slots;
    List<Model> ordered = new ArrayList<>(models);
    ordered.sort(Comparator.comparing(m -> m.member));
    ClassFile cf = ClassFile.of();
    return cf.build(
        thisClass,
        clb -> {
          clb.withFlags(AccessFlag.PUBLIC, AccessFlag.SUPER);
          clb.withField(
              "SLOTS",
              ClassDesc.ofDescriptor("I"),
              fb -> {
                fb.withFlags(AccessFlag.PUBLIC, AccessFlag.STATIC, AccessFlag.FINAL);
                fb.with(ConstantValueAttribute.of(nslots));
              });
          for (int i = 0; i < ordered.size(); i++) {
            final Model one = ordered.get(i);
            clb.withMethodBody(
                one.member,
                mt("(Lghcjvm/runtime/Bank;)V"),
                ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                cob -> emitMethod(cob, one));
          }
        });
  }

  private static void emitMethod(CodeBuilder cob, Model m) {
    List<String> joinNames = new ArrayList<>();
    List<Label> joinLabels = new ArrayList<>();
    for (int j = 0; j < m.joins.size(); j++) {
      joinNames.add(m.joins.get(j).label);
      joinLabels.add(cob.newLabel());
    }
    boolean hasCont = m.cont != null && !m.cont.isEmpty();
    emitOps(cob, m.body, joinNames, joinLabels, m.joins, hasCont);
    if (hasCont) {
      cob.aload(0);
      cob.invokestatic(
          ClassDesc.of(m.className), m.cont, mt("(Lghcjvm/runtime/Bank;)V"));
      cob.return_();
    }
    for (int j = 0; j < m.joins.size(); j++) {
      cob.labelBinding(joinLabels.get(j));
      emitOps(cob, m.joins.get(j).body, joinNames, joinLabels, m.joins, false);
    }
  }

  private static void emitOps(
      CodeBuilder cob,
      List<Op> ops,
      List<String> joinNames,
      List<Label> joinLabels,
      List<Join> joins,
      boolean moreAfterList) {
    for (int i = 0; i < ops.size(); i++) {
      Op op = ops.get(i);
      switch (op.kind) {
        case "APPLY" -> emitApply(cob, op);
        case "UNBOX" -> emitUnbox(cob, op);
        case "LIT" -> emitLit(cob, op);
        case "JUMP" -> emitJump(cob, op, joinNames, joinLabels, joins);
        case "RETURN" -> emitReturn(cob, op);
        // moreAfterList: nested in an alt, or a shard continue follows.
        // i+1 < size alone is the same defect as treating CASE as
        // terminating — the inner CASE is last in the alt.
        case "CASE" -> emitCase(
            cob, op, joinNames, joinLabels, joins,
            i + 1 < ops.size() || moreAfterList);
        default -> throw new IllegalArgumentException("op " + op.kind);
      }
    }
  }

  private static void emitApply(CodeBuilder cob, Op op) {
    switch (op.form) {
      case "+#" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getLong", mt("(I)J"));
        cob.aload(0);
        loadInt(cob, op.args[1]);
        cob.invokevirtual(bank(), "getLong", mt("(I)J"));
        cob.ladd();
        cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
      }
      case "+##" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getDouble", mt("(I)D"));
        cob.aload(0);
        loadInt(cob, op.args[1]);
        cob.invokevirtual(bank(), "getDouble", mt("(I)D"));
        cob.dadd();
        cob.invokevirtual(bank(), "setDouble", mt("(ID)V"));
      }
      case "int2Double#" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getLong", mt("(I)J"));
        cob.l2d();
        cob.invokevirtual(bank(), "setDouble", mt("(ID)V"));
      }
      case "word2Int#" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getLong", mt("(I)J"));
        cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
      }
      case "(#,#)" -> {
        copySlot(cob, op.args[0], op.dests[0]);
        copySlot(cob, op.args[1], op.dests[1]);
      }
      case "I#" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.new_(boxI());
        cob.dup();
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getLong", mt("(I)J"));
        cob.invokespecial(boxI(), "<init>", mt("(J)V"));
        cob.invokevirtual(bank(), "setObj", mt("(ILjava/lang/Object;)V"));
      }
      case "D#" -> {
        cob.aload(0);
        loadInt(cob, op.dests[0]);
        cob.new_(boxD());
        cob.dup();
        cob.aload(0);
        loadInt(cob, op.args[0]);
        cob.invokevirtual(bank(), "getDouble", mt("(I)D"));
        cob.invokespecial(boxD(), "<init>", mt("(D)V"));
        cob.invokevirtual(bank(), "setObj", mt("(ILjava/lang/Object;)V"));
      }
      default -> throw new IllegalArgumentException("form " + op.form);
    }
  }

  private static void copyLong(CodeBuilder cob, int src, int dest) {
    cob.aload(0);
    loadInt(cob, dest);
    cob.aload(0);
    loadInt(cob, src);
    cob.invokevirtual(bank(), "getLong", mt("(I)J"));
    cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
  }

  /**
   * Slots are untyped in the IR (HIGH-3). Copying only the long lane
   * drops a boxed {@code I}/{@code D}. Copy both lanes.
   */
  private static void copySlot(CodeBuilder cob, int src, int dest) {
    copyLong(cob, src, dest);
    cob.aload(0);
    loadInt(cob, dest);
    cob.aload(0);
    loadInt(cob, src);
    cob.invokevirtual(bank(), "getObj", mt("(I)Ljava/lang/Object;"));
    cob.invokevirtual(bank(), "setObj", mt("(ILjava/lang/Object;)V"));
  }

  private static void emitUnbox(CodeBuilder cob, Op op) {
    cob.aload(0);
    loadInt(cob, op.dest);
    cob.aload(0);
    loadInt(cob, op.scrut);
    cob.invokevirtual(bank(), "getObj", mt("(I)Ljava/lang/Object;"));
    if ("I#".equals(op.form)) {
      cob.checkcast(boxI());
      cob.getfield(boxI(), "payload", ClassDesc.ofDescriptor("J"));
      cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
    } else if ("D#".equals(op.form)) {
      cob.checkcast(boxD());
      cob.getfield(boxD(), "payload", ClassDesc.ofDescriptor("D"));
      cob.invokevirtual(bank(), "setDouble", mt("(ID)V"));
    } else {
      throw new IllegalArgumentException("unbox " + op.form);
    }
  }

  private static void emitLit(CodeBuilder cob, Op op) {
    cob.aload(0);
    loadInt(cob, op.dest);
    String t = op.text;
    if (t.endsWith("#")) {
      t = t.substring(0, t.length() - 1);
    }
    if (t.indexOf('.') >= 0) {
      cob.ldc(Double.parseDouble(t));
      cob.invokevirtual(bank(), "setDouble", mt("(ID)V"));
    } else {
      cob.ldc(Long.parseLong(t));
      cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
    }
  }

  private static void emitJump(
      CodeBuilder cob, Op op, List<String> joinNames, List<Label> joinLabels, List<Join> joins) {
    int ji = joinNames.indexOf(op.label);
    if (ji < 0) {
      throw new IllegalArgumentException("unknown join " + op.label);
    }
    Join j = joins.get(ji);
    int n = op.args.length;
    if (n != j.params.length) {
      throw new IllegalArgumentException("jump arity");
    }
    // Parallel move. Sequential copySlot clobbers a self-jump that
    // permutes its own params (F2): k(y,x) became k(y,y).
    int longBase = 1;
    int objBase = 1 + 2 * n;
    for (int k = 0; k < n; k++) {
      cob.aload(0);
      loadInt(cob, op.args[k]);
      cob.invokevirtual(bank(), "getLong", mt("(I)J"));
      cob.lstore(longBase + 2 * k);
      cob.aload(0);
      loadInt(cob, op.args[k]);
      cob.invokevirtual(bank(), "getObj", mt("(I)Ljava/lang/Object;"));
      cob.astore(objBase + k);
    }
    for (int k = 0; k < n; k++) {
      cob.aload(0);
      loadInt(cob, j.params[k]);
      cob.lload(longBase + 2 * k);
      cob.invokevirtual(bank(), "setLong", mt("(IJ)V"));
      cob.aload(0);
      loadInt(cob, j.params[k]);
      cob.aload(objBase + k);
      cob.invokevirtual(bank(), "setObj", mt("(ILjava/lang/Object;)V"));
    }
    cob.goto_(joinLabels.get(ji));
  }

  private static void emitReturn(CodeBuilder cob, Op op) {
    cob.aload(0);
    cob.invokevirtual(bank(), "clearResults", mt("()V"));
    int[] slots = op.dests;
    for (int k = 0; k < slots.length; k++) {
      cob.aload(0);
      loadInt(cob, slots[k]);
      cob.invokevirtual(bank(), "addResult", mt("(I)V"));
    }
    cob.return_();
  }

  /**
   * Twin of {@code plan.py:_terminates}. Change both together.
   *
   * True when the last op already leaves the method or jumps to a join.
   * A CASE terminates only if every alternative terminates — the op
   * kind is not that property. Treating every CASE as terminating made
   * a nested fall-through CASE emit {@code clearResults; return} and
   * drop the rest of the block.
   */
  private static boolean terminates(List<Op> body) {
    if (body == null || body.isEmpty()) {
      return false;
    }
    Op last = body.get(body.size() - 1);
    String k = last.kind;
    if ("RETURN".equals(k) || "JUMP".equals(k)) {
      return true;
    }
    if ("CASE".equals(k)) {
      if (last.alts == null || last.alts.isEmpty()) {
        return false;
      }
      for (int i = 0; i < last.alts.size(); i++) {
        if (!terminates(last.alts.get(i).body)) {
          return false;
        }
      }
      return true;
    }
    return false;
  }

  private static void emitCase(
      CodeBuilder cob,
      Op op,
      List<String> joinNames,
      List<Label> joinLabels,
      List<Join> joins,
      boolean moreFollows) {
    cob.aload(0);
    loadInt(cob, op.scrut);
    cob.invokevirtual(bank(), "getLong", mt("(I)J"));
    // Full 64-bit compare. l2i made 2^32 look like 0# (F1).
    cob.lstore(1);
    Label def = cob.newLabel();
    Label after = cob.newLabel();
    List<Label> bodies = new ArrayList<>();
    int defAlt = -1;
    boolean needAfter = false;
    for (int a = 0; a < op.alts.size(); a++) {
      Alt alt = op.alts.get(a);
      if ("__DEFAULT".equals(alt.tag)) {
        defAlt = a;
        bodies.add(null);
        continue;
      }
      String tag = alt.tag;
      if (tag.endsWith("#")) {
        tag = tag.substring(0, tag.length() - 1);
      }
      Label body = cob.newLabel();
      bodies.add(body);
      cob.lload(1);
      cob.ldc(Long.parseLong(tag));
      cob.lcmp();
      cob.ifeq(body);
    }
    cob.goto_(def);
    for (int a = 0; a < op.alts.size(); a++) {
      if ("__DEFAULT".equals(op.alts.get(a).tag)) {
        continue;
      }
      cob.labelBinding(bodies.get(a));
      // Alt bodies continue to this CASE's after (or return). A nested
      // fall-through CASE is last in the alt, so moreAfterList is true.
      emitOps(cob, op.alts.get(a).body, joinNames, joinLabels, joins, true);
      if (!terminates(op.alts.get(a).body)) {
        cob.goto_(after);
        needAfter = true;
      }
    }
    cob.labelBinding(def);
    if (defAlt >= 0) {
      emitOps(cob, op.alts.get(defAlt).body, joinNames, joinLabels, joins, true);
      if (!terminates(op.alts.get(defAlt).body)) {
        needAfter = true;
      }
    } else {
      cob.aload(0);
      cob.invokevirtual(bank(), "clearResults", mt("()V"));
      cob.return_();
    }
    if (needAfter) {
      cob.labelBinding(after);
      if (!moreFollows) {
        cob.aload(0);
        cob.invokevirtual(bank(), "clearResults", mt("()V"));
        cob.return_();
      }
    }
  }

  private static void loadInt(CodeBuilder cob, int v) {
    switch (v) {
      case -1 -> cob.iconst_m1();
      case 0 -> cob.iconst_0();
      case 1 -> cob.iconst_1();
      case 2 -> cob.iconst_2();
      case 3 -> cob.iconst_3();
      case 4 -> cob.iconst_4();
      case 5 -> cob.iconst_5();
      default -> {
        if (v == (byte) v) {
          cob.bipush(v);
        } else if (v == (short) v) {
          cob.sipush(v);
        } else {
          cob.ldc(v);
        }
      }
    }
  }

  private static String[] split(String line) {
    return line.trim().split(" +");
  }

  private static int[] csv(String s) {
    if (s == null || s.isEmpty()) {
      return new int[0];
    }
    String[] p = s.split(",");
    int[] out = new int[p.length];
    for (int i = 0; i < p.length; i++) {
      out[i] = Integer.parseInt(p[i]);
    }
    return out;
  }
}
