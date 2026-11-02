// SPDX-License-Identifier: Apache-2.0
package ghcjvm.runtime;

import java.lang.classfile.Attributes;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.attribute.StackMapTableAttribute;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.util.List;
import java.util.Optional;

/**
 * Generated classes enter the JVM only through {@link #define}. Verification
 * and a non-empty {@code <clinit>} check are preconditions of
 * {@code defineClass}: an unverified or initializing class is refused, not
 * defined, so it cannot be executed. Launch has no {@code Class.forName}
 * path on the application loader for a generated class.
 *
 * Stack-map presence is named when a major-50+ method with control flow
 * lacks a StackMapTable, instead of collapsing into a generic VerifyError.
 */
public final class Loader extends ClassLoader {
  /** Java 6. StackMapTable is required for branched code at this version. */
  public static final int STACK_MAP_MAJOR = 50;

  public Loader() {
    super(Loader.class.getClassLoader());
  }

  /**
   * Typed refusal. Not a crash: Launch catches this and does not invoke.
   */
  public static final class Unverified extends Exception {
    public final String reason;
    public final String identity;
    public final String jvmName;

    public Unverified(String reason, String identity, String jvmName, String detail) {
      super(reason + (identity.isEmpty() ? "" : " identity=" + identity)
          + (detail == null || detail.isEmpty() ? "" : " " + detail));
      this.reason = reason;
      this.identity = identity == null ? "" : identity;
      this.jvmName = jvmName == null ? "" : jvmName;
    }
  }

  public Class<?> define(String binaryName, byte[] bytes) throws Unverified {
    return define(binaryName, bytes, null);
  }

  public Class<?> define(String binaryName, byte[] bytes, String member)
      throws Unverified {
    String jvmName = member == null || member.isEmpty()
        ? binaryName
        : binaryName + "." + member;
    String identity = identityOf(binaryName, member);
    check(bytes, identity, jvmName);
    return defineClass(binaryName, bytes, 0, bytes.length);
  }

  static void check(byte[] bytes, String identity, String jvmName)
      throws Unverified {
    ClassFile cf = ClassFile.of();
    ClassModel model;
    try {
      model = cf.parse(bytes);
    } catch (RuntimeException ex) {
      throw new Unverified("class-format", identity, jvmName, ex.getMessage());
    }
    // D-033: a generated class is a plain Object subclass. Any other
    // superclass (or an interface flag, or a missing superclass) would
    // run unchecked initializer code during Class.forName.
    if ((model.flags().flagsMask() & ClassFile.ACC_INTERFACE) != 0
        || model.superclass().isEmpty()
        || !model.superclass().get().asInternalName().equals("java/lang/Object")) {
      throw new Unverified("superclass", identity, jvmName,
          model.superclass().map(e -> e.asInternalName()).orElse("<none>"));
    }
    // D-042: initializing this class also runs the <clinit> of any direct
    // superinterface that declares a default method. Refuse interfaces.
    if (!model.interfaces().isEmpty()) {
      throw new Unverified("interfaces", identity, jvmName,
          model.interfaces().get(0).asInternalName());
    }
    int major = model.majorVersion();
    if (major >= STACK_MAP_MAJOR) {
      for (MethodModel meth : model.methods()) {
        Optional<CodeAttribute> code = meth.findAttribute(Attributes.code());
        if (code.isEmpty()) {
          continue;
        }
        if (needsStackMap(code.get()) && !hasStackMapTable(code.get())) {
          throw new Unverified("stack-map-missing", identity, jvmName, "");
        }
      }
    }
    List<VerifyError> errs = cf.verify(bytes);
    if (!errs.isEmpty()) {
      throw new Unverified("verify-error", identity, jvmName, errs.get(0).getMessage());
    }
    String clinit = clinitKind(model);
    if (!"absent".equals(clinit) && !"empty".equals(clinit)) {
      throw new Unverified("clinit", identity, jvmName, clinit);
    }
  }

  /**
   * Same classification as {@code Emit.inspectClinit}: absent / empty /
   * invoke / code. A non-empty {@code <clinit>} evaluates something;
   * generated classes must not.
   */
  static String clinitKind(ClassModel cm) {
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

  static boolean hasStackMapTable(CodeAttribute code) {
    return code.findAttribute(Attributes.stackMapTable()).isPresent();
  }

  static boolean needsStackMap(CodeAttribute code) {
    for (var el : code) {
      if (el instanceof BranchInstruction
          || el instanceof TableSwitchInstruction
          || el instanceof LookupSwitchInstruction) {
        return true;
      }
    }
    return false;
  }

  /**
   * Inverse of {@code naming.names.parse_qualified}. Kept here so the
   * diagnostic can name the JSTG identity on the loader path; a test
   * binds the two.
   */
  static String identityOf(String binary, String member) {
    if (member == null || member.isEmpty() || binary == null) {
      return "";
    }
    String q = binary + "." + member;
    String[] parts = q.split("\\.");
    if (parts.length != 4 || !"ghcjvm".equals(parts[0])) {
      return "";
    }
    String pkg = parts[1];
    String module = parts[2];
    String mem = parts[3];
    if (!pkg.startsWith("p") || pkg.length() != 65) {
      return "";
    }
    String digest = pkg.substring(1);
    for (int i = 0; i < digest.length(); i++) {
      char c = digest.charAt(i);
      if (!((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f'))) {
        return "";
      }
    }
    int at = mem.lastIndexOf("$s");
    if (at < 0) {
      return "";
    }
    String encoded = mem.substring(0, at);
    String occ = unescapeOcc(encoded);
    if (occ == null) {
      return "";
    }
    return module + "." + occ;
  }

  static String unescapeOcc(String encoded) {
    StringBuilder out = new StringBuilder();
    for (int i = 0; i < encoded.length(); i++) {
      char ch = encoded.charAt(i);
      if (ch != '$') {
        out.append(ch);
        continue;
      }
      if (i + 1 >= encoded.length()) {
        return null;
      }
      char code = encoded.charAt(i + 1);
      if (code == 'd') {
        out.append('$');
      } else if (code == 'p') {
        out.append('\'');
      } else {
        return null;
      }
      i++;
    }
    return out.toString();
  }
}
