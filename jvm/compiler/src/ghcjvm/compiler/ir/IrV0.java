// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.ir;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * Native-plusOne IR v0: a tiny builder for exactly one shape, the raw
 * {@code Int#} worker {@code plusOne# x = x +# 1}.
 *
 * <p>Three nodes only: {@code Param} (a raw unboxed {@code I64} input --
 * never a boxed closure), {@code ConstI64}, {@code PrimAddInt}. There
 * is deliberately no {@code UnboxInt} node: evaluated-box-to-payload
 * unboxing and forcing stay caller/assembler-owned under the existing
 * lowering, and the captured JSTG must confirm the worker shape rather
 * than assuming it from the {@code plusOne} name.
 *
 * <p>Builder API only: byte serialization is pending a concrete format
 * (no magic, opcodes, endianness, or widths are frozen by v0), so this
 * class offers no encode/decode.
 *
 * <p>Node value types: {@link Ty#I64} on every node. There is
 * deliberately no other type tag: v0 carries 64-bit integers only.
 *
 * <p>Caller-evaluates precondition: every {@code Param} must already be
 * the evaluated payload (unboxing/forcing happened caller-side). v0
 * emits no eval, enter, or update code, so passing anything else is a
 * caller bug this builder cannot detect. The v0 result stays unboxed
 * {@link Ty#I64}; reboxing into an {@code Int} constructor is the
 * caller's job, never the IR's.
 *
 * <p>Full refusal list (every entry is enforced, fail-closed):
 * R3 node count {@code > 64}; R5 operand id out of range or not yet
 * defined (forward references forbidden: operands must be strictly
 * earlier nodes); R6 type mismatch ({@code PrimAddInt} operands must
 * be {@code I64}); R7 duplicate or non-dense param index (params must
 * be introduced in ascending dense order from 0); R8 finishing with
 * zero nodes; R9 root node not {@code I64} (covers boxed results: no
 * rebox node exists in v0); R11 builder use after {@code finish};
 * R13 null/blank function name; R14 non-I64 payload (no such builder
 * method exists; any future one must refuse here rather than widen v0
 * silently).
 */
public final class IrV0 {
  private IrV0() {}

  /** Maximum nodes per function. */
  public static final int MAX_NODES = 64;

  /** v0 opcodes. */
  public static final int OP_PARAM = 1;
  public static final int OP_CONST_I64 = 2;
  public static final int OP_PRIM_ADD_INT = 3;

  /** v0 value-type tags. */
  public enum Ty {
    /** An unboxed 64-bit integer (every node). */
    I64
  }

  /** Thrown for every R3..R14 refusal. Fail-closed, unchecked. */
  public static final class Refused extends IllegalArgumentException {
    private static final long serialVersionUID = 1L;

    public Refused(String reason) {
      super("IrV0 refused: " + Objects.requireNonNull(reason));
    }
  }

  /**
   * A single built node. Operand ids are strictly smaller node indices.
   * A plain class (not a record): the operand array needs value
   * equality, which a record's default {@code equals} does not give.
   */
  public static final class Node {
    private final int opcode;
    private final Ty ty;
    private final long imm;
    private final int[] operands;

    public Node(int opcode, Ty ty, long imm, int[] operands) {
      this.opcode = opcode;
      this.ty = Objects.requireNonNull(ty, "ty");
      this.imm = imm;
      this.operands = operands.clone();
    }

    public int opcode() {
      return opcode;
    }

    public Ty ty() {
      return ty;
    }

    public long imm() {
      return imm;
    }

    public int[] operands() {
      return operands.clone();
    }

    @Override
    public boolean equals(Object o) {
      if (!(o instanceof Node n)) {
        return false;
      }
      return opcode == n.opcode && ty == n.ty && imm == n.imm
          && java.util.Arrays.equals(operands, n.operands);
    }

    @Override
    public int hashCode() {
      int h = Integer.hashCode(opcode) * 31 + ty.hashCode();
      h = h * 31 + Long.hashCode(imm);
      return h * 31 + java.util.Arrays.hashCode(operands);
    }

    @Override
    public String toString() {
      return "Node[" + opcode + "," + ty + "," + imm + ","
          + java.util.Arrays.toString(operands) + "]";
    }
  }

  /** A finished function: name, nodes in id order, root node id. */
  public record IrFunc(String name, List<Node> nodes, int root) {
    public IrFunc {
      Objects.requireNonNull(name, "name");
      nodes = List.copyOf(nodes);
    }
  }

  /** Mutable v0 builder. Single use: {@code finish} seals it (R11). */
  public static final class Builder {
    private final List<Node> nodes = new ArrayList<>();
    private int params = 0;
    private boolean done = false;

    private int append(Node node) {
      if (done) {
        throw new Refused("R11 builder already finished");
      }
      if (nodes.size() >= MAX_NODES) {
        throw new Refused("R3 node cap " + MAX_NODES + " exceeded");
      }
      nodes.add(node);
      return nodes.size() - 1;
    }

    private Node get(int id) {
      if (id < 0 || id >= nodes.size()) {
        throw new Refused("R5 operand " + id + " out of range");
      }
      return nodes.get(id);
    }

    /**
     * Introduces raw-`Int#` param {@code index}; must be dense ascending
     * from 0 (R7). The param is unboxed {@code I64}, never a closure.
     */
    public int param(int index) {
      if (index != params) {
        throw new Refused("R7 param index " + index + " not dense next " + params);
      }
      params++;
      return append(new Node(OP_PARAM, Ty.I64, index, new int[] {}));
    }

    /** An unboxed 64-bit literal (R14: no other literal type exists). */
    public int constI64(long value) {
      return append(new Node(OP_CONST_I64, Ty.I64, value, new int[] {}));
    }

    /** Unboxed add; both operands must be {@code I64} nodes (R6). */
    public int primAddInt(int lhs, int rhs) {
      Node l = get(lhs);
      Node r = get(rhs);
      if (l.ty() != Ty.I64 || r.ty() != Ty.I64) {
        throw new Refused("R6 primAddInt operands must be I64");
      }
      return append(new Node(OP_PRIM_ADD_INT, Ty.I64, 0, new int[] {lhs, rhs}));
    }

    /**
     * Finishes the function. Refuses empty node lists (R8) and a
     * non-{@code I64} root (R9: a boxed result has no v0 node, so
     * requesting one refuses here).
     */
    public IrFunc finish(String name, int root) {
      if (done) {
        throw new Refused("R11 builder already finished");
      }
      if (name == null || name.isBlank()) {
        throw new Refused("R13 null or blank function name");
      }
      if (nodes.isEmpty()) {
        throw new Refused("R8 empty function");
      }
      Node r = get(root);
      if (r.ty() != Ty.I64) {
        throw new Refused("R9 root is not unboxed I64; v0 has no rebox node");
      }
      done = true;
      return new IrFunc(name, List.copyOf(nodes), root);
    }
  }

  /**
   * The canonical v0 worker: {@code p0 = param 0} (raw {@code Int#});
   * {@code c1 = 1}; {@code r = primAddInt p0 c1}. Three nodes, root
   * {@code r}. Caller-evaluates precondition applies to {@code p0}:
   * unboxing/forcing happened caller-side.
   */
  public static IrFunc plusOne() {
    Builder b = new Builder();
    int p0 = b.param(0);
    int c1 = b.constI64(1L);
    int r = b.primAddInt(p0, c1);
    return b.finish("plusOne", r);
  }

  /** All v0 node kinds, for capability reporting. */
  public static List<String> nodeKinds() {
    return Collections.unmodifiableList(
        List.of("Param", "ConstI64", "PrimAddInt"));
  }
}
