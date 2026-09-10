// SPDX-License-Identifier: Apache-2.0
// Copyright (c) Moritz Angermann <moritz@zw3rk.com>, zw3rk pte. ltd.
package jvmghc.spike.stack;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.PseudoInstruction;
import java.lang.classfile.TypeKind;
import java.lang.classfile.instruction.ArrayLoadInstruction;
import java.lang.classfile.instruction.ArrayStoreInstruction;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.ConvertInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.IncrementInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LabelTarget;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.MonitorInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.NewPrimitiveArrayInstruction;
import java.lang.classfile.instruction.NewReferenceArrayInstruction;
import java.lang.classfile.instruction.OperatorInstruction;
import java.lang.classfile.instruction.ReturnInstruction;
import java.lang.classfile.instruction.StackInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.classfile.instruction.SwitchCase;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.classfile.instruction.ThrowInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.io.IOException;
import java.nio.file.Path;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.BitSet;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

/**
 * STACK-004: a static verifier over real javac-produced bytecode, built on the
 * pinned bytecode library (JDK 25 Class-File API).
 *
 * <p>Rule under test: at a semantic safe point, no Haskell closure reference
 * may be live in a Java local or on the Java operand stack. Any such reference
 * is liveness the runtime cannot see, cannot trace, and cannot capture.
 *
 * <p>The analysis is a forward abstract interpretation of local/operand tags
 * plus a backward local-liveness analysis, both over the method CFG. Anything
 * it does not model makes the method UNRESOLVED (fail closed) rather than
 * accepted.
 *
 * <p>{@code enforceLocalLiveness=false} and {@code enforceOperandStack=false}
 * are the negative controls: with the rule removed the same class must be
 * accepted, which is what shows the rule is load bearing.
 */
public final class Verifier {

    /** Fully-qualified internal name of the Haskell closure type. */
    public static final String CLOSURE_DESC = "Ljvmghc/spike/stack/Rt$Closure;";
    /** Any invocation of a method on this class named "bounce" is a safe point. */
    public static final String SAFEPOINT_OWNER = "jvmghc/spike/stack/probe/SafePointApi";
    public static final String SAFEPOINT_NAME = "bounce";

    public record Finding(String method, int index, String detail) {}

    public record Result(String className, List<Finding> findings, List<String> unresolved) {
        public boolean rejected() { return !findings.isEmpty(); }
    }

    private static final int OTHER = 0;
    private static final int CLOSURE = 1;

    private static int merge(int a, int b) { return Math.max(a, b); }   // CLOSURE is top

    private static int tagOfDesc(String desc) {
        return CLOSURE_DESC.equals(desc) ? CLOSURE : OTHER;
    }

    public static Result verify(Path classFile, boolean enforceLocalLiveness,
                                boolean enforceOperandStack) throws IOException {
        ClassModel cm = ClassFile.of().parse(classFile);
        List<Finding> findings = new ArrayList<>();
        List<String> unresolved = new ArrayList<>();
        String cname = cm.thisClass().asInternalName();
        for (MethodModel m : cm.methods()) {
            m.code().ifPresent(code -> analyze(cname, m, code, findings, unresolved,
                                               enforceLocalLiveness, enforceOperandStack));
        }
        return new Result(cname, findings, unresolved);
    }

    // -------------------------------------------------------------- analysis

    private static void analyze(String cname, MethodModel m, CodeModel code,
                                List<Finding> findings, List<String> unresolved,
                                boolean enforceLocalLiveness, boolean enforceOperandStack) {
        String mname = m.methodName().stringValue() + m.methodType().stringValue();

        List<Instruction> ins = new ArrayList<>();
        Map<Label, Integer> labelIndex = new IdentityHashMap<>();
        for (CodeElement e : code) {
            if (e instanceof LabelTarget lt) {
                labelIndex.put(lt.label(), ins.size());
            } else if (e instanceof Instruction i) {
                ins.add(i);
            } else if (e instanceof PseudoInstruction) {
                // line numbers, local-variable tables, exception handlers: no stack effect
            } else {
                unresolved.add(cname + "." + mname + ": unmodelled code element " + e.getClass());
                return;
            }
        }
        int n = ins.size();
        if (n == 0) return;

        // Exception handlers introduce edges the straight CFG below does not
        // model. Fail closed rather than pretend.
        if (!code.exceptionHandlers().isEmpty()) {
            unresolved.add(cname + "." + mname + ": exception handlers not modelled");
            return;
        }

        int maxLocals;
        if (code instanceof java.lang.classfile.attribute.CodeAttribute ca) {
            maxLocals = ca.maxLocals();
        } else {
            unresolved.add(cname + "." + mname + ": no CodeAttribute; max_locals unavailable");
            return;
        }

        // ---- CFG successors
        List<int[]> succ = new ArrayList<>(n);
        for (int i = 0; i < n; i++) {
            Instruction in = ins.get(i);
            List<Integer> s = new ArrayList<>();
            if (in instanceof BranchInstruction b) {
                Integer t = labelIndex.get(b.target());
                if (t == null) { unresolved.add(cname + "." + mname + ": unresolved branch target"); return; }
                s.add(t);
                if (b.opcode() != Opcode.GOTO && b.opcode() != Opcode.GOTO_W) s.add(i + 1);
            } else if (in instanceof TableSwitchInstruction t) {
                Integer d = labelIndex.get(t.defaultTarget());
                if (d == null) { unresolved.add(cname + "." + mname + ": unresolved switch default"); return; }
                s.add(d);
                for (SwitchCase c : t.cases()) s.add(labelIndex.get(c.target()));
            } else if (in instanceof LookupSwitchInstruction t) {
                Integer d = labelIndex.get(t.defaultTarget());
                if (d == null) { unresolved.add(cname + "." + mname + ": unresolved switch default"); return; }
                s.add(d);
                for (SwitchCase c : t.cases()) s.add(labelIndex.get(c.target()));
            } else if (in instanceof ReturnInstruction || in instanceof ThrowInstruction) {
                // terminal
            } else if (i + 1 < n) {
                s.add(i + 1);
            }
            int[] arr = new int[s.size()];
            for (int k = 0; k < arr.length; k++) {
                Integer v = s.get(k);
                if (v == null) { unresolved.add(cname + "." + mname + ": unresolved switch case"); return; }
                arr[k] = v;
            }
            succ.add(arr);
        }

        // ---- backward local liveness (read before write)
        BitSet[] readsAt = new BitSet[n];
        BitSet[] writesAt = new BitSet[n];
        for (int i = 0; i < n; i++) {
            readsAt[i] = new BitSet(maxLocals);
            writesAt[i] = new BitSet(maxLocals);
            Instruction in = ins.get(i);
            if (in instanceof LoadInstruction l) readsAt[i].set(l.slot());
            else if (in instanceof StoreInstruction st) writesAt[i].set(st.slot());
            else if (in instanceof IncrementInstruction inc) { readsAt[i].set(inc.slot()); writesAt[i].set(inc.slot()); }
        }
        BitSet[] liveIn = new BitSet[n];
        BitSet[] liveOut = new BitSet[n];
        for (int i = 0; i < n; i++) { liveIn[i] = new BitSet(maxLocals); liveOut[i] = new BitSet(maxLocals); }
        boolean changed = true;
        int rounds = 0;
        while (changed) {
            changed = false;
            if (++rounds > 4096) { unresolved.add(cname + "." + mname + ": liveness did not converge"); return; }
            for (int i = n - 1; i >= 0; i--) {
                BitSet out = new BitSet(maxLocals);
                for (int s : succ.get(i)) out.or(liveIn[s]);
                BitSet in2 = (BitSet) out.clone();
                in2.andNot(writesAt[i]);
                in2.or(readsAt[i]);
                if (!out.equals(liveOut[i]) || !in2.equals(liveIn[i])) {
                    liveOut[i] = out; liveIn[i] = in2; changed = true;
                }
            }
        }

        // ---- forward tag abstract interpretation
        int[][] localsAt = new int[n][];
        List<List<Integer>> stackAt = new ArrayList<>();
        for (int i = 0; i < n; i++) stackAt.add(null);

        int[] entryLocals = new int[maxLocals];
        Arrays.fill(entryLocals, OTHER);
        // Parameter slots: mark closure-typed parameters.
        int slot = m.flags().has(java.lang.reflect.AccessFlag.STATIC) ? 0 : 1;
        for (var p : m.methodTypeSymbol().parameterList()) {
            String d = p.descriptorString();
            if (slot < maxLocals) entryLocals[slot] = tagOfDesc(d);
            slot += (d.equals("J") || d.equals("D")) ? 2 : 1;
        }
        localsAt[0] = entryLocals;
        stackAt.set(0, List.of());

        ArrayDeque<Integer> work = new ArrayDeque<>();
        work.add(0);
        int guard = 0;
        while (!work.isEmpty()) {
            if (++guard > 200000) { unresolved.add(cname + "." + mname + ": tag analysis did not converge"); return; }
            int i = work.poll();
            int[] loc = localsAt[i];
            List<Integer> stk = stackAt.get(i);
            if (loc == null || stk == null) continue;
            Instruction in = ins.get(i);

            int[] nloc = loc.clone();
            List<Integer> nstk = new ArrayList<>(stk);
            String fail = transfer(in, nloc, nstk);
            if (fail != null) { unresolved.add(cname + "." + mname + " @" + i + ": " + fail); return; }

            for (int s : succ.get(i)) {
                boolean ch = false;
                if (localsAt[s] == null) { localsAt[s] = nloc.clone(); ch = true; }
                else {
                    int[] cur = localsAt[s];
                    for (int k = 0; k < maxLocals; k++) {
                        int mg = merge(cur[k], nloc[k]);
                        if (mg != cur[k]) { cur[k] = mg; ch = true; }
                    }
                }
                if (stackAt.get(s) == null) { stackAt.set(s, new ArrayList<>(nstk)); ch = true; }
                else {
                    List<Integer> cur = stackAt.get(s);
                    if (cur.size() != nstk.size()) {
                        unresolved.add(cname + "." + mname + " @" + s + ": inconsistent operand stack height");
                        return;
                    }
                    for (int k = 0; k < cur.size(); k++) {
                        int mg = merge(cur.get(k), nstk.get(k));
                        if (mg != cur.get(k)) { cur.set(k, mg); ch = true; }
                    }
                }
                if (ch) work.add(s);
            }
        }

        // ---- the rule
        for (int i = 0; i < n; i++) {
            if (!(ins.get(i) instanceof InvokeInstruction inv)) continue;
            if (!isSafePoint(inv)) continue;
            int[] loc = localsAt[i];
            List<Integer> stk = stackAt.get(i);
            if (loc == null || stk == null) continue;             // unreachable
            if (enforceLocalLiveness) {
                for (int s = 0; s < maxLocals; s++) {
                    if (loc[s] == CLOSURE && liveOut[i].get(s)) {
                        findings.add(new Finding(mname, i,
                            "closure reference live in Java local slot " + s
                            + " across safe point " + inv.owner().asInternalName() + "."
                            + inv.name().stringValue()));
                    }
                }
            }
            if (enforceOperandStack) {
                int args = inv.typeSymbol().parameterCount()
                         + (inv.opcode() == Opcode.INVOKESTATIC ? 0 : 1);
                int below = stk.size() - args;
                for (int k = 0; k < below; k++) {
                    if (stk.get(k) == CLOSURE) {
                        findings.add(new Finding(mname, i,
                            "closure reference live on the Java operand stack (depth " + k
                            + ") across safe point " + inv.name().stringValue()));
                    }
                }
            }
        }
    }

    private static boolean isSafePoint(InvokeInstruction inv) {
        return SAFEPOINT_OWNER.equals(inv.owner().asInternalName())
            && SAFEPOINT_NAME.equals(inv.name().stringValue());
    }

    /** Returns null on success, or a reason string that makes the method UNRESOLVED. */
    private static String transfer(Instruction in, int[] loc, List<Integer> stk) {
        try {
            switch (in) {
                case LoadInstruction l -> stk.add(l.slot() < loc.length ? loc[l.slot()] : OTHER);
                case StoreInstruction s -> {
                    int v = pop(stk);
                    if (s.slot() < loc.length) loc[s.slot()] = (s.typeKind() == TypeKind.REFERENCE) ? v : OTHER;
                }
                case IncrementInstruction ignored -> { }
                case ConstantInstruction c -> stk.add(OTHER);
                case NewObjectInstruction c -> stk.add(OTHER);
                case NewPrimitiveArrayInstruction c -> { pop(stk); stk.add(OTHER); }
                case NewReferenceArrayInstruction c -> { pop(stk); stk.add(OTHER); }
                case TypeCheckInstruction t -> {
                    if (t.opcode() == Opcode.CHECKCAST) {
                        pop(stk);
                        stk.add(tagOfDesc(t.type().asSymbol().descriptorString()));
                    } else { pop(stk); stk.add(OTHER); }
                }
                case FieldInstruction fi -> {
                    String d = fi.typeSymbol().descriptorString();
                    switch (fi.opcode()) {
                        case GETSTATIC -> stk.add(tagOfDesc(d));
                        case PUTSTATIC -> pop(stk);
                        case GETFIELD -> { pop(stk); stk.add(tagOfDesc(d)); }
                        case PUTFIELD -> { pop(stk); pop(stk); }
                        default -> { return "unmodelled field opcode " + fi.opcode(); }
                    }
                }
                case ArrayLoadInstruction a -> {
                    pop(stk); pop(stk);
                    // Element type is not carried by the instruction: treat a
                    // reference element as possibly a closure (fail closed).
                    stk.add(a.typeKind() == TypeKind.REFERENCE ? CLOSURE : OTHER);
                }
                case ArrayStoreInstruction a -> { pop(stk); pop(stk); pop(stk); }
                case InvokeInstruction inv -> {
                    int args = inv.typeSymbol().parameterCount()
                             + (inv.opcode() == Opcode.INVOKESTATIC ? 0 : 1);
                    // R15, Goal 0021. The argument tags used to be popped and
                    // DISCARDED, and the result tagged from the DECLARED return
                    // descriptor alone. So `Object identity(Object)` produced
                    // OTHER however closure-shaped its argument was, and a
                    // closure laundered through it became invisible -- the same
                    // hidden-local defect this verifier rejects, one cast apart.
                    //
                    // Provenance through erased references is not modelled here,
                    // and the class contract says an unmodelled flow is
                    // UNRESOLVED (fail closed) rather than accepted. So it is
                    // reported, not silently downgraded. This is deliberately
                    // conservative: it fires whenever a CLOSURE is consumed by a
                    // call whose declared return is a reference that is not the
                    // closure type, because that is exactly when the tag could
                    // have flowed through unseen.
                    boolean closureConsumed = false;
                    for (int k = 0; k < args; k++) {
                        if (pop(stk) == CLOSURE) closureConsumed = true;
                    }
                    String rd = inv.typeSymbol().returnType().descriptorString();
                    if (!"V".equals(rd)) {
                        int tag = tagOfDesc(rd);
                        boolean returnsReference = rd.startsWith("L") || rd.startsWith("[");
                        if (closureConsumed && tag == OTHER && returnsReference) {
                            return "closure provenance erased through "
                                 + inv.owner().asInternalName() + "." + inv.name().stringValue()
                                 + " returning " + rd
                                 + " (erased-reference provenance is not modelled)";
                        }
                        stk.add(tag);
                    }
                }
                case OperatorInstruction op -> {
                    switch (op.opcode()) {
                        case INEG, LNEG, FNEG, DNEG, ARRAYLENGTH -> { pop(stk); stk.add(OTHER); }
                        default -> { pop(stk); pop(stk); stk.add(OTHER); }
                    }
                }
                case ConvertInstruction c -> { pop(stk); stk.add(OTHER); }
                case StackInstruction s -> {
                    switch (s.opcode()) {
                        case POP, POP2 -> pop(stk);
                        case DUP, DUP2 -> stk.add(stk.get(stk.size() - 1));
                        case DUP_X1 -> stk.add(stk.size() - 2, stk.get(stk.size() - 1));
                        case SWAP -> {
                            int a = pop(stk), b = pop(stk);
                            stk.add(a); stk.add(b);
                        }
                        default -> { return "unmodelled stack opcode " + s.opcode(); }
                    }
                }
                case BranchInstruction b -> {
                    switch (b.opcode()) {
                        case IFEQ, IFNE, IFLT, IFGE, IFGT, IFLE, IFNULL, IFNONNULL -> pop(stk);
                        case IF_ICMPEQ, IF_ICMPNE, IF_ICMPLT, IF_ICMPGE, IF_ICMPGT, IF_ICMPLE,
                             IF_ACMPEQ, IF_ACMPNE -> { pop(stk); pop(stk); }
                        case GOTO, GOTO_W -> { }
                        default -> { return "unmodelled branch opcode " + b.opcode(); }
                    }
                }
                case TableSwitchInstruction t -> pop(stk);
                case LookupSwitchInstruction t -> pop(stk);
                case ReturnInstruction r -> { if (r.typeKind() != TypeKind.VOID) pop(stk); }
                case ThrowInstruction t -> pop(stk);
                case MonitorInstruction mi -> pop(stk);
                default -> { return "unmodelled instruction " + in.getClass().getSimpleName()
                                    + " (" + in.opcode() + ")"; }
            }
        } catch (RuntimeException e) {
            return "stack modelling failed: " + e;
        }
        return null;
    }

    private static int pop(List<Integer> stk) {
        if (stk.isEmpty()) throw new IllegalStateException("operand stack underflow");
        return stk.remove(stk.size() - 1);
    }
}
