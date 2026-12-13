// SPDX-License-Identifier: Apache-2.0
import java.io.*;
import java.lang.classfile.*;
import java.lang.classfile.constantpool.MethodHandleEntry;
import java.lang.classfile.instruction.*;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.*;
import java.net.*;
import java.nio.file.*;
import java.util.*;
import java.util.zip.*;
/** Merged boot+closure link check (Goal 0037): scans only hs/ classes in the scan jars and resolves each hs/* or ghcjvm/rts/* invoke or field reference against the explicitly supplied jars (scan jars plus --resolve-only jars; java.class.path is never consulted, so a stale class there cannot satisfy a ref) via Class.forName(name,false,loader) (no initialization). Exact name, descriptor incl. return type, staticness by opcode, and JVMS 5.4.4 access from the recorded caller class (private = same nest host, so generated private self-calls pass and private cross-class access fails; package = same package and loader; protected = same package or subclass; public = public declaring-class chain, nestmate, or same package), incl. inherited members (superclass chain first, then superinterfaces, first exact match decides; static interface methods only via their own interface); constructors only in their owner (protected = same package, or super() from a subclass); BootstrapMethods entries (CONSTANT_Dynamic/invokedynamic bootstrap handles, e.g. ghcjvm/rts/LinkerCondyBootstrap.bootstrap, and owned method-handle arguments) are also collected and resolved as method/field refs by handle kind; duplicate hs/ classes across scan jars fail closed. Limits: this checker never executes a bootstrap and never performs a settled-immutable/condy lookup, and it is NOT full bytecode verification; a separate Goal0037VerifyLibrary pass (ghcjvm.rts.Loader.check plus -Xverify:all linkage) is a required companion and a BootLinks78 pass alone must not be reported as Loader.check verification. Exit 1 mismatch, 2 usage. [--self-test] [--resolve-only=<jar>]... <scan.jar> [scan.jar ...] */
public final class Goal0037BootLinks78 {
    private static final int MAX_REPORTED = 25;
    private record Ref(String owner, String name, String desc, Opcode op, boolean method, boolean superInit, String caller) implements Comparable<Ref> {
        Ref(String o, String n, String d, Opcode op, boolean m, String c) { this(o, n, d, op, m, false, c); }
        Ref(String o, String n, String d, Opcode op, boolean m) { this(o, n, d, op, m, false, ""); }
        public int compareTo(Ref o) { return Comparator.comparing(Ref::method).thenComparing(Ref::owner).thenComparing(Ref::name).thenComparing(Ref::caller).thenComparing(Ref::superInit).thenComparing(Ref::desc).thenComparing(r -> r.op().name()).compare(this, o); }
        public String toString() { return caller + " -> " + owner + "." + name + desc + " [" + op.name() + "]"; }
    }
    public static void main(String[] args) {
        Objects.requireNonNull(java.lang.constant.ConstantDescs.CD_void); // JDK 25 reciprocal-init guard for primitive descriptors.
        boolean self = false; List<Path> jars = new ArrayList<>(), resolveOnly = new ArrayList<>();
        for (String a : args) {
            if (a.equals("--self-test")) self = true;
            else if (a.startsWith("--resolve-only=") && a.length() > 15) resolveOnly.add(Path.of(a.substring(15)));
            else if (a.startsWith("--") || a.contains("*")) { usage(); System.exit(2); }
            else jars.add(Path.of(a));
        }
        if ((jars.isEmpty() && !self) || jars.stream().anyMatch(Files::isDirectory) || resolveOnly.stream().anyMatch(Files::isDirectory)) { usage(); System.exit(2); }
        boolean ok = !self || selfTest(); if (!jars.isEmpty()) ok = scan(jars, resolveOnly) && ok;
        System.exit(ok ? 0 : 1);
    }
    private static void usage() { System.err.println("usage: Goal0037BootLinks78 [--self-test] [--resolve-only=<jar>]... <scan.jar> [scan.jar ...] (scan jars: hs/ classes only; resolve-only jars never scanned; wildcard and directory arguments refused; link resolution only -- a separate Goal0037VerifyLibrary/Loader.check pass is required for verification)"); }
    private static boolean scan(List<Path> jars, List<Path> resolveOnly) {
        List<Path> explicit = new ArrayList<>(jars); explicit.addAll(resolveOnly);
        List<String> failures = new ArrayList<>(); Set<Ref> refs = new TreeSet<>(); Set<String> seen = new HashSet<>(); int classes = 0;
        try (URLClassLoader loader = loader(explicit)) {
            Set<URL> allowed = new HashSet<>(); for (Path p : explicit) allowed.add(p.toAbsolutePath().toUri().toURL());
            for (Path jar : jars) try (ZipFile zip = new ZipFile(jar.toFile())) {
                Enumeration<? extends ZipEntry> es = zip.entries();
                while (es.hasMoreElements()) {
                    ZipEntry e = es.nextElement();
                    if (e.isDirectory() || !e.getName().endsWith(".class") || !e.getName().startsWith("hs/")) continue;
                    if (!seen.add(e.getName())) { failures.add("duplicate class " + e.getName() + " in merged jars"); continue; }
                    try (InputStream in = zip.getInputStream(e)) { classes++; collect(in.readAllBytes(), refs); } catch (Exception | LinkageError ex) { failures.add(e.getName() + ": " + msg(ex)); }
                }
            } catch (IOException | RuntimeException ex) { failures.add(jar + ": " + msg(ex)); }
            if (classes == 0) failures.add("no hs/ classes in scan jars (refusing vacuous pass)"); if (refs.isEmpty() && failures.isEmpty()) failures.add("no hs/ or ghcjvm/rts/ references (refusing vacuous pass)");
            for (Ref r : refs) { String err = resolve(r, loader, allowed); if (err != null) failures.add(err); }
        } catch (IOException | RuntimeException ex) { failures.add("merged jars: " + msg(ex)); }
        failures.stream().limit(MAX_REPORTED).forEach(f -> System.err.println("FAIL " + f));
        if (failures.size() > MAX_REPORTED) System.err.println("FAIL ... and " + (failures.size() - MAX_REPORTED) + " more");
        System.out.printf("classes=%d refs=%d failures=%d%n", classes, refs.size(), failures.size());
        return failures.isEmpty();
    }
    private static URLClassLoader loader(List<Path> jars) throws IOException {
        // Explicit jars only: java.class.path (incl. wildcards) is deliberately not consulted.
        Set<URL> urls = new LinkedHashSet<>(); for (Path j : jars) urls.add(j.toAbsolutePath().toUri().toURL());
        return new URLClassLoader(urls.toArray(new URL[0]), ClassLoader.getPlatformClassLoader());
    }
    private static boolean owned(String o) { return o.startsWith("hs/") || o.startsWith("ghcjvm/rts/"); }
    private static void collect(byte[] bytes, Set<Ref> refs) {
        ClassModel cls = ClassFile.of().parse(bytes);
        String caller = cls.thisClass().asInternalName();
        String parent = cls.superclass().map(c -> c.asInternalName()).orElse("");
        for (MethodModel m : cls.methods()) m.code().ifPresent(code -> code.forEach(el -> {
            if (el instanceof InvokeInstruction ii && owned(ii.owner().asInternalName()))
                refs.add(new Ref(ii.owner().asInternalName(), ii.name().stringValue(), ii.type().stringValue(), ii.opcode(), true, ii.name().equalsString("<init>") && m.methodName().equalsString("<init>") && ii.owner().asInternalName().equals(parent), caller));
            else if (el instanceof FieldInstruction fi && owned(fi.owner().asInternalName())) refs.add(new Ref(fi.owner().asInternalName(), fi.name().stringValue(), fi.type().stringValue(), fi.opcode(), false, caller));
        }));
        cls.findAttribute(Attributes.bootstrapMethods()).ifPresent(attr -> { for (BootstrapMethodEntry bsm : attr.bootstrapMethods()) { addHandle(bsm.bootstrapMethod(), caller, refs); for (var arg : bsm.arguments()) if (arg instanceof MethodHandleEntry mh) addHandle(mh, caller, refs); } });
    }
    private static void addHandle(MethodHandleEntry mh, String caller, Set<Ref> refs) {
        var ref = mh.reference(); String owner = ref.owner().asInternalName(); if (!owned(owner)) return;
        int kind = mh.kind(); boolean method = kind >= 5;
        Opcode op = switch (kind) { case 1 -> Opcode.GETFIELD; case 2 -> Opcode.GETSTATIC; case 3 -> Opcode.PUTFIELD; case 4 -> Opcode.PUTSTATIC; case 5 -> Opcode.INVOKEVIRTUAL; case 6 -> Opcode.INVOKESTATIC; case 7, 8 -> Opcode.INVOKESPECIAL; case 9 -> Opcode.INVOKEINTERFACE; default -> Opcode.INVOKESTATIC; };
        refs.add(new Ref(owner, ref.name().stringValue(), ref.type().stringValue(), op, method, caller));
    }
    private static String resolve(Ref r, ClassLoader loader, Set<URL> allowed) {
        try {
            Class<?> owner = load(r.owner(), loader);
            URL source = owner.getProtectionDomain() == null || owner.getProtectionDomain().getCodeSource() == null ? null : owner.getProtectionDomain().getCodeSource().getLocation();
            if (source == null || !allowed.contains(source)) return r + ": owner resolved outside the explicit jars (stale classpath refused)";
            Class<?> caller = r.caller().isEmpty() ? null : load(r.caller(), loader);
            if (caller == null) return r + ": reference without caller class";
            return resolveLoaded(owner, caller, r, loader);
        } catch (RuntimeException | LinkageError ex) { return r + ": owner not loadable without initialization: " + msg(ex); }
    }
    private static String resolveLoaded(Class<?> owner, Class<?> caller, Ref r, ClassLoader loader) {
        try { return r.method() ? resolveMethod(owner, caller, r, loader) : resolveField(owner, caller, r, loader); } catch (RuntimeException | LinkageError ex) { return r + ": " + msg(ex); }
    }
    private static boolean sameNest(Class<?> a, Class<?> b) { return a.getNestHost() == b.getNestHost(); }
    private static boolean samePackage(Class<?> a, Class<?> b) { return a.getPackageName().equals(b.getPackageName()) && a.getClassLoader() == b.getClassLoader(); }
    private static boolean accessible(int mods, Class<?> declaring, Class<?> caller) {
        if (caller == null) return Modifier.isPublic(mods) && publicClass(declaring);
        if (Modifier.isPublic(mods)) return publicClass(declaring) || sameNest(caller, declaring) || samePackage(caller, declaring);
        if (Modifier.isPrivate(mods)) return sameNest(caller, declaring);
        if (Modifier.isProtected(mods)) return samePackage(caller, declaring) || declaring.isAssignableFrom(caller);
        return samePackage(caller, declaring);
    }
    private static boolean ctorAccessible(int mods, Class<?> owner, Class<?> caller, boolean superInit) {
        if (Modifier.isPrivate(mods)) return caller != null && sameNest(caller, owner);
        if (Modifier.isProtected(mods)) return caller != null && (samePackage(caller, owner) || (superInit && owner.isAssignableFrom(caller)));
        return accessible(mods, owner, caller);
    }
    private static String resolveMethod(Class<?> owner, Class<?> caller, Ref r, ClassLoader loader) {
        MethodTypeDesc mt;
        try { mt = MethodTypeDesc.ofDescriptor(r.desc()); } catch (RuntimeException ex) { return r + ": malformed method descriptor"; }
        Class<?>[] params = mt.parameterList().stream().map(d -> classForDesc(d.descriptorString(), loader)).toArray(Class<?>[]::new);
        boolean wantStatic = r.op() == Opcode.INVOKESTATIC;
        if (r.name().equals("<init>")) {
            if (!mt.returnType().descriptorString().equals("V")) return r + ": constructor descriptor must return void";
            if (r.op() != Opcode.INVOKESPECIAL) return r + ": <init> requires invokespecial";
            boolean inaccessible = false;
            for (Constructor<?> c : owner.getDeclaredConstructors()) {
                if (!Arrays.equals(c.getParameterTypes(), params)) continue;
                if (ctorAccessible(c.getModifiers(), owner, caller, r.superInit())) return null; inaccessible = true;
            }
            return r + (inaccessible ? ": constructor with exact descriptor is inaccessible from caller " + callerName(caller) : ": no accessible constructor with exact descriptor in " + owner.getName());
        }
        if (r.op() == Opcode.INVOKEVIRTUAL && owner.isInterface()) return r + ": invokevirtual owner is an interface";
        if (r.op() == Opcode.INVOKEINTERFACE && !owner.isInterface()) return r + ": invokeinterface owner is not an interface";
        if (!wantStatic && r.op() != Opcode.INVOKEVIRTUAL && r.op() != Opcode.INVOKEINTERFACE && r.op() != Opcode.INVOKESPECIAL) return r + ": unexpected opcode for method reference";
        boolean wrongStatic = false;
        for (Class<?> c : hierarchy(owner)) for (Method m : c.getDeclaredMethods()) {
            if (!m.getName().equals(r.name()) || !Arrays.equals(m.getParameterTypes(), params) || !descriptor(m).equals(r.desc())) continue;
            if (Modifier.isStatic(m.getModifiers()) != wantStatic) { wrongStatic = true; continue; }
            if (Modifier.isStatic(m.getModifiers()) && c.isInterface() && c != owner) continue;
            return accessible(m.getModifiers(), c, caller) ? null : r + ": method with exact descriptor is inaccessible from caller " + callerName(caller);
        }
        return r + (wrongStatic ? ": exact-descriptor method exists but static/instance disagrees with opcode" : ": no accessible method with exact descriptor (incl. return type) in hierarchy of " + owner.getName());
    }
    private static String resolveField(Class<?> owner, Class<?> caller, Ref r, ClassLoader loader) {
        boolean wantStatic = r.op() == Opcode.GETSTATIC || r.op() == Opcode.PUTSTATIC;
        if (!wantStatic && r.op() != Opcode.GETFIELD && r.op() != Opcode.PUTFIELD) return r + ": unexpected opcode for field reference";
        Class<?> type = classForDesc(r.desc(), loader); boolean wrongStatic = false;
        for (Class<?> c : hierarchy(owner)) for (Field f : c.getDeclaredFields()) {
            if (!f.getName().equals(r.name()) || !f.getType().equals(type)) continue;
            if (Modifier.isStatic(f.getModifiers()) != wantStatic) { wrongStatic = true; continue; }
            return accessible(f.getModifiers(), c, caller) ? null : r + ": field with exact type is inaccessible from caller " + callerName(caller);
        }
        return r + (wrongStatic ? ": exact-type field exists but static/instance disagrees with opcode" : ": no accessible field with exact type in hierarchy of " + owner.getName());
    }
    private static String callerName(Class<?> caller) { return caller == null ? "<none>" : caller.getName(); }
    private static List<Class<?>> hierarchy(Class<?> start) {
        List<Class<?>> out = new ArrayList<>(); Set<Class<?>> seen = new HashSet<>();
        for (Class<?> c = start; c != null; c = c.getSuperclass()) if (seen.add(c)) out.add(c);
        Deque<Class<?>> work = new ArrayDeque<>(); for (Class<?> c : out) work.addAll(Arrays.asList(c.getInterfaces()));
        while (!work.isEmpty()) { Class<?> c = work.poll(); if (c == null || !seen.add(c)) continue; out.add(c); work.addAll(Arrays.asList(c.getInterfaces())); } return out; }
    private static boolean publicClass(Class<?> c) { for (Class<?> x = c; x != null; x = x.getEnclosingClass()) if (!Modifier.isPublic(x.getModifiers())) return false; return true; }
    private static Class<?> load(String internal, ClassLoader loader) {
        if (internal.startsWith("[")) throw new IllegalArgumentException("array owner not a class: " + internal);
        try { return Class.forName(internal.replace('/', '.'), false, loader); } catch (ClassNotFoundException ex) { throw new IllegalArgumentException("class not found: " + internal); }
    }
    private static Class<?> classForDesc(String d, ClassLoader loader) {
        if (d.length() == 1) return switch (d) {
            case "Z" -> boolean.class; case "B" -> byte.class; case "C" -> char.class; case "S" -> short.class; case "I" -> int.class; case "J" -> long.class; case "F" -> float.class; case "D" -> double.class;
            case "V" -> void.class; default -> throw new IllegalArgumentException("bad descriptor: " + d); };
        if (d.startsWith("[")) { int dims = 0; while (dims < d.length() && d.charAt(dims) == '[') dims++; return Array.newInstance(classForDesc(d.substring(dims), loader), new int[dims]).getClass(); }
        if (d.startsWith("L") && d.endsWith(";") && d.length() > 2) return load(d.substring(1, d.length() - 1), loader);
        throw new IllegalArgumentException("malformed type descriptor: " + d);
    }
    private static String descriptor(Method m) { StringBuilder sb = new StringBuilder("("); for (Class<?> p : m.getParameterTypes()) sb.append(typeDesc(p)); return sb.append(')').append(typeDesc(m.getReturnType())).toString(); }
    private static String typeDesc(Class<?> t) {
        if (t.isArray()) return "[" + typeDesc(t.getComponentType()); if (!t.isPrimitive()) return "L" + t.getName().replace('.', '/') + ";";
        return switch (t.getName()) { case "boolean" -> "Z"; case "byte" -> "B"; case "char" -> "C"; case "short" -> "S"; case "int" -> "I"; case "long" -> "J"; case "float" -> "F"; case "double" -> "D"; default -> "V"; };
    }
    private static String msg(Throwable ex) { return ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getClass().getSimpleName() + ": " + ex.getMessage(); }
    public static final class InitProbe { public static boolean boomed; }
    public static class FixtureGrand { private int greet() { return 9; } }
    public interface FixtureIface { default int greet() { return 8; } static int ifaceOnly() { return 5; } int inst(String s); }
    public static class FixtureBase extends FixtureGrand implements FixtureIface {
        static { InitProbe.boomed = true; }
        public static long stat(long x) { return x; } public int inst(String s) { return s.length(); } public String name() { return "n"; }
        public static int counter; public long field;
        private int secret() { return 1; } private long hidden;
        int pkg() { return 2; } long pkgField;
        protected int prot() { return 3; } protected long protField;
    }
    public static final class Fixture extends FixtureBase { public Fixture(long x) { } protected Fixture() { } }
    private static boolean selfTest() {
        Class<?> f = Fixture.class, base = FixtureBase.class, other = String.class, iface = FixtureIface.class; int checks = 0, failures = 0;
        for (boolean viaSuper : new boolean[] {false, true}) {
            checks++; Ref init = new Ref(f.getName().replace('.', '/'), "<init>", "()V", Opcode.INVOKESPECIAL, true, viaSuper, f.getName().replace('.', '/'));
            if (resolveLoaded(f, f, init, f.getClassLoader()) != null) { failures++; System.err.println("SELF-TEST FAIL protected constructor same-package viaSuper=" + viaSuper); }
        }
        checks++; Ref badInit = new Ref(f.getName().replace('.', '/'), "<init>", "()V", Opcode.INVOKESPECIAL, true, true, other.getName().replace('.', '/'));
        if (resolveLoaded(f, other, badInit, f.getClassLoader()) == null) { failures++; System.err.println("SELF-TEST FAIL protected constructor cross-package non-subclass must refuse"); }
        // Row shape: {owner, caller, name, desc, opcode, method, expectedPass}. Unrelated caller = String (other package/loader/nest).
        Object[][] rows = {
            {f, f, "stat", "(J)J", Opcode.INVOKESTATIC, true, true}, {f, f, "inst", "(Ljava/lang/String;)I", Opcode.INVOKEVIRTUAL, true, true}, {f, f, "name", "()Ljava/lang/String;", Opcode.INVOKEVIRTUAL, true, true}, {f, f, "<init>", "(J)V", Opcode.INVOKESPECIAL, true, true}, {f, f, "field", "J", Opcode.GETFIELD, false, true}, {f, f, "counter", "I", Opcode.GETSTATIC, false, true}, {f, f, "stat", "(J)I", Opcode.INVOKESTATIC, true, false},
            {f, f, "stat", "(J)J", Opcode.INVOKEVIRTUAL, true, false}, {f, other, "secret", "()I", Opcode.INVOKEVIRTUAL, true, false}, {f, f, "inst", "(I)I", Opcode.INVOKEVIRTUAL, true, false}, {f, f, "<init>", "(I)V", Opcode.INVOKESPECIAL, true, false}, {f, f, "field", "I", Opcode.GETFIELD, false, false}, {f, f, "counter", "I", Opcode.GETFIELD, false, false}, {f, f, "inst", "(Ljava/lang/String;", Opcode.INVOKEVIRTUAL, true, false},
            {base, base, "secret", "()I", Opcode.INVOKEVIRTUAL, true, true}, {base, base, "hidden", "J", Opcode.GETFIELD, false, true},
            {base, other, "hidden", "J", Opcode.GETFIELD, false, false}, {base, f, "pkg", "()I", Opcode.INVOKEVIRTUAL, true, true},
            {base, other, "pkg", "()I", Opcode.INVOKEVIRTUAL, true, false}, {base, f, "pkgField", "J", Opcode.GETFIELD, false, true},
            {base, f, "prot", "()I", Opcode.INVOKEVIRTUAL, true, true}, {base, other, "prot", "()I", Opcode.INVOKEVIRTUAL, true, false},
            {base, other, "protField", "J", Opcode.GETFIELD, false, false},
            {f, other, "<init>", "()V", Opcode.INVOKESPECIAL, true, false},
            {base, other, "greet", "()I", Opcode.INVOKEVIRTUAL, true, false}, {iface, other, "greet", "()I", Opcode.INVOKEVIRTUAL, true, false},
            {base, other, "ifaceOnly", "()I", Opcode.INVOKESTATIC, true, false}, {iface, other, "ifaceOnly", "()I", Opcode.INVOKESTATIC, true, true},
        };
        for (Object[] row : rows) {
            checks++; Class<?> owner = (Class<?>) row[0], caller = (Class<?>) row[1];
            Ref r = new Ref(owner.getName().replace('.', '/'), (String) row[2], (String) row[3], (Opcode) row[4], (Boolean) row[5], false, caller.getName().replace('.', '/'));
            if ((Boolean) row[6] == (resolveLoaded(owner, caller, r, owner.getClassLoader()) != null)) { failures++; System.err.println("SELF-TEST FAIL " + r); } }
        if (InitProbe.boomed) { failures++; System.err.println("SELF-TEST FAIL fixture class was initialized during resolution"); }
        System.out.printf("self-test checks=%d failures=%d%n", checks, failures);
        return failures == 0;
    }
}
