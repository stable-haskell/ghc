// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Loader;
import java.io.*;
import java.lang.classfile.*;
import java.lang.classfile.instruction.*;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.*;
import java.net.*;
import java.nio.file.*;
import java.util.*;
import java.util.zip.*;

/**
 * JDK 25 verifier: scans every class in a production archive via
 * java.lang.classfile and resolves each INVOKE* / field reference owned by ghcjvm/rts/* against the real public RTS API by reflection with
 * Class.forName(name, false, loader) (no class initialization). Matching is
 * exact: name, full descriptor incl. return type, parameter types,
 * static-vs-instance by opcode, constructors only in the owner class.
 * Inherited members come from a visited-set-bounded hierarchy walk, never guessed.
 * Any mismatch fails closed (exit 1; usage exit 2). [--self-test] [--boot-list=module-names.txt] <production.jar> [resolution.jar ...]
 */
public final class Goal0037BootMethodRefs {
    private static final String RTS_PREFIX = "ghcjvm/rts/";
    private static final int MAX_REPORTED = 25;
    private record Ref(String owner, String name, String desc, Opcode op, boolean method, boolean superInit) implements Comparable<Ref> {
        Ref(String owner, String name, String desc, Opcode op, boolean method) {
            this(owner, name, desc, op, method, false);
        }
        public int compareTo(Ref o) {
            return Comparator.comparing(Ref::method).thenComparing(Ref::owner).thenComparing(Ref::name)
                .thenComparing(Ref::superInit).thenComparing(Ref::desc).thenComparing(r -> r.op().name()).compare(this, o);
        }
        public String toString() { return owner + "." + name + desc + " [" + op.name() + "]"; }
    }
    public static void main(String[] args) {
        // Initialize the JDK descriptor constants before the first primitive
        // method descriptor triggers reciprocal initialization on JDK 25.
        Objects.requireNonNull(java.lang.constant.ConstantDescs.CD_void);
        boolean self = false;
        Path inventory = null;
        List<Path> jars = new ArrayList<>();
        for (String a : args) {
            if (a.equals("--self-test")) self = true;
            else if (a.startsWith("--boot-list=") && inventory == null) inventory = Path.of(a.substring(12));
            else if (a.startsWith("--")) { usage(); System.exit(2); }
            else jars.add(Path.of(a));
        }
        if ((!self || inventory != null) && jars.isEmpty()) { usage(); System.exit(2); }
        boolean ok = !self || selfTest();
        if (!jars.isEmpty()) ok = scan(jars, inventory) && ok;
        System.exit(ok ? 0 : 1);
    }
    private static void usage() { System.err.println("usage: Goal0037BootMethodRefs [--self-test] [--boot-list=module-names.txt] <production.jar> [resolution.jar ...]"); }
    private static boolean scan(List<Path> jars, Path inventory) {
        Path archive = jars.get(0);
        List<String> failures = new ArrayList<>();
        Set<Ref> refs = new TreeSet<>();
        int classes = 0;
        try (URLClassLoader loader = loader(jars); ZipFile zip = new ZipFile(archive.toFile())) {
            if (inventory != null) verifyInventory(inventory, zip);
            Set<String> seen = new HashSet<>();
            Enumeration<? extends ZipEntry> entries = zip.entries();
            while (entries.hasMoreElements()) {
                ZipEntry e = entries.nextElement();
                if (e.isDirectory() || !e.getName().endsWith(".class")) continue;
                if (!seen.add(e.getName())) { failures.add("duplicate class entry " + e.getName()); continue; }
                try (InputStream in = zip.getInputStream(e)) {
                    classes++;
                    byte[] bytes = in.readAllBytes();
                    if (inventory != null) {
                        String owner = e.getName().substring(0, e.getName().length() - 6);
                        Loader.check(owner, owner, bytes);
                        // Resolve all method descriptors and force HotSpot verification.
                        // Never initialize a guest class here.
                        Class<?> cls = load(owner, loader);
                        cls.getDeclaredMethods();
                        URL source = cls.getProtectionDomain().getCodeSource().getLocation();
                        if (!source.equals(archive.toUri().toURL()))
                            throw new IOException("class resolved outside the candidate archive");
                    }
                    collect(bytes, refs);
                } catch (Exception | LinkageError ex) {
                    failures.add(e.getName() + ": " + msg(ex));
                }
            }
            if (classes == 0) failures.add(archive + ": no .class entries");
            if (refs.isEmpty() && failures.isEmpty())
                failures.add(archive + ": no ghcjvm/rts/* references (refusing vacuous pass)");
            for (Ref r : refs) { String err = resolve(r, loader); if (err != null) failures.add(err); }
        } catch (IOException | RuntimeException ex) { failures.add(archive + ": " + msg(ex)); }
        failures.stream().limit(MAX_REPORTED).forEach(f -> System.err.println("FAIL " + f));
        if (failures.size() > MAX_REPORTED) System.err.println("FAIL ... and " + (failures.size() - MAX_REPORTED) + " more");
        System.out.printf("classes=%d refs=%d failures=%d%n", classes, refs.size(), failures.size());
        return failures.isEmpty();
    }
    // The pinned corpus has 207 ghc-internal documents. Prim.Panic is
    // separately vendored for absentError and does not count toward the 207.
    private static void verifyInventory(Path inventory, ZipFile zip) throws IOException {
        List<String> modules = new ArrayList<>(Files.readAllLines(inventory));
        if (modules.size() != 207 || new HashSet<>(modules).size() != 207
                || modules.contains("GHC.Internal.Prim.Panic"))
            throw new IOException("expected 207 distinct boot modules excluding Prim.Panic");
        modules.add("GHC.Internal.Prim.Panic");
        Set<String> expected = new TreeSet<>();
        for (String module : modules) {
            if (!module.matches("[A-Z][A-Za-z0-9_]*(\\.[A-Z][A-Za-z0-9_]*)*"))
                throw new IOException("invalid module in boot inventory: " + module);
            String owner = "hs/ghc-internal/" + module.replace('.', '/');
            expected.add(owner + ".class");
            expected.add(owner + ".link.json");
        }
        for (ZipEntry e : Collections.list(zip.entries())) {
            if (!expected.remove(e.getName()) || e.getMethod() != ZipEntry.STORED
                    || e.getSize() <= 0 || e.getSize() > (64L << 20))
                throw new IOException("unexpected, duplicate or invalid entry " + e.getName());
        }
        if (!expected.isEmpty()) throw new IOException("missing boot entries " + expected);
    }
    private static URLClassLoader loader(List<Path> jars) throws IOException {
        Set<URL> urls = new LinkedHashSet<>();
        for (Path j : jars) urls.add(j.toUri().toURL());
        for (String p : System.getProperty("java.class.path", "").split(File.pathSeparator)) if (!p.isEmpty()) urls.add(Path.of(p).toUri().toURL());
        return new URLClassLoader(urls.toArray(new URL[0]), ClassLoader.getPlatformClassLoader());
    }
    private static void collect(byte[] bytes, Set<Ref> refs) {
        ClassModel cls = ClassFile.of().parse(bytes);
        String parent = cls.superclass().map(c -> c.asInternalName()).orElse("");
        for (MethodModel m : cls.methods()) m.code().ifPresent(code -> code.forEach(el -> {
            if (el instanceof InvokeInstruction ii && ii.owner().asInternalName().startsWith(RTS_PREFIX))
                refs.add(new Ref(ii.owner().asInternalName(), ii.name().stringValue(), ii.type().stringValue(), ii.opcode(), true,
                    ii.name().equalsString("<init>") && m.methodName().equalsString("<init>") &&
                    ii.owner().asInternalName().equals(parent)));
            else if (el instanceof FieldInstruction fi && fi.owner().asInternalName().startsWith(RTS_PREFIX))
                refs.add(new Ref(fi.owner().asInternalName(), fi.name().stringValue(), fi.type().stringValue(), fi.opcode(), false));
        }));
    }
    private static String resolve(Ref r, ClassLoader loader) {
        try { return resolveLoaded(load(r.owner(), loader), r, loader); }
        catch (RuntimeException | LinkageError ex) { return r + ": owner not loadable without initialization: " + msg(ex); }
    }
    private static String resolveLoaded(Class<?> owner, Ref r, ClassLoader loader) {
        try { return r.method() ? resolveMethod(owner, r, loader) : resolveField(owner, r, loader); }
        catch (RuntimeException | LinkageError ex) { return r + ": " + msg(ex); }
    }
    private static String resolveMethod(Class<?> owner, Ref r, ClassLoader loader) {
        MethodTypeDesc mt;
        try { mt = MethodTypeDesc.ofDescriptor(r.desc()); }
        catch (RuntimeException ex) { return r + ": malformed method descriptor"; }
        Class<?>[] params = mt.parameterList().stream().map(d -> classForDesc(d.descriptorString(), loader)).toArray(Class<?>[]::new);
        boolean wantStatic = r.op() == Opcode.INVOKESTATIC;
        if (r.name().equals("<init>")) {
            if (!mt.returnType().descriptorString().equals("V")) return r + ": constructor descriptor must return void";
            if (r.op() != Opcode.INVOKESPECIAL) return r + ": <init> requires invokespecial";
            for (Constructor<?> c : owner.getDeclaredConstructors())
                if ((Modifier.isPublic(c.getModifiers()) || (r.superInit() && Modifier.isProtected(c.getModifiers())))
                        && publicClass(owner) && Arrays.equals(c.getParameterTypes(), params)) return null;
            return r + ": no public constructor with exact descriptor in " + owner.getName();
        }
        if (r.op() == Opcode.INVOKEINTERFACE && !owner.isInterface()) return r + ": invokeinterface owner is not an interface";
        if (!wantStatic && r.op() != Opcode.INVOKEVIRTUAL && r.op() != Opcode.INVOKEINTERFACE && r.op() != Opcode.INVOKESPECIAL)
            return r + ": unexpected opcode for method reference";
        boolean wrongStatic = false;
        for (Class<?> c : hierarchy(owner)) for (Method m : c.getDeclaredMethods()) {
            if (!m.getName().equals(r.name()) || !Modifier.isPublic(m.getModifiers()) || !publicClass(c)) continue;
            if (!Arrays.equals(m.getParameterTypes(), params) || !descriptor(m).equals(r.desc())) continue;
            if (Modifier.isStatic(m.getModifiers()) == wantStatic) return null;
            wrongStatic = true;
        }
        return r + (wrongStatic ? ": exact-descriptor method exists but static/instance disagrees with opcode"
            : ": no public method with exact descriptor (incl. return type) in hierarchy of " + owner.getName());
    }
    private static String resolveField(Class<?> owner, Ref r, ClassLoader loader) {
        boolean wantStatic = r.op() == Opcode.GETSTATIC || r.op() == Opcode.PUTSTATIC;
        if (!wantStatic && r.op() != Opcode.GETFIELD && r.op() != Opcode.PUTFIELD) return r + ": unexpected opcode for field reference";
        Class<?> type = classForDesc(r.desc(), loader);
        boolean wrongStatic = false;
        for (Class<?> c : hierarchy(owner)) for (Field f : c.getDeclaredFields()) {
            if (!f.getName().equals(r.name()) || !Modifier.isPublic(f.getModifiers()) || !publicClass(c)) continue;
            if (!f.getType().equals(type)) continue;
            if (Modifier.isStatic(f.getModifiers()) == wantStatic) return null;
            wrongStatic = true;
        }
        return r + (wrongStatic ? ": exact-type field exists but static/instance disagrees with opcode"
            : ": no public field with exact type in hierarchy of " + owner.getName());
    }
    private static List<Class<?>> hierarchy(Class<?> start) {
        List<Class<?>> out = new ArrayList<>();
        Set<Class<?>> seen = new HashSet<>();
        Deque<Class<?>> work = new ArrayDeque<>(); work.add(start);
        while (!work.isEmpty()) {
            Class<?> c = work.poll(); if (c == null || !seen.add(c)) continue;
            out.add(c); if (c.getSuperclass() != null) work.add(c.getSuperclass()); work.addAll(Arrays.asList(c.getInterfaces()));
        }
        return out;
    }
    private static boolean publicClass(Class<?> c) {
        for (Class<?> x = c; x != null; x = x.getEnclosingClass()) if (!Modifier.isPublic(x.getModifiers())) return false;
        return true;
    }
    private static Class<?> load(String internal, ClassLoader loader) {
        if (internal.startsWith("[")) throw new IllegalArgumentException("array owner not a class: " + internal);
        try { return Class.forName(internal.replace('/', '.'), false, loader); }
        catch (ClassNotFoundException ex) { throw new IllegalArgumentException("class not found: " + internal); }
    }
    private static Class<?> classForDesc(String d, ClassLoader loader) {
        if (d.length() == 1) return switch (d) {
            case "Z" -> boolean.class; case "B" -> byte.class; case "C" -> char.class; case "S" -> short.class;
            case "I" -> int.class; case "J" -> long.class; case "F" -> float.class; case "D" -> double.class;
            case "V" -> void.class; default -> throw new IllegalArgumentException("bad descriptor: " + d); };
        if (d.startsWith("[")) {
            int dims = 0; while (dims < d.length() && d.charAt(dims) == '[') dims++;
            return Array.newInstance(classForDesc(d.substring(dims), loader), new int[dims]).getClass();
        }
        if (d.startsWith("L") && d.endsWith(";") && d.length() > 2) return load(d.substring(1, d.length() - 1), loader);
        throw new IllegalArgumentException("malformed type descriptor: " + d);
    }
    private static String descriptor(Method m) {
        StringBuilder sb = new StringBuilder("(");
        for (Class<?> p : m.getParameterTypes()) sb.append(typeDesc(p));
        return sb.append(')').append(typeDesc(m.getReturnType())).toString();
    }
    private static String typeDesc(Class<?> t) {
        if (t.isArray()) return "[" + typeDesc(t.getComponentType());
        if (!t.isPrimitive()) return "L" + t.getName().replace('.', '/') + ";";
        return switch (t.getName()) {
            case "boolean" -> "Z"; case "byte" -> "B"; case "char" -> "C"; case "short" -> "S";
            case "int" -> "I"; case "long" -> "J"; case "float" -> "F"; case "double" -> "D"; default -> "V"; };
    }
    private static String msg(Throwable ex) { return ex.getMessage() == null ? ex.getClass().getSimpleName() : ex.getClass().getSimpleName() + ": " + ex.getMessage(); }
    public static final class InitProbe { public static boolean boomed; }
    public static class FixtureBase {
        static { InitProbe.boomed = true; }
        public static long stat(long x) { return x; }
        public int inst(String s) { return s.length(); }
        public String name() { return "n"; }
        public static int counter;
        public long field;
        private int secret() { return 1; }
    }
    public static final class Fixture extends FixtureBase {
        public Fixture(long x) { }
        protected Fixture() { }
        public int inst(String s) { return 0; }
    }
    private static int checks, selfFailures;
    private static boolean selfTest() {
        Class<?> f = Fixture.class;
        // Code has a protected constructor. Its generated direct subclasses
        // must be able to call super(), while an unrelated caller may not.
        for (boolean viaSuper : new boolean[] {false, true}) {
            checks++;
            Ref init = new Ref(f.getName().replace('.', '/'), "<init>", "()V", Opcode.INVOKESPECIAL, true, viaSuper);
            if ((resolveLoaded(f, init, f.getClassLoader()) == null) != viaSuper) {
                selfFailures++;
                System.err.println("SELF-TEST FAIL protected constructor viaSuper=" + viaSuper);
            }
        }
        Object[][] rows = {
            {f, "stat", "(J)J", Opcode.INVOKESTATIC, true, true}, {f, "inst", "(Ljava/lang/String;)I", Opcode.INVOKEVIRTUAL, true, true},
            {f, "name", "()Ljava/lang/String;", Opcode.INVOKEVIRTUAL, true, true}, {f, "<init>", "(J)V", Opcode.INVOKESPECIAL, true, true},
            {f, "field", "J", Opcode.GETFIELD, false, true}, {f, "counter", "I", Opcode.GETSTATIC, false, true},
            {f, "stat", "(J)I", Opcode.INVOKESTATIC, true, false}, {f, "stat", "(J)J", Opcode.INVOKEVIRTUAL, true, false},
            {f, "secret", "()I", Opcode.INVOKEVIRTUAL, true, false}, {f, "inst", "(I)I", Opcode.INVOKEVIRTUAL, true, false},
            {f, "<init>", "(I)V", Opcode.INVOKESPECIAL, true, false}, {f, "field", "I", Opcode.GETFIELD, false, false},
            {f, "counter", "I", Opcode.GETFIELD, false, false}, {f, "inst", "(Ljava/lang/String;", Opcode.INVOKEVIRTUAL, true, false},
        };
        for (Object[] row : rows) {
            checks++;
            Class<?> owner = (Class<?>) row[0];
            Ref r = new Ref(owner.getName().replace('.', '/'), (String) row[1], (String) row[2], (Opcode) row[3], (Boolean) row[4]);
            String err = resolveLoaded(owner, r, owner.getClassLoader());
            if ((Boolean) row[5] == (err != null)) { selfFailures++; System.err.println("SELF-TEST FAIL " + r + ": " + err); }
        }
        checks++;
        try (InputStream in = Goal0037BootMethodRefs.class.getResourceAsStream("/Goal0037BootMethodRefs.class")) {
            byte[] selfBytes = in == null ? null : in.readAllBytes();
            if (selfBytes == null) selfBytes = Files.readAllBytes(Path.of(Goal0037BootMethodRefs.class.getProtectionDomain().getCodeSource().getLocation().toURI()).resolve("Goal0037BootMethodRefs.class"));
            Set<Ref> mine = new TreeSet<>(); collect(selfBytes, mine);
            Ref check = new Ref("ghcjvm/rts/Loader", "check", "(Ljava/lang/String;Ljava/lang/String;[B)V",
                Opcode.INVOKESTATIC, true);
            if (!mine.equals(Set.of(check))) throw new IllegalStateException("self-scan RTS refs: " + mine);
            checks++;
            try (InputStream pure = Fixture.class.getResourceAsStream("Goal0037BootMethodRefs$Fixture.class")) {
                Set<Ref> none = new TreeSet<>();
                collect(Objects.requireNonNull(pure).readAllBytes(), none);
                if (!none.isEmpty()) throw new IllegalStateException("non-RTS fixture refs: " + none);
            }
        } catch (Exception ex) { selfFailures++; System.err.println("SELF-TEST FAIL fixture scan: " + msg(ex)); }
        checks++;
        if (InitProbe.boomed) { selfFailures++; System.err.println("SELF-TEST FAIL fixture class was initialized during resolution"); }
        System.out.printf("self-test checks=%d failures=%d%n", checks, selfFailures);
        return selfFailures == 0;
    }
}
