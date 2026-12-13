// SPDX-License-Identifier: Apache-2.0
import ghcjvm.rts.Loader;
import java.io.IOException;
import java.io.InputStream;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * Precise library-jar validation for one production archive (Goal 0037):
 * the merged boot/closure companion produced by production_boot_closure.
 * Every class entry must pass ghcjvm.rts.Loader.check, then load through
 * the JVM verifier (run with -Xverify:all) via Class.forName(name, false,
 * loader) with reflection forcing linkage of every declared member, and
 * must originate from this exact archive (unshadowed CodeSource). Every
 * class carries exactly one paired .link.json manifest and vice versa;
 * manifest JSON schema stays with production_boot_closure. No other entry
 * is tolerated, so a jar MANIFEST Class-Path can never pull in a bridge
 * archive: this checker follows no manifest traversal. The classpath must
 * hold only this checker and the RTS; the candidate archive is reached
 * solely through a URLClassLoader over [archive] whose parent is Loader's
 * loader. Output is deterministic: OK/FAIL tab lines in sorted entry
 * order; exit 0 iff every class passes, 1 on any failure, 2 on usage.
 */
public final class Goal0037VerifyLibrary {
    private Goal0037VerifyLibrary() {}
    public static void main(String[] args) {
        if (args.length != 1) {
            System.err.println("usage: Goal0037VerifyLibrary <archive.jar>");
            System.exit(2);
        }
        System.exit(run(Path.of(args[0]), args[0]) ? 0 : 1);
    }
    private static boolean run(Path archive, String label) {
        List<String> failures = new ArrayList<>();
        URL archiveUrl;
        try {
            archiveUrl = archive.toAbsolutePath().normalize().toUri().toURL();
        } catch (IOException | RuntimeException ex) {
            System.out.println("FAIL\t" + label + "\t" + msg(ex));
            return false;
        }
        try (ZipFile zip = new ZipFile(archive.toFile());
             URLClassLoader loader = new URLClassLoader(
                     new URL[] {archiveUrl}, Loader.class.getClassLoader())) {
            List<? extends ZipEntry> entries = Collections.list(zip.entries());
            entries.sort(Comparator.comparing(ZipEntry::getName));
            List<String> structural = inventory(entries);
            if (!structural.isEmpty()) {
                structural.forEach(f -> System.out.println("FAIL\t" + f));
                return false;
            }
            List<ZipEntry> classes = new ArrayList<>();
            for (ZipEntry e : entries)
                if (e.getName().endsWith(".class")) classes.add(e);
            if (classes.isEmpty()) {
                System.out.println("FAIL\t" + label + "\tno .class entries");
                return false;
            }
            for (ZipEntry e : classes) {
                String owner = e.getName().substring(0, e.getName().length() - 6);
                try {
                    checkOne(zip, e, owner, loader, archiveUrl);
                    System.out.println("OK\t" + owner);
                } catch (Throwable t) {
                    failures.add(owner);
                    System.out.println("FAIL\t" + owner + "\t" + msg(t));
                }
            }
        } catch (IOException | RuntimeException ex) {
            System.out.println("FAIL\t" + label + "\t" + msg(ex));
            return false;
        }
        return failures.isEmpty();
    }

    /** Fail-closed entry inventory: clean hs/ paths, no duplicates, exactly one .link.json per .class. */
    private static List<String> inventory(List<? extends ZipEntry> entries) {
        List<String> bad = new ArrayList<>();
        Set<String> seen = new HashSet<>();
        Set<String> classStems = new TreeSet<>();
        Set<String> linkStems = new TreeSet<>();
        for (ZipEntry e : entries) {
            String name = e.getName();
            String why = entryProblem(e);
            if (why != null) { bad.add(name + "\t" + why); continue; }
            if (!seen.add(name)) { bad.add(name + "\tduplicate entry"); continue; }
            if (name.endsWith(".class")) classStems.add(name.substring(0, name.length() - 6));
            else linkStems.add(name.substring(0, name.length() - 10));
        }
        Set<String> unpaired = new TreeSet<>(classStems);
        unpaired.removeAll(linkStems);
        Set<String> orphan = new TreeSet<>(linkStems);
        orphan.removeAll(classStems);
        unpaired.forEach(s -> bad.add(s + ".class\tunpaired class (no .link.json manifest)"));
        orphan.forEach(s -> bad.add(s + ".link.json\tunpaired manifest (no .class)"));
        Collections.sort(bad);
        return bad;
    }

    private static String entryProblem(ZipEntry e) {
        String name = e.getName();
        if (e.isDirectory() || name.endsWith("/")) return "directory entry";
        if (name.isEmpty() || name.indexOf(0) >= 0 || name.indexOf('\\') >= 0)
            return "empty, NUL or backslash in path";
        if (name.startsWith("/")) return "absolute path";
        String[] parts = name.split("/", -1);
        if (parts.length < 2 || !parts[0].equals("hs")) return "want a clean hs/... relative path";
        for (String p : parts) if (p.isEmpty() || p.equals(".") || p.equals(".."))
            return "want a clean hs/... relative path";
        if (name.endsWith(".class")) {
            if (name.length() <= "hs/".length() + 6) return "empty entry stem";
        } else if (name.endsWith(".link.json")) {
            if (name.length() <= "hs/".length() + 10) return "empty entry stem";
        } else {
            return "want a .class or .link.json entry (no manifest/bridge entries)";
        }
        return null;
    }

    private static void checkOne(ZipFile zip, ZipEntry entry, String owner,
                                   ClassLoader loader, URL archiveUrl) throws Exception {
        byte[] bytes;
        try (InputStream in = zip.getInputStream(entry)) { bytes = in.readAllBytes(); }
        Loader.check(owner, owner, bytes);
        Class<?> cls = Class.forName(owner.replace('/', '.'), false, loader);
        cls.getDeclaredMethods();
        cls.getDeclaredFields();
        cls.getDeclaredConstructors();
        if (cls.getProtectionDomain() == null || cls.getProtectionDomain().getCodeSource() == null
                || !archiveUrl.equals(cls.getProtectionDomain().getCodeSource().getLocation()))
            throw new IllegalStateException("shadowed origin for " + owner);
    }

    private static String msg(Throwable t) {
        String s = String.valueOf(t).split("\n", 2)[0].replace('\t', ' ').strip();
        return s.isEmpty() ? t.getClass().getSimpleName() : s;
    }
}
