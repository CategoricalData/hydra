package hydra;

import hydra.build.overlay.java.Generation;
import hydra.core.markdown.Document;
import hydra.core.model.Name;
import hydra.core.packaging.Module;
import hydra.core.packaging.ModuleName;

import java.io.File;
import java.io.PrintWriter;
import java.nio.file.Files;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Regenerates docs/specification/{primitives,types}/*.md from the kernel via
 * hydra.core.Codegen.generateModuleDoc + hydra.core.print.Markdown.document (#723).
 *
 * Each page maps to one or more kernel module namespaces (PAGE_MODULES below).
 * Most primitives/ pages are 1:1 with a hydra.core.lib.<name> module; equality.md
 * and ordering.md are permanently out of per-module scope (they catalog primitives
 * by type-class membership across many source files, not by a single module).
 * Some types/ pages combine a type module with its paired hydra.core.error.<name>
 * module.
 *
 * Usage:
 *   java hydra.RegenerateSpec [--tests] [--module <namespace>]...
 *
 * --tests regenerates only the tests/ pages (one per kernel test module, plus tests/index.md), for the
 * CI freshness check (#891).
 *
 * With no --module flags, regenerates every page listed in PAGE_MODULES. One
 * or more --module flags scope regeneration to pages whose module list
 * intersects the given namespaces.
 *
 * Invoked by bin/regenerate-spec.sh, which resolves the classpath and fails
 * loudly on a non-zero exit or a missing "Wrote N page(s)" confirmation line.
 */
public class RegenerateSpec {

    // Matches CLAUDE.md's documented convention for generated source files verbatim, since no
    // distinct wording has been specified for generated prose pages. Prepended here, outside the
    // Markdown-AST, rather than folded into generateModuleDoc's Document content: hand-authored
    // pages put this notice BEFORE the title, but hydra.core.print.markdown's document printer
    // always emits "H1 title followed by its blocks" (its own documented, general-purpose
    // contract) -- so a Block.raw notice inside Document.content would land after the title.
    private static final String GENERATED_FILE_NOTICE =
            "<!-- Note: this is an automatically generated file. Do not edit. -->\n\n";

    /**
     * A generated test page larger than this many bytes is split into one page per second-level group, with the
     * module page reduced to an index of the parts (#891). GitHub stops rendering Markdown near 512 KB, so the
     * threshold leaves headroom. Splitting never drops a case.
     */
    private static final int TEST_PAGE_SPLIT_THRESHOLD_BYTES = 400 * 1024;

    /** page path (relative to docs/specification/) -> backing module namespaces. */
    private static final Map<String, List<String>> PAGE_MODULES = buildPageModules();

    private static Map<String, List<String>> buildPageModules() {
        Map<String, List<String>> m = new LinkedHashMap<>();
        // primitives/ — 1:1 with hydra.core.lib.<name>, except equality/ordering
        // (documented exclusions; see docs/specification/primitives/*.md IOU headers
        // and .claude/commands/regenerate-spec.md).
        for (String name : Arrays.asList(
                "chars", "effects", "eithers", "files", "functions", "hashing", "lists",
                "literals", "logic", "maps", "math", "optionals", "pairs", "regex", "sets",
                "strings", "system", "text")) {
            m.put("primitives/" + name + ".md", Arrays.asList("hydra.core.lib." + name));
        }
        // types/ — combines a type module with its paired hydra.core.error.<name> module
        // where one exists.
        m.put("types/files.md", Arrays.asList("hydra.core.file", "hydra.core.error.file"));
        m.put("types/system.md", Arrays.asList("hydra.core.system", "hydra.core.error.system"));
        m.put("types/time.md", Arrays.asList("hydra.core.time"));
        m.put("types/util.md", Arrays.asList("hydra.core.util"));
        return m;
    }

    public static void main(String[] args) throws Exception {
        List<String> moduleFilters = new ArrayList<>();
        boolean testsOnly = false;
        for (int i = 0; i < args.length; i++) {
            if ("--tests".equals(args[i])) {
                testsOnly = true;
            } else if ("--module".equals(args[i]) && i + 1 < args.length) {
                moduleFilters.add(args[++i]);
            } else {
                System.err.println("Usage: hydra.RegenerateSpec [--tests] [--module <namespace>]...");
                System.exit(1);
            }
        }

        String worktreeRoot = System.getenv("HYDRA_ROOT");
        if (worktreeRoot == null || worktreeRoot.isEmpty()) {
            worktreeRoot = Paths.get("").toAbsolutePath().toString();
        }
        String kernelMainDir = worktreeRoot
                + File.separator + "dist" + File.separator + "json"
                + File.separator + "hydra-kernel" + File.separator + "src"
                + File.separator + "main" + File.separator + "json";

        System.err.println("Loading universe from " + kernelMainDir + " ...");
        Map<Name, hydra.core.model.Type> schemaMap = Generation.bootstrapSchemaMap();
        List<ModuleName> mainNs = Generation.readManifestField(kernelMainDir, "mainModules");
        List<Module> universe = Generation.loadModulesFromJson(kernelMainDir, schemaMap, mainNs);
        System.err.println("  loaded " + universe.size() + " modules");

        Map<String, Module> byNamespace = new LinkedHashMap<>();
        for (Module m : universe) {
            byNamespace.put(m.name.value, m);
        }

        int written = 0;
        for (Map.Entry<String, List<String>> entry : PAGE_MODULES.entrySet()) {
            String page = entry.getKey();
            List<String> namespaces = entry.getValue();
            if (testsOnly || (!moduleFilters.isEmpty() && !containsAny(namespaces, moduleFilters))) {
                continue;
            }

            List<Document> docs = new ArrayList<>();
            for (String ns : namespaces) {
                Module mod = byNamespace.get(ns);
                if (mod == null) {
                    System.err.println("ERROR: module " + ns + " (backing page " + page
                            + ") not found in the loaded universe.");
                    System.exit(2);
                }
                docs.add(hydra.core.Codegen.generateModuleDoc(mod));
            }

            String rendered = renderPage(docs);
            java.nio.file.Path outPath = Paths.get(worktreeRoot, "docs", "specification", page);
            Files.createDirectories(outPath.getParent());
            try (PrintWriter pw = new PrintWriter(outPath.toFile())) {
                pw.print(rendered);
            }
            written++;
            System.err.println("Wrote " + written + " page: " + page);
        }

        // tests/ -- one page per kernel test module, generated from its allTests definition (#891).
        String kernelTestDir = worktreeRoot
                + File.separator + "dist" + File.separator + "json"
                + File.separator + "hydra-kernel" + File.separator + "src"
                + File.separator + "test" + File.separator + "json";
        List<ModuleName> testNs = Generation.readManifestField(kernelMainDir, "testModules");
        List<Module> documentedTestMods = new ArrayList<>();
        java.util.Set<String> writtenTestPages = new java.util.HashSet<>();
        boolean allTestModulesSelected = moduleFilters.isEmpty();
        if (!allTestModulesSelected) {
            allTestModulesSelected = true;
            for (ModuleName tns : testNs) {
                allTestModulesSelected &= moduleFilters.contains(tns.value);
            }
        }
        for (ModuleName tns : testNs) {
            if (!moduleFilters.isEmpty() && !moduleFilters.contains(tns.value)) {
                continue;
            }
            List<Module> testMods = Generation.loadModulesFromJson(
                    kernelTestDir, schemaMap, Arrays.asList(tns));
            // Helper modules (testGraph, testTerms, ...) define no allTests group: nothing to document.
            if (!hasAllTests(testMods.get(0))) {
                System.err.println("Skipped (no allTests): " + tns.value);
                continue;
            }
            Module testMod = withReducedAllTests(universe, testMods.get(0));
            documentedTestMods.add(testMod);
            Document testDoc = orFail(hydra.core.Testdoc.generateTestDoc(testMod), tns.value);
            String suffix = tns.value.replaceFirst("^hydra\\.core\\.test\\.", "");
            for (Map.Entry<String, String> part : renderTestPage(suffix, testDoc).entrySet()) {
                java.nio.file.Path outPath = Paths.get(worktreeRoot, "docs", "specification", "tests", part.getKey());
                Files.createDirectories(outPath.getParent());
                try (PrintWriter pw = new PrintWriter(outPath.toFile())) {
                    pw.print(part.getValue());
                }
                writtenTestPages.add(part.getKey());
                written++;
                System.err.println("Wrote " + written + " page: tests/" + part.getKey());
            }
        }

        // The index lists every documented test module, so it is only written when all of them were processed.
        if (allTestModulesSelected && !documentedTestMods.isEmpty()) {
            String rendered = renderPage(Arrays.asList(orFail(hydra.core.Testdoc.generateTestIndex(documentedTestMods), "tests/index.md")));
            java.nio.file.Path outPath = Paths.get(worktreeRoot, "docs", "specification", "tests", "index.md");
            Files.createDirectories(outPath.getParent());
            try (PrintWriter pw = new PrintWriter(outPath.toFile())) {
                pw.print(rendered);
            }
            writtenTestPages.add("index.md");
            written++;
            System.err.println("Wrote " + written + " page: tests/index.md");
            // A full run owns the whole tests/ directory: drop pages of modules that no longer have a test group.
            java.nio.file.Path testsDir = Paths.get(worktreeRoot, "docs", "specification", "tests");
            List<java.nio.file.Path> existing = new ArrayList<>();
            try (java.util.stream.Stream<java.nio.file.Path> all = Files.walk(testsDir)) {
                all.filter(f -> Files.isRegularFile(f) && f.getFileName().toString().endsWith(".md")).forEach(existing::add);
            }
            for (java.nio.file.Path f : existing) {
                String rel = testsDir.relativize(f).toString().replace(File.separatorChar, '/');
                if (!writtenTestPages.contains(rel)) {
                    Files.delete(f);
                    System.err.println("Removed stale page: tests/" + rel);
                }
            }
            // Drop part directories left empty by the removals (a module that is no longer split).
            try (java.util.stream.Stream<java.nio.file.Path> dirs = Files.walk(testsDir)) {
                List<java.nio.file.Path> sub = new ArrayList<>();
                dirs.filter(d -> Files.isDirectory(d) && !d.equals(testsDir)).forEach(sub::add);
                sub.sort((a, b) -> b.getNameCount() - a.getNameCount());
                for (java.nio.file.Path d : sub) {
                    try (java.util.stream.Stream<java.nio.file.Path> kids = Files.list(d)) {
                        if (!kids.findAny().isPresent()) {
                            Files.delete(d);
                        }
                    }
                }
            }
        }

        if (written == 0) {
            System.err.println("ERROR: no pages matched the given --module filter(s): " + moduleFilters);
            System.exit(2);
        }
        System.err.println("Wrote " + written + " page(s).");
    }

    /**
     * Renders one or more generateModuleDoc Documents as a single page: a single
     * generated-file notice up front, then each module's Document rendered in
     * namespace order and concatenated.
     */
    private static String renderPage(List<Document> docs) {
        StringBuilder sb = new StringBuilder(GENERATED_FILE_NOTICE);
        for (int i = 0; i < docs.size(); i++) {
            if (i > 0) {
                sb.append("\n\n");
            }
            sb.append(hydra.core.print.Markdown.document(docs.get(i)));
        }
        sb.append("\n");
        return sb.toString();
    }

    /**
     * Renders one test page, as a map of file name (relative to tests/) to content. A page over
     * TEST_PAGE_SPLIT_THRESHOLD_BYTES is split: each group nested directly under a top-level group becomes its own
     * page under tests/<suffix>/, and the module page keeps the preface and a list of links to the parts.
     */
    private static Map<String, String> renderTestPage(String suffix, Document doc) {
        Map<String, String> out = new LinkedHashMap<>();
        String whole = renderPage(Arrays.asList(doc));
        if (whole.getBytes(java.nio.charset.StandardCharsets.UTF_8).length <= TEST_PAGE_SPLIT_THRESHOLD_BYTES) {
            out.put(suffix + ".md", whole);
            return out;
        }
        List<hydra.core.markdown.Block> preface = new ArrayList<>();
        List<hydra.core.markdown.Block> indexBlocks = new ArrayList<>();
        Map<String, String> parts = new LinkedHashMap<>();
        Set<String> usedSlugs = new LinkedHashSet<>();
        for (hydra.core.markdown.Block b : doc.content) {
            if (!(b instanceof hydra.core.markdown.Block.Section)) {
                preface.add(b);
            }
        }
        indexBlocks.addAll(preface);
        for (hydra.core.markdown.Block b : doc.content) {
            if (!(b instanceof hydra.core.markdown.Block.Section)) {
                continue;
            }
            hydra.core.markdown.Section group = ((hydra.core.markdown.Block.Section) b).value;
            List<hydra.core.markdown.Block> own = new ArrayList<>();
            List<hydra.core.markdown.Section> kids = new ArrayList<>();
            for (hydra.core.markdown.Block c : group.content) {
                if (c instanceof hydra.core.markdown.Block.Section) {
                    kids.add(((hydra.core.markdown.Block.Section) c).value);
                } else {
                    own.add(c);
                }
            }
            if (kids.isEmpty()) {
                indexBlocks.add(b);
                continue;
            }
            List<hydra.core.markdown.ListItem> items = new ArrayList<>();
            for (hydra.core.markdown.Section kid : kids) {
                String title = headingText(kid.heading);
                String slug = uniqueSlug(title, usedSlugs);
                String file = suffix + "/" + slug + ".md";
                List<hydra.core.markdown.Block> partBlocks = new ArrayList<>();
                partBlocks.add(paragraphOf(
                        new hydra.core.markdown.Inline.Text("Part of "),
                        new hydra.core.markdown.Inline.Link(new hydra.core.markdown.Link(
                                Arrays.<hydra.core.markdown.Inline>asList(new hydra.core.markdown.Inline.Text(doc.title)),
                                "../" + suffix + ".md")),
                        new hydra.core.markdown.Inline.Text(".")));
                partBlocks.addAll(preface);
                partBlocks.add(new hydra.core.markdown.Block.Section(kid));
                parts.put(file, renderPage(Arrays.asList(new Document(doc.title + " / " + title, partBlocks))));
                items.add(new hydra.core.markdown.ListItem(Arrays.<hydra.core.markdown.Block>asList(paragraphOf(
                        new hydra.core.markdown.Inline.Link(new hydra.core.markdown.Link(
                                Arrays.<hydra.core.markdown.Inline>asList(new hydra.core.markdown.Inline.Text(title)),
                                file))))));
            }
            List<hydra.core.markdown.Block> groupBlocks = new ArrayList<>(own);
            groupBlocks.add(new hydra.core.markdown.Block.List(new hydra.core.markdown.List(false, items)));
            indexBlocks.add(new hydra.core.markdown.Block.Section(
                    new hydra.core.markdown.Section(group.heading, groupBlocks, group.anchor)));
        }
        if (parts.isEmpty()) {
            System.err.println("WARNING: tests/" + suffix + ".md exceeds " + TEST_PAGE_SPLIT_THRESHOLD_BYTES
                    + " bytes but has no nested groups to split on; writing it whole.");
            out.put(suffix + ".md", whole);
            return out;
        }
        out.put(suffix + ".md", renderPage(Arrays.asList(new Document(doc.title, indexBlocks))));
        out.putAll(parts);
        return out;
    }

    private static hydra.core.markdown.Block paragraphOf(hydra.core.markdown.Inline... inlines) {
        return new hydra.core.markdown.Block.Paragraph(new hydra.core.markdown.Paragraph(
                Arrays.asList(inlines), hydra.core.overlay.java.util.Optional.<String>none()));
    }

    private static String headingText(hydra.core.markdown.Heading h) {
        StringBuilder sb = new StringBuilder();
        for (hydra.core.markdown.Inline i : h.content) {
            if (i instanceof hydra.core.markdown.Inline.Text) {
                sb.append(((hydra.core.markdown.Inline.Text) i).value);
            } else if (i instanceof hydra.core.markdown.Inline.Code) {
                sb.append(((hydra.core.markdown.Inline.Code) i).value);
            }
        }
        return sb.toString();
    }

    /** A file-name-safe, unique slug for a group title. */
    private static String uniqueSlug(String title, Set<String> used) {
        String base = title.replaceAll("[^A-Za-z0-9]+", "-").replaceAll("^-+|-+$", "");
        if (base.isEmpty()) {
            base = "group";
        }
        String slug = base;
        for (int n = 2; !used.add(slug); n++) {
            slug = base + "-" + n;
        }
        return slug;
    }

    /** The Right value of a result of hydra.core.testdoc, or an exception naming what could not be rendered. */
    private static <R> R orFail(hydra.core.overlay.java.util.Either<String, R> result, String what) {
        if (result instanceof hydra.core.overlay.java.util.Either.Left) {
            throw new IllegalStateException("Cannot render " + what + ": "
                    + ((hydra.core.overlay.java.util.Either.Left<String, R>) result).value);
        }
        return ((hydra.core.overlay.java.util.Either.Right<String, R>) result).value;
    }

    /**
     * A test module whose allTests group is built by helper functions (rather than written out as a TestGroup record)
     * is evaluated first, so that it renders like a literal one: the kernel reducer, over the kernel universe plus the
     * module itself (with annotations and types stripped), expands the helpers, and a bottom-up pass reduces what the
     * reducer leaves unreduced inside injections and records. Lambdas are not entered, so the case thunks stay as
     * written, and test fixtures (testGraph, testContext, ...) are not in the graph, so references to them stay
     * symbolic. A module whose allTests is already a record is returned unchanged (#952).
     */
    private static Module withReducedAllTests(List<Module> universe, Module mod) {
        String allTests = mod.name.value + ".allTests";
        hydra.core.packaging.TermDefinition target = null;
        for (hydra.core.packaging.Definition d : mod.definitions) {
            if (d instanceof hydra.core.packaging.Definition.Term
                    && ((hydra.core.packaging.Definition.Term) d).value.name.value.equals(allTests)) {
                target = ((hydra.core.packaging.Definition.Term) d).value;
            }
        }
        if (target == null || isRecordTerm(target.body)) {
            return mod;
        }
        List<Module> stripped = new ArrayList<>();
        for (Module m : universe) {
            stripped.add(withStrippedBodies(m));
        }
        Module strippedMod = withStrippedBodies(mod);
        List<Module> combined = new ArrayList<>(stripped);
        combined.add(strippedMod);
        final hydra.core.graph.Graph graph = hydra.core.Codegen.modulesToGraph(Generation.bootstrapGraph(), stripped, combined);
        final hydra.core.typing.InferenceContext cx = new hydra.core.typing.InferenceContext(0, new ArrayList<>());
        hydra.core.model.Term start = reduceOrFail(cx, graph, new hydra.core.model.Term.Variable(new Name(allTests)), allTests);
        java.util.function.Function<java.util.function.Function<hydra.core.model.Term, hydra.core.model.Term>,
                java.util.function.Function<hydra.core.model.Term, hydra.core.model.Term>> pass = recurse -> t -> {
            if (t instanceof hydra.core.model.Term.Lambda) {
                return t;
            }
            hydra.core.model.Term r = recurse.apply(t);
            if (r instanceof hydra.core.model.Term.Application || r instanceof hydra.core.model.Term.Variable) {
                hydra.core.overlay.java.util.Either<hydra.core.errors.Error_, hydra.core.model.Term> e =
                        hydra.core.Reduction.reduceTerm(cx, graph, true, r);
                if (e instanceof hydra.core.overlay.java.util.Either.Right) {
                    return ((hydra.core.overlay.java.util.Either.Right<hydra.core.errors.Error_, hydra.core.model.Term>) e).value;
                }
            }
            return r;
        };
        hydra.core.model.Term body = hydra.core.Rewriting.rewriteTerm(pass, start);
        List<hydra.core.packaging.Definition> defs = new ArrayList<>();
        for (hydra.core.packaging.Definition d : mod.definitions) {
            if (d instanceof hydra.core.packaging.Definition.Term
                    && ((hydra.core.packaging.Definition.Term) d).value.name.value.equals(allTests)) {
                hydra.core.packaging.TermDefinition td = ((hydra.core.packaging.Definition.Term) d).value;
                defs.add(new hydra.core.packaging.Definition.Term(
                        new hydra.core.packaging.TermDefinition(td.name, td.metadata, td.signature, body)));
            } else {
                defs.add(d);
            }
        }
        return new Module(mod.name, mod.metadata, mod.dependencies, defs);
    }

    private static hydra.core.model.Term reduceOrFail(hydra.core.typing.InferenceContext cx, hydra.core.graph.Graph graph,
            hydra.core.model.Term t, String what) {
        hydra.core.overlay.java.util.Either<hydra.core.errors.Error_, hydra.core.model.Term> e =
                hydra.core.Reduction.reduceTerm(cx, graph, true, t);
        if (e instanceof hydra.core.overlay.java.util.Either.Left) {
            throw new IllegalStateException("Cannot evaluate " + what + ": "
                    + ((hydra.core.overlay.java.util.Either.Left<hydra.core.errors.Error_, hydra.core.model.Term>) e).value);
        }
        return ((hydra.core.overlay.java.util.Either.Right<hydra.core.errors.Error_, hydra.core.model.Term>) e).value;
    }

    /** The module with the annotations and type information removed from every term definition body. */
    private static Module withStrippedBodies(Module mod) {
        List<hydra.core.packaging.Definition> defs = new ArrayList<>();
        for (hydra.core.packaging.Definition d : mod.definitions) {
            if (d instanceof hydra.core.packaging.Definition.Term) {
                hydra.core.packaging.TermDefinition td = ((hydra.core.packaging.Definition.Term) d).value;
                defs.add(new hydra.core.packaging.Definition.Term(new hydra.core.packaging.TermDefinition(
                        td.name, td.metadata, td.signature,
                        hydra.core.Strip.removeTermAnnotations(hydra.core.Strip.removeTypesFromTerm(td.body)))));
            } else {
                defs.add(d);
            }
        }
        return new Module(mod.name, mod.metadata, mod.dependencies, defs);
    }

    private static boolean isRecordTerm(hydra.core.model.Term t) {
        while (t instanceof hydra.core.model.Term.Annotated) {
            t = ((hydra.core.model.Term.Annotated) t).value.body;
        }
        return t instanceof hydra.core.model.Term.Record;
    }

    private static boolean hasAllTests(Module mod) {
        String allTests = mod.name.value + ".allTests";
        for (hydra.core.packaging.Definition d : mod.definitions) {
            if (d instanceof hydra.core.packaging.Definition.Term
                    && ((hydra.core.packaging.Definition.Term) d).value.name.value.equals(allTests)) {
                return true;
            }
        }
        return false;
    }

    private static boolean containsAny(List<String> namespaces, List<String> filters) {
        for (String ns : namespaces) {
            if (filters.contains(ns)) {
                return true;
            }
        }
        return false;
    }
}
