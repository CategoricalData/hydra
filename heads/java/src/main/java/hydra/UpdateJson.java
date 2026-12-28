package hydra;

import hydra.build.overlay.java.Generation;
import hydra.core.Codegen;
import hydra.core.graph.Graph;
import hydra.core.graph.Primitive;
import hydra.core.model.Binding;
import hydra.core.model.Name;
import hydra.core.model.Term;
import hydra.core.model.Type;
import hydra.core.model.TypeScheme;
import hydra.core.overlay.java.util.Either;
import hydra.core.overlay.java.util.Optional;
import hydra.core.overlay.java.util.Pair;
import hydra.core.packaging.Definition;
import hydra.core.packaging.Module;
import hydra.core.packaging.ModuleName;
import hydra.core.packaging.PrimitiveDefinition;
import hydra.core.packaging.TermDefinition;
import hydra.core.packaging.TypeDefinition;
import hydra.core.typing.InferenceContext;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.Collectors;
import java.util.stream.Stream;

/**
 * Regenerate {@code dist/json} for a textually-sourced package from its {@code .hydra} sources, on the published
 * Java host (#672): no Haskell, no local host build. The non-Haskell counterpart of the Haskell
 * {@code update-json-main} / {@code update-json-test} pipeline for packages whose {@code package.json} declares
 * {@code "textualSources": "all"}, and byte-identical to it.
 *
 * <p>Per package:</p>
 * <ol>
 *   <li>Load the modules of the package's transitive dependencies from their {@code dist/json}, then parse every
 *       {@code .hydra} file against them with the kernel's {@code parseModules}, as {@code Hydra.TextualSources}
 *       does.</li>
 *   <li>Build the inference graph with primitive <em>signatures</em> taken from the parsed {@code primitive}
 *       declarations (the source of truth) and only the <em>implementations</em> from the host registry, so a
 *       hand-written host signature that drifts from its declaration cannot leak into the output.</li>
 *   <li>Synthesize the encode/decode modules ({@code generation.encode}, {@code generation.decode}).</li>
 *   <li>Infer the main modules, then the test modules, inferring term definitions only, as Haskell's
 *       {@code inferModulesGivenSchemes} does (the kernel {@code Codegen.inferModulesGiven} also infers primitive
 *       default implementations, which changes the type-argument order at their call sites).</li>
 *   <li>Synthesize the DSL wrapper modules ({@code generation.dsl}) from the inferred modules.</li>
 *   <li>Write every module's JSON, the package manifest, and prune JSON for modules no longer emitted.</li>
 * </ol>
 *
 * <p>The module classification comes from the #851 descriptor in {@code packages/<pkg>/package.json}:
 * {@code modules.scan.test} (or {@code modules.list}) splits the parsed sources into main and test modules, and the
 * {@code generation} profile selects the DSL and encode/decode families. {@link Profile} mirrors
 * {@code bin/lib/generation_profile.py}; the published host now ships {@code hydra.build.profiles}, which it should call
 * instead.</p>
 *
 * <p>Usage (via {@code bin/update-json.sh}):</p>
 * <pre>
 *   java -cp ... hydra.UpdateJson --hydra-root DIR [--dist-json-root DIR] [--package hydra-kernel]
 * </pre>
 */
public class UpdateJson {
    private static final long START = System.nanoTime();

    public static void main(String[] args) throws Exception {
        String hydraRoot = null;
        String distJsonRoot = null;
        List<String> packages = new ArrayList<>();
        for (int i = 0; i < args.length; i++) {
            boolean valued = args[i].equals("--hydra-root") || args[i].equals("--dist-json-root")
                || args[i].equals("--package");
            if (valued && i + 1 >= args.length) {
                fail(args[i] + " requires a value");
            }
            switch (args[i]) {
                case "--hydra-root": hydraRoot = args[++i]; break;
                case "--dist-json-root": distJsonRoot = args[++i]; break;
                case "--package": packages.add(args[++i]); break;
                case "--help": case "-h":
                    System.out.println("Usage: java hydra.UpdateJson --hydra-root DIR [--dist-json-root DIR] [--package PKG]...");
                    return;
                default:
                    fail("unknown argument: " + args[i]);
            }
        }
        if (hydraRoot == null) {
            fail("--hydra-root is required");
        }
        if (distJsonRoot == null) {
            distJsonRoot = hydraRoot + "/dist/json";
        }
        if (packages.isEmpty()) {
            packages = textualPackages(hydraRoot);
        }
        for (String pkg : packages) {
            if (!updatePackageWithKernel(hydraRoot, distJsonRoot, pkg)) {
                updatePackage(hydraRoot, distJsonRoot, pkg);
            }
        }
        log("done");
    }

    /**
     * Regenerate a package's dist/json with the host-neutral hydra.build.updatejson.updatePackage (#672 C0a): this
     * driver only reads the inputs and writes the result. Returns false, so that the Java pipeline below runs instead,
     * when the host predates that function (the published 0.18.2 host does), or when HYDRA_UPDATE_JSON_DRIVER=java.
     * HYDRA_UPDATE_JSON_DRIVER=kernel fails instead of falling back.
     */
    @SuppressWarnings("unchecked")
    private static boolean updatePackageWithKernel(String hydraRoot, String distJsonRoot, String pkg) throws Exception {
        String driver = System.getenv().getOrDefault("HYDRA_UPDATE_JSON_DRIVER", "auto");
        require(List.of("auto", "kernel", "java").contains(driver),
            "HYDRA_UPDATE_JSON_DRIVER must be auto, kernel or java, not " + driver);
        if (driver.equals("java")) {
            return false;
        }
        Class<?> updatejson;
        try {
            updatejson = Class.forName("hydra.build.Updatejson");
        } catch (ClassNotFoundException e) {
            require(!driver.equals("kernel"), pkg + ": HYDRA_UPDATE_JSON_DRIVER=kernel, but this host has no "
                + "hydra.build.Updatejson");
            log(pkg + ": this host has no hydra.build.updatejson; using the Java pipeline");
            return false;
        }
        // A host which has the module but not this signature has drifted from this driver: fail rather than fall back.
        java.lang.reflect.Method updatePackage;
        try {
            updatePackage = updatejson.getMethod("updatePackage",
                Graph.class, String.class, List.class, List.class, List.class, List.class, Optional.class, List.class);
        } catch (NoSuchMethodException e) {
            fail(pkg + ": hydra.build.Updatejson has no updatePackage(Graph, String, List, List, List, List, Optional, "
                + "List); "
                + "update this driver to match hydra.build.updatejson");
            return false;
        }
        Path pkgDir = Paths.get(hydraRoot, "packages", pkg);
        Path outRoot = Paths.get(distJsonRoot, pkg);
        String descriptor = new String(Files.readAllBytes(pkgDir.resolve("package.json")), StandardCharsets.UTF_8);
        List<Module> depModules = new ArrayList<>();
        List<String> depManifests = new ArrayList<>();
        for (String dep : dependencyClosure(hydraRoot, pkg)) {
            Path depJson = Paths.get(distJsonRoot, dep, "src", "main", "json");
            depModules.addAll(loadMainModules(depJson));
            depManifests.add(new String(Files.readAllBytes(depJson.resolve("manifest.json")), StandardCharsets.UTF_8));
        }
        log(pkg + ": loaded " + depModules.size() + " dependency modules; running hydra.build.updatejson.updatePackage");
        Path sourceRoot = pkgDir.resolve("src/main/hydra");
        List<Pair<String, String>> sources = new ArrayList<>();
        try (Stream<Path> walk = Files.walk(sourceRoot)) {
            for (Path p : walk.filter(f -> f.toString().endsWith(".hydra")).sorted().collect(Collectors.toList())) {
                sources.add(new Pair<>(sourceRoot.relativize(p).toString(),
                    new String(Files.readAllBytes(p), StandardCharsets.UTF_8)));
            }
        }
        List<String> existing = new ArrayList<>();
        for (String set : List.of("src/main/json", "src/test/json")) {
            Path root = outRoot.resolve(set);
            if (Files.isDirectory(root)) {
                try (Stream<Path> walk = Files.walk(root)) {
                    for (Path p : walk.filter(f -> f.toString().endsWith(".json")).sorted().collect(Collectors.toList())) {
                        existing.add(outRoot.relativize(p).toString());
                    }
                }
            }
        }
        Path exemptionsFile = pkgDir.resolve("totality-exemptions.txt");
        Optional<String> exemptions = Files.exists(exemptionsFile)
            ? Optional.given(new String(Files.readAllBytes(exemptionsFile), StandardCharsets.UTF_8))
            : Optional.none();
        // Under textualSources {"only": [...]}, the unlisted modules keep their current source, so updatePackage reads
        // them from the package's own dist/json.
        List<Module> ownModules = PackageJson.read(pkgDir.resolve("package.json")).get("textualSources") instanceof Map
            ? loadMainModules(outRoot.resolve("src/main/json"))
            : new ArrayList<>();
        Either<?, Pair<List<Pair<String, String>>, List<String>>> result =
            (Either<?, Pair<List<Pair<String, String>>, List<String>>>) updatePackage.invoke(null,
                Generation.bootstrapGraph(), descriptor, depModules, depManifests, sources, existing, exemptions,
                ownModules);
        Pair<List<Pair<String, String>>, List<String>> update = right(result, pkg);
        for (Pair<String, String> w : update.first) {
            writeIfChanged(outRoot.resolve(w.first), w.second);
        }
        for (String d : update.second) {
            Files.delete(outRoot.resolve(d));
            System.err.println("  pruned orphan JSON: " + outRoot.resolve(d));
        }
        log(pkg + ": wrote " + update.first.size() + " files under " + outRoot);
        return true;
    }

    private static void updatePackage(String hydraRoot, String distJsonRoot, String pkg) throws Exception {
        Path pkgDir = Paths.get(hydraRoot, "packages", pkg);
        Map<String, Object> descriptor = PackageJson.read(pkgDir.resolve("package.json"));
        if (!"all".equals(descriptor.get("textualSources"))) {
            fail(pkg + ": package.json does not declare \"textualSources\": \"all\"");
        }
        // The dependencies' modules come from their dist/json, as written by an earlier run of this driver or by the
        // Haskell pipeline: every module file under src/main/json, so DSL wrappers resolve as well as manifest modules.
        List<Module> depModules = new ArrayList<>();
        Set<String> depEncodingModules = new HashSet<>();
        for (String dep : dependencyClosure(hydraRoot, pkg)) {
            Path depJson = Paths.get(distJsonRoot, dep, "src", "main", "json");
            depModules.addAll(loadMainModules(depJson));
            depEncodingModules.addAll(encodingModuleNames(depJson));
        }
        if (!depModules.isEmpty()) {
            log(pkg + ": loaded " + depModules.size() + " dependency modules");
        }
        log(pkg + ": parsing .hydra sources");

        // Bare names resolve against the dependencies' modules without their synthesized encoders and decoders, as in
        // the Haskell pipeline, whose universe holds no derived modules: otherwise a bare `type` in a module importing
        // hydra.core.print.model and hydra.core.decode.model is ambiguous (hydra.core.decode.model.type).
        List<Module> parseUniverse = depModules.stream()
            .filter(m -> !depEncodingModules.contains(m.name.value))
            .collect(Collectors.toList());
        List<Module> parsed = new ArrayList<>(parseSources(pkgDir.resolve("src/main/hydra"), parseUniverse));
        parsed.addAll(constructedModules(descriptor, depModules, parsed, pkg));
        Map<String, Module> byNs = new LinkedHashMap<>();
        for (Module m : parsed) {
            byNs.put(m.name.value, m);
        }
        Set<String> testNs = new HashSet<>(Profile.testModules(descriptor, new ArrayList<>(byNs.keySet()), pkg));
        List<String> mainNs = new ArrayList<>();
        Set<String> typeNs = new HashSet<>();
        for (Module m : parsed) {
            if (!testNs.contains(m.name.value)) {
                mainNs.add(m.name.value);
                if (m.definitions.stream().anyMatch(d -> d instanceof Definition.Type)) {
                    typeNs.add(m.name.value);
                }
            }
        }
        List<String> dslNs = Profile.family(descriptor, "dsl", mainNs, typeNs, pkg);
        List<String> encodeNs = Profile.family(descriptor, "encode", mainNs, typeNs, pkg);
        List<String> decodeNs = Profile.family(descriptor, "decode", mainNs, typeNs, pkg);
        // The manifest records one encoding list (mainEncodingModules), as the Haskell writer does.
        require(encodeNs.equals(decodeNs), pkg + ": package.json generation.encode and generation.decode select "
            + "different modules, which manifest.json cannot record");
        List<Module> mainSources = new ArrayList<>();
        List<Module> testSources = new ArrayList<>();
        for (Module m : parsed) {
            (testNs.contains(m.name.value) ? testSources : mainSources).add(m);
        }
        log(pkg + ": parsed " + mainSources.size() + " main + " + testSources.size() + " test modules");

        List<Module> declaring = new ArrayList<>(depModules);
        declaring.addAll(parsed);
        Graph bootstrap = withDeclaredPrimitiveSignatures(Generation.bootstrapGraph(), declaring);

        List<Module> sourceUniverse = new ArrayList<>(depModules);
        sourceUniverse.addAll(mainSources);
        List<Module> derived = new ArrayList<>();
        List<Module> encodingSources = select(byNs, encodeNs, pkg, "generation.encode");
        derived.addAll(Generation.generateEncoderModules(sourceUniverse, encodingSources));
        derived.addAll(Generation.generateDecoderModules(sourceUniverse,
            select(byNs, decodeNs, pkg, "generation.decode")));
        derived.removeIf(m -> m.definitions.isEmpty());
        log(pkg + ": synthesized " + derived.size() + " encode/decode modules");

        List<Module> universe = new ArrayList<>(sourceUniverse);
        universe.addAll(derived);
        List<Module> inferredMain = inferTermsOnly(bootstrap, universe, mainSources);
        log(pkg + ": inferred " + inferredMain.size() + " main modules");

        Map<String, Module> inferredByNs = new HashMap<>();
        for (Module m : inferredMain) {
            inferredByNs.put(m.name.value, m);
        }
        List<Module> typedMain = new ArrayList<>(depModules);
        typedMain.addAll(inferredMain);
        typedMain.addAll(derived);
        List<Module> dslSources = select(inferredByNs, dslNs, pkg, "generation.dsl");
        List<Module> dslModules = Generation.generateDslModules(typedMain, dslSources);
        dslModules.removeIf(m -> m.definitions.isEmpty());
        log(pkg + ": synthesized " + dslModules.size() + " DSL wrapper modules");

        List<Module> testUniverse = new ArrayList<>(typedMain);
        testUniverse.addAll(testSources);
        List<Module> inferredTests = inferTermsOnly(bootstrap, testUniverse, testSources);
        log(pkg + ": inferred " + inferredTests.size() + " test modules");

        Path mainOut = Paths.get(distJsonRoot, pkg, "src", "main", "json");
        Path testOut = Paths.get(distJsonRoot, pkg, "src", "test", "json");
        Set<Path> written = new HashSet<>();
        // Hand-written modules are encoded against their own graph; derived modules (no inference, as Haskell's
        // doInfer=False pass) against the typed main universe plus themselves.
        written.addAll(writeModules(mainOut, typedMain, inferredMain));
        List<Module> derivedAll = new ArrayList<>(derived);
        derivedAll.addAll(dslModules);
        written.addAll(writeModules(mainOut, typedMain, derivedAll));
        List<Module> typedAll = new ArrayList<>(typedMain);
        typedAll.addAll(inferredTests);
        written.addAll(writeModules(testOut, typedAll, inferredTests));
        if (pkg.equals("hydra-build")) {
            // Test modules go under test/json only: the Haskell pipeline's orphan prune (#405) removes any main/json
            // copy, because the manifest lists them as testModules.
            written.addAll(writeBuildDataFiles(mainOut, sourceUniverse));
        }

        List<Module> mainModules = new ArrayList<>(inferredMain);
        mainModules.addAll(derived);
        Path manifest = mainOut.resolve("manifest.json");
        writeIfChanged(manifest, hydra.core.json.Writer.printJson(withModuleFormatVersion(
            packageManifestJson(pkg, mainModules, dslSources, encodingSources, inferredTests)))
            + "\n");
        written.add(manifest);

        pruneOrphans(mainOut, written);
        pruneOrphans(testOut, written);
        log(pkg + ": wrote " + written.size() + " files under " + Paths.get(distJsonRoot, pkg));
    }

    /**
     * Write hydra-build's data artifacts for the shell scripts, as Hydra.ManifestGeneration does: languages.json,
     * expected-libraries.json and coder-baseline.json, each a JSON object of string lists evaluated from the
     * corresponding hydra.build term. The universe is the parsed (untyped) sources: the reducer does not evaluate
     * through the type applications inference adds.
     */
    private static List<Path> writeBuildDataFiles(Path mainOut, List<Module> universe) throws IOException {
        Graph graph = Codegen.modulesToGraph(Generation.bootstrapGraph(), universe, universe);
        List<Path> paths = new ArrayList<>();
        paths.add(writeStringLists(mainOut.resolve("languages.json"), graph, List.of(
            new Pair<>("all", "hydra.build.registry.allLanguageNames"),
            new Pair<>("lisp", "hydra.build.registry.lispDialectNames"),
            new Pair<>("testMatrix", "hydra.build.registry.testMatrixNames"),
            new Pair<>("benchHosts", "hydra.build.registry.benchHostNames"),
            new Pair<>("inferenceBench", "hydra.build.registry.inferenceBenchHostNames"),
            new Pair<>("benchDefault", "hydra.build.registry.benchDefaultNames"))));
        paths.add(writeStringLists(mainOut.resolve("expected-libraries.json"), graph, List.of(
            new Pair<>("expectedLibraries", "hydra.build.libraries.expectedLibraries"))));
        paths.add(writeStringLists(mainOut.resolve("coder-baseline.json"), graph, List.of(
            new Pair<>("coderBaseline", "hydra.build.publishsets.coderBaselinePackages"))));
        return paths;
    }

    /** Write a JSON object whose fields are string lists, each the value of the named term (wrappers unwrapped). */
    private static Path writeStringLists(Path path, Graph graph, List<Pair<String, String>> fields) throws IOException {
        List<Pair<String, hydra.core.json.model.Value>> out = new ArrayList<>();
        for (Pair<String, String> f : fields) {
            Term value = right(hydra.core.Reduction.reduceTerm(new InferenceContext(0, new ArrayList<>()), graph, true,
                new Term.Variable(new Name(f.second))), "evaluating " + f.second);
            List<hydra.core.json.model.Value> strings = new ArrayList<>();
            for (Term t : asList(value, f.second)) {
                strings.add(new hydra.core.json.model.Value.String_(asString(t, f.second)));
            }
            out.add(new Pair<>(f.first, new hydra.core.json.model.Value.Array(strings)));
        }
        writeIfChanged(path, hydra.core.json.Writer.printJson(new hydra.core.json.model.Value.Object_(out)) + "\n");
        return path;
    }

    private static Term stripTerm(Term t) {
        while (t instanceof Term.Annotated) {
            t = ((Term.Annotated) t).value.body;
        }
        return t;
    }

    private static List<Term> asList(Term t, String what) {
        t = stripTerm(t);
        require(t instanceof Term.List, what + ": expected a list, got " + t);
        return ((Term.List) t).value;
    }

    private static String asString(Term t, String what) {
        t = stripTerm(t);
        if (t instanceof Term.Wrap) {
            t = stripTerm(((Term.Wrap) t).value.body);
        }
        require(t instanceof Term.Literal && ((Term.Literal) t).value instanceof hydra.core.model.Literal.String_,
            what + ": expected a list of strings, got element " + t);
        return ((hydra.core.model.Literal.String_) ((Term.Literal) t).value).value;
    }

    /**
     * Call packageManifestJson on whichever manifest class the host has: hydra.build.Manifests on main, the 0.18.1
     * name hydra.build.ManifestWriter otherwise. Reflective so one driver builds against both until 0.18.2 publishes.
     */
    private static hydra.core.json.model.Value packageManifestJson(String pkg, List<Module> mainMods,
            List<Module> dslMods, List<Module> encMods, List<Module> testMods) throws Exception {
        Class<?> writer;
        try {
            writer = Class.forName("hydra.build.Manifests");
        } catch (ClassNotFoundException e) {
            writer = Class.forName("hydra.build.ManifestWriter");
        }
        java.lang.reflect.Method m = writer.getDeclaredMethod("packageManifestJson",
            String.class, List.class, List.class, List.class, List.class);
        m.setAccessible(true);
        return (hydra.core.json.model.Value) m.invoke(null, pkg, mainMods, dslMods, encMods, testMods);
    }

    /**
     * Add {@code "moduleFormatVersion": 1} after {@code manifestFormatVersion} when the manifest lacks it. The
     * Haskell manifest writer (Hydra.Generation.writePerPackageManifestsJson) emits it; the translingual
     * hydra.build.Manifests does not yet, so without this the kernel manifest would differ by that one field.
     */
    private static hydra.core.json.model.Value withModuleFormatVersion(hydra.core.json.model.Value manifest) {
        List<Pair<String, hydra.core.json.model.Value>> fields = ((hydra.core.json.model.Value.Object_) manifest).value;
        List<Pair<String, hydra.core.json.model.Value>> out = new ArrayList<>();
        for (Pair<String, hydra.core.json.model.Value> f : fields) {
            if (f.first.equals("moduleFormatVersion")) {
                return manifest;
            }
            out.add(f);
            if (f.first.equals("manifestFormatVersion")) {
                out.add(new Pair<>("moduleFormatVersion", new hydra.core.json.model.Value.Number_(java.math.BigDecimal.ONE)));
            }
        }
        return new hydra.core.json.model.Value.Object_(out);
    }

    /**
     * Parse every .hydra file under a root with the kernel's parseModules, as Hydra.TextualSources does: it resolves
     * names across the sources and the dependency modules and fills omitted optional record fields with none (#877).
     */
    private static List<Module> parseSources(Path root, List<Module> depModules) throws IOException {
        List<Pair<String, String>> sources = new ArrayList<>();
        try (Stream<Path> walk = Files.walk(root)) {
            for (Path p : walk.filter(f -> f.toString().endsWith(".hydra")).sorted().collect(Collectors.toList())) {
                sources.add(new Pair<>(root.relativize(p).toString(),
                    new String(Files.readAllBytes(p), StandardCharsets.UTF_8)));
            }
        }
        return right(hydra.core.parse.Packaging.parseModules(depModules, sources), root.toString());
    }

    /**
     * The package's constructed modules (#958): each name in {@code constructedModules} is a term definition of type
     * Module or list Module; evaluate it with the kernel reducer on the untyped parsed modules and decode the result.
     * The module's own name is authoritative, but it must not collide with a parsed module's.
     *
     * <p>This is the same logic as {@code hydra.build.modules.evaluateConstructedModules}, in Java, because the
     * published host this driver runs on predates that function. It is replaced by a call to it (from
     * {@code hydra.build.updatejson.updatePackage}, #672) once the host contains it.</p>
     */
    private static List<Module> constructedModules(Map<String, Object> descriptor, List<Module> depModules,
            List<Module> parsed, String pkg) {
        Object names = descriptor.get("constructedModules");
        if (names == null) {
            return new ArrayList<>();
        }
        require(names instanceof List, pkg + ": package.json constructedModules must be a list of definition names");
        List<Module> universe = new ArrayList<>(depModules);
        universe.addAll(parsed);
        Graph graph = Codegen.modulesToGraph(withDeclaredPrimitiveSignatures(Generation.bootstrapGraph(), universe),
            universe, universe);
        Set<String> taken = new HashSet<>();
        for (Module m : parsed) {
            taken.add(m.name.value);
        }
        List<Module> out = new ArrayList<>();
        for (Object n : (List<?>) names) {
            require(n instanceof String, pkg + ": package.json constructedModules entries must be strings");
            String what = pkg + ": constructed module definition " + n;
            Term reduced = hydra.core.Strip.deannotateTerm(right(hydra.core.Reduction.reduceTerm(
                new InferenceContext(0, new ArrayList<>()), graph, true, new Term.Variable(new Name((String) n))),
                what));
            List<Term> items = reduced instanceof Term.List ? ((Term.List) reduced).value : List.of(reduced);
            for (Term t : items) {
                Module m = right(hydra.core.decode.Packaging.module(graph, t), what + " is not a Module or list Module");
                require(taken.add(m.name.value), what + ": module " + m.name.value + " is already defined");
                out.add(m);
            }
        }
        log(pkg + ": evaluated " + out.size() + " constructed modules");
        return out;
    }

    /** Replace each host primitive's signature with its parsed declaration; every declared primitive must exist. */
    private static Graph withDeclaredPrimitiveSignatures(Graph bootstrap, List<Module> parsed) {
        Map<Name, Primitive> primitives = new LinkedHashMap<>(bootstrap.primitives);
        for (Module m : parsed) {
            for (Definition d : m.definitions) {
                if (d instanceof Definition.Primitive) {
                    PrimitiveDefinition pd = ((Definition.Primitive) d).value;
                    Primitive hostPrimitive = primitives.get(pd.name);
                    require(hostPrimitive != null, "declared primitive " + pd.name.value
                        + " has no implementation in the host registry");
                    primitives.put(pd.name, hostPrimitive.withDefinition(hostPrimitive.definition.withSignature(pd.signature)));
                }
            }
        }
        return bootstrap.withPrimitives(primitives);
    }

    /**
     * Infer the targets' term definitions against a universe, mirroring Haskell's
     * Hydra.Generation.inferModulesGivenSchemes: term bindings of the targets, plus untyped term bindings of the
     * other modules in their closure, are inferred; primitive default implementations are not.
     */
    private static List<Module> inferTermsOnly(Graph bootstrap, List<Module> universe, List<Module> targets) {
        Graph graph = Codegen.modulesToGraph(bootstrap, universe, universe);
        Map<ModuleName, Module> byName = new LinkedHashMap<>();
        for (Module m : universe) {
            byName.put(m.name, m);
        }
        Set<String> targetNs = new HashSet<>();
        for (Module m : targets) {
            targetNs.add(m.name.value);
        }
        List<Binding> toInfer = new ArrayList<>();
        List<Binding> untouched = new ArrayList<>();
        for (Module m : Codegen.moduleDepsTransitive(byName, targets)) {
            boolean isTarget = targetNs.contains(m.name.value);
            for (Definition d : m.definitions) {
                if (d instanceof Definition.Term) {
                    TermDefinition td = ((Definition.Term) d).value;
                    Optional<TypeScheme> scheme = td.signature.isGiven()
                        ? Optional.given(hydra.core.Scoping.termSignatureToTypeScheme(td.signature.fromGiven()))
                        : Optional.none();
                    Binding b = new Binding(td.name, td.body, scheme);
                    if (isTarget || scheme.isNone()) {
                        toInfer.add(b);
                    } else {
                        untouched.add(b);
                    }
                }
            }
        }
        Pair<Pair<Graph, List<Binding>>, InferenceContext> result = right(hydra.core.Inference.inferGraphTypes(
            new InferenceContext(0, new ArrayList<>()), toInfer, graph), "inference");
        List<Binding> all = new ArrayList<>(result.first.second);
        all.addAll(untouched);
        List<Module> refreshed = new ArrayList<>();
        for (Module m : targets) {
            refreshed.add(Codegen.refreshModule(all, m));
        }
        return refreshed;
    }

    /** Encode modules against the schema of (universe + modules) and write them under a source-set root. */
    private static List<Path> writeModules(Path outRoot, List<Module> universe, List<Module> modules) throws IOException {
        List<Module> combined = new ArrayList<>(universe);
        combined.addAll(modules);
        Graph graph = Codegen.modulesToGraph(Generation.bootstrapGraph(), universe, combined);
        Map<Name, Type> schema = Codegen.buildSchemaMap(graph);
        List<Path> paths = new ArrayList<>();
        for (Module m : modules) {
            Path path = outRoot.resolve(Generation.moduleNameToPath(m.name) + ".json");
            writeIfChanged(path, right(Codegen.moduleToJson(schema, m), "encoding " + m.name.value) + "\n");
            paths.add(path);
        }
        return paths;
    }

    private static void writeIfChanged(Path path, String content) throws IOException {
        byte[] bytes = content.getBytes(StandardCharsets.UTF_8);
        if (Files.exists(path) && java.util.Arrays.equals(Files.readAllBytes(path), bytes)) {
            return;
        }
        Files.createDirectories(path.getParent());
        Files.write(path, bytes);
    }

    /** Delete JSON files under a source-set root that this run did not write (modules no longer emitted). */
    private static void pruneOrphans(Path root, Set<Path> written) throws IOException {
        if (!Files.isDirectory(root)) {
            return;
        }
        List<Path> orphans;
        try (Stream<Path> walk = Files.walk(root)) {
            orphans = walk.filter(p -> p.toString().endsWith(".json") && !written.contains(p)).sorted()
                .collect(Collectors.toList());
        }
        for (Path p : orphans) {
            Files.delete(p);
            System.err.println("  pruned orphan JSON: " + p);
        }
    }

    private static List<Module> select(Map<String, Module> byNs, List<String> names, String pkg, String field) {
        List<Module> out = new ArrayList<>();
        for (String ns : names) {
            Module m = byNs.get(ns);
            require(m != null, pkg + ": package.json " + field + " selects " + ns + ", which is not a main module");
            out.add(m);
        }
        return out;
    }

    /** Packages whose package.json declares "textualSources": "all", in name order. */
    /** The textually-sourced packages, dependencies first, so each one's dependencies are written before it. */
    private static List<String> textualPackages(String hydraRoot) throws IOException {
        Set<String> textual = new TreeSet<>();
        try (Stream<Path> dirs = Files.list(Paths.get(hydraRoot, "packages"))) {
            for (Path dir : dirs.collect(Collectors.toList())) {
                Path pj = dir.resolve("package.json");
                // hydra-bench is opt-in (bin/sync-bench.sh, or --package hydra-bench): its stress workloads take
                // about 20 minutes to infer, so the default set, and the CI reproducibility check over it, leave it out.
                if (Files.exists(pj) && "all".equals(PackageJson.read(pj).get("textualSources"))
                        && !dir.getFileName().toString().equals("hydra-bench")) {
                    textual.add(dir.getFileName().toString());
                }
            }
        }
        List<String> out = new ArrayList<>();
        for (String pkg : textual) {
            for (String p : dependencyClosure(hydraRoot, pkg)) {
                if (textual.contains(p) && !out.contains(p)) {
                    out.add(p);
                }
            }
            if (!out.contains(pkg)) {
                out.add(pkg);
            }
        }
        return out;
    }

    /** A package's transitive package.json dependencies, each after its own dependencies (the package excluded). */
    private static List<String> dependencyClosure(String hydraRoot, String pkg) throws IOException {
        List<String> out = new ArrayList<>();
        addDependencies(hydraRoot, pkg, out, new HashSet<>());
        return out;
    }

    private static void addDependencies(String hydraRoot, String pkg, List<String> out, Set<String> visiting)
            throws IOException {
        require(visiting.add(pkg), pkg + ": package.json dependencies form a cycle");
        Object deps = PackageJson.read(Paths.get(hydraRoot, "packages", pkg, "package.json")).get("dependencies");
        if (deps != null) {
            require(deps instanceof List, pkg + ": package.json dependencies: expected a list");
            for (Object dep : (List<?>) deps) {
                if (!out.contains((String) dep)) {
                    addDependencies(hydraRoot, (String) dep, out, visiting);
                    out.add((String) dep);
                }
            }
        }
        visiting.remove(pkg);
    }

    /** The names of the encoder and decoder modules synthesized for a dist/json main source root's package. */
    private static Set<String> encodingModuleNames(Path root) throws IOException {
        Object sources = PackageJson.read(root.resolve("manifest.json")).get("mainEncodingModules");
        require(sources instanceof List, root.resolve("manifest.json") + ": expected a mainEncodingModules list");
        Set<String> names = new HashSet<>();
        for (Object source : (List<?>) sources) {
            ModuleName name = new ModuleName((String) source);
            names.add(hydra.core.Encoding.encodeModuleName(name).value);
            names.add(hydra.core.Decoding.decodeModuleName(name).value);
        }
        return names;
    }

    /** Every module under a dist/json main source root (manifest.json excluded). */
    private static List<Module> loadMainModules(Path root) throws IOException {
        require(Files.isDirectory(root), root + ": missing; regenerate the dependency's dist/json first");
        List<ModuleName> names = new ArrayList<>();
        try (Stream<Path> walk = Files.walk(root)) {
            for (Path p : walk.filter(f -> f.toString().endsWith(".json")).sorted().collect(Collectors.toList())) {
                String rel = root.relativize(p).toString();
                if (!rel.equals("manifest.json")) {
                    names.add(new ModuleName(rel.substring(0, rel.length() - ".json".length()).replace('/', '.')));
                }
            }
        }
        return Generation.loadModulesFromJson(root.toString(), Generation.bootstrapSchemaMap(), names);
    }

    private static <L, R> R right(Either<L, R> e, String what) {
        if (e instanceof Either.Left) {
            fail(what + ": " + ((Either.Left<L, R>) e).value);
        }
        return ((Either.Right<L, R>) e).value;
    }

    private static void require(boolean condition, String message) {
        if (!condition) {
            fail(message);
        }
    }

    private static void fail(String message) {
        System.err.println("UpdateJson: " + message);
        System.exit(1);
    }

    private static void log(String message) {
        Runtime rt = Runtime.getRuntime();
        System.err.printf("[%6.1fs %5dMB] %s%n", (System.nanoTime() - START) / 1e9,
            (rt.totalMemory() - rt.freeMemory()) >> 20, message);
    }

    /**
     * The #851 module descriptor and generation profile of a package.json, with the semantics of
     * {@code bin/lib/generation_profile.py} (the reference reader, checked against manifest.json in CI).
     */
    private static final class Profile {
        private static final List<String> SELECTORS = List.of("none", "types", "all");

        /**
         * The test modules among the scanned ones: those modules.scan.test matches, or modules.list.test, in which
         * case modules.list.main and modules.list.test together must name exactly the scanned modules.
         */
        static List<String> testModules(Map<String, Object> descriptor, List<String> scanned, String pkg) {
            String where = pkg + ": package.json modules";
            Object src = descriptor.get("modules");
            require(src instanceof Map && ((Map<?, ?>) src).size() == 1
                    && (((Map<?, ?>) src).containsKey("scan") || ((Map<?, ?>) src).containsKey("list")),
                where + ": expected exactly one of \"scan\" or \"list\"");
            Object list = ((Map<?, ?>) src).get("list");
            if (list != null) {
                require(list instanceof Map, where + ".list: expected an object");
                List<String> main = patterns((Map<?, ?>) list, "main", where + ".list");
                List<String> test = patterns((Map<?, ?>) list, "test", where + ".list");
                Set<String> declared = new TreeSet<>(main);
                declared.addAll(test);
                require(declared.equals(new TreeSet<>(scanned)), where + ".list: main and test must name exactly the "
                    + ".hydra modules; declared " + declared + ", found " + new TreeSet<>(scanned));
                return test.stream().sorted().collect(Collectors.toList());
            }
            Object scan = ((Map<?, ?>) src).get("scan");
            require(scan instanceof Map, where + ".scan: expected an object");
            Object test = ((Map<?, ?>) scan).get("test");
            if (test == null) {
                return List.of();
            }
            require(test instanceof Map, where + ".scan.test: expected an object");
            List<String> include = patterns((Map<?, ?>) test, "include", where + ".scan.test");
            List<String> exclude = patterns((Map<?, ?>) test, "exclude", where + ".scan.test");
            return scanned.stream()
                .filter(n -> matchesAny(include, n) && !matchesAny(exclude, n))
                .collect(Collectors.toList());
        }

        /** The sorted main modules one generation family selects; an absent family selects nothing. */
        static List<String> family(Map<String, Object> descriptor, String fam, List<String> main, Set<String> typeNs,
                String pkg) {
            String where = pkg + ": package.json generation";
            Object profile = descriptor.getOrDefault("generation", Map.of());
            require(profile instanceof Map, where + ": expected an object");
            for (Object k : ((Map<?, ?>) profile).keySet()) {
                require(List.of("dsl", "encode", "decode").contains(k),
                    where + ": unknown family " + k + " (expected dsl, encode, decode)");
            }
            Object sel = ((Map<?, ?>) profile).get(fam);
            if (sel == null) {
                return List.of();
            }
            where = where + "." + fam;
            require(sel instanceof Map, where + ": expected an object");
            Object selector = ((Map<?, ?>) sel).get("select");
            require(SELECTORS.contains(selector), where + ": \"select\" must be one of none, types, all");
            List<String> include = patterns((Map<?, ?>) sel, "include", where);
            List<String> exclude = patterns((Map<?, ?>) sel, "exclude", where);
            for (String p : include) {
                require(main.stream().anyMatch(n -> matches(p, n)),
                    where + ": include pattern '" + p + "' matches no main module of the package");
            }
            Set<String> chosen = new TreeSet<>();
            for (String n : main) {
                boolean base = "all".equals(selector) || ("types".equals(selector) && typeNs.contains(n));
                if ((base || matchesAny(include, n)) && !matchesAny(exclude, n)) {
                    chosen.add(n);
                }
            }
            return new ArrayList<>(chosen);
        }

        /** An exact module name, or "prefix.*", which matches every module whose name starts with "prefix.". */
        static boolean matches(String pattern, String name) {
            return pattern.endsWith(".*")
                ? name.startsWith(pattern.substring(0, pattern.length() - 1))
                : name.equals(pattern);
        }

        private static boolean matchesAny(List<String> patterns, String name) {
            return patterns.stream().anyMatch(p -> matches(p, name));
        }

        private static List<String> patterns(Map<?, ?> obj, String key, String where) {
            Object v = obj.containsKey(key) ? obj.get(key) : List.of();
            require(v instanceof List && ((List<?>) v).stream().allMatch(o -> o instanceof String),
                where + ": \"" + key + "\" must be a list of module-name patterns");
            List<String> out = new ArrayList<>();
            for (Object o : (List<?>) v) {
                out.add((String) o);
            }
            return out;
        }
    }

    /** Minimal reader for packages/<pkg>/package.json via the kernel JSON parser. */
    private static final class PackageJson {
        static Map<String, Object> read(Path path) throws IOException {
            String text = new String(Files.readAllBytes(path), StandardCharsets.UTF_8);
            hydra.core.json.model.Value value = right(parse(text), path.toString());
            Object plain = toPlain(value);
            require(plain instanceof Map, path + ": expected a JSON object");
            @SuppressWarnings("unchecked")
            Map<String, Object> map = (Map<String, Object>) plain;
            return map;
        }

        private static Either<String, hydra.core.json.model.Value> parse(String text) {
            hydra.core.parsing.ParseResult<hydra.core.json.model.Value> r = hydra.core.json.Parser.parseJson(text);
            if (r instanceof hydra.core.parsing.ParseResult.Success) {
                return Either.right(((hydra.core.parsing.ParseResult.Success<hydra.core.json.model.Value>) r).value.value);
            }
            return Either.left("invalid JSON: " + r);
        }

        private static Object toPlain(hydra.core.json.model.Value v) {
            if (v instanceof hydra.core.json.model.Value.Object_) {
                Map<String, Object> m = new LinkedHashMap<>();
                for (Pair<String, hydra.core.json.model.Value> e : ((hydra.core.json.model.Value.Object_) v).value) {
                    m.put(e.first, toPlain(e.second));
                }
                return m;
            } else if (v instanceof hydra.core.json.model.Value.Array) {
                List<Object> l = new ArrayList<>();
                for (hydra.core.json.model.Value x : ((hydra.core.json.model.Value.Array) v).value) {
                    l.add(toPlain(x));
                }
                return l;
            } else if (v instanceof hydra.core.json.model.Value.String_) {
                return ((hydra.core.json.model.Value.String_) v).value;
            }
            return v;
        }
    }
}
