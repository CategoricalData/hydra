package hydra;

import hydra.core.testing.TestGroup;
import hydra.rdf.test.TestSuite;

import org.junit.jupiter.api.DynamicNode;
import org.junit.jupiter.api.TestFactory;

import java.util.stream.Stream;

/**
 * Java executor for hydra-rdf's own test suite. Package-scoped counterpart to
 * TestSuiteRunner (hydra-kernel); part of #1048's per-package test aggregation. JUnit
 * discovers this class alongside TestSuiteRunner automatically, so no
 * composition/registration step is needed.
 *
 * All of hydra-rdf's test cases are universal (pure string comparison); no test-graph
 * construction is needed here (unlike TestSuiteRunner, hydra-rdf's tests don't evaluate
 * against a primitive-backed Graph). Uses the same generic walker (HydraTestGroupWalker)
 * as the kernel runner.
 */
public class RdfTestSuiteRunner {

    private static final String BENCHMARK_OUTPUT = System.getenv("HYDRA_BENCHMARK_OUTPUT");

    @TestFactory
    Stream<DynamicNode> rdfTests() {
        TestGroup allTests = TestSuite.allTests();
        return new HydraTestGroupWalker("java", BENCHMARK_OUTPUT).walk(allTests, 0.0);
    }
}
