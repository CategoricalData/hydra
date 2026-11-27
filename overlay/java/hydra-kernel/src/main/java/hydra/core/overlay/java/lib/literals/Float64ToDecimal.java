package hydra.core.overlay.java.lib.literals;

import hydra.core.model.Name;
import hydra.core.model.Term;
import hydra.core.model.TypeScheme;
import hydra.core.overlay.java.dsl.Terms;
import hydra.core.overlay.java.dsl.Types;
import hydra.core.graph.Graph;
import hydra.core.overlay.java.tools.PrimitiveFunction;

import java.math.BigDecimal;
import java.util.List;
import java.util.function.Function;

import static hydra.core.overlay.java.dsl.Types.function;
import static hydra.core.overlay.java.dsl.Types.scheme;
import hydra.core.errors.Error_;
import hydra.core.overlay.java.util.Either;

/**
 * Primitive function which converts a float64 (IEEE 754 double) to a decimal (arbitrary-precision exact decimal).
 * Uses the shortest round-trip digits (in Double.toString format, JDK-independent), stripping the cosmetic trailing
 * ".0" Java always appends to whole values, and normalizing to minimal scale (no trailing fractional zeros) via
 * stripTrailingZeros -- the decimal's scale must reflect only the significant digits (2.0 is scale-0 "2", not
 * scale-1 "2.0"; 1e16 is scale -16).
 */
public class Float64ToDecimal extends PrimitiveFunction {
    public Name name() {
        return hydra.core.lib.Literals.float64ToDecimal().name;
    }

    @Override
    public TypeScheme type() {
        return scheme(function(Types.float64(), Types.decimal()));
    }

    @Override
    protected Function<List<Term>, Function<Graph, Either<Error_, Term>>> implementation() {
        return args -> graph -> hydra.core.overlay.java.lib.eithers.Map.apply(d -> Terms.decimal(apply(d)), hydra.core.extract.Model.float64(graph, args.get(0)));
    }

    public static BigDecimal apply(Double value) {
        String s = ShortestDecimal.toJavaString(value);
        return new BigDecimal(s).stripTrailingZeros();
    }
}
