package hydra.core.overlay.java.lib.ordering;

import hydra.core.model.Name;
import hydra.core.model.Term;
import hydra.core.model.TypeScheme;
import hydra.core.overlay.java.dsl.Types;
import hydra.core.graph.Graph;
import hydra.core.overlay.java.tools.PrimitiveFunction;

import java.util.List;
import java.util.function.Function;

import static hydra.core.overlay.java.dsl.Types.function;
import static hydra.core.overlay.java.dsl.Types.scheme;
import static hydra.core.overlay.java.dsl.Types.schemeOrd;
import hydra.core.errors.Error_;
import hydra.core.overlay.java.util.Either;


/**
 * Returns the minimum of two values.
 */
public class Min extends PrimitiveFunction {
    public Name name() {
        return hydra.core.lib.Ordering.min().name;
    }

    @Override
    public TypeScheme type() {
        return schemeOrd("x", function(Types.var("x"), Types.var("x"), Types.var("x")));
    }

    @Override
    protected Function<List<Term>, Function<Graph, Either<Error_, Term>>> implementation() {
        // Compare by order keys, so union variants compare in declared order (#848)
        return args -> graph -> hydra.core.overlay.java.lib.eithers.Map.apply(
            (Integer cmp) -> cmp <= 0 ? args.get(0) : args.get(1),
            hydra.core.overlay.java.lib.OrderKeys.compare(graph, args.get(0), args.get(1)));
    }

    /**
     * Returns the minimum of two values.
     * @param <A> the comparable type
     * @param left the first value
     * @return a function that takes the second value and returns the minimum
     */
    @SuppressWarnings("unchecked")
    public static <A> Function<A, A> apply(A left) {
        return right -> apply(left, right);
    }

    /**
     * Returns the minimum of two values.
     * @param <A> the comparable type
     * @param left the first value
     * @param right the second value
     * @return the minimum of the two values
     */
    @SuppressWarnings("unchecked")
    public static <A> A apply(A left, A right) {
        return hydra.core.overlay.java.util.Comparing.compare(left, right) <= 0 ? left : right;
    }
}
