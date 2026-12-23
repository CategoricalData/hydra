<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.query

Generated from the kernel test module `hydra.core.test.query` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/query.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.graph as graph
import hydra.core.lib.lists as lists
import hydra.core.lib.maps as maps
import hydra.core.lib.pairs as pairs
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.matching as matching
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.query as query
import hydra.core.testing as testing
import hydra.core.typing as typing
```

## query

### join by a shared null

```
actual: showAnswers (matching.answer (testGraph g1Elements) concertsInHometownFragment)
expected: showAnswers
  (substs
    [
      [
        ("g", var "gig1")⟨string⟩⟨model.Term⟩,
        ("p", var "arthur")⟨string⟩⟨model.Term⟩,
        ("c", str "Cottington")⟨string⟩⟨model.Term⟩,
        ("y", int 1979:int32)⟨string⟩⟨model.Term⟩,
        ("n", str "Arthur Dent")⟨string⟩⟨model.Term⟩],
      [
        ("g", var "gig2")⟨string⟩⟨model.Term⟩,
        ("p", var "arthur")⟨string⟩⟨model.Term⟩,
        ("c", str "Cottington")⟨string⟩⟨model.Term⟩,
        ("y", int 1980:int32)⟨string⟩⟨model.Term⟩,
        ("n", str "Arthur Dent")⟨string⟩⟨model.Term⟩],
      [
        ("g", var "gig4")⟨string⟩⟨model.Term⟩,
        ("p", var "ford")⟨string⟩⟨model.Term⟩,
        ("c", str "Guildford")⟨string⟩⟨model.Term⟩,
        ("y", int 1981:int32)⟨string⟩⟨model.Term⟩,
        ("n", str "Ford Prefect")⟨string⟩⟨model.Term⟩]])
```

### adding an element adds answers

```
actual: showAnswers
  (matching.answer (testGraph (lists.concat2⟨(model.Name, model.Term)⟩ g1Elements [trillian])) concertsInHometownFragment)
expected: showAnswers (substs g1WithTrillianAnswers)
```

### answers do not depend on insertion order

```
actual: showAnswers
  (matching.answer
    (testGraph (lists.reverse⟨(model.Name, model.Term)⟩ (lists.concat2⟨(model.Name, model.Term)⟩ g1Elements [trillian])))
    concertsInHometownFragment)
expected: showAnswers (substs g1WithTrillianAnswers)
```

### a binding named after an existing element constrains it

```
actual: showAnswers
  (matching.answer
    (testGraph g1Elements)
    query.Fragment{
      bindings = [
        model.Binding{name = model.Name{"gig1"}, term = concert (var "c") (var "y"), typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{name = model.Name{"p"}, term = person (var "n") (var "c"), typeScheme = none⟨model.TypeScheme⟩}],
      nulls = sets.fromList⟨model.Name⟩ [model.Name{"p"}, model.Name{"c"}, model.Name{"y"}, model.Name{"n"}]})
expected: showAnswers
  (substs
    [
      [
        ("p", var "arthur")⟨string⟩⟨model.Term⟩,
        ("c", str "Cottington")⟨string⟩⟨model.Term⟩,
        ("y", int 1979:int32)⟨string⟩⟨model.Term⟩,
        ("n", str "Arthur Dent")⟨string⟩⟨model.Term⟩]])
```

### an omitted record field behaves as a fresh typed null

```
actual: showAnswers
  (matching.answer
    (testGraph g1Elements)
    query.Fragment{
      bindings = [
        model.Binding{
          name = model.Name{"p"},
          term = model.Term{
            record = model.Record{
              typeName = model.Name{"Person"},
              fields = [model.Field{name = model.Name{"hometown"}, term = var "c"}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      nulls = sets.fromList⟨model.Name⟩ [model.Name{"p"}, model.Name{"c"}]})
expected: showAnswers
  (substs
    [
      [
        ("p", var "arthur")⟨string⟩⟨model.Term⟩,
        ("c", str "Cottington")⟨string⟩⟨model.Term⟩,
        ("p.name", str "Arthur Dent")⟨string⟩⟨model.Term⟩],
      [
        ("p", var "ford")⟨string⟩⟨model.Term⟩,
        ("c", str "Guildford")⟨string⟩⟨model.Term⟩,
        ("p.name", str "Ford Prefect")⟨string⟩⟨model.Term⟩]])
```
