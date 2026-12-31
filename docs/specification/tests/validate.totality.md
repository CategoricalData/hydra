<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.validate.totality

Generated from the kernel test module `hydra.core.test.validate.totality` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/validate/totality.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.error.model as error.model
import hydra.core.lib.lists as lists
import hydra.core.lib.logic as logic
import hydra.core.lib.sets as sets
import hydra.core.model as model
import hydra.core.testing as testing
import hydra.core.validate.totality as totality
```

## totality

### accepted

#### structural: recursion on a record accessor of the parameter

```
actual: verdict [(model.Name{"f"}, lam "x" (app (var "f") (app projectChild (var "x"))))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

#### structural: recursion on a variable bound by a case branch

```
actual: verdict
  [
    (model.Name{"f"}, lam "x" (app (casesOn "node" (lam "y" (app (var "f") (var "y")))) (var "x")))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

#### structural: recursion through a list of children

```
actual: verdict
  [
    (model.Name{"f"}, lam "x" (app (app (var "hydra.core.lib.lists.map") (var "f")) (app projectChild (var "x"))))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

#### structural: mutual recursion, each call on a strict subterm

```
actual: verdict
  [
    (model.Name{"f"}, lam "x" (app (var "g") (app projectChild (var "x"))))⟨model.Name⟩⟨model.Term⟩,
    (model.Name{"g"}, lam "y" (app (var "f") (app projectChild (var "y"))))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

#### fuel: the decrement sits in the else-branch of a guard on the parameter

```
actual: verdict [(model.Name{"f"}, lam "n" (fuelGuarded (app (var "f") (fuelDecrement "n"))))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

#### no recursion at all

```
actual: verdict [(model.Name{"f"}, lam "x" (var "x"))⟨model.Name⟩⟨model.Term⟩]
expected: "total"
```

### rejected

#### self-recursion on the unchanged parameter

```
actual: verdict [(model.Name{"f"}, lam "x" (app (var "f") (var "x")))⟨model.Name⟩⟨model.Term⟩]
expected: "non-total"
```

#### fuel without a guard

```
actual: verdict [(model.Name{"f"}, lam "n" (app (var "f") (fuelDecrement "n")))⟨model.Name⟩⟨model.Term⟩]
expected: "non-total"
```

#### fuel decremented in the exhausted branch

```
actual: verdict
  [
    (
      model.Name{"f"},
      lam
        "n"
        (app
          (app
            (app (var "hydra.core.lib.logic.ifElse") (app (app (var "hydra.core.lib.ordering.lte") (var "n")) (lit 0:int32)))
            (app (var "f") (fuelDecrement "n")))
          (lit 0:int32)))⟨model.Name⟩⟨model.Term⟩]
expected: "non-total"
```

#### mutual recursion that never shrinks

```
actual: verdict
  [
    (model.Name{"f"}, lam "x" (app (var "g") (var "x")))⟨model.Name⟩⟨model.Term⟩,
    (model.Name{"g"}, lam "y" (app (var "f") (var "y")))⟨model.Name⟩⟨model.Term⟩]
expected: "non-total"
```

#### let-bound recursion on an unchanged argument

```
actual: verdict
  [
    (
      model.Name{"f"},
      lam
        "x"
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"go"},
                term = lam "y" (app (var "go") (var "y")),
                typeScheme = none⟨model.TypeScheme⟩}],
            body = app (var "go") (var "x")}})⟨model.Name⟩⟨model.Term⟩]
expected: "non-total"
```
