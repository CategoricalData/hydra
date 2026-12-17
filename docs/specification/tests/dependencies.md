<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.dependencies

Generated from the kernel test module `hydra.core.test.dependencies` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/dependencies.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.adapt as adapt
import hydra.core.coders as coders
import hydra.core.constants as constants
import hydra.core.dependencies as dependencies
import hydra.core.lexical as lexical
import hydra.core.lib.eithers as eithers
import hydra.core.lib.maps as maps
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.resolution as resolution
import hydra.core.templates as templates
import hydra.core.testing as testing
```

## dependencies

### simplifyTerm

#### const application with literal

```
actual: print.model.term
  (dependencies.simplifyTerm
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              literal = model.Literal{
                string = "foo"}}}},
        argument = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "foo"}}
```

#### identity application

```
actual: print.model.term
  (dependencies.simplifyTerm
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"x"}}]}}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term model.Term{list = [model.Term{variable = model.Name{"y"}}, model.Term{variable = model.Name{"y"}}]}
```

#### unused parameter

```
actual: print.model.term
  (dependencies.simplifyTerm
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              literal = model.Literal{
                string = "foo"}}}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term model.Term{literal = model.Literal{string = "foo"}}
```

#### nested lambda applications

```
actual: print.model.term
  (dependencies.simplifyTerm
    model.Term{
      application = model.Application{
        function = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"a"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{variable = model.Name{"a"}}]}}},
                argument = model.Term{
                  variable = model.Name{"x"}}}}}},
        argument = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{variable = model.Name{"y"}}]}
```

### flattenLetTerms

#### non-let term unchanged

```
actual: print.model.term
  (dependencies.flattenLetTerms model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### list term unchanged

```
actual: print.model.term
  (dependencies.flattenLetTerms model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]})
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "foo"}}]}
```

#### sequential lets in body are flattened

```
actual: print.model.term
  (dependencies.flattenLetTerms
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}
```

#### nested binding in let value is flattened

```
actual: print.model.term
  (dependencies.flattenLetTerms
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"y"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"b"}}]}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"a"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b"},
          term = model.Term{
            list = [model.Term{variable = model.Name{"b_x"}}, model.Term{variable = model.Name{"b_y"}}]},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"b"}}]}}}
```

#### multiple levels of nesting are flattened

```
actual: print.model.term
  (dependencies.flattenLetTerms
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"b"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩},
                  model.Binding{
                    name = model.Name{"y"},
                    term = model.Term{
                      let = model.Let{
                        bindings = [
                          model.Binding{
                            name = model.Name{"p"},
                            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}},
                            typeScheme = none⟨model.TypeScheme⟩},
                          model.Binding{
                            name = model.Name{"q"},
                            term = model.Term{
                              list = [
                                model.Term{variable = model.Name{"x"}},
                                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
                            typeScheme = none⟨model.TypeScheme⟩}],
                        body = model.Term{
                          list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"q"}}]}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"b"}}]}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"a"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_y_p"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 137:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_y_q"},
          term = model.Term{
            list = [
              model.Term{variable = model.Name{"b_x"}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}}]},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b_y"},
          term = model.Term{
            list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"b_y_q"}}]},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"b"},
          term = model.Term{
            list = [model.Term{variable = model.Name{"b_x"}}, model.Term{variable = model.Name{"b_y"}}]},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"b"}}]}}}
```

### liftLambdaAboveLet

#### simple let with lambda in body

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

#### bare lambda unchanged

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"x"}}}}
```

#### bare let unchanged

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### lambda with let in body unchanged

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"y"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

#### let with two nested lambdas

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"z"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}}}}
```

#### lambda inside let body already above let

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"z"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"z"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"z"}}}}}}}}
```

#### let without lambda in body unchanged

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "hello"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{string = "hello"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        pair = (model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}})⟨model.Term⟩⟨model.Term⟩}}}
```

#### multiple let bindings with lambda

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "hello"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"z"},
            domain = none⟨model.Type⟩,
            body = model.Term{variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"z"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{literal = model.Literal{string = "hello"}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

#### nested lets with lambda at innermost level

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"y"},
                term = model.Term{literal = model.Literal{string = "hello"}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"z"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"z"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"y"},
                  term = model.Term{literal = model.Literal{string = "hello"}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}}}}
```

#### lambda between two lets

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{literal = model.Literal{string = "hello"}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"z"},
                  term = model.Term{literal = model.Literal{string = "hello"}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}}}}
```

#### multiple lambdas between nested lets

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"a"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"b"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                        typeScheme = none⟨model.TypeScheme⟩}],
                    body = model.Term{
                      variable = model.Name{"a"}}}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"a"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"b"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    variable = model.Name{"a"}}}}}}}}}}
```

#### multiple lambdas already above let

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"z"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"z"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"z"}}}}}}}}
```

#### annotation above let containing lambda

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            map{}⟨model.Name⟩⟨model.Term⟩}}}
```

#### annotation above lambda in let body

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}},
          annotation = model.Term{
            map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                (λn:model.Name. model.Term{
                    variable = n})
                map{}⟨model.Name⟩⟨model.Term⟩}}}}}
```

#### annotation between two lambdas

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"z"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"z"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"x"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    variable = model.Name{"x"}}}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{
                        variable = n})
                    map{}⟨model.Name⟩⟨model.Term⟩}}}}}}}
```

#### annotation on the body of lambda in let

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  variable = model.Name{"x"}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"y"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"x"}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{
                        variable = n})
                    map{}⟨model.Name⟩⟨model.Term⟩}}}}}}}
```

#### annotation on lambda already above let

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  variable = model.Name{"x"}}}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            map{}⟨model.Name⟩⟨model.Term⟩}}}
```

#### let-lambda inside a list

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      list = [
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"x"}}}}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

#### let-lambda in multiple list elements

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      list = [
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"y"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"x"}}}}}},
        model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"z"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"w"},
                domain = none⟨model.Type⟩,
                body = model.Term{variable = model.Name{"z"}}}}}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"y"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"x"}}}}}},
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"w"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"z"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"z"}}}}}}]}
```

#### let-lambda in a let binding value

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"y"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"x"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### let-lambda inside a pair

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      pair = (
          model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x"}}}}}},
          model.Term{literal = model.Literal{string = "test"}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"x"}}}}}},
        model.Term{literal = model.Literal{string = "test"}})⟨model.Term⟩⟨model.Term⟩}
```

#### let-lambda in both elements of a pair

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      pair = (
          model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"x"}}}}}},
          model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"z"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"w"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"z"}}}}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"y"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"x"}}}}}},
        model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"w"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"z"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"z"}}}}}})⟨model.Term⟩⟨model.Term⟩}
```

#### let-lambda inside lambda body

```
actual: print.model.term
  (dependencies.liftLambdaAboveLet
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"outer"},
        domain = none⟨model.Type⟩,
        body = model.Term{
          let = model.Let{
            bindings = [
              model.Binding{
                name = model.Name{"x"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                typeScheme = none⟨model.TypeScheme⟩}],
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"inner"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  variable = model.Name{"x"}}}}}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"outer"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"inner"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"x"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                variable = model.Name{"x"}}}}}}}}
```

### topologicalSortBindings

#### isolated bindings

```
actual: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  (dependencies.topologicalSortBindingMap
    (maps.fromList⟨model.Name⟩⟨model.Term⟩
      [
        (model.Name{"a"}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"b"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]))
expected: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  [
    [(model.Name{"a"}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Name⟩⟨model.Term⟩],
    [(model.Name{"b"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]]
```

#### single recursive binding

```
actual: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  (dependencies.topologicalSortBindingMap
    (maps.fromList⟨model.Name⟩⟨model.Term⟩
      [(model.Name{"a"}, model.Term{list = [model.Term{variable = model.Name{"a"}}]})⟨model.Name⟩⟨model.Term⟩]))
expected: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  [[(model.Name{"a"}, model.Term{list = [model.Term{variable = model.Name{"a"}}]})⟨model.Name⟩⟨model.Term⟩]]
```

#### mutually recursive bindings

```
actual: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  (dependencies.topologicalSortBindingMap
    (maps.fromList⟨model.Name⟩⟨model.Term⟩
      [
        (model.Name{"a"}, model.Term{list = [model.Term{variable = model.Name{"b"}}]})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"b"}, model.Term{list = [model.Term{variable = model.Name{"a"}}]})⟨model.Name⟩⟨model.Term⟩]))
expected: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  [
    [
      (model.Name{"a"}, model.Term{list = [model.Term{variable = model.Name{"b"}}]})⟨model.Name⟩⟨model.Term⟩,
      (model.Name{"b"}, model.Term{list = [model.Term{variable = model.Name{"a"}}]})⟨model.Name⟩⟨model.Term⟩]]
```

#### mixed bindings

```
actual: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  (dependencies.topologicalSortBindingMap
    (maps.fromList⟨model.Name⟩⟨model.Term⟩
      [
        (model.Name{"a"}, model.Term{variable = model.Name{"b"}})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"b"}, model.Term{list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"c"}}]})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"c"}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"d"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]))
expected: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  [
    [(model.Name{"c"}, model.Term{literal = model.Literal{string = "foo"}})⟨model.Name⟩⟨model.Term⟩],
    [
      (model.Name{"a"}, model.Term{variable = model.Name{"b"}})⟨model.Name⟩⟨model.Term⟩,
      (model.Name{"b"}, model.Term{list = [model.Term{variable = model.Name{"a"}}, model.Term{variable = model.Name{"c"}}]})⟨model.Name⟩⟨model.Term⟩],
    [(model.Name{"d"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]]
```

#### type-annotated binding is dependency-free

```
actual: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  (dependencies.topologicalSortBindingMap
    (maps.fromList⟨model.Name⟩⟨model.Term⟩
      [
        (
          model.Name{"a"},
          model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{variable = model.Name{"b"}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{variable = n})
                    map{
                      constants.keyType = model.Term{literal = model.Literal{string = "someType"}}}}}})⟨model.Name⟩⟨model.Term⟩,
        (model.Name{"b"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]))
expected: print.model.list⟨list (model.Name, model.Term)⟩
  (λgroup:list (model.Name, model.Term). print.model.list⟨(model.Name, model.Term)⟩
      (λpair:(model.Name, model.Term). strings.concat
          [
            "(",
            model.Name/ (pairs.first⟨model.Name⟩⟨model.Term⟩ pair),
            ", ",
            print.model.term (pairs.second⟨model.Name⟩⟨model.Term⟩ pair),
            ")"])
      group)
  [
    [
      (
        model.Name{"a"},
        model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{variable = model.Name{"b"}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{variable = n})
                  map{
                    constants.keyType = model.Term{literal = model.Literal{string = "someType"}}}}}})⟨model.Name⟩⟨model.Term⟩],
    [(model.Name{"b"}, model.Term{literal = model.Literal{string = "bar"}})⟨model.Name⟩⟨model.Term⟩]]
```

### cycle guards

#### inlineType: cyclic aliases are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Type. print.model.type v)
  (dependencies.inlineType
    map{model.Name{"A"} = model.Type{variable = model.Name{"B"}}, model.Name{"B"} = model.Type{variable = model.Name{"A"}}}
    model.Type{variable = model.Name{"A"}})
expected: "error"
```

#### inlineType: an acyclic alias is inlined

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Type. print.model.type v)
  (dependencies.inlineType
    map{model.Name{"A"} = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
    model.Type{variable = model.Name{"A"}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### replaceTypedefs: cyclic aliases are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Type. print.model.type v)
  (dependencies.replaceTypedefs
    map{
      model.Name{"A"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{variable = model.Name{"B"}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩},
      model.Name{"B"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{variable = model.Name{"A"}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
    model.Type{variable = model.Name{"A"}})
expected: "error"
```

#### replaceTypedefs: an acyclic alias is replaced

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Type⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Type. print.model.type v)
  (dependencies.replaceTypedefs
    map{
      model.Name{"A"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
    model.Type{list = model.Type{variable = model.Name{"A"}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### stripAndDereferenceTerm: cyclic variables are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. print.model.term v)
  (lexical.stripAndDereferenceTerm
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{variable = model.Name{"x"}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Term{variable = model.Name{"x"}})
expected: "error"
```

#### stripAndDereferenceTerm: an acyclic chain is followed

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. print.model.term v)
  (lexical.stripAndDereferenceTerm
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### stripAndDereferenceTermEither: cyclic variables are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. print.model.term v)
  (lexical.stripAndDereferenceTermEither
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{variable = model.Name{"x"}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Term{variable = model.Name{"x"}})
expected: "error"
```

#### stripAndDereferenceTermEither: an acyclic chain is followed

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. print.model.term v)
  (lexical.stripAndDereferenceTermEither
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}
```

#### resolveTerm: cyclic variables are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨optional model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:optional model.Term. "ok")
  (lexical.resolveTerm
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{variable = model.Name{"x"}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Name{"x"})
expected: "error"
```

#### resolveTerm: an acyclic chain resolves

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨optional model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:optional model.Term. "ok")
  (lexical.resolveTerm
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Name{"x"})
expected: "ok"
```

#### dereferenceSchemaType: cyclic aliases are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨optional model.TypeScheme⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:optional model.TypeScheme. "ok")
  (lexical.dereferenceSchemaType
    model.Name{"A"}
    map{
      model.Name{"A"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{variable = model.Name{"B"}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩},
      model.Name{"B"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{variable = model.Name{"A"}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}})
expected: "error"
```

#### dereferenceSchemaType: an acyclic alias resolves

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨optional model.TypeScheme⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:optional model.TypeScheme. "ok")
  (lexical.dereferenceSchemaType
    model.Name{"A"}
    map{
      model.Name{"A"} = model.TypeScheme{
        variables = []⟨model.Name⟩,
        body = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}})
expected: "ok"
```

#### matchUnion: cyclic variables are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. print.model.term v)
  (lexical.matchUnion⟨model.Term⟩
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{}⟨model.Name⟩⟨model.TypeScheme⟩
      [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{variable = model.Name{"y"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{variable = model.Name{"x"}},
          typeScheme = none⟨model.TypeScheme⟩}])
    model.Name{"T"}
    []⟨(model.Name, model.Term → either hydra.core.errors.Error model.Term)⟩
    model.Term{variable = model.Name{"x"}})
expected: "error"
```

#### fieldTypes: cyclic type references are an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨map model.Name model.Type⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:map model.Name model.Type. "ok")
  (resolution.fieldTypes⟨hydra.core.typing.InferenceContext⟩
    lexical.emptyInferenceContext
    (lexical.elementsToGraph
      lexical.emptyGraph
      map{
        model.Name{"A"} = model.TypeScheme{
          variables = []⟨model.Name⟩,
          body = model.Type{variable = model.Name{"B"}},
          constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩},
        model.Name{"B"} = model.TypeScheme{
          variables = []⟨model.Name⟩,
          body = model.Type{variable = model.Name{"A"}},
          constraints = map{}⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
      []⟨model.Binding⟩)
    model.Type{variable = model.Name{"A"}})
expected: "error"
```

#### instantiateTemplate: a self-referential type is an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:model.Term. "ok")
  (templates.instantiateTemplate⟨hydra.core.typing.InferenceContext⟩
    lexical.emptyInferenceContext
    true
    map{model.Name{"A"} = model.Type{variable = model.Name{"A"}}}
    model.Name{"A"}
    model.Type{variable = model.Name{"A"}})
expected: "error"
```

#### adaptFloatType: an unsupported type with no supported alternative is an error

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨optional model.FloatType⟩⟨string⟩
  (λ_:hydra.core.errors.Error. "error")
  (λv:optional model.FloatType. "ok")
  (adapt.adaptFloatType
    coders.LanguageConstraints{
      literalVariants = set{}⟨hydra.core.variants.LiteralVariant⟩,
      floatTypes = set{}⟨model.FloatType⟩,
      integerTypes = set{}⟨model.IntegerType⟩,
      termVariants = set{}⟨hydra.core.variants.TermVariant⟩,
      typeVariants = set{}⟨hydra.core.variants.TypeVariant⟩,
      types = λ_:model.Type. true}
    model.FloatType{`float32`})
expected: "error"
```
