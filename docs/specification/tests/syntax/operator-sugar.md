<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / operator sugar

Part of [hydra.core.test.syntax](../syntax.md).

Generated from the kernel test module `hydra.core.test.syntax` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/syntax.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.maps as maps
import hydra.core.lib.optionals as optionals
import hydra.core.lib.sets as sets
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.packaging as packaging
import hydra.core.parse.core as core
import hydra.core.parse.packaging as parse.packaging
import hydra.core.parsing as parsing
import hydra.core.paths as paths
import hydra.core.positions as positions
import hydra.core.print.model as print.model
import hydra.core.print.packaging as print.packaging
import hydra.core.test.testTerms as testTerms
import hydra.core.test.testTypes as testTypes
import hydra.core.testing as testing
import hydra.core.typing as typing
```

### operator sugar

#### add: a + b -> math.add a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.add"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### sub: a - b -> math.sub a b (binary minus)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.sub"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### mul: a * b -> math.mul a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a * b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.mul"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### div: a / b -> math.divide a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a / b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.divide"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### precedence: a + b * c -> math.add a (math.mul b c)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b * c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.add"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.mul"}},
              argument = model.Term{
                variable = model.Name{"b"}}}},
          argument = model.Term{
            variable = model.Name{"c"}}}}}}
```

#### left-assoc: a - b - c -> math.sub (math.sub a b) c

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a - b - c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.math.sub"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.sub"}},
                  argument = model.Term{
                    variable = model.Name{"a"}}}},
              argument = model.Term{
                variable = model.Name{"b"}}}}}},
      argument = model.Term{variable = model.Name{"c"}}}}
```

#### neg-literal: f -1:int32 is application (tighter than binary minus)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f -1:int32")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = -1:int32}}}}}
```

#### lt: a < b -> ordering.lt a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a < b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.ordering.lt"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### lte: a <= b -> ordering.lte a b (longer token not shadowed by '<')

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a <= b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.ordering.lte"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### eq: a == b -> equality.equal a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a == b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.equality.equal"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### gte: a >= b -> ordering.gte a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a >= b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.ordering.gte"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### gt: a > b -> ordering.gt a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a > b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.ordering.gt"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### mixed: a + b < c -> ordering.lt (math.add a b) c

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a + b < c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.ordering.lt"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.math.add"}},
                  argument = model.Term{
                    variable = model.Name{"a"}}}},
              argument = model.Term{
                variable = model.Name{"b"}}}}}},
      argument = model.Term{variable = model.Name{"c"}}}}
```

#### and: a && b -> logic.and a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.logic.and"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### or: a || b -> logic.or a b

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.logic.or"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{variable = model.Name{"b"}}}}
```

#### and right-assoc: a && b && c -> logic.and a (logic.and b c)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b && c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.logic.and"}},
          argument = model.Term{
            variable = model.Name{"a"}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.logic.and"}},
              argument = model.Term{
                variable = model.Name{"b"}}}},
          argument = model.Term{
            variable = model.Name{"c"}}}}}}
```

#### and tighter than or: a && b || c -> logic.or (logic.and a b) c

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a && b || c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.logic.or"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.logic.and"}},
                  argument = model.Term{
                    variable = model.Name{"a"}}}},
              argument = model.Term{
                variable = model.Name{"b"}}}}}},
      argument = model.Term{variable = model.Name{"c"}}}}
```

#### not: !a -> logic.not a

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "!a")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"hydra.core.lib.logic.not"}},
      argument = model.Term{variable = model.Name{"a"}}}}
```

#### not unicode: ¬a -> logic.not a

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "¬a")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"hydra.core.lib.logic.not"}},
      argument = model.Term{variable = model.Name{"a"}}}}
```

#### pipeline: x |> f -> f x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "x |> f")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### pipeline chain: x |> f |> g -> g (f x)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "x |> f |> g")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"g"}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### compose: f >> g -> functions.compose g f

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f >> g")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.functions.compose"}},
          argument = model.Term{
            variable = model.Name{"g"}}}},
      argument = model.Term{variable = model.Name{"f"}}}}
```

#### compose chain: f >> g >> h -> compose h (compose g f)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f >> g >> h")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.functions.compose"}},
          argument = model.Term{
            variable = model.Name{"h"}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.functions.compose"}},
              argument = model.Term{
                variable = model.Name{"g"}}}},
          argument = model.Term{
            variable = model.Name{"f"}}}}}}
```

#### compose binds tighter than pipeline: x |> f >> g -> compose g f x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "x |> f >> g")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.functions.compose"}},
              argument = model.Term{
                variable = model.Name{"g"}}}},
          argument = model.Term{
            variable = model.Name{"f"}}}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### compose looser than or: a || b >> c

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a || b >> c")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.functions.compose"}},
          argument = model.Term{
            variable = model.Name{"c"}}}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.logic.or"}},
              argument = model.Term{
                variable = model.Name{"a"}}}},
          argument = model.Term{
            variable = model.Name{"b"}}}}}}
```

#### unspaced compose: f>>g is not composition (#857)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "no parse")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f>>g")
expected: "no parse"
```

#### unspaced div: a/b is not division (#857)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "no parse")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a/b")
expected: "no parse"
```

#### unspaced lt: a<b is not a comparison (#857)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "no parse")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a<b")
expected: "no parse"
```

#### half-spaced: a <b is not a comparison (#857)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "no parse")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a <b")
expected: "no parse"
```

#### half-spaced: a+ b is not addition (#857)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. "no parse")
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "a+ b")
expected: "no parse"
```
