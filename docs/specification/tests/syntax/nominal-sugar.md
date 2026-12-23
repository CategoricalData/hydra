<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / nominal sugar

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

### nominal sugar

#### record sugar: multi-field

```
actual: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Person"},
      fields = [
        model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
        model.Field{
          name = model.Name{"age"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
expected: "example.Person{firstName = \"Alice\", age = 30:int32}"
```

#### record sugar: multi-field round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        record = model.Record{
          typeName = model.Name{"example.Person"},
          fields = [
            model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
            model.Field{
              name = model.Name{"age"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}))
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Person"},
      fields = [
        model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Alice"}}},
        model.Field{
          name = model.Name{"age"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}}]}}
```

#### record sugar: bareword unit field

```
actual: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Person"},
      fields = [
        model.Field{name = model.Name{"contactInfo"}, term = model.Term{`unit`}},
        model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Arthur"}}}]}}
expected: "example.Person{contactInfo, firstName = \"Arthur\"}"
```

#### record sugar: bareword unit field round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        record = model.Record{
          typeName = model.Name{"example.Person"},
          fields = [
            model.Field{name = model.Name{"contactInfo"}, term = model.Term{`unit`}},
            model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Arthur"}}}]}}))
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Person"},
      fields = [
        model.Field{name = model.Name{"contactInfo"}, term = model.Term{`unit`}},
        model.Field{name = model.Name{"firstName"}, term = model.Term{literal = model.Literal{string = "Arthur"}}}]}}
```

#### injection sugar: unit variant prints as bareword record-style construct

```
actual: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"example.Color"},
      field = model.Field{name = model.Name{"red"}, term = model.Term{`unit`}}}}
expected: "example.Color{red}"
```

#### injection sugar: unit variant string round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"example.Color"},
          field = model.Field{name = model.Name{"red"}, term = model.Term{`unit`}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"example.Color"},
      field = model.Field{name = model.Name{"red"}, term = model.Term{`unit`}}}}
```

#### injection sugar: data variant

```
actual: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"example.Length"},
      field = model.Field{
        name = model.Name{"meters"},
        term = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}}}
expected: "example.Length{meters = 1:int32}"
```

#### injection sugar: data variant string round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"example.Length"},
          field = model.Field{
            name = model.Name{"meters"},
            term = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"example.Length"},
      field = model.Field{
        name = model.Name{"meters"},
        term = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 1:int32}}}}}}
```

#### wrap sugar: literal body

```
actual: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 100:int32}}}}}
expected: "example.Meters{100:int32}"
```

#### wrap sugar: literal body round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"example.Meters"},
          body = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 100:int32}}}}}))
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 100:int32}}}}}
```

#### wrap: variable body keeps keyword form (ambiguous as record field otherwise)

```
actual: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{variable = model.Name{"x"}}}}
expected: "wrap(example.Meters){x}"
```

#### wrap: variable body keyword form round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"example.Meters"},
          body = model.Term{variable = model.Name{"x"}}}}))
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{variable = model.Name{"x"}}}}
```

#### project sugar: Name/field (#857 R13)

```
actual: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.Person"}, fieldName = model.Name{"firstName"}}}
expected: "example.Person/firstName"
```

#### project sugar: a lowercase type name keeps Name[field] (#857 R13)

```
actual: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.person"}, fieldName = model.Name{"firstName"}}}
expected: "example.person[firstName]"
```

#### project sugar: lowercase type name round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{project = model.Projection{typeName = model.Name{"example.person"}, fieldName = model.Name{"firstName"}}}))
expected: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.person"}, fieldName = model.Name{"firstName"}}}
```

#### project sugar round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{project = model.Projection{typeName = model.Name{"example.Person"}, fieldName = model.Name{"firstName"}}}))
expected: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.Person"}, fieldName = model.Name{"firstName"}}}
```

#### unwrap sugar: Name/ (#857 R13, card 157)

```
actual: print.model.term model.Term{unwrap = model.Name{"example.Meters"}}
expected: "example.Meters/"
```

#### unwrap sugar: a lowercase type name keeps Name[]

```
actual: print.model.term model.Term{unwrap = model.Name{"example.meters"}}
expected: "example.meters[]"
```

#### unwrap sugar: lowercase type name round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{unwrap = model.Name{"example.meters"}}))
expected: print.model.term model.Term{unwrap = model.Name{"example.meters"}}
```

#### unwrap sugar: an applied unwrap keeps its space

```
actual: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{unwrap = model.Name{"example.Meters"}},
      argument = model.Term{variable = model.Name{"x"}}}}
expected: "example.Meters/ x"
```

#### unwrap sugar: an applied unwrap round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        application = model.Application{
          function = model.Term{unwrap = model.Name{"example.Meters"}},
          argument = model.Term{variable = model.Name{"x"}}}}))
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{unwrap = model.Name{"example.Meters"}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### unwrap sugar round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{unwrap = model.Name{"example.Meters"}}))
expected: print.model.term model.Term{unwrap = model.Name{"example.Meters"}}
```

#### cases: '_' default handler round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = given model.Term{literal = model.Literal{string = "caution"}},
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "stop"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "stop"}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "go"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "go"}}}}]}}))
expected: print.model.term
  model.Term{
    cases = model.CaseStatement{
      typeName = model.Name{"example.Color"},
      default = given model.Term{literal = model.Literal{string = "caution"}},
      cases = [
        model.CaseAlternative{
          name = model.Field/name
              model.Field{
                name = model.Name{"red"},
                term = model.Term{literal = model.Literal{string = "stop"}}},
          handler = model.Field/term
              model.Field{
                name = model.Name{"red"},
                term = model.Term{literal = model.Literal{string = "stop"}}}},
        model.CaseAlternative{
          name = model.Field/name
              model.Field{
                name = model.Name{"green"},
                term = model.Term{literal = model.Literal{string = "go"}}},
          handler = model.Field/term
              model.Field{
                name = model.Name{"green"},
                term = model.Term{literal = model.Literal{string = "go"}}}}]}}
```

#### cases: '_' default only round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = given model.Term{literal = model.Literal{string = "caution"}},
          cases = []⟨model.CaseAlternative⟩}}))
expected: print.model.term
  model.Term{
    cases = model.CaseStatement{
      typeName = model.Name{"example.Color"},
      default = given model.Term{literal = model.Literal{string = "caution"}},
      cases = []⟨model.CaseAlternative⟩}}
```

#### case sugar: binder branch → λ-handler, nullary branch as-is, default

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Color x { red y = \"r\", green = \"g\", _ = \"c\" }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = given model.Term{
              literal = model.Literal{
                string = "c"}},
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "r"}}}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          literal = model.Literal{
                            string = "r"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "g"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "g"}}}}]}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### case sugar: single nullary branch desugars to applied cases

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Color x { red = \"stop\" }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = none⟨model.Term⟩,
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "stop"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "stop"}}}}]}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### case sugar: binder branch desugars handler to a lambda over the payload

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Length len { meters m = m }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = none⟨model.Term⟩,
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"meters"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"m"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"m"}}}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"meters"},
                    term = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"m"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"m"}}}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
```

#### case sugar: no-binder branch keeps handler as-is

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Color c { red = \"r\", green = \"g\" }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = none⟨model.Term⟩,
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "r"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "r"}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "g"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"green"},
                    term = model.Term{literal = model.Literal{string = "g"}}}}]}},
      argument = model.Term{variable = model.Name{"c"}}}}
```

#### case sugar: parenthesized compound scrutinee

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Color (f y) { red = \"r\" }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Color"},
          default = none⟨model.Term⟩,
          cases = [
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "r"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"red"},
                    term = model.Term{literal = model.Literal{string = "r"}}}}]}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"y"}}}}}}
```
