<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / syntax revision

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

### syntax revision

#### R1: reserved-word field labels print bare

```
actual: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Rec"},
      fields = [
        model.Field{
          name = model.Name{"type"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
        model.Field{name = model.Name{"list"}, term = model.Term{literal = model.Literal{string = "x"}}}]}}
expected: "example.Rec{type = 1:int32, list = \"x\"}"
```

#### R1: reserved-word field labels round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        record = model.Record{
          typeName = model.Name{"example.Rec"},
          fields = [
            model.Field{
              name = model.Name{"type"},
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
            model.Field{name = model.Name{"list"}, term = model.Term{literal = model.Literal{string = "x"}}}]}}))
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Rec"},
      fields = [
        model.Field{
          name = model.Name{"type"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
        model.Field{name = model.Name{"list"}, term = model.Term{literal = model.Literal{string = "x"}}}]}}
```

#### R1: backticked labels still parse

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "example.Rec{`type` = 1:int32, `list` = \"x\"}")
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Rec"},
      fields = [
        model.Field{
          name = model.Name{"type"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
        model.Field{name = model.Name{"list"}, term = model.Term{literal = model.Literal{string = "x"}}}]}}
```

#### R1: a reserved bare unit field keeps its backticks

```
actual: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"example.Rec"},
      fields = [model.Field{name = model.Name{"none"}, term = model.Term{`unit`}}]}}
expected: "example.Rec{`none`}"
```

#### R1: projection of a reserved field name prints bare

```
actual: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.Rec"}, fieldName = model.Name{"type"}}}
expected: "example.Rec/type"
```

#### R1: bare '_' binder

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λ_. x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"x"}}}}
```

#### R1: '_' binder prints bare

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"x"}}}}
expected: "λ_. x"
```

#### #897: a digit-leading variable prints backticked

```
actual: print.model.term model.Term{variable = model.Name{"0abc"}}
expected: "`0abc`"
```

#### #897: an exponent-like variable prints backticked

```
actual: print.model.term model.Term{variable = model.Name{"7e5"}}
expected: "`7e5`"
```

#### #897: a letter-leading alphanumeric variable prints bare

```
actual: print.model.term model.Term{variable = model.Name{"abc123"}}
expected: "abc123"
```

#### #897: digit-leading variables round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{variable = model.Name{"4ep2x"}}))
expected: print.model.term model.Term{variable = model.Name{"4ep2x"}}
```

#### #897: a variable starting with 'λ' prints backticked

```
actual: print.model.term model.Term{variable = model.Name{"λx"}}
expected: "`λx`"
```

#### #897: a variable starting with 'λ' round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{variable = model.Name{"λx"}}))
expected: print.model.term model.Term{variable = model.Name{"λx"}}
```

#### #897: a variable starting with 'Λ' round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{variable = model.Name{"Λt"}}))
expected: print.model.term model.Term{variable = model.Name{"Λt"}}
```

#### #971: a backtick in a variable prints escaped

```
actual: print.model.term model.Term{variable = model.Name{"a`b"}}
expected: "`a\\`b`"
```

#### #971: an escaped backtick parses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "`a\\`b`")
expected: print.model.term model.Term{variable = model.Name{"a`b"}}
```

#### #971: a backtick, a backslash and a control character round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{variable = model.Name{"a`b\\c\n"}}))
expected: print.model.term model.Term{variable = model.Name{"a`b\\c\n"}}
```

#### R2: lambda

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
expected: "λx. f x"
```

#### R2: type lambda

```
actual: print.model.term
  model.Term{typeLambda = model.TypeLambda{parameter = model.Name{"t"}, body = model.Term{variable = model.Name{"x"}}}}
expected: "Λt. x"
```

#### R3/R4: applied cases prints in case form with branch binders

```
actual: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}},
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
                          variable = model.Name{"m"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
expected: "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32}"
```

#### R3/R4: case form round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        application = model.Application{
          function = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"example.Length"},
              default = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}},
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
                              variable = model.Name{"m"}}}}}},
                model.CaseAlternative{
                  name = model.Field/name
                      model.Field{
                        name = model.Name{"feet"},
                        term = model.Term{literal = model.Literal{string = "f"}}},
                  handler = model.Field/term
                      model.Field{
                        name = model.Name{"feet"},
                        term = model.Term{literal = model.Literal{string = "f"}}}}]}},
          argument = model.Term{variable = model.Name{"len"}}}}))
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}},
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
                          variable = model.Name{"m"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
```

#### R4: branch binders in raw cases

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "cases(example.Length){meters m = m, feet = \"f\", _ = 0:int32} len")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}},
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
                          variable = model.Name{"m"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
```

#### R3: a further argument follows the case form

```
actual: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"example.Length"},
              default = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 0:int32}}},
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
                              variable = model.Name{"m"}}}}}},
                model.CaseAlternative{
                  name = model.Field/name
                      model.Field{
                        name = model.Name{"feet"},
                        term = model.Term{literal = model.Literal{string = "f"}}},
                  handler = model.Field/term
                      model.Field{
                        name = model.Name{"feet"},
                        term = model.Term{literal = model.Literal{string = "f"}}}}]}},
          argument = model.Term{
            variable = model.Name{"len"}}}},
      argument = model.Term{variable = model.Name{"y"}}}}
expected: "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32} y"
```

#### R5: cases by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "cases example.Length {meters m = m, feet = \"f\", _ = 0:int32} len")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}},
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
                          variable = model.Name{"m"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
```

#### R5: left by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "left x")
expected: print.model.term model.Term{either = (left model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}
```

#### R5: right by juxtaposition, compound argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "right (f x)")
expected: print.model.term
  model.Term{
    either = (right model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"x"}}}})⟨model.Term⟩⟨model.Term⟩}
```

#### R5: given by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "given x")
expected: print.model.term model.Term{optional = given model.Term{variable = model.Name{"x"}}}
```

#### R5: left(...) still parses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "left(x)")
expected: print.model.term model.Term{either = (left model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}
```

#### R5: project by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "project example.Person firstName")
expected: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.Person"}, fieldName = model.Name{"firstName"}}}
```

#### R5: unwrap by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "unwrap example.Meters")
expected: print.model.term model.Term{unwrap = model.Name{"example.Meters"}}
```

#### R5: inject by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "inject example.Length {meters = 1:int32}")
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

#### R5: record by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "record example.Person {firstName = \"Alice\", age = 30:int32}")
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

#### R5: wrap by juxtaposition

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "wrap example.Meters 100:int32")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 100:int32}}}}}
```

#### R5: wrap(...){...} still parses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "wrap(example.Meters){100:int32}")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"example.Meters"},
      body = model.Term{
        literal = model.Literal{
          integer = model.IntegerValue{
            int32 = 100:int32}}}}}
```

#### R5: left prints by juxtaposition

```
actual: print.model.term model.Term{either = (left model.Term{variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}
expected: "left x"
```

#### R5: a compound argument is parenthesized

```
actual: print.model.term
  model.Term{
    optional = given model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}
expected: "given (f x)"
```

#### R5: a keyword application as an argument is parenthesized

```
actual: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        either = (right model.Term{
            variable = model.Name{"x"}})⟨model.Term⟩⟨model.Term⟩}}}
expected: "f (right x)"
```

#### R5: nested keyword applications round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        optional = given model.Term{
            either = (left model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}})⟨model.Term⟩⟨model.Term⟩}}))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        either = (left model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"x"}}}})⟨model.Term⟩⟨model.Term⟩}}
```

#### R5: an annotated argument is parenthesized

```
actual: print.model.term
  model.Term{
    optional = given model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{variable = model.Name{"x"}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "given (x@{tag = \"x\"})"
```

#### R5: an annotated compound argument round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        optional = given model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}))
expected: print.model.term
  model.Term{
    optional = given model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"x"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
```

#### R7: an annotation map prints without a head

```
actual: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{variable = model.Name{"x"}},
      annotation = model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}
expected: "x@{tag = \"x\"}"
```

#### stacked term annotations chain left

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. case model.Term t {
      annotated = λat:model.AnnotatedTerm. print.model.term (model.AnnotatedTerm/body at),
      _ = "not annotated"})
  (core.parseTerm "x@{inner = \"i\"}@{outer = \"o\"}")
expected: "x@{inner = \"i\"}"
```

#### stacked type annotations chain left

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. case model.Type t {
      annotated = λat:model.AnnotatedType. print.model.type (model.AnnotatedType/body at),
      _ = "not annotated"})
  (core.parseType "string@{inner = \"i\"}@{outer = \"o\"}")
expected: "string@{inner = \"i\"}"
```

#### an empty annotation layer is kept

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. case model.Term t {
      annotated = λat:model.AnnotatedTerm. print.model.term (model.AnnotatedTerm/body at),
      _ = "not annotated"})
  (core.parseTerm "x@map{}")
expected: "x"
```

#### an empty annotation layer round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{variable = model.Name{"x"}},
          annotation = model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}}}))
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{variable = model.Name{"x"}},
      annotation = model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}}}
```

#### an annotated annotation payload is parenthesized

```
actual: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{variable = model.Name{"x"}},
      annotation = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            variable = model.Name{"m"}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
expected: "x@(m@{tag = \"x\"})"
```

#### an annotated annotation payload round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{variable = model.Name{"x"}},
          annotation = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"m"}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}))
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{variable = model.Name{"x"}},
      annotation = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            variable = model.Name{"m"}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
```

#### R8: list T

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "list int32")
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### R8: map K V

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "map string (list int32)")
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

#### R8: either L R

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "either string int32")
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{literal = model.LiteralType{`string`}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### R8: optional (set T)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "optional (set string)")
expected: print.model.type model.Type{optional = model.Type{set = model.Type{literal = model.LiteralType{`string`}}}}
```

#### R8: wrap T

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "wrap int32")
expected: print.model.type model.Type{wrap = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### R8: list<T> still parses

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "list<int32>")
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### R8: wrap(T) still parses

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "wrap(int32)")
expected: print.model.type model.Type{wrap = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### R8: list prints by juxtaposition

```
actual: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
expected: "list int32"
```

#### R8: a compound argument is parenthesized

```
actual: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{literal = model.LiteralType{`string`}},
      values = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
expected: "map string (list int32)"
```

#### R8: wrap prints by juxtaposition

```
actual: print.model.type model.Type{wrap = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
expected: "wrap int32"
```

#### R8: an application is a function domain without parentheses

```
actual: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        optional = model.Type{
          set = model.Type{
            literal = model.LiteralType{
              `string`}}}},
      codomain = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
expected: "optional (set string) → either string int32"
```

#### R8: nested constructors round-trip

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        map = model.MapType{
          keys = model.Type{
            either = model.EitherType{
              left = model.Type{
                literal = model.LiteralType{
                  `string`}},
              right = model.Type{
                list = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}}},
          values = model.Type{
            optional = model.Type{
              wrap = model.Type{
                literal = model.LiteralType{
                  `string`}}}}}}))
expected: print.model.type
  model.Type{
    map = model.MapType{
      keys = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              `string`}},
          right = model.Type{
            list = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}}},
      values = model.Type{
        optional = model.Type{
          wrap = model.Type{
            literal = model.LiteralType{
              `string`}}}}}}
```

#### R8: an annotated argument is parenthesized

```
actual: print.model.type
  model.Type{
    wrap = model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "wrap ((list int32)@{tag = \"x\"})"
```

#### R8: an annotated argument round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        wrap = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}))
expected: print.model.type
  model.Type{
    wrap = model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
```

#### R8: an annotated keyword application round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            wrap = model.Type{
              list = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}))
expected: print.model.type
  model.Type{
    annotated = model.AnnotatedType{
      body = model.Type{
        wrap = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      annotation = model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}
```

#### R8: an annotated variable argument round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        list = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{variable = model.Name{"a"}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}))
expected: print.model.type
  model.Type{
    list = model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{variable = model.Name{"a"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
```

#### R8: an annotation after a parenthesized wrap argument annotates the argument

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "wrap (list int32)@{tag = \"x\"}")
expected: print.model.type
  model.Type{
    wrap = model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}
```

#### R8: an annotation after a parenthesized wrap argument leaves the wrap unannotated

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. case model.Type t {
      annotated = λat:model.AnnotatedType. print.model.type (model.AnnotatedType/body at),
      _ = "not annotated"})
  (core.parseType "wrap (list int32)@{tag = \"x\"}")
expected: "not annotated"
```

#### R8: an annotation after a parenthesized wrap annotates the wrap

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. case model.Type t {
      annotated = λat:model.AnnotatedType. print.model.type (model.AnnotatedType/body at),
      _ = "not annotated"})
  (core.parseType "(wrap (list int32))@{tag = \"x\"}")
expected: "wrap (list int32)"
```

#### R8: a leading forall chain prints as declared parameters

```
actual: print.packaging.typeDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TypeDefinition{
    name = model.Name{"Pair"},
    metadata = none⟨packaging.EntityMetadata⟩,
    body = model.TypeScheme{
      variables = []⟨model.Name⟩,
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"a"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                pair = model.PairType{
                  first = model.Type{
                    variable = model.Name{"a"}},
                  second = model.Type{
                    variable = model.Name{"b"}}}}}}}},
      constraints = maps.empty⟨model.Name⟩⟨model.TypeVariableConstraints⟩}}
expected: "type Pair a b = (a, b)"
```

#### R9: backslash for λ

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "\\x. f x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### R9: /\ for Λ

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "/\\t. x")
expected: print.model.term
  model.Term{typeLambda = model.TypeLambda{parameter = model.Name{"t"}, body = model.Term{variable = model.Name{"x"}}}}
```

#### R9: abutting .<T> for ⟨T⟩

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f.<int32>")
expected: print.model.term
  model.Term{
    typeApplication = model.TypeApplicationTerm{
      body = model.Term{variable = model.Name{"f"}},
      type = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### D2: .<T> after a qualified name

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "lists.map.<int32>")
expected: print.model.term
  model.Term{
    typeApplication = model.TypeApplicationTerm{
      body = model.Term{variable = model.Name{"lists.map"}},
      type = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### D2: .<T> with an old-form angle type inside

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f.<list<int32>>")
expected: print.model.term
  model.Term{
    typeApplication = model.TypeApplicationTerm{
      body = model.Term{variable = model.Name{"f"}},
      type = model.Type{
        list = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}}}
```

#### R9: -> for →

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "int32 -> string")
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### R9: an all-ASCII module parses to the same module as its Unicode twin

```
actual: eithers.either⟨string⟩⟨list packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmods:list packaging.Module. strings.join
      "\n"
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            [
              packaging.ModuleName/ (packaging.Module/name m),
              "\n",
              strings.join
                "\n"
                (lists.map⟨packaging.Definition⟩⟨string⟩
                  (λd:packaging.Definition. case packaging.Definition d {
                      type = λtd:packaging.TypeDefinition. strings.concat
                            [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
                      term = λtd:packaging.TermDefinition. strings.concat
                            [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
                      primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                            (packaging.PrimitiveDefinition/name pd)})
                  (packaging.Module/definitions m))])
        mods))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      (
        "ascii.hydra",
        "module test.ascii\n\ntype Pair a b = record{first: a, second: b}\ntype Fn = int32 -> list string\nterm apply : forall a, b. (a -> b) -> a -> b = \\f, x. f x\nterm poly = /\\t. \\x:t. x\nterm inst = apply.<int32>.<int32>\nterm pick = \\e. case test.ascii.E e {left l = l, right _ = 0:int32}\n")⟨string⟩⟨string⟩])
expected: eithers.either⟨string⟩⟨list packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmods:list packaging.Module. strings.join
      "\n"
      (lists.map⟨packaging.Module⟩⟨string⟩
        (λm:packaging.Module. strings.concat
            [
              packaging.ModuleName/ (packaging.Module/name m),
              "\n",
              strings.join
                "\n"
                (lists.map⟨packaging.Definition⟩⟨string⟩
                  (λd:packaging.Definition. case packaging.Definition d {
                      type = λtd:packaging.TypeDefinition. strings.concat
                            [model.Name/ (packaging.TypeDefinition/name td), " = ", print.model.typeScheme (packaging.TypeDefinition/body td)],
                      term = λtd:packaging.TermDefinition. strings.concat
                            [model.Name/ (packaging.TermDefinition/name td), " = ", print.model.term (packaging.TermDefinition/body td)],
                      primitive = λpd:packaging.PrimitiveDefinition. model.Name/
                            (packaging.PrimitiveDefinition/name pd)})
                  (packaging.Module/definitions m))])
        mods))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      (
        "unicode.hydra",
        "module test.ascii\n\ntype Pair = ∀a, b. record{first: a, second: b}\ntype Fn = int32 → list<string>\nterm apply : ∀a, b. (a → b) → a → b = λf, x.f x\nterm poly = Λt.λx:t. x\nterm inst = apply⟨int32⟩⟨int32⟩\nterm pick = λe.cases(test.ascii.E){left = λl.l, right = λ`_`.0:int32} e\n")⟨string⟩⟨string⟩])
```

#### R7: map{...}

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "map{\"a\" = 1:int32}")
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩]}
```

#### R7: empty map{}

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "map{}")
expected: print.model.term model.Term{map = maps.fromList⟨model.Term⟩⟨model.Term⟩ []⟨(model.Term, model.Term)⟩}
```

#### R7: set {...} with a space

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "set {1:int32}")
expected: print.model.term
  model.Term{
    set = sets.fromList⟨model.Term⟩
        [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### R7: a set prints with its head

```
actual: print.model.term
  model.Term{
    set = sets.fromList⟨model.Term⟩
        [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
expected: "set{1:int32, 2:int32}"
```

#### R10: trailing comma in a list

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "[1:int32, 2:int32,]")
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

#### R10: trailing comma in record sugar

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "example.Person{firstName = \"Alice\", age = 30:int32,}")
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

#### R10: trailing comma in case branches

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "case example.Length len {meters m = m, feet = \"f\", _ = 0:int32,}")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"example.Length"},
          default = given model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}},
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
                          variable = model.Name{"m"}}}}}},
            model.CaseAlternative{
              name = model.Field/name
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}},
              handler = model.Field/term
                  model.Field{
                    name = model.Name{"feet"},
                    term = model.Term{literal = model.Literal{string = "f"}}}}]}},
      argument = model.Term{variable = model.Name{"len"}}}}
```

#### R13: Name/field

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "example.Person/firstName")
expected: print.model.term
  model.Term{project = model.Projection{typeName = model.Name{"example.Person"}, fieldName = model.Name{"firstName"}}}
```

#### R13: Name/ unwrap

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "example.Meters/")
expected: print.model.term model.Term{unwrap = model.Name{"example.Meters"}}
```

#### R13: Name/ applied needs a space

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "example.Meters/ x")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{unwrap = model.Name{"example.Meters"}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### D4: trailing where in a term signature

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "forall x. x -> x -> boolean where equality x")
expected: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "∀x. (equality x) ⇒ x → x → boolean")
```

#### D4: several trailing constraints, trailing comma

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "forall k, v. k -> v -> boolean where ordering k, equality v,")
expected: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "∀k, v. (ordering k, equality v) ⇒ k → v → boolean")
```

#### D4: trailing where in a type scheme

```
actual: eithers.either⟨string⟩⟨model.TypeScheme⟩⟨string⟩
  (λe:string. e)
  (λts:model.TypeScheme. print.model.typeScheme ts)
  (core.parseTypeScheme "∀x. list x where ordering x")
expected: eithers.either⟨string⟩⟨model.TypeScheme⟩⟨string⟩
  (λe:string. e)
  (λts:model.TypeScheme. print.model.typeScheme ts)
  (core.parseTypeScheme "∀x. (ordering x) ⇒ list x")
```

#### D4: a trailing constraint on an unbound variable is an error

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. "parse error")
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "forall x. x -> boolean where equality y")
expected: "parse error"
```

#### D4: constraints print as a trailing where clause

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "∀k, v. (ordering k, equality v) ⇒ k → v → boolean")
expected: "∀k, v. k → v → boolean where ordering k, equality v"
```

#### D4: a printed scheme's where clause reads back

```
actual: eithers.either⟨string⟩⟨model.TypeScheme⟩⟨string⟩
  (λe:string. e)
  (λts:model.TypeScheme. print.model.typeScheme ts)
  (core.parseTypeScheme "∀x. list x where ordering x")
expected: eithers.either⟨string⟩⟨model.TypeScheme⟩⟨string⟩
  (λe:string. e)
  (λts:model.TypeScheme. print.model.typeScheme ts)
  (core.parseTypeScheme "∀x. list x where ordering x")
```

#### D3: curried named primitive signature

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive add : (x: int32) -> (y: int32) -> int32")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive add (x: int32, y: int32) : int32")
```

#### D3: partial naming leaves the other parameters unnamed

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive add : (x: int32) -> int32 -> int32")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive add : (x: int32) → int32 → int32")
```

#### D3: header and a function-typed parameter

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.prims\n\nprimitive bind : forall x, y. (e: effect x) -> (f: x -> effect y) -> effect y")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive bind ∀x, y. (e: effect x, f: (x → effect y)) : effect y")
```

#### D3: lazy parameters

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive pick : forall x. boolean -> (t: lazy x) -> (f: lazy x) -> x")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive pick : ∀x. boolean → (t: lazy x) → (f: lazy x) → x")
```

#### D3 + D4: curried signature with a trailing where clause

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.prims\n\nprimitive same : forall x. (a: x) -> (b: x) -> boolean where equality x")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.prims\n\nprimitive same ∀x. (equality x) ⇒ (a: x, b: x) : boolean")
```
