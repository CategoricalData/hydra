<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / annotation round-trips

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

### annotation round-trips

#### annotated literal round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"annotated"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                fields = [
                  model.Field{
                    name = model.Name{"body"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
                  model.Field{
                    name = model.Name{"annotation"},
                    term = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [(model.Name{"description"}, model.Term{literal = model.Literal{string = "the answer"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"annotated"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
            fields = [
              model.Field{
                name = model.Name{"body"},
                term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{variable = n})
                      (maps.fromList⟨model.Name⟩⟨model.Term⟩
                        [(model.Name{"description"}, model.Term{literal = model.Literal{string = "the answer"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}
```

#### annotated variable round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"annotated"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                fields = [
                  model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
                  model.Field{
                    name = model.Name{"annotation"},
                    term = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a variable"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"annotated"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
            fields = [
              model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{variable = n})
                      (maps.fromList⟨model.Name⟩⟨model.Term⟩
                        [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a variable"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}
```

#### annotated application round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"annotated"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                fields = [
                  model.Field{
                    name = model.Name{"body"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{variable = model.Name{"f"}},
                        argument = model.Term{variable = model.Name{"x"}}}}},
                  model.Field{
                    name = model.Name{"annotation"},
                    term = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a call"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"annotated"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
            fields = [
              model.Field{
                name = model.Name{"body"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"f"}},
                    argument = model.Term{variable = model.Name{"x"}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{variable = n})
                      (maps.fromList⟨model.Name⟩⟨model.Term⟩
                        [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a call"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}
```

#### stacked annotations round-trip (chains left)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"annotated"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                fields = [
                  model.Field{
                    name = model.Name{"body"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"annotated"},
                          term = model.Term{
                            record = model.Record{
                              typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                              fields = [
                                model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
                                model.Field{
                                  name = model.Name{"annotation"},
                                  term = model.Term{
                                    map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                                        (λn:model.Name. model.Term{variable = n})
                                        (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                          [(model.Name{"description"}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}},
                  model.Field{
                    name = model.Name{"annotation"},
                    term = model.Term{
                      map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                          (λn:model.Name. model.Term{variable = n})
                          (maps.fromList⟨model.Name⟩⟨model.Term⟩
                            [(model.Name{"description"}, model.Term{literal = model.Literal{string = "outer"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"annotated"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
            fields = [
              model.Field{
                name = model.Name{"body"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"annotated"},
                      term = model.Term{
                        record = model.Record{
                          typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                          fields = [
                            model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
                            model.Field{
                              name = model.Name{"annotation"},
                              term = model.Term{
                                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                                    (λn:model.Name. model.Term{variable = n})
                                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                                      [(model.Name{"description"}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{variable = n})
                      (maps.fromList⟨model.Name⟩⟨model.Term⟩
                        [(model.Name{"description"}, model.Term{literal = model.Literal{string = "outer"}})⟨model.Name⟩⟨model.Term⟩])}}]}}}}}
```

#### annotation with a compound (non-atomic) payload round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"annotated"},
            term = model.Term{
              record = model.Record{
                typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
                fields = [
                  model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
                  model.Field{
                    name = model.Name{"annotation"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{variable = model.Name{"f"}},
                        argument = model.Term{variable = model.Name{"y"}}}}}]}}}}}))
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"annotated"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.AnnotatedTerm"},
            fields = [
              model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"x"}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"f"}},
                    argument = model.Term{variable = model.Name{"y"}}}}}]}}}}}
```

#### annotated type round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{literal = model.LiteralType{`string`}},
          annotation = model.Term{
            map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                (λn:model.Name. model.Term{variable = n})
                (maps.fromList⟨model.Name⟩⟨model.Term⟩
                  [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a type"}})⟨model.Name⟩⟨model.Term⟩])}}}))
expected: print.model.type
  model.Type{
    annotated = model.AnnotatedType{
      body = model.Type{literal = model.LiteralType{`string`}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            (maps.fromList⟨model.Name⟩⟨model.Term⟩
              [(model.Name{"description"}, model.Term{literal = model.Literal{string = "a type"}})⟨model.Name⟩⟨model.Term⟩])}}}
```

#### stacked type annotations round-trip (chains left)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            annotated = model.AnnotatedType{
              body = model.Type{
                literal = model.LiteralType{
                  `string`}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{
                        variable = n})
                    (maps.fromList⟨model.Name⟩⟨model.Term⟩
                      [(model.Name{"inner"}, model.Term{literal = model.Literal{string = "i"}})⟨model.Name⟩⟨model.Term⟩])}}},
          annotation = model.Term{
            map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                (λn:model.Name. model.Term{variable = n})
                (maps.fromList⟨model.Name⟩⟨model.Term⟩
                  [(model.Name{"outer"}, model.Term{literal = model.Literal{string = "o"}})⟨model.Name⟩⟨model.Term⟩])}}}))
expected: print.model.type
  model.Type{
    annotated = model.AnnotatedType{
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            literal = model.LiteralType{
              `string`}},
          annotation = model.Term{
            map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                (λn:model.Name. model.Term{
                    variable = n})
                (maps.fromList⟨model.Name⟩⟨model.Term⟩
                  [(model.Name{"inner"}, model.Term{literal = model.Literal{string = "i"}})⟨model.Name⟩⟨model.Term⟩])}}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            (maps.fromList⟨model.Name⟩⟨model.Term⟩
              [(model.Name{"outer"}, model.Term{literal = model.Literal{string = "o"}})⟨model.Name⟩⟨model.Term⟩])}}}
```
