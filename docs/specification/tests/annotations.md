<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.annotations

Generated from the kernel test module `hydra.core.test.annotations` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/annotations.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.maps as maps
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## annotations

### arbitrary annotations

#### set single annotation #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k1"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 42:int32}}}}}}}}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "foo"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "k1"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 42:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### set single annotation #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "myKey"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = -17:int32}}}}}}}}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "bar"}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "bar"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "myKey"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = -17:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### set single annotation #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "x"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "hello"}}}}}}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int32"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 0:int32}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 0:int32}}}}}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "x"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "hello"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### get existing annotation #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "k1"}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k1"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = "value"}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"string"},
                  term = model.Term{
                    literal = model.Literal{
                      string = "value"}}}}}}}}}
```

#### get existing annotation #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "foo"}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "foo"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = ""}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 99:int32}}}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"string"},
                  term = model.Term{
                    literal = model.Literal{
                      string = ""}}}}}}}}}
```

#### get existing annotation #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "key"}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "key"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 123:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "test"}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 123:int32}}}}}}}}}}}}}
```

#### get missing annotation #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "k1"}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int16"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int16 = 42:int16}}}}}}}}}}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### get missing annotation #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "nonexistent"}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "hello"}}}}}}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### get missing annotation #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "k1"}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k2"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 1:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### set multiple annotations #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k2"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 200:int32}}}}}}}}}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k1"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = "first"}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"boolean"},
                        term = model.Term{
                          literal = model.Literal{
                            boolean = true}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"boolean"},
                            term = model.Term{
                              literal = model.Literal{
                                boolean = true}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "k1"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "first"}}}}}}}})⟨model.Term⟩⟨model.Term⟩,
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "k2"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 200:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### set multiple annotations #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "b"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 0:int32}}}}}}}}}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "a"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = -5:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "test"}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "test"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "a"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = -5:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩,
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "b"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 0:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### outer annotation overrides inner #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k1"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "outer"}}}}}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k1"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = "inner"}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "bar"}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "bar"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "k1"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "outer"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### outer annotation overrides inner #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "x"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "new"}}}}}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "x"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = "old"}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 42:int32}}}}}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "x"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "new"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### outer annotation overrides inner #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "key"}}}}}},
            argument = model.Term{
              optional = given model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 999:int32}}}}}}}}}}}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "key"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 1:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"boolean"},
                        term = model.Term{
                          literal = model.Literal{
                            boolean = false}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"boolean"},
                            term = model.Term{
                              literal = model.Literal{
                                boolean = false}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "key"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 999:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### unset single annotation #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k1"}}}}}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k1"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"string"},
                                term = model.Term{
                                  literal = model.Literal{
                                    string = "foo"}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int64"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int64 = 137:int64}}}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"literal"},
        term = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Literal"},
            field = model.Field{
              name = model.Name{"integer"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                  field = model.Field{
                    name = model.Name{"int64"},
                    term = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int64 = 137:int64}}}}}}}}}}}}
```

#### unset single annotation #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "x"}}}}}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "x"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 42:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "test"}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"literal"},
        term = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Literal"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "test"}}}}}}}}
```

#### unset one of multiple annotations #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "k1"}}}}}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "k2"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 200:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                        argument = model.Term{
                          wrap = model.WrappedTerm{
                            typeName = model.Name{"hydra.core.model.Name"},
                            body = model.Term{
                              literal = model.Literal{
                                string = "k1"}}}}}},
                    argument = model.Term{
                      optional = given model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.Term"},
                            field = model.Field{
                              name = model.Name{"literal"},
                              term = model.Term{
                                inject = model.Injection{
                                  typeName = model.Name{"hydra.core.model.Literal"},
                                  field = model.Field{
                                    name = model.Name{"string"},
                                    term = model.Term{
                                      literal = model.Literal{
                                        string = "first"}}}}}}}}}}},
                argument = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int64"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int64 = 137:int64}}}}}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int64"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int64 = 137:int64}}}}}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "k2"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 200:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### unset one of multiple annotations #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                argument = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "b"}}}}}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                    argument = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "b"}}}}}},
                argument = model.Term{
                  optional = given model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.Term"},
                        field = model.Field{
                          name = model.Name{"literal"},
                          term = model.Term{
                            inject = model.Injection{
                              typeName = model.Name{"hydra.core.model.Literal"},
                              field = model.Field{
                                name = model.Name{"integer"},
                                term = model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                    field = model.Field{
                                      name = model.Name{"int32"},
                                      term = model.Term{
                                        literal = model.Literal{
                                          integer = model.IntegerValue{
                                            int32 = 2:int32}}}}}}}}}}}}}}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.annotations.setTermAnnotation"}},
                        argument = model.Term{
                          wrap = model.WrappedTerm{
                            typeName = model.Name{"hydra.core.model.Name"},
                            body = model.Term{
                              literal = model.Literal{
                                string = "a"}}}}}},
                    argument = model.Term{
                      optional = given model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.Term"},
                            field = model.Field{
                              name = model.Name{"literal"},
                              term = model.Term{
                                inject = model.Injection{
                                  typeName = model.Name{"hydra.core.model.Literal"},
                                  field = model.Field{
                                    name = model.Name{"integer"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                                        field = model.Field{
                                          name = model.Name{"int32"},
                                          term = model.Term{
                                            literal = model.Literal{
                                              integer = model.IntegerValue{
                                                int32 = 1:int32}}}}}}}}}}}}}}},
                argument = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "x"}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "x"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "a"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"integer"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                field = model.Field{
                                                  name = model.Name{"int32"},
                                                  term = model.Term{
                                                    literal = model.Literal{
                                                      integer = model.IntegerValue{
                                                        int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

### descriptions

#### set description #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    string = "my description"}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "foo"}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "foo"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "description"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "my description"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### set description #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    string = ""}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int32"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 42:int32}}}}}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "description"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = ""}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### set description #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    string = "A longer description with spaces"}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"boolean"},
                    term = model.Term{
                      literal = model.Literal{
                        boolean = true}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"boolean"},
                            term = model.Term{
                              literal = model.Literal{
                                boolean = true}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "description"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "A longer description with spaces"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### get existing description #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "hello"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 42:int32}}}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    either = (right model.Term{optional = given model.Term{literal = model.Literal{string = "hello"}}})⟨model.Term⟩⟨model.Term⟩}
```

#### get existing description #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = ""}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "test"}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    either = (right model.Term{optional = given model.Term{literal = model.Literal{string = ""}}})⟨model.Term⟩⟨model.Term⟩}
```

#### get existing description #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "desc"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"boolean"},
                        term = model.Term{
                          literal = model.Literal{
                            boolean = false}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    either = (right model.Term{optional = given model.Term{literal = model.Literal{string = "desc"}}})⟨model.Term⟩⟨model.Term⟩}
```

#### get missing description #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int16"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int16 = 42:int16}}}}}}}}}}}}}})
expected: print.model.term model.Term{either = (right model.Term{optional = none⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

#### get missing description #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"string"},
                    term = model.Term{
                      literal = model.Literal{
                        string = "no description here"}}}}}}}}}})
expected: print.model.term model.Term{either = (right model.Term{optional = none⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

#### get missing description #3

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.getTermDescription"}},
                argument = model.Term{
                  variable = model.Name{"hydra.core.lexical.emptyInferenceContext"}}}},
            argument = model.Term{
              variable = model.Name{"hydra.core.lexical.emptyGraph"}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int32"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 0:int32}}}}}}}}}}}}}})
expected: print.model.term model.Term{either = (right model.Term{optional = none⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}
```

#### outer description overrides inner #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    string = "outer"}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "inner"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "bar"}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"string"},
                            term = model.Term{
                              literal = model.Literal{
                                string = "bar"}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "description"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "outer"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### outer description overrides inner #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    string = "new"}}}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "old"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int32"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 99:int32}}}}}}}}}}}}}}}})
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
                      name = model.Name{"literal"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Literal"},
                          field = model.Field{
                            name = model.Name{"integer"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.IntegerValue"},
                                field = model.Field{
                                  name = model.Name{"int32"},
                                  term = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 99:int32}}}}}}}}}}}}},
              model.Field{
                name = model.Name{"annotation"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"map"},
                      term = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"variable"},
                                      term = model.Term{
                                        wrap = model.WrappedTerm{
                                          typeName = model.Name{"hydra.core.model.Name"},
                                          body = model.Term{
                                            literal = model.Literal{
                                              string = "description"}}}}}}},
                                model.Term{
                                  inject = model.Injection{
                                    typeName = model.Name{"hydra.core.model.Term"},
                                    field = model.Field{
                                      name = model.Name{"literal"},
                                      term = model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Literal"},
                                          field = model.Field{
                                            name = model.Name{"string"},
                                            term = model.Term{
                                              literal = model.Literal{
                                                string = "new"}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}
```

#### unset description #1

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "desc"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"integer"},
                        term = model.Term{
                          inject = model.Injection{
                            typeName = model.Name{"hydra.core.model.IntegerValue"},
                            field = model.Field{
                              name = model.Name{"int64"},
                              term = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int64 = 137:int64}}}}}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"literal"},
        term = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Literal"},
            field = model.Field{
              name = model.Name{"integer"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                  field = model.Field{
                    name = model.Name{"int64"},
                    term = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int64 = 137:int64}}}}}}}}}}}}
```

#### unset description #2

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.setTermDescription"}},
            argument = model.Term{
              optional = none⟨model.Term⟩}}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"hydra.core.annotations.setTermDescription"}},
                argument = model.Term{
                  optional = given model.Term{
                      literal = model.Literal{
                        string = "to be removed"}}}}},
            argument = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Term"},
                field = model.Field{
                  name = model.Name{"literal"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.Literal"},
                      field = model.Field{
                        name = model.Name{"string"},
                        term = model.Term{
                          literal = model.Literal{
                            string = "test"}}}}}}}}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"literal"},
        term = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Literal"},
            field = model.Field{
              name = model.Name{"string"},
              term = model.Term{
                literal = model.Literal{
                  string = "test"}}}}}}}}
```

### layered annotations

#### get annotation from unannotated term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "one"}}}}}},
        argument = model.Term{
          inject = model.Injection{
            typeName = model.Name{"hydra.core.model.Term"},
            field = model.Field{
              name = model.Name{"literal"},
              term = model.Term{
                inject = model.Injection{
                  typeName = model.Name{"hydra.core.model.Literal"},
                  field = model.Field{
                    name = model.Name{"integer"},
                    term = model.Term{
                      inject = model.Injection{
                        typeName = model.Name{"hydra.core.model.IntegerValue"},
                        field = model.Field{
                          name = model.Name{"int32"},
                          term = model.Term{
                            literal = model.Literal{
                              integer = model.IntegerValue{
                                int32 = 42:int32}}}}}}}}}}}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

#### get annotation from singly annotated term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "one"}}}}}},
        argument = model.Term{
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
                            name = model.Name{"literal"},
                            term = model.Term{
                              inject = model.Injection{
                                typeName = model.Name{"hydra.core.model.Literal"},
                                field = model.Field{
                                  name = model.Name{"integer"},
                                  term = model.Term{
                                    inject = model.Injection{
                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                      field = model.Field{
                                        name = model.Name{"int32"},
                                        term = model.Term{
                                          literal = model.Literal{
                                            integer = model.IntegerValue{
                                              int32 = 42:int32}}}}}}}}}}}}},
                    model.Field{
                      name = model.Name{"annotation"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Term"},
                          field = model.Field{
                            name = model.Name{"map"},
                            term = model.Term{
                              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                  [
                                    (
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"variable"},
                                            term = model.Term{
                                              wrap = model.WrappedTerm{
                                                typeName = model.Name{"hydra.core.model.Name"},
                                                body = model.Term{
                                                  literal = model.Literal{
                                                    string = "one"}}}}}}},
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"literal"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.Literal"},
                                                field = model.Field{
                                                  name = model.Name{"integer"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                      field = model.Field{
                                                        name = model.Name{"int32"},
                                                        term = model.Term{
                                                          literal = model.Literal{
                                                            integer = model.IntegerValue{
                                                              int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}}}}}}}}}
```

#### get inner annotation from doubly annotated term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "one"}}}}}},
        argument = model.Term{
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
                                  model.Field{
                                    name = model.Name{"body"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"literal"},
                                          term = model.Term{
                                            inject = model.Injection{
                                              typeName = model.Name{"hydra.core.model.Literal"},
                                              field = model.Field{
                                                name = model.Name{"integer"},
                                                term = model.Term{
                                                  inject = model.Injection{
                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                    field = model.Field{
                                                      name = model.Name{"int32"},
                                                      term = model.Term{
                                                        literal = model.Literal{
                                                          integer = model.IntegerValue{
                                                            int32 = 42:int32}}}}}}}}}}}}},
                                  model.Field{
                                    name = model.Name{"annotation"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"map"},
                                          term = model.Term{
                                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                [
                                                  (
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"variable"},
                                                          term = model.Term{
                                                            wrap = model.WrappedTerm{
                                                              typeName = model.Name{"hydra.core.model.Name"},
                                                              body = model.Term{
                                                                literal = model.Literal{
                                                                  string = "one"}}}}}}},
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"literal"},
                                                          term = model.Term{
                                                            inject = model.Injection{
                                                              typeName = model.Name{"hydra.core.model.Literal"},
                                                              field = model.Field{
                                                                name = model.Name{"integer"},
                                                                term = model.Term{
                                                                  inject = model.Injection{
                                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                    field = model.Field{
                                                                      name = model.Name{"int32"},
                                                                      term = model.Term{
                                                                        literal = model.Literal{
                                                                          integer = model.IntegerValue{
                                                                            int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                    model.Field{
                      name = model.Name{"annotation"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Term"},
                          field = model.Field{
                            name = model.Name{"map"},
                            term = model.Term{
                              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                  [
                                    (
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"variable"},
                                            term = model.Term{
                                              wrap = model.WrappedTerm{
                                                typeName = model.Name{"hydra.core.model.Name"},
                                                body = model.Term{
                                                  literal = model.Literal{
                                                    string = "two"}}}}}}},
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"literal"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.Literal"},
                                                field = model.Field{
                                                  name = model.Name{"integer"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                      field = model.Field{
                                                        name = model.Name{"int32"},
                                                        term = model.Term{
                                                          literal = model.Literal{
                                                            integer = model.IntegerValue{
                                                              int32 = 2:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 1:int32}}}}}}}}}}}}}
```

#### get outer annotation from doubly annotated term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "two"}}}}}},
        argument = model.Term{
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
                                  model.Field{
                                    name = model.Name{"body"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"literal"},
                                          term = model.Term{
                                            inject = model.Injection{
                                              typeName = model.Name{"hydra.core.model.Literal"},
                                              field = model.Field{
                                                name = model.Name{"integer"},
                                                term = model.Term{
                                                  inject = model.Injection{
                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                    field = model.Field{
                                                      name = model.Name{"int32"},
                                                      term = model.Term{
                                                        literal = model.Literal{
                                                          integer = model.IntegerValue{
                                                            int32 = 42:int32}}}}}}}}}}}}},
                                  model.Field{
                                    name = model.Name{"annotation"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"map"},
                                          term = model.Term{
                                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                [
                                                  (
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"variable"},
                                                          term = model.Term{
                                                            wrap = model.WrappedTerm{
                                                              typeName = model.Name{"hydra.core.model.Name"},
                                                              body = model.Term{
                                                                literal = model.Literal{
                                                                  string = "one"}}}}}}},
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"literal"},
                                                          term = model.Term{
                                                            inject = model.Injection{
                                                              typeName = model.Name{"hydra.core.model.Literal"},
                                                              field = model.Field{
                                                                name = model.Name{"integer"},
                                                                term = model.Term{
                                                                  inject = model.Injection{
                                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                    field = model.Field{
                                                                      name = model.Name{"int32"},
                                                                      term = model.Term{
                                                                        literal = model.Literal{
                                                                          integer = model.IntegerValue{
                                                                            int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                    model.Field{
                      name = model.Name{"annotation"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Term"},
                          field = model.Field{
                            name = model.Name{"map"},
                            term = model.Term{
                              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                  [
                                    (
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"variable"},
                                            term = model.Term{
                                              wrap = model.WrappedTerm{
                                                typeName = model.Name{"hydra.core.model.Name"},
                                                body = model.Term{
                                                  literal = model.Literal{
                                                    string = "two"}}}}}}},
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"literal"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.Literal"},
                                                field = model.Field{
                                                  name = model.Name{"integer"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                      field = model.Field{
                                                        name = model.Name{"int32"},
                                                        term = model.Term{
                                                          literal = model.Literal{
                                                            integer = model.IntegerValue{
                                                              int32 = 2:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 2:int32}}}}}}}}}}}}}
```

#### get non-overridden annotation from triply annotated term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "two"}}}}}},
        argument = model.Term{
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
                                                model.Field{
                                                  name = model.Name{"body"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                      field = model.Field{
                                                        name = model.Name{"literal"},
                                                        term = model.Term{
                                                          inject = model.Injection{
                                                            typeName = model.Name{"hydra.core.model.Literal"},
                                                            field = model.Field{
                                                              name = model.Name{"integer"},
                                                              term = model.Term{
                                                                inject = model.Injection{
                                                                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                  field = model.Field{
                                                                    name = model.Name{"int32"},
                                                                    term = model.Term{
                                                                      literal = model.Literal{
                                                                        integer = model.IntegerValue{
                                                                          int32 = 42:int32}}}}}}}}}}}}},
                                                model.Field{
                                                  name = model.Name{"annotation"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                      field = model.Field{
                                                        name = model.Name{"map"},
                                                        term = model.Term{
                                                          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                              [
                                                                (
                                                                  model.Term{
                                                                    inject = model.Injection{
                                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                                      field = model.Field{
                                                                        name = model.Name{"variable"},
                                                                        term = model.Term{
                                                                          wrap = model.WrappedTerm{
                                                                            typeName = model.Name{"hydra.core.model.Name"},
                                                                            body = model.Term{
                                                                              literal = model.Literal{
                                                                                string = "one"}}}}}}},
                                                                  model.Term{
                                                                    inject = model.Injection{
                                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                                      field = model.Field{
                                                                        name = model.Name{"literal"},
                                                                        term = model.Term{
                                                                          inject = model.Injection{
                                                                            typeName = model.Name{"hydra.core.model.Literal"},
                                                                            field = model.Field{
                                                                              name = model.Name{"integer"},
                                                                              term = model.Term{
                                                                                inject = model.Injection{
                                                                                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                                  field = model.Field{
                                                                                    name = model.Name{"int32"},
                                                                                    term = model.Term{
                                                                                      literal = model.Literal{
                                                                                        integer = model.IntegerValue{
                                                                                          int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                                  model.Field{
                                    name = model.Name{"annotation"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"map"},
                                          term = model.Term{
                                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                [
                                                  (
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"variable"},
                                                          term = model.Term{
                                                            wrap = model.WrappedTerm{
                                                              typeName = model.Name{"hydra.core.model.Name"},
                                                              body = model.Term{
                                                                literal = model.Literal{
                                                                  string = "two"}}}}}}},
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"literal"},
                                                          term = model.Term{
                                                            inject = model.Injection{
                                                              typeName = model.Name{"hydra.core.model.Literal"},
                                                              field = model.Field{
                                                                name = model.Name{"integer"},
                                                                term = model.Term{
                                                                  inject = model.Injection{
                                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                    field = model.Field{
                                                                      name = model.Name{"int32"},
                                                                      term = model.Term{
                                                                        literal = model.Literal{
                                                                          integer = model.IntegerValue{
                                                                            int32 = 2:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                    model.Field{
                      name = model.Name{"annotation"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Term"},
                          field = model.Field{
                            name = model.Name{"map"},
                            term = model.Term{
                              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                  [
                                    (
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"variable"},
                                            term = model.Term{
                                              wrap = model.WrappedTerm{
                                                typeName = model.Name{"hydra.core.model.Name"},
                                                body = model.Term{
                                                  literal = model.Literal{
                                                    string = "one"}}}}}}},
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"literal"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.Literal"},
                                                field = model.Field{
                                                  name = model.Name{"integer"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                      field = model.Field{
                                                        name = model.Name{"int32"},
                                                        term = model.Term{
                                                          literal = model.Literal{
                                                            integer = model.IntegerValue{
                                                              int32 = 99:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 2:int32}}}}}}}}}}}}}
```

#### outer annotation overrides inner in layered term

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.annotations.getTermAnnotation"}},
            argument = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "one"}}}}}},
        argument = model.Term{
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
                                                model.Field{
                                                  name = model.Name{"body"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                      field = model.Field{
                                                        name = model.Name{"literal"},
                                                        term = model.Term{
                                                          inject = model.Injection{
                                                            typeName = model.Name{"hydra.core.model.Literal"},
                                                            field = model.Field{
                                                              name = model.Name{"integer"},
                                                              term = model.Term{
                                                                inject = model.Injection{
                                                                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                  field = model.Field{
                                                                    name = model.Name{"int32"},
                                                                    term = model.Term{
                                                                      literal = model.Literal{
                                                                        integer = model.IntegerValue{
                                                                          int32 = 42:int32}}}}}}}}}}}}},
                                                model.Field{
                                                  name = model.Name{"annotation"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                      field = model.Field{
                                                        name = model.Name{"map"},
                                                        term = model.Term{
                                                          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                              [
                                                                (
                                                                  model.Term{
                                                                    inject = model.Injection{
                                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                                      field = model.Field{
                                                                        name = model.Name{"variable"},
                                                                        term = model.Term{
                                                                          wrap = model.WrappedTerm{
                                                                            typeName = model.Name{"hydra.core.model.Name"},
                                                                            body = model.Term{
                                                                              literal = model.Literal{
                                                                                string = "one"}}}}}}},
                                                                  model.Term{
                                                                    inject = model.Injection{
                                                                      typeName = model.Name{"hydra.core.model.Term"},
                                                                      field = model.Field{
                                                                        name = model.Name{"literal"},
                                                                        term = model.Term{
                                                                          inject = model.Injection{
                                                                            typeName = model.Name{"hydra.core.model.Literal"},
                                                                            field = model.Field{
                                                                              name = model.Name{"integer"},
                                                                              term = model.Term{
                                                                                inject = model.Injection{
                                                                                  typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                                  field = model.Field{
                                                                                    name = model.Name{"int32"},
                                                                                    term = model.Term{
                                                                                      literal = model.Literal{
                                                                                        integer = model.IntegerValue{
                                                                                          int32 = 1:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                                  model.Field{
                                    name = model.Name{"annotation"},
                                    term = model.Term{
                                      inject = model.Injection{
                                        typeName = model.Name{"hydra.core.model.Term"},
                                        field = model.Field{
                                          name = model.Name{"map"},
                                          term = model.Term{
                                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                                [
                                                  (
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"variable"},
                                                          term = model.Term{
                                                            wrap = model.WrappedTerm{
                                                              typeName = model.Name{"hydra.core.model.Name"},
                                                              body = model.Term{
                                                                literal = model.Literal{
                                                                  string = "two"}}}}}}},
                                                    model.Term{
                                                      inject = model.Injection{
                                                        typeName = model.Name{"hydra.core.model.Term"},
                                                        field = model.Field{
                                                          name = model.Name{"literal"},
                                                          term = model.Term{
                                                            inject = model.Injection{
                                                              typeName = model.Name{"hydra.core.model.Literal"},
                                                              field = model.Field{
                                                                name = model.Name{"integer"},
                                                                term = model.Term{
                                                                  inject = model.Injection{
                                                                    typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                                    field = model.Field{
                                                                      name = model.Name{"int32"},
                                                                      term = model.Term{
                                                                        literal = model.Literal{
                                                                          integer = model.IntegerValue{
                                                                            int32 = 2:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}},
                    model.Field{
                      name = model.Name{"annotation"},
                      term = model.Term{
                        inject = model.Injection{
                          typeName = model.Name{"hydra.core.model.Term"},
                          field = model.Field{
                            name = model.Name{"map"},
                            term = model.Term{
                              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                  [
                                    (
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"variable"},
                                            term = model.Term{
                                              wrap = model.WrappedTerm{
                                                typeName = model.Name{"hydra.core.model.Name"},
                                                body = model.Term{
                                                  literal = model.Literal{
                                                    string = "one"}}}}}}},
                                      model.Term{
                                        inject = model.Injection{
                                          typeName = model.Name{"hydra.core.model.Term"},
                                          field = model.Field{
                                            name = model.Name{"literal"},
                                            term = model.Term{
                                              inject = model.Injection{
                                                typeName = model.Name{"hydra.core.model.Literal"},
                                                field = model.Field{
                                                  name = model.Name{"integer"},
                                                  term = model.Term{
                                                    inject = model.Injection{
                                                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                                                      field = model.Field{
                                                        name = model.Name{"int32"},
                                                        term = model.Term{
                                                          literal = model.Literal{
                                                            integer = model.IntegerValue{
                                                              int32 = 99:int32}}}}}}}}}}}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}}}}}}})
expected: print.model.term
  model.Term{
    optional = given model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"literal"},
            term = model.Term{
              inject = model.Injection{
                typeName = model.Name{"hydra.core.model.Literal"},
                field = model.Field{
                  name = model.Name{"integer"},
                  term = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"hydra.core.model.IntegerValue"},
                      field = model.Field{
                        name = model.Name{"int32"},
                        term = model.Term{
                          literal = model.Literal{
                            integer = model.IntegerValue{
                              int32 = 99:int32}}}}}}}}}}}}}
```
