<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.hoisting.cases

Generated from the kernel test module `hydra.core.test.hoisting.cases` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/hoisting/cases.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.hoisting as hoisting
import hydra.core.lexical as lexical
import hydra.core.lib.maps as maps
import hydra.core.lib.pairs as pairs
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.testing as testing
```

## hoistCases

### hoistSubterms

#### hoistNothing: simple let unchanged

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λ_:(list hydra.core.paths.SubtermStep, model.Term). false)
    lexical.emptyGraph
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

#### hoistNothing: let with list in body unchanged

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λ_:(list hydra.core.paths.SubtermStep, model.Term). false)
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{variable = model.Name{"x"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        list = [
          model.Term{variable = model.Name{"x"}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}}
```

#### hoistNothing: let with application in body unchanged

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λ_:(list hydra.core.paths.SubtermStep, model.Term). false)
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{variable = model.Name{"g"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"h"}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{variable = model.Name{"g"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"h"}},
              argument = model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}}}}}}
```

#### hoistLists: list in body is hoisted into local let

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_1"}}}}}}}}
```

#### hoistLists: multiple lists in body are hoisted together

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"pair"}},
                argument = model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"_hoist_x_body_2"},
              term = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"pair"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_body_1"}}}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_2"}}}}}}}}
```

#### hoistLists: list in binding value is hoisted into local let

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_x_1"},
                  term = model.Term{
                    list = [
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### hoistLists: nested lists hoisted from inside out

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              list = [
                model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"_hoist_x_body_2"},
              term = model.Term{
                list = [
                  model.Term{variable = model.Name{"_hoist_x_body_1"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_2"}}}}}}}}
```

#### hoistApplications: application in list element is hoisted

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {application = λ_:model.Application. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{variable = model.Name{"x"}}}},
            model.Term{variable = model.Name{"y"}}]}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{variable = model.Name{"x"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            list = [model.Term{variable = model.Name{"_hoist_x_body_1"}}, model.Term{variable = model.Name{"y"}}]}}}}}
```

#### hoistApplications: application in record field is hoisted

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {application = λ_:model.Application. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          record = model.Record{
            typeName = model.Name{"Data"},
            fields = [
              model.Field{
                name = model.Name{"value"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"f"}},
                    argument = model.Term{variable = model.Name{"x"}}}}}]}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{variable = model.Name{"x"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"Data"},
              fields = [model.Field{name = model.Name{"value"}, term = model.Term{variable = model.Name{"_hoist_x_body_1"}}}]}}}}}}
```

#### hoistApplications: nested applications hoisted from inside out

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {application = λ_:model.Application. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}}}}]}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"g"}},
                  argument = model.Term{variable = model.Name{"x"}}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"_hoist_x_body_2"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_body_1"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            list = [model.Term{variable = model.Name{"_hoist_x_body_2"}}]}}}}}
```

#### hoistCaseStatements: case in application argument is hoisted

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {cases = λ_:model.CaseStatement. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{
                    variable = model.Name{"x"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"y"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            optional = given model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = given model.Term{variable = model.Name{"x"}},
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_1"}}}}}}}}
```

#### hoistCaseStatements: case in list element is hoisted

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {cases = λ_:model.CaseStatement. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          list = [
            model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Result"},
                default = given model.Term{variable = model.Name{"y"}},
                cases = [
                  model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{variable = model.Name{"x"}}},
                  model.CaseAlternative{
                    name = model.Name{"err"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}]}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Result"},
                  default = given model.Term{variable = model.Name{"y"}},
                  cases = [
                    model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{variable = model.Name{"x"}}},
                    model.CaseAlternative{
                      name = model.Name{"err"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            list = [model.Term{variable = model.Name{"_hoist_x_body_1"}}]}}}}}
```

#### hoistLists: nested let - inner let processed independently

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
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
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}}})
expected: print.model.term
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
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_y_body_1"},
                  term = model.Term{
                    list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_y_body_1"}}}}}}}}}}
```

#### hoistLists: non-let term is unchanged

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          list = [
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        list = [
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}}
```

#### hoistApplications: bare application unchanged

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {application = λ_:model.Application. true, _ = false})
    lexical.emptyGraph
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"g"}},
            argument = model.Term{
              variable = model.Name{"x"}}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"g"}},
          argument = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### hoistLists: term referring to let-bound variable needs no capture

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              list = [
                model.Term{variable = model.Name{"x"}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{variable = model.Name{"x"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_1"}}}}}}}}
```

#### hoistLists: term referring to lambda above let needs no capture

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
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
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  list = [model.Term{variable = model.Name{"y"}}, model.Term{variable = model.Name{"x"}}]}}}}}}})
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
              term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_x_body_1"},
                  term = model.Term{
                    list = [model.Term{variable = model.Name{"y"}}, model.Term{variable = model.Name{"x"}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_body_1"}}}}}}}}}}
```

#### hoistLists: lambda-bound var not free in hoisted term needs no capture

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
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
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  list = [
                    model.Term{variable = model.Name{"x"}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{variable = model.Name{"x"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"y"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_body_1"}}}}}}}}}}
```

#### hoistLists: lambda-bound var free in hoisted term requires capture

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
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
            body = model.Term{
              application = model.Application{
                function = model.Term{
                  variable = model.Name{"f"}},
                argument = model.Term{
                  list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"y"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"_hoist_x_body_1"}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}}}}}}}}}}
```

#### hoistLists: only free lambda-bound vars are captured

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"b"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"b"}}]}}}}}}}}})
expected: print.model.term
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
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"b"}}]}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"f"}},
                      argument = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_x_body_1"}},
                          argument = model.Term{
                            variable = model.Name{"b"}}}}}}}}}}}}}}
```

#### hoistLists: stable naming for binding and body

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  list = [
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"g"}},
            argument = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_x_1"},
                  term = model.Term{
                    list = [
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 4:int32}}}]},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"g"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_1"}}}}}}}}
```

#### hoistLists: stable naming for multiple bindings

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"f"}},
                argument = model.Term{
                  list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{
                  list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_x_1"},
                  term = model.Term{
                    list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"f"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_x_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_y_1"},
                  term = model.Term{
                    list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"g"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_y_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### hoistLists: polymorphic binding with self-reference below hoisted term

```
actual: print.model.term
  (hoisting.hoistSubterms
    (λpt:(list hydra.core.paths.SubtermStep, model.Term). case model.Term (pairs.second⟨list hydra.core.paths.SubtermStep⟩⟨model.Term⟩
        pt) {list = λ_:list model.Term. true, _ = false})
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"x"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"pair"}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"f"}},
                            argument = model.Term{
                              variable = model.Name{"x"}}}}}},
                    argument = model.Term{
                      list = [
                        model.Term{variable = model.Name{"x"}},
                        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        list = [
                          model.Term{variable = model.Name{"x"}},
                          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"pair"}},
                          argument = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"f"}},
                              argument = model.Term{
                                variable = model.Name{"x"}}}}}},
                      argument = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_f_1"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 42:int32}}}}}}}
```

### hoistCaseStatements

#### case at top level of let body is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          cases = model.CaseStatement{
            typeName = model.Name{"Optional"},
            default = given model.Term{
                variable = model.Name{"x"}},
            cases = [
              model.CaseAlternative{
                name = model.Name{"just"},
                handler = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"y"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{variable = model.Name{"y"}}}}},
              model.CaseAlternative{
                name = model.Name{"nothing"},
                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            optional = given model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        cases = model.CaseStatement{
          typeName = model.Name{"Optional"},
          default = given model.Term{
              variable = model.Name{"x"}},
          cases = [
            model.CaseAlternative{
              name = model.Name{"just"},
              handler = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{variable = model.Name{"y"}}}}},
            model.CaseAlternative{
              name = model.Name{"nothing"},
              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}
```

#### case in let binding value is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{variable = model.Name{"y"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"z"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"z"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{variable = model.Name{"y"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"z"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"z"}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### case inside lambda body is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = given model.Term{
                        variable = model.Name{"a"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = given model.Term{
                      variable = model.Name{"a"}},
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            optional = given model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 42:int32}}}}}}}}
```

#### case inside nested lambdas is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"b"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Result"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{variable = model.Name{"b"}}},
                          model.CaseAlternative{
                            name = model.Name{"err"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}},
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
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Result"},
                      default = given model.Term{
                          variable = model.Name{"a"}},
                      cases = [
                        model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{variable = model.Name{"b"}}},
                        model.CaseAlternative{
                          name = model.Name{"err"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case as LHS of one application is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              argument = model.Term{variable = model.Name{"x"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case wrapped in annotation is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              annotated = model.AnnotatedTerm{
                body = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                annotation = model.Term{
                  map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                      (λn:model.Name. model.Term{
                          variable = n})
                      map{}⟨model.Name⟩⟨model.Term⟩}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              annotation = model.Term{
                map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                    (λn:model.Name. model.Term{
                        variable = n})
                    map{}⟨model.Name⟩⟨model.Term⟩}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in lambda with one application is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}}}},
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
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  argument = model.Term{
                    variable = model.Name{"a"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case as RHS of application IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"g"}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_f_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in nested application LHS IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"z"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"w"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{
                                      variable = model.Name{"z"}}}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"w"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{
                                  literal = model.Literal{
                                    integer = model.IntegerValue{
                                      int32 = 0:int32}}}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{variable = model.Name{"y"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"z"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"w"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    variable = model.Name{"z"}}}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"w"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                literal = model.Literal{
                                  integer = model.IntegerValue{
                                    int32 = 0:int32}}}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"_hoist_f_1"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}},
                  argument = model.Term{
                    variable = model.Name{"y"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case inside list element IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              list = [
                model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}]},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                list = [model.Term{variable = model.Name{"_hoist_f_1"}}]}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case inside lambda inside list IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              list = [
                model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"a"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}]},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = given model.Term{
                              variable = model.Name{"a"}},
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"y"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                list = [
                  model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_f_1"}},
                          argument = model.Term{
                            variable = model.Name{"a"}}}}}}]}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### list inside lambda is NOT hoisted (only case statements)

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  list = [
                    model.Term{variable = model.Name{"a"}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                list = [
                  model.Term{variable = model.Name{"a"}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            literal = model.Literal{
              integer = model.IntegerValue{
                int32 = 0:int32}}}}}}}
```

#### case in binding is not hoisted, case in arg position is hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{variable = model.Name{"a"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"z"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"z"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{
                    variable = model.Name{"b"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"w"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"w"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{variable = model.Name{"a"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"z"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"z"}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hoist_x_body_1"},
              term = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = given model.Term{variable = model.Name{"b"}},
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"w"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"w"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"f"}},
              argument = model.Term{
                variable = model.Name{"_hoist_x_body_1"}}}}}}}}
```

#### case in nested let body is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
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
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{
                    variable = model.Name{"z"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"w"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"w"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}})
expected: print.model.term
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
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{
                  variable = model.Name{"z"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"w"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"w"}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}}
```

#### case in let inside lambda is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"x"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                        typeScheme = none⟨model.TypeScheme⟩}],
                    body = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}},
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
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"x"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{
                          variable = model.Name{"a"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in lambda inside let body is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"a"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{
                    variable = model.Name{"a"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"y"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"y"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"a"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{
                  variable = model.Name{"a"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"y"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"y"}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}}
```

#### case with let+lambda+app is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"x"},
                        term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                        typeScheme = none⟨model.TypeScheme⟩}],
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          cases = model.CaseStatement{
                            typeName = model.Name{"Optional"},
                            default = none⟨model.Term⟩,
                            cases = [
                              model.CaseAlternative{
                                name = model.Name{"just"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"y"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{variable = model.Name{"y"}}}}},
                              model.CaseAlternative{
                                name = model.Name{"nothing"},
                                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}}}}}},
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
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"x"},
                      term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = none⟨model.Term⟩,
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"y"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in triple application LHS IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          cases = model.CaseStatement{
                            typeName = model.Name{"Optional"},
                            default = none⟨model.Term⟩,
                            cases = [
                              model.CaseAlternative{
                                name = model.Name{"just"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"a"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{
                                      lambda = model.Lambda{
                                        parameter = model.Name{"b"},
                                        domain = none⟨model.Type⟩,
                                        body = model.Term{
                                          lambda = model.Lambda{
                                            parameter = model.Name{"c"},
                                            domain = none⟨model.Type⟩,
                                            body = model.Term{
                                              variable = model.Name{"a"}}}}}}}}},
                              model.CaseAlternative{
                                name = model.Name{"nothing"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"b"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{
                                      lambda = model.Lambda{
                                        parameter = model.Name{"c"},
                                        domain = none⟨model.Type⟩,
                                        body = model.Term{
                                          literal = model.Literal{
                                            integer = model.IntegerValue{
                                              int32 = 0:int32}}}}}}}}]}},
                        argument = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      variable = model.Name{"y"}}}},
                argument = model.Term{variable = model.Name{"z"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"a"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"b"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    lambda = model.Lambda{
                                      parameter = model.Name{"c"},
                                      domain = none⟨model.Type⟩,
                                      body = model.Term{
                                        variable = model.Name{"a"}}}}}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"b"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"c"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{
                                    literal = model.Literal{
                                      integer = model.IntegerValue{
                                        int32 = 0:int32}}}}}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_f_1"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}},
                      argument = model.Term{
                        variable = model.Name{"y"}}}},
                  argument = model.Term{
                    variable = model.Name{"z"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case as second argument IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_f_1"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in both arguments - both hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"x"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"x"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                argument = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = given model.Term{
                        variable = model.Name{"b"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{variable = model.Name{"a"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"x"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"x"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩},
                model.Binding{
                  name = model.Name{"_hoist_f_2"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{variable = model.Name{"b"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        variable = model.Name{"_hoist_f_1"}}}},
                  argument = model.Term{
                    variable = model.Name{"_hoist_f_2"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in second list element IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}]},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{variable = model.Name{"_hoist_f_1"}}]}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### multiple cases in list - all hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              list = [
                model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = given model.Term{variable = model.Name{"a"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"x"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"x"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = given model.Term{variable = model.Name{"b"}},
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}}]},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{variable = model.Name{"a"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"x"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"x"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩},
                model.Binding{
                  name = model.Name{"_hoist_f_2"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{variable = model.Name{"b"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                list = [model.Term{variable = model.Name{"_hoist_f_1"}}, model.Term{variable = model.Name{"_hoist_f_2"}}]}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in pair first element IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              pair = (
                  model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                pair = (
                    model.Term{variable = model.Name{"_hoist_f_1"}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in pair second element IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              pair = (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}})⟨model.Term⟩⟨model.Term⟩},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                pair = (
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    model.Term{variable = model.Name{"_hoist_f_1"}})⟨model.Term⟩⟨model.Term⟩}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in child let binding hoisted into child

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"outer"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"inner"},
                    term = model.Term{
                      application = model.Application{
                        function = model.Term{variable = model.Name{"g"}},
                        argument = model.Term{
                          cases = model.CaseStatement{
                            typeName = model.Name{"Optional"},
                            default = none⟨model.Term⟩,
                            cases = [
                              model.CaseAlternative{
                                name = model.Name{"just"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"y"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{variable = model.Name{"y"}}}}},
                              model.CaseAlternative{
                                name = model.Name{"nothing"},
                                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"inner"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"outer"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"outer"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"inner"},
                  term = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"_hoist_inner_1"},
                          term = model.Term{
                            cases = model.CaseStatement{
                              typeName = model.Name{"Optional"},
                              default = none⟨model.Term⟩,
                              cases = [
                                model.CaseAlternative{
                                  name = model.Name{"just"},
                                  handler = model.Term{
                                    lambda = model.Lambda{
                                      parameter = model.Name{"y"},
                                      domain = none⟨model.Type⟩,
                                      body = model.Term{variable = model.Name{"y"}}}}},
                                model.CaseAlternative{
                                  name = model.Name{"nothing"},
                                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                          typeScheme = none⟨model.TypeScheme⟩}],
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"g"}},
                          argument = model.Term{
                            variable = model.Name{"_hoist_inner_1"}}}}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"inner"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"outer"}}}}
```

#### case in child let body hoisted into child

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"outer"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"inner"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"g"}},
                    argument = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"outer"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"outer"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"inner"},
                  term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                let = model.Let{
                  bindings = [
                    model.Binding{
                      name = model.Name{"_hoist_inner_body_1"},
                      term = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = none⟨model.Term⟩,
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"y"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                      typeScheme = none⟨model.TypeScheme⟩}],
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"g"}},
                      argument = model.Term{
                        variable = model.Name{"_hoist_inner_body_1"}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"outer"}}}}
```

#### case at top level of child let NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"outer"},
            term = model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"inner"},
                    term = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{variable = model.Name{"inner"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"outer"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"outer"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"inner"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{variable = model.Name{"inner"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"outer"}}}}
```

#### cases in both outer and child - each hoisted locally

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"outer"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      variable = model.Name{"f"}},
                    argument = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"x"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"x"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                argument = model.Term{
                  let = model.Let{
                    bindings = [
                      model.Binding{
                        name = model.Name{"inner"},
                        term = model.Term{
                          application = model.Application{
                            function = model.Term{variable = model.Name{"g"}},
                            argument = model.Term{
                              cases = model.CaseStatement{
                                typeName = model.Name{"Optional"},
                                default = given model.Term{
                                    variable = model.Name{"b"}},
                                cases = [
                                  model.CaseAlternative{
                                    name = model.Name{"just"},
                                    handler = model.Term{
                                      lambda = model.Lambda{
                                        parameter = model.Name{"y"},
                                        domain = none⟨model.Type⟩,
                                        body = model.Term{variable = model.Name{"y"}}}}},
                                  model.CaseAlternative{
                                    name = model.Name{"nothing"},
                                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}}}},
                        typeScheme = none⟨model.TypeScheme⟩}],
                    body = model.Term{
                      variable = model.Name{"inner"}}}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"outer"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"outer"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_outer_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{variable = model.Name{"a"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"x"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"x"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"f"}},
                      argument = model.Term{
                        variable = model.Name{"_hoist_outer_1"}}}},
                  argument = model.Term{
                    let = model.Let{
                      bindings = [
                        model.Binding{
                          name = model.Name{"inner"},
                          term = model.Term{
                            let = model.Let{
                              bindings = [
                                model.Binding{
                                  name = model.Name{"_hoist_inner_1"},
                                  term = model.Term{
                                    cases = model.CaseStatement{
                                      typeName = model.Name{"Optional"},
                                      default = given model.Term{variable = model.Name{"b"}},
                                      cases = [
                                        model.CaseAlternative{
                                          name = model.Name{"just"},
                                          handler = model.Term{
                                            lambda = model.Lambda{
                                              parameter = model.Name{"y"},
                                              domain = none⟨model.Type⟩,
                                              body = model.Term{variable = model.Name{"y"}}}}},
                                        model.CaseAlternative{
                                          name = model.Name{"nothing"},
                                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}},
                                  typeScheme = none⟨model.TypeScheme⟩}],
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"g"}},
                                  argument = model.Term{
                                    variable = model.Name{"_hoist_inner_1"}}}}}},
                          typeScheme = none⟨model.TypeScheme⟩}],
                      body = model.Term{
                        variable = model.Name{"inner"}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"outer"}}}}
```

#### lambda after app LHS takes us out of top level

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"a"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"a"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = given model.Term{
                              variable = model.Name{"a"}},
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"y"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"y"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_f_1"}},
                          argument = model.Term{
                            variable = model.Name{"a"}}}}}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case inside case branch is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{variable = model.Name{"x"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"a"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          cases = model.CaseStatement{
                            typeName = model.Name{"Optional"},
                            default = given model.Term{
                                variable = model.Name{"a"}},
                            cases = [
                              model.CaseAlternative{
                                name = model.Name{"just"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"b"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{variable = model.Name{"b"}}}}},
                              model.CaseAlternative{
                                name = model.Name{"nothing"},
                                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{variable = model.Name{"x"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = given model.Term{
                              variable = model.Name{"a"}},
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"b"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"b"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case inside case default branch is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{variable = model.Name{"x"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"a"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{variable = model.Name{"a"}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = given model.Term{
                            variable = model.Name{"y"}},
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"b"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"b"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Optional"},
              default = given model.Term{variable = model.Name{"x"}},
              cases = [
                model.CaseAlternative{
                  name = model.Name{"just"},
                  handler = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{variable = model.Name{"a"}}}}},
                model.CaseAlternative{
                  name = model.Name{"nothing"},
                  handler = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = given model.Term{
                          variable = model.Name{"y"}},
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"b"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"b"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in arg position inside case branch IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Optional"},
                default = given model.Term{variable = model.Name{"x"}},
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"just"},
                    handler = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"a"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          application = model.Application{
                            function = model.Term{
                              variable = model.Name{"g"}},
                            argument = model.Term{
                              cases = model.CaseStatement{
                                typeName = model.Name{"Optional"},
                                default = given model.Term{
                                    variable = model.Name{"a"}},
                                cases = [
                                  model.CaseAlternative{
                                    name = model.Name{"just"},
                                    handler = model.Term{
                                      lambda = model.Lambda{
                                        parameter = model.Name{"b"},
                                        domain = none⟨model.Type⟩,
                                        body = model.Term{variable = model.Name{"b"}}}}},
                                  model.CaseAlternative{
                                    name = model.Name{"nothing"},
                                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}}}}},
                  model.CaseAlternative{
                    name = model.Name{"nothing"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        cases = model.CaseStatement{
                          typeName = model.Name{"Optional"},
                          default = given model.Term{
                              variable = model.Name{"a"}},
                          cases = [
                            model.CaseAlternative{
                              name = model.Name{"just"},
                              handler = model.Term{
                                lambda = model.Lambda{
                                  parameter = model.Name{"b"},
                                  domain = none⟨model.Type⟩,
                                  body = model.Term{variable = model.Name{"b"}}}}},
                            model.CaseAlternative{
                              name = model.Name{"nothing"},
                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = given model.Term{
                      variable = model.Name{"x"}},
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"a"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            application = model.Application{
                              function = model.Term{
                                variable = model.Name{"g"}},
                              argument = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"_hoist_f_1"}},
                                  argument = model.Term{
                                    variable = model.Name{"a"}}}}}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in let body inside applied case default IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"a"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"a"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{
                          let = model.Let{
                            bindings = [
                              model.Binding{
                                name = model.Name{"b"},
                                term = model.Term{
                                  application = model.Application{
                                    function = model.Term{variable = model.Name{"g"}},
                                    argument = model.Term{variable = model.Name{"x"}}}},
                                typeScheme = none⟨model.TypeScheme⟩}],
                            body = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  cases = model.CaseStatement{
                                    typeName = model.Name{"Result"},
                                    default = none⟨model.Term⟩,
                                    cases = [
                                      model.CaseAlternative{
                                        name = model.Name{"ok"},
                                        handler = model.Term{
                                          lambda = model.Lambda{
                                            parameter = model.Name{"y"},
                                            domain = none⟨model.Type⟩,
                                            body = model.Term{variable = model.Name{"y"}}}}},
                                      model.CaseAlternative{
                                        name = model.Name{"err"},
                                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                                argument = model.Term{
                                  variable = model.Name{"b"}}}}}}}]}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"a"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"a"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{
                        let = model.Let{
                          bindings = [
                            model.Binding{
                              name = model.Name{"b"},
                              term = model.Term{
                                application = model.Application{
                                  function = model.Term{variable = model.Name{"g"}},
                                  argument = model.Term{variable = model.Name{"x"}}}},
                              typeScheme = none⟨model.TypeScheme⟩}],
                          body = model.Term{
                            let = model.Let{
                              bindings = [
                                model.Binding{
                                  name = model.Name{"_hoist_b_body_1"},
                                  term = model.Term{
                                    cases = model.CaseStatement{
                                      typeName = model.Name{"Result"},
                                      default = none⟨model.Term⟩,
                                      cases = [
                                        model.CaseAlternative{
                                          name = model.Name{"ok"},
                                          handler = model.Term{
                                            lambda = model.Lambda{
                                              parameter = model.Name{"y"},
                                              domain = none⟨model.Type⟩,
                                              body = model.Term{variable = model.Name{"y"}}}}},
                                        model.CaseAlternative{
                                          name = model.Name{"err"},
                                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                                  typeScheme = none⟨model.TypeScheme⟩}],
                              body = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    variable = model.Name{"_hoist_b_body_1"}},
                                  argument = model.Term{
                                    variable = model.Name{"b"}}}}}}}}}]}},
              argument = model.Term{variable = model.Name{"x"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case in let body inside applied case branch IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"a"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              let = model.Let{
                                bindings = [
                                  model.Binding{
                                    name = model.Name{"b"},
                                    term = model.Term{
                                      application = model.Application{
                                        function = model.Term{variable = model.Name{"h"}},
                                        argument = model.Term{variable = model.Name{"a"}}}},
                                    typeScheme = none⟨model.TypeScheme⟩}],
                                body = model.Term{
                                  application = model.Application{
                                    function = model.Term{
                                      cases = model.CaseStatement{
                                        typeName = model.Name{"Result"},
                                        default = none⟨model.Term⟩,
                                        cases = [
                                          model.CaseAlternative{
                                            name = model.Name{"ok"},
                                            handler = model.Term{
                                              lambda = model.Lambda{
                                                parameter = model.Name{"y"},
                                                domain = none⟨model.Type⟩,
                                                body = model.Term{variable = model.Name{"y"}}}}},
                                          model.CaseAlternative{
                                            name = model.Name{"err"},
                                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                                    argument = model.Term{
                                      variable = model.Name{"b"}}}}}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"a"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{
                            let = model.Let{
                              bindings = [
                                model.Binding{
                                  name = model.Name{"b"},
                                  term = model.Term{
                                    application = model.Application{
                                      function = model.Term{variable = model.Name{"h"}},
                                      argument = model.Term{variable = model.Name{"a"}}}},
                                  typeScheme = none⟨model.TypeScheme⟩}],
                              body = model.Term{
                                let = model.Let{
                                  bindings = [
                                    model.Binding{
                                      name = model.Name{"_hoist_b_body_1"},
                                      term = model.Term{
                                        cases = model.CaseStatement{
                                          typeName = model.Name{"Result"},
                                          default = none⟨model.Term⟩,
                                          cases = [
                                            model.CaseAlternative{
                                              name = model.Name{"ok"},
                                              handler = model.Term{
                                                lambda = model.Lambda{
                                                  parameter = model.Name{"y"},
                                                  domain = none⟨model.Type⟩,
                                                  body = model.Term{variable = model.Name{"y"}}}}},
                                            model.CaseAlternative{
                                              name = model.Name{"err"},
                                              handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                                      typeScheme = none⟨model.TypeScheme⟩}],
                                  body = model.Term{
                                    application = model.Application{
                                      function = model.Term{
                                        variable = model.Name{"_hoist_b_body_1"}},
                                      argument = model.Term{
                                        variable = model.Name{"b"}}}}}}}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              argument = model.Term{variable = model.Name{"x"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case application at top level of binding is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  cases = model.CaseStatement{
                    typeName = model.Name{"Optional"},
                    default = none⟨model.Term⟩,
                    cases = [
                      model.CaseAlternative{
                        name = model.Name{"just"},
                        handler = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{variable = model.Name{"y"}}}}},
                      model.CaseAlternative{
                        name = model.Name{"nothing"},
                        handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                cases = model.CaseStatement{
                  typeName = model.Name{"Optional"},
                  default = none⟨model.Term⟩,
                  cases = [
                    model.CaseAlternative{
                      name = model.Name{"just"},
                      handler = model.Term{
                        lambda = model.Lambda{
                          parameter = model.Name{"y"},
                          domain = none⟨model.Type⟩,
                          body = model.Term{variable = model.Name{"y"}}}}},
                    model.CaseAlternative{
                      name = model.Name{"nothing"},
                      handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
              argument = model.Term{variable = model.Name{"x"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case application in arg position IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{variable = model.Name{"g"}},
                argument = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                    argument = model.Term{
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
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"g"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"_hoist_f_1"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case application inside immediately-applied lambda IS hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"a"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          cases = model.CaseStatement{
                            typeName = model.Name{"Optional"},
                            default = none⟨model.Term⟩,
                            cases = [
                              model.CaseAlternative{
                                name = model.Name{"just"},
                                handler = model.Term{
                                  lambda = model.Lambda{
                                    parameter = model.Name{"y"},
                                    domain = none⟨model.Type⟩,
                                    body = model.Term{variable = model.Name{"y"}}}}},
                              model.CaseAlternative{
                                name = model.Name{"nothing"},
                                handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                        argument = model.Term{
                          variable = model.Name{"a"}}}}}},
                argument = model.Term{variable = model.Name{"x"}}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"f"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"f"},
          term = model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"_hoist_f_1"},
                  term = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"a"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"_hoist_f_1"}},
                          argument = model.Term{
                            variable = model.Name{"a"}}}}}},
                  argument = model.Term{
                    variable = model.Name{"x"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```

#### case application in lambda body is NOT hoisted

```
actual: print.model.term
  (hoisting.hoistCaseStatements
    lexical.emptyGraph
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"f"},
            term = model.Term{
              lambda = model.Lambda{
                parameter = model.Name{"a"},
                domain = none⟨model.Type⟩,
                body = model.Term{
                  application = model.Application{
                    function = model.Term{
                      cases = model.CaseStatement{
                        typeName = model.Name{"Optional"},
                        default = none⟨model.Term⟩,
                        cases = [
                          model.CaseAlternative{
                            name = model.Name{"just"},
                            handler = model.Term{
                              lambda = model.Lambda{
                                parameter = model.Name{"y"},
                                domain = none⟨model.Type⟩,
                                body = model.Term{variable = model.Name{"y"}}}}},
                          model.CaseAlternative{
                            name = model.Name{"nothing"},
                            handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                    argument = model.Term{
                      variable = model.Name{"a"}}}}}},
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
              parameter = model.Name{"a"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                application = model.Application{
                  function = model.Term{
                    cases = model.CaseStatement{
                      typeName = model.Name{"Optional"},
                      default = none⟨model.Term⟩,
                      cases = [
                        model.CaseAlternative{
                          name = model.Name{"just"},
                          handler = model.Term{
                            lambda = model.Lambda{
                              parameter = model.Name{"y"},
                              domain = none⟨model.Type⟩,
                              body = model.Term{variable = model.Name{"y"}}}}},
                        model.CaseAlternative{
                          name = model.Name{"nothing"},
                          handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 0:int32}}}}]}},
                  argument = model.Term{
                    variable = model.Name{"a"}}}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"f"}}}}
```
