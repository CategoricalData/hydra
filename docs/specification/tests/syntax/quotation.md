<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / quotation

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

### quotation

#### quoted variable

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term x")
expected: print.model.term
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
                string = "x"}}}}}}}
```

#### quoted names are verbatim

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term hydra.core.model.Term")
expected: print.model.term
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
                string = "hydra.core.model.Term"}}}}}}}
```

#### quoted application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term (f x)")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"application"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Application"},
            fields = [
              model.Field{
                name = model.Name{"function"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "f"}}}}}}}},
              model.Field{
                name = model.Name{"argument"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "x"}}}}}}}}]}}}}}
```

#### a quote takes a postfix-level argument, like 'left'

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term f x")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        inject = model.Injection{
          typeName = model.Name{"hydra.core.model.Term"},
          field = model.Field{
            name = model.Name{"variable"},
            term = model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"hydra.core.model.Name"},
                body = model.Term{
                  literal = model.Literal{
                    string = "f"}}}}}}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

#### unquoted name in term position

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term (f $x)")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"application"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Application"},
            fields = [
              model.Field{
                name = model.Name{"function"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "f"}}}}}}}},
              model.Field{name = model.Name{"argument"}, term = model.Term{variable = model.Name{"x"}}}]}}}}}
```

#### unquoted parenthesized term in term position

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term (f $(g y))")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"application"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Application"},
            fields = [
              model.Field{
                name = model.Name{"function"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "f"}}}}}}}},
              model.Field{
                name = model.Name{"argument"},
                term = model.Term{
                  application = model.Application{
                    function = model.Term{variable = model.Name{"g"}},
                    argument = model.Term{variable = model.Name{"y"}}}}}]}}}}}
```

#### unquotes in binder (Name) and body (Term) positions

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term (λ$n.$b)")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"lambda"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Lambda"},
            fields = [
              model.Field{name = model.Name{"parameter"}, term = model.Term{variable = model.Name{"n"}}},
              model.Field{name = model.Name{"domain"}, term = model.Term{optional = none⟨model.Term⟩}},
              model.Field{name = model.Name{"body"}, term = model.Term{variable = model.Name{"b"}}}]}}}}}
```

#### a lambda may follow 'quote term' without parentheses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term λ$n.f $b")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"lambda"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Lambda"},
            fields = [
              model.Field{name = model.Name{"parameter"}, term = model.Term{variable = model.Name{"n"}}},
              model.Field{name = model.Name{"domain"}, term = model.Term{optional = none⟨model.Term⟩}},
              model.Field{
                name = model.Name{"body"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"application"},
                      term = model.Term{
                        record = model.Record{
                          typeName = model.Name{"hydra.core.model.Application"},
                          fields = [
                            model.Field{
                              name = model.Name{"function"},
                              term = model.Term{
                                inject = model.Injection{
                                  typeName = model.Name{"hydra.core.model.Term"},
                                  field = model.Field{
                                    name = model.Name{"variable"},
                                    term = model.Term{
                                      wrap = model.WrappedTerm{
                                        typeName = model.Name{"hydra.core.model.Name"},
                                        body = model.Term{
                                          literal = model.Literal{
                                            string = "f"}}}}}}}},
                            model.Field{name = model.Name{"argument"}, term = model.Term{variable = model.Name{"b"}}}]}}}}}}]}}}}}
```

#### unquote in type position inside a term quote

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term f⟨$t⟩")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"typeApplication"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.TypeApplicationTerm"},
            fields = [
              model.Field{
                name = model.Name{"body"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "f"}}}}}}}},
              model.Field{name = model.Name{"type"}, term = model.Term{variable = model.Name{"t"}}}]}}}}}
```

#### quoted record, with no parentheses

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term Person{name = $n}")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"record"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Record"},
            fields = [
              model.Field{
                name = model.Name{"typeName"},
                term = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "Person"}}}}},
              model.Field{
                name = model.Name{"fields"},
                term = model.Term{
                  list = [
                    model.Term{
                      record = model.Record{
                        typeName = model.Name{"hydra.core.model.Field"},
                        fields = [
                          model.Field{
                            name = model.Name{"name"},
                            term = model.Term{
                              wrap = model.WrappedTerm{
                                typeName = model.Name{"hydra.core.model.Name"},
                                body = model.Term{literal = model.Literal{string = "name"}}}}},
                          model.Field{name = model.Name{"term"}, term = model.Term{variable = model.Name{"n"}}}]}}]}}]}}}}}
```

#### quote inside an unquote

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote term (f $(quote term g))")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Term"},
      field = model.Field{
        name = model.Name{"application"},
        term = model.Term{
          record = model.Record{
            typeName = model.Name{"hydra.core.model.Application"},
            fields = [
              model.Field{
                name = model.Name{"function"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "f"}}}}}}}},
              model.Field{
                name = model.Name{"argument"},
                term = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"hydra.core.model.Term"},
                    field = model.Field{
                      name = model.Name{"variable"},
                      term = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "g"}}}}}}}}]}}}}}
```

#### quoted type

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote type hydra.core.model.Term")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Type"},
      field = model.Field{
        name = model.Name{"variable"},
        term = model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"hydra.core.model.Name"},
            body = model.Term{
              literal = model.Literal{
                string = "hydra.core.model.Term"}}}}}}}
```

#### unquote in a quoted type

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quote type (list $t)")
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"hydra.core.model.Type"},
      field = model.Field{
        name = model.Name{"list"},
        term = model.Term{variable = model.Name{"t"}}}}}
```

#### a name merely starting with 'quote' is a variable

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "quoted")
expected: print.model.term model.Term{variable = model.Name{"quoted"}}
```

#### an unquote outside any quote is an error

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f $(g x)")
expected: "unquote outside a quote: $(g x)"
```

#### a projection chain inside a quote is an error

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. optionals.withDefault⟨string⟩ "" (lists.last⟨string⟩ (strings.splitOn ": " e)))
  (λt:model.Term. print.model.term t)
  (core.parseTerm "quote term T/f1/f2")
expected: "a projection chain cannot be quoted (T/f1/f2), so write each step as its own projection"
```
