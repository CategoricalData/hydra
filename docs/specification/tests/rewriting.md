<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.rewriting

Generated from the kernel test module `hydra.core.test.rewriting` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/rewriting.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.coders as coders
import hydra.core.lib.equality as equality
import hydra.core.lib.lists as lists
import hydra.core.lib.logic as logic
import hydra.core.lib.maps as maps
import hydra.core.lib.math as math
import hydra.core.lib.pairs as pairs
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.rewriting as rewriting
import hydra.core.testing as testing
```

## rewriting

### foldOverTerm

#### collect labels from single node - pre-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨model.Literal⟩⟨model.Term⟩
        (λlit:model.Literal. model.Term{literal = lit})
        (rewriting.foldOverTerm⟨list model.Literal⟩
          coders.TraversalOrder{pre}
          (λacc:list model.Literal, `term`:model.Term. lists.concat⟨model.Literal⟩
              [
                acc,
                case model.Term `term` {
                  pair = λp:(model.Term, model.Term). case model.Term (pairs.first⟨model.Term⟩⟨model.Term⟩ p) {literal = λlit:model.Literal. [lit], _ = []⟨model.Literal⟩},
                  _ = []⟨model.Literal⟩}])
          []⟨model.Literal⟩
          model.Term{
            pair = (model.Term{literal = model.Literal{string = "a"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "a"}}]}
```

#### collect labels from tree - pre-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨model.Literal⟩⟨model.Term⟩
        (λlit:model.Literal. model.Term{literal = lit})
        (rewriting.foldOverTerm⟨list model.Literal⟩
          coders.TraversalOrder{pre}
          (λacc:list model.Literal, `term`:model.Term. lists.concat⟨model.Literal⟩
              [
                acc,
                case model.Term `term` {
                  pair = λp:(model.Term, model.Term). case model.Term (pairs.first⟨model.Term⟩⟨model.Term⟩ p) {literal = λlit:model.Literal. [lit], _ = []⟨model.Literal⟩},
                  _ = []⟨model.Literal⟩}])
          []⟨model.Literal⟩
          model.Term{
            pair = (
                model.Term{literal = model.Literal{string = "a"}},
                model.Term{
                  list = [
                    model.Term{
                      pair = (model.Term{literal = model.Literal{string = "b"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
                    model.Term{
                      pair = (
                          model.Term{literal = model.Literal{string = "c"}},
                          model.Term{
                            list = [
                              model.Term{
                                pair = (model.Term{literal = model.Literal{string = "d"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}]})⟨model.Term⟩⟨model.Term⟩}]})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "a"}},
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "c"}},
      model.Term{literal = model.Literal{string = "d"}}]}
```

#### collect labels from single node - post-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨model.Literal⟩⟨model.Term⟩
        (λlit:model.Literal. model.Term{literal = lit})
        (rewriting.foldOverTerm⟨list model.Literal⟩
          coders.TraversalOrder{post}
          (λacc:list model.Literal, `term`:model.Term. lists.concat⟨model.Literal⟩
              [
                acc,
                case model.Term `term` {
                  pair = λp:(model.Term, model.Term). case model.Term (pairs.first⟨model.Term⟩⟨model.Term⟩ p) {literal = λlit:model.Literal. [lit], _ = []⟨model.Literal⟩},
                  _ = []⟨model.Literal⟩}])
          []⟨model.Literal⟩
          model.Term{
            pair = (model.Term{literal = model.Literal{string = "a"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term model.Term{list = [model.Term{literal = model.Literal{string = "a"}}]}
```

#### collect labels from tree - post-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨model.Literal⟩⟨model.Term⟩
        (λlit:model.Literal. model.Term{literal = lit})
        (rewriting.foldOverTerm⟨list model.Literal⟩
          coders.TraversalOrder{post}
          (λacc:list model.Literal, `term`:model.Term. lists.concat⟨model.Literal⟩
              [
                acc,
                case model.Term `term` {
                  pair = λp:(model.Term, model.Term). case model.Term (pairs.first⟨model.Term⟩⟨model.Term⟩ p) {literal = λlit:model.Literal. [lit], _ = []⟨model.Literal⟩},
                  _ = []⟨model.Literal⟩}])
          []⟨model.Literal⟩
          model.Term{
            pair = (
                model.Term{literal = model.Literal{string = "a"}},
                model.Term{
                  list = [
                    model.Term{
                      pair = (model.Term{literal = model.Literal{string = "b"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩},
                    model.Term{
                      pair = (
                          model.Term{literal = model.Literal{string = "c"}},
                          model.Term{
                            list = [
                              model.Term{
                                pair = (model.Term{literal = model.Literal{string = "d"}}, model.Term{list = []⟨model.Term⟩})⟨model.Term⟩⟨model.Term⟩}]})⟨model.Term⟩⟨model.Term⟩}]})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "b"}},
      model.Term{literal = model.Literal{string = "d"}},
      model.Term{literal = model.Literal{string = "c"}},
      model.Term{literal = model.Literal{string = "a"}}]}
```

#### sum int32 literals

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              list = [
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}},
                model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          variable = model.Name{"x"}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 10:int32}}}}}]}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 52:int32}}}
```

#### collect list lengths - pre-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨int32⟩⟨model.Term⟩
        (λn:int32. model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = n}}})
        (rewriting.foldOverTerm⟨list int32⟩
          coders.TraversalOrder{pre}
          (λacc:list int32, `term`:model.Term. lists.concat⟨int32⟩
              [acc, case model.Term `term` {list = λelems:list model.Term. [lists.length⟨model.Term⟩ elems], _ = []⟨int32⟩}])
          []⟨int32⟩
          model.Term{
            list = [
              model.Term{
                list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "bar"}}]},
              model.Term{
                application = model.Application{
                  function = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        variable = model.Name{"x"}}}},
                  argument = model.Term{
                    list = [model.Term{literal = model.Literal{string = "quux"}}]}}}]})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### collect list lengths - post-order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨int32⟩⟨model.Term⟩
        (λn:int32. model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = n}}})
        (rewriting.foldOverTerm⟨list int32⟩
          coders.TraversalOrder{post}
          (λacc:list int32, `term`:model.Term. lists.concat⟨int32⟩
              [acc, case model.Term `term` {list = λelems:list model.Term. [lists.length⟨model.Term⟩ elems], _ = []⟨int32⟩}])
          []⟨int32⟩
          model.Term{
            list = [
              model.Term{
                list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "bar"}}]},
              model.Term{
                application = model.Application{
                  function = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        variable = model.Name{"x"}}}},
                  argument = model.Term{
                    list = [model.Term{literal = model.Literal{string = "quux"}}]}}}]})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

### rewriteType

#### String type in left side of either is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{literal = model.LiteralType{`string`}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### String type in right side of either is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        right = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### String types in both sides of either are replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{literal = model.LiteralType{`string`}},
        right = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### String type in nested either (left of left) is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{
          either = model.EitherType{
            left = model.Type{
              literal = model.LiteralType{
                `string`}},
            right = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}}}},
        right = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int64`}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      right = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int64`}}}}}
```

#### String type in nested either (right of right) is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int64`}}},
        right = model.Type{
          either = model.EitherType{
            left = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            right = model.Type{
              literal = model.LiteralType{
                `string`}}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int64`}}},
      right = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}}}
```

#### String types in complex nested either are all replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      either = model.EitherType{
        left = model.Type{
          either = model.EitherType{
            left = model.Type{
              literal = model.LiteralType{
                `string`}},
            right = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        right = model.Type{
          either = model.EitherType{
            left = model.Type{
              literal = model.LiteralType{
                `string`}},
            right = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int64`}}}}}}})
expected: print.model.type
  model.Type{
    either = model.EitherType{
      left = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}},
      right = model.Type{
        either = model.EitherType{
          left = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int64`}}}}}}}
```

#### String in list type is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{list = model.Type{literal = model.LiteralType{`string`}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### String in function domain is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      function = model.FunctionType{
        domain = model.Type{literal = model.LiteralType{`string`}},
        codomain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int64`}}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int64`}}}}}
```

#### String in function codomain is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int64`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int64`}}},
      codomain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}}}}
```

#### String in optional type is replaced

```
actual: print.model.type
  (rewriting.rewriteType
    (λrecurse:model.Type → model.Type, typ:model.Type. logic.ifElse⟨model.Type⟩
        (equality.equal⟨model.Type⟩
          typ
          model.Type{literal = model.LiteralType{`string`}})
        model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}}
        (recurse typ))
    model.Type{optional = model.Type{literal = model.LiteralType{`string`}}})
expected: print.model.type model.Type{optional = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

### rewriteTerm

#### string literal foo replaced with bar

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{literal = model.Literal{string = "foo"}})
expected: print.model.term model.Term{literal = model.Literal{string = "bar"}}
```

#### string in variable not changed

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{variable = model.Name{"x"}}
```

#### string in list

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      list = [model.Term{literal = model.Literal{string = "foo"}}, model.Term{literal = model.Literal{string = "baz"}}]})
expected: print.model.term
  model.Term{
    list = [model.Term{literal = model.Literal{string = "bar"}}, model.Term{literal = model.Literal{string = "baz"}}]}
```

#### multiple strings in list

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      list = [
        model.Term{literal = model.Literal{string = "foo"}},
        model.Term{literal = model.Literal{string = "foo"}},
        model.Term{literal = model.Literal{string = "baz"}}]})
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{string = "bar"}},
      model.Term{literal = model.Literal{string = "bar"}},
      model.Term{literal = model.Literal{string = "baz"}}]}
```

#### string in optional (just)

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{optional = given model.Term{literal = model.Literal{string = "foo"}}})
expected: print.model.term model.Term{optional = given model.Term{literal = model.Literal{string = "bar"}}}
```

#### string in function application

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"print"}},
        argument = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"print"}},
      argument = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in lambda body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      lambda = model.Lambda{
        parameter = model.Name{"x"},
        domain = none⟨model.Type⟩,
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in nested applications

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"f"}},
        argument = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"g"}},
            argument = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"g"}},
          argument = model.Term{
            literal = model.Literal{
              string = "bar"}}}}}}
```

#### string in record field

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      record = model.Record{
        typeName = model.Name{"Person"},
        fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "foo"}}}]}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Person"},
      fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "bar"}}}]}}
```

#### strings in multiple record fields

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      record = model.Record{
        typeName = model.Name{"Data"},
        fields = [
          model.Field{name = model.Name{"a"}, term = model.Term{literal = model.Literal{string = "foo"}}},
          model.Field{name = model.Name{"b"}, term = model.Term{literal = model.Literal{string = "baz"}}},
          model.Field{name = model.Name{"c"}, term = model.Term{literal = model.Literal{string = "foo"}}}]}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"Data"},
      fields = [
        model.Field{name = model.Name{"a"}, term = model.Term{literal = model.Literal{string = "bar"}}},
        model.Field{name = model.Name{"b"}, term = model.Term{literal = model.Literal{string = "baz"}}},
        model.Field{name = model.Name{"c"}, term = model.Term{literal = model.Literal{string = "bar"}}}]}}
```

#### string in pair

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      pair = (
          model.Term{literal = model.Literal{string = "foo"}},
          model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩})
expected: print.model.term
  model.Term{
    pair = (
        model.Term{literal = model.Literal{string = "bar"}},
        model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})⟨model.Term⟩⟨model.Term⟩}
```

#### string in let binding value

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{string = "bar"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### string in let body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in first case branch

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      cases = model.CaseStatement{
        typeName = model.Name{"Result"},
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "foo"}}},
          model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}})
expected: print.model.term
  model.Term{
    cases = model.CaseStatement{
      typeName = model.Name{"Result"},
      default = none⟨model.Term⟩,
      cases = [
        model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "bar"}}},
        model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}}
```

#### string in second case branch

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      cases = model.CaseStatement{
        typeName = model.Name{"Result"},
        default = none⟨model.Term⟩,
        cases = [
          model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "baz"}}},
          model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "foo"}}}]}})
expected: print.model.term
  model.Term{
    cases = model.CaseStatement{
      typeName = model.Name{"Result"},
      default = none⟨model.Term⟩,
      cases = [
        model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "baz"}}},
        model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "bar"}}}]}}
```

#### string in default branch

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      cases = model.CaseStatement{
        typeName = model.Name{"Result"},
        default = given model.Term{literal = model.Literal{string = "foo"}},
        cases = [
          model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "baz"}}},
          model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}})
expected: print.model.term
  model.Term{
    cases = model.CaseStatement{
      typeName = model.Name{"Result"},
      default = given model.Term{literal = model.Literal{string = "bar"}},
      cases = [
        model.CaseAlternative{name = model.Name{"success"}, handler = model.Term{literal = model.Literal{string = "baz"}}},
        model.CaseAlternative{name = model.Name{"error"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}}
```

#### string deeply nested in record in list in application

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      application = model.Application{
        function = model.Term{variable = model.Name{"process"}},
        argument = model.Term{
          list = [
            model.Term{
              record = model.Record{
                typeName = model.Name{"Item"},
                fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "foo"}}}]}}]}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"process"}},
      argument = model.Term{
        list = [
          model.Term{
            record = model.Record{
              typeName = model.Name{"Item"},
              fields = [model.Field{name = model.Name{"value"}, term = model.Term{literal = model.Literal{string = "bar"}}}]}}]}}}
```

#### string in union inject value

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      inject = model.Injection{
        typeName = model.Name{"Result"},
        field = model.Field{
          name = model.Name{"success"},
          term = model.Term{literal = model.Literal{string = "foo"}}}}})
expected: print.model.term
  model.Term{
    inject = model.Injection{
      typeName = model.Name{"Result"},
      field = model.Field{
        name = model.Name{"success"},
        term = model.Term{literal = model.Literal{string = "bar"}}}}}
```

#### string in wrapped term

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      wrap = model.WrappedTerm{
        typeName = model.Name{"Email"},
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"Email"},
      body = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in annotated term body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{literal = model.Literal{string = "foo"}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{literal = model.Literal{string = "bar"}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            map{}⟨model.Name⟩⟨model.Term⟩}}}
```

#### string in first of multiple let bindings

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "baz"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"x"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{string = "bar"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{string = "baz"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"x"}}}}
```

#### string in second of multiple let bindings

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{string = "baz"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"y"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{string = "baz"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{string = "bar"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"y"}}}}
```

#### string in all let bindings and body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"x"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩},
          model.Binding{
            name = model.Name{"y"},
            term = model.Term{literal = model.Literal{string = "foo"}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{literal = model.Literal{string = "bar"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{literal = model.Literal{string = "bar"}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in set

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      set = set{
        model.Term{literal = model.Literal{string = "baz"}},
        model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    set = set{
      model.Term{literal = model.Literal{string = "bar"}},
      model.Term{literal = model.Literal{string = "baz"}}}}
```

#### string in type lambda body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      typeLambda = model.TypeLambda{
        parameter = model.Name{"a"},
        body = model.Term{literal = model.Literal{string = "foo"}}}})
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{literal = model.Literal{string = "bar"}}}}
```

#### string in type application body

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      typeApplication = model.TypeApplicationTerm{
        body = model.Term{literal = model.Literal{string = "foo"}},
        type = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.term
  model.Term{
    typeApplication = model.TypeApplicationTerm{
      body = model.Term{literal = model.Literal{string = "bar"}},
      type = model.Type{literal = model.LiteralType{`string`}}}}
```

#### string in nested type lambdas

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      typeLambda = model.TypeLambda{
        parameter = model.Name{"a"},
        body = model.Term{
          typeLambda = model.TypeLambda{
            parameter = model.Name{"b"},
            body = model.Term{
              literal = model.Literal{
                string = "foo"}}}}}})
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"b"},
          body = model.Term{
            literal = model.Literal{
              string = "bar"}}}}}}
```

#### string in case branch within let binding

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      let = model.Let{
        bindings = [
          model.Binding{
            name = model.Name{"handler"},
            term = model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Result"},
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{literal = model.Literal{string = "foo"}}},
                  model.CaseAlternative{name = model.Name{"err"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}},
            typeScheme = none⟨model.TypeScheme⟩}],
        body = model.Term{variable = model.Name{"handler"}}}})
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"handler"},
          term = model.Term{
            cases = model.CaseStatement{
              typeName = model.Name{"Result"},
              default = none⟨model.Term⟩,
              cases = [
                model.CaseAlternative{name = model.Name{"ok"}, handler = model.Term{literal = model.Literal{string = "bar"}}},
                model.CaseAlternative{name = model.Name{"err"}, handler = model.Term{literal = model.Literal{string = "baz"}}}]}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"handler"}}}}
```

#### string in annotated wrapped record field

```
actual: print.model.term
  (rewriting.rewriteTerm
    (λrecurse:model.Term → model.Term, `term`:model.Term. logic.ifElse⟨model.Term⟩
        (equality.equal⟨model.Term⟩
          `term`
          model.Term{literal = model.Literal{string = "foo"}})
        model.Term{literal = model.Literal{string = "bar"}}
        (recurse `term`))
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          wrap = model.WrappedTerm{
            typeName = model.Name{"User"},
            body = model.Term{
              record = model.Record{
                typeName = model.Name{"UserData"},
                fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "foo"}}}]}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    annotated = model.AnnotatedTerm{
      body = model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"User"},
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"UserData"},
              fields = [model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "bar"}}}]}}}},
      annotation = model.Term{
        map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
            (λn:model.Name. model.Term{variable = n})
            map{}⟨model.Name⟩⟨model.Term⟩}}}
```

### rewriteAndFoldTermWithPath

#### path tracking through application - sum literals

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              application = model.Application{
                function = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"x"}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### path tracking through nested applications

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              application = model.Application{
                function = model.Term{
                  application = model.Application{
                    function = model.Term{
                      lambda = model.Lambda{
                        parameter = model.Name{"x"},
                        domain = none⟨model.Type⟩,
                        body = model.Term{
                          lambda = model.Lambda{
                            parameter = model.Name{"y"},
                            domain = none⟨model.Type⟩,
                            body = model.Term{
                              list = [model.Term{variable = model.Name{"x"}}, model.Term{variable = model.Name{"y"}}]}}}}},
                    argument = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}},
                argument = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 2:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### path tracking through let bindings

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              let = model.Let{
                bindings = [
                  model.Binding{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  list = [
                    model.Term{variable = model.Name{"x"}},
                    model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 32:int32}}}]}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### path tracking through record fields

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              record = model.Record{
                typeName = model.Name{"Point"},
                fields = [
                  model.Field{
                    name = model.Name{"x"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 10:int32}}}},
                  model.Field{
                    name = model.Name{"y"},
                    term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 20:int32}}}}]}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 30:int32}}}
```

#### path tracking through case branches

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              cases = model.CaseStatement{
                typeName = model.Name{"Result"},
                default = none⟨model.Term⟩,
                cases = [
                  model.CaseAlternative{
                    name = model.Name{"ok"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}},
                  model.CaseAlternative{
                    name = model.Name{"err"},
                    handler = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}]}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}
```

#### path tracking through pair

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              pair = (
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 5:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 7:int32}}})⟨model.Term⟩⟨model.Term⟩}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 12:int32}}}
```

#### path tracking through optional

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              optional = given model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 42:int32}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### path tracking through wrapped term

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              wrap = model.WrappedTerm{
                typeName = model.Name{"Age"},
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 25:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 25:int32}}}
```

#### path tracking through type lambda

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              typeLambda = model.TypeLambda{
                parameter = model.Name{"a"},
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 100:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 100:int32}}}
```

#### path tracking through type application

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              typeApplication = model.TypeApplicationTerm{
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 50:int32}}},
                type = model.Type{
                  literal = model.LiteralType{
                    `string`}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 50:int32}}}
```

#### path tracking through set elements

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
            model.Term{
              set = set{
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 6:int32}}}
```

#### deep nesting - application in lambda in let

```
actual: print.model.term
  model.Term{
    literal = model.Literal{
      integer = model.IntegerValue{
        int32 = rewriting.foldOverTerm⟨int32⟩
            coders.TraversalOrder{pre}
            (λacc:int32, `term`:model.Term. math.add⟨int32⟩
                acc
                (case model.Term `term` {
                  literal = λlit:model.Literal. case model.Literal lit {
                        integer = λintVal:model.IntegerValue. case model.IntegerValue intVal {
                              int32 = λn:int32. n,
                              _ = 0:int32},
                        _ = 0:int32},
                  _ = 0:int32}))
            0:int32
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
                              variable = model.Name{"x"}},
                            argument = model.Term{
                              literal = model.Literal{
                                integer = model.IntegerValue{
                                  int32 = 5:int32}}}}}}},
                    typeScheme = none⟨model.TypeScheme⟩}],
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 10:int32}}}}}}}}
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 15:int32}}}
```

#### collect list lengths in nested structure

```
actual: print.model.term
  model.Term{
    list = lists.map⟨int32⟩⟨model.Term⟩
        (λn:int32. model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = n}}})
        (rewriting.foldOverTerm⟨list int32⟩
          coders.TraversalOrder{pre}
          (λacc:list int32, `term`:model.Term. lists.concat⟨int32⟩
              [acc, case model.Term `term` {list = λelems:list model.Term. [lists.length⟨model.Term⟩ elems], _ = []⟨int32⟩}])
          []⟨int32⟩
          model.Term{
            list = [
              model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]},
              model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}]})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### collect list lengths in let body

```
actual: print.model.term
  model.Term{
    list = lists.map⟨int32⟩⟨model.Term⟩
        (λn:int32. model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = n}}})
        (rewriting.foldOverTerm⟨list int32⟩
          coders.TraversalOrder{pre}
          (λacc:list int32, `term`:model.Term. lists.concat⟨int32⟩
              [acc, case model.Term `term` {list = λelems:list model.Term. [lists.length⟨model.Term⟩ elems], _ = []⟨int32⟩}])
          []⟨int32⟩
          model.Term{
            let = model.Let{
              bindings = [
                model.Binding{
                  name = model.Name{"xs"},
                  term = model.Term{
                    list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]},
                  typeScheme = none⟨model.TypeScheme⟩}],
              body = model.Term{
                list = [
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
                  model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}}})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

### subtermsWithSteps

#### either left child is found

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            either = (left model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}]}
```

#### either right child is found

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            either = (right model.Term{
                literal = model.Literal{
                  integer = model.IntegerValue{
                    int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term
  model.Term{list = [model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

#### pair children are found in order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            pair = (
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
                model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}]}
```

#### list elements are found in order

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            list = [
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### set elements are all found

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            set = set{
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
              model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}}})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}},
      model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 3:int32}}}]}
```

#### map entries are all found as pairs

```
actual: print.model.term
  model.Term{
    list = lists.map⟨(hydra.core.paths.SubtermStep, model.Term)⟩⟨model.Term⟩
        (λst:(hydra.core.paths.SubtermStep, model.Term). pairs.second⟨hydra.core.paths.SubtermStep⟩⟨model.Term⟩
            st)
        (rewriting.subtermsWithSteps
          model.Term{
            map = map{
              model.Term{literal = model.Literal{string = "a"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}},
              model.Term{literal = model.Literal{string = "b"}} = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}}}})}
expected: print.model.term
  model.Term{
    list = [
      model.Term{
        pair = (
            model.Term{literal = model.Literal{string = "a"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}})⟨model.Term⟩⟨model.Term⟩},
      model.Term{
        pair = (
            model.Term{literal = model.Literal{string = "b"}},
            model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 2:int32}}})⟨model.Term⟩⟨model.Term⟩}]}
```

### subtypesWithSteps

#### either children are found in order

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps
      model.Type{
        either = model.EitherType{
          left = model.Type{literal = model.LiteralType{`string`}},
          right = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}))
expected: "string/int32"
```

#### pair children are found in order

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps
      model.Type{
        pair = model.PairType{
          first = model.Type{literal = model.LiteralType{`string`}},
          second = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}))
expected: "string/int32"
```

#### function domain and codomain are found in order

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps
      model.Type{
        function = model.FunctionType{
          domain = model.Type{literal = model.LiteralType{`string`}},
          codomain = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}}}))
expected: "string/int32"
```

#### map keys and values are found in order

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps
      model.Type{
        map = model.MapType{
          keys = model.Type{literal = model.LiteralType{`string`}},
          values = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}}))
expected: "string/int32"
```

#### list element is found

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps model.Type{list = model.Type{literal = model.LiteralType{`string`}}}))
expected: "string"
```

#### optional element is found

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}))
expected: "string"
```

#### leaf types have no children

```
actual: strings.join
  "/"
  (lists.map⟨(hydra.core.paths.SubtypeStep, model.Type)⟩⟨string⟩
    (λst:(hydra.core.paths.SubtypeStep, model.Type). print.model.type
        (pairs.second⟨hydra.core.paths.SubtypeStep⟩⟨model.Type⟩ st))
    (rewriting.subtypesWithSteps model.Type{literal = model.LiteralType{`string`}}))
expected: ""
```
