<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.strip

Generated from the kernel test module `hydra.core.test.strip` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/strip.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.maps as maps
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.strip as strip
import hydra.core.testing as testing
```

## strip

### deannotateTerm

#### unannotated literal unchanged

```
actual: print.model.term
  (strip.deannotateTerm model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### unannotated variable unchanged

```
actual: print.model.term (strip.deannotateTerm model.Term{variable = model.Name{"x"}})
expected: print.model.term model.Term{variable = model.Name{"x"}}
```

#### unannotated lambda unchanged

```
actual: print.model.term
  (strip.deannotateTerm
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

#### single annotation stripped

```
actual: print.model.term
  (strip.deannotateTerm
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          literal = model.Literal{
            integer = model.IntegerValue{
              int32 = 42:int32}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### nested annotations stripped

```
actual: print.model.term
  (strip.deannotateTerm
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 42:int32}}},
            annotation = model.Term{
              map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
                  (λn:model.Name. model.Term{
                      variable = n})
                  map{}⟨model.Name⟩⟨model.Term⟩}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 42:int32}}}
```

#### annotated lambda stripped

```
actual: print.model.term
  (strip.deannotateTerm
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          lambda = model.Lambda{
            parameter = model.Name{"x"},
            domain = none⟨model.Type⟩,
            body = model.Term{
              variable = model.Name{"x"}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"x"},
      domain = none⟨model.Type⟩,
      body = model.Term{variable = model.Name{"x"}}}}
```

#### annotated application stripped

```
actual: print.model.term
  (strip.deannotateTerm
    model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"f"}},
            argument = model.Term{
              variable = model.Name{"x"}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{variable = model.Name{"x"}}}}
```

### deannotateType

#### unannotated primitive type unchanged

```
actual: print.model.type (strip.deannotateType model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### unannotated string type unchanged

```
actual: print.model.type (strip.deannotateType model.Type{literal = model.LiteralType{`string`}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### unannotated function type unchanged

```
actual: print.model.type
  (strip.deannotateType
    model.Type{
      function = model.FunctionType{
        domain = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        codomain = model.Type{literal = model.LiteralType{`string`}}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```

#### single annotation stripped

```
actual: print.model.type
  (strip.deannotateType
    model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}
```

#### nested annotations stripped

```
actual: print.model.type
  (strip.deannotateType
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
                  map{}⟨model.Name⟩⟨model.Term⟩}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{literal = model.LiteralType{`string`}}
```

#### annotated list type stripped

```
actual: print.model.type
  (strip.deannotateType
    model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type model.Type{list = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}}}
```

#### annotated function type stripped

```
actual: print.model.type
  (strip.deannotateType
    model.Type{
      annotated = model.AnnotatedType{
        body = model.Type{
          function = model.FunctionType{
            domain = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            codomain = model.Type{
              literal = model.LiteralType{
                `string`}}}},
        annotation = model.Term{
          map = maps.mapKeys⟨model.Name⟩⟨model.Term⟩⟨model.Term⟩
              (λn:model.Name. model.Term{variable = n})
              map{}⟨model.Name⟩⟨model.Term⟩}}})
expected: print.model.type
  model.Type{
    function = model.FunctionType{
      domain = model.Type{
        literal = model.LiteralType{
          integer = model.IntegerType{
            `int32`}}},
      codomain = model.Type{literal = model.LiteralType{`string`}}}}
```
