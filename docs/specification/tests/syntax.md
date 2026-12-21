<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax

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

## textual syntax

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

### comment preservation

#### a '#' comment before a term definition's body round-trips

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.term\n\nterm greeting =\n  # Say hello to the given name\n  \"Hello\"")
expected: "# hydra-syntax: 2\nmodule test.comment.term\n\nterm greeting =\n  # Say hello to the given name\n  \"Hello\""
```

#### a '#' comment before a type definition's body round-trips

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.type\n\ntype Age =\n  # A person's age in whole years, never negative\n  int32")
expected: "# hydra-syntax: 2\nmodule test.comment.type\n\ntype Age =\n  # A person's age in whole years, never negative\n  int32"
```

#### a '#' comment before a let body round-trips

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    # Return the bound value unchanged\n    x")
expected: "# hydra-syntax: 2\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    # Return the bound value unchanged\n    x"
```

#### a '#' comment before a lambda body round-trips

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.lambda\n\nterm double = λx.\n  # Return the parameter unchanged\n  x")
expected: "# hydra-syntax: 2\nmodule test.comment.lambda\n\nterm double = λx.\n  # Return the parameter unchanged\n  x"
```

#### a '#' comment before a case alternative's body round-trips

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    # The boolean true case\n    \"yes\",\n  false = \"no\"}")
expected: "# hydra-syntax: 2\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    # The boolean true case\n    \"yes\",\n  false = \"no\"}"
```

#### a '##' doc comment and a leading '#' body comment coexist

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule
    "# hydra-syntax: 2\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  # Returns a greeting string\n  \"Hello\"")
expected: "# hydra-syntax: 2\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  # Returns a greeting string\n  \"Hello\""
```

#### a definition with no '#' comment round-trips unchanged

```
actual: eithers.either⟨string⟩⟨string⟩⟨string⟩
  (λe:string. e)
  (λs:string. s)
  (print.packaging.reformatModule "# hydra-syntax: 2\nmodule test.comment.none\n\nterm identity = λx. x")
expected: "# hydra-syntax: 2\nmodule test.comment.none\n\nterm identity = λx. x"
```

### fixture corpus round-trips

#### corpus: testDataArthur (nominal record)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term testTerms.testDataArthur))
expected: print.model.term testTerms.testDataArthur
```

#### corpus: testTypePerson (record)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypePerson))
expected: print.model.type testTypes.testTypePerson
```

#### corpus: testTypeUnionMonomorphic (monomorphic union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionMonomorphic))
expected: print.model.type testTypes.testTypeUnionMonomorphic
```

#### corpus: testTypeLatLonPoly (polymorphic record, single forall)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeLatLonPoly))
expected: print.model.type testTypes.testTypeLatLonPoly
```

#### corpus: testTypeTriple (triple forall)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeTriple))
expected: print.model.type testTypes.testTypeTriple
```

#### corpus: testTypeList (self-recursive polymorphic record)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeList))
expected: print.model.type testTypes.testTypeList
```

#### corpus: testTypeUnionPolymorphicRecursive (self-recursive polymorphic union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionPolymorphicRecursive))
expected: print.model.type testTypes.testTypeUnionPolymorphicRecursive
```

#### corpus: testTypeUnionPolymorphicRecursiveListWrapped (list-wrapped recursive union)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeUnionPolymorphicRecursiveListWrapped))
expected: print.model.type testTypes.testTypeUnionPolymorphicRecursiveListWrapped
```

#### corpus: testTypeStringAlias (wrap)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeStringAlias))
expected: print.model.type testTypes.testTypeStringAlias
```

#### corpus: testTypePolymorphicWrapper (forall + wrap + list)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypePolymorphicWrapper))
expected: print.model.type testTypes.testTypePolymorphicWrapper
```

#### corpus: testTypeSymmetricTriple (two-variable forall + wrap + applied type)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeSymmetricTriple))
expected: print.model.type testTypes.testTypeSymmetricTriple
```

#### corpus: optionalStringType

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.optionalStringType))
expected: print.model.type testTypes.optionalStringType
```

#### corpus: listOfSetOfStringsType (nested containers)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.listOfSetOfStringsType))
expected: print.model.type testTypes.listOfSetOfStringsType
```

#### corpus: mapOfStringsToIntsType

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.mapOfStringsToIntsType))
expected: print.model.type testTypes.mapOfStringsToIntsType
```

#### corpus: eitherStringOrInt8Type

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.eitherStringOrInt8Type))
expected: print.model.type testTypes.eitherStringOrInt8Type
```

#### corpus: concatType (curried function type)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.concatType))
expected: print.model.type testTypes.concatType
```

#### corpus: testTypeTimestamp (union with a uint64 variant)

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType (print.model.type testTypes.testTypeTimestamp))
expected: print.model.type testTypes.testTypeTimestamp
```

### destructuring sugar

#### pair let: let (x,y) := e in x + y

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "let (x, y) := e in x + y")
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"_hydra_destructure_pair"},
          term = model.Term{variable = model.Name{"e"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"x"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.pairs.first"}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_pair"}}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"y"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.pairs.second"}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_pair"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{
        application = model.Application{
          function = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"hydra.core.lib.math.add"}},
              argument = model.Term{
                variable = model.Name{"x"}}}},
          argument = model.Term{
            variable = model.Name{"y"}}}}}}
```

#### pair lambda: λ(x,y). x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λ(x, y). x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_hydra_destructure_arg"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hydra_destructure_pair"},
              term = model.Term{variable = model.Name{"_hydra_destructure_arg"}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.pairs.first"}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_pair"}}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.pairs.second"}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_pair"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

#### typed-record let: let Person{firstName, lastName} := e in firstName

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "let example.Person{firstName, lastName} := e in firstName")
expected: print.model.term
  model.Term{
    let = model.Let{
      bindings = [
        model.Binding{
          name = model.Name{"_hydra_destructure_record"},
          term = model.Term{variable = model.Name{"e"}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"firstName"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = model.Name{"example.Person"},
                  fieldName = model.Name{"firstName"}}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_record"}}}},
          typeScheme = none⟨model.TypeScheme⟩},
        model.Binding{
          name = model.Name{"lastName"},
          term = model.Term{
            application = model.Application{
              function = model.Term{
                project = model.Projection{
                  typeName = model.Name{"example.Person"},
                  fieldName = model.Name{"lastName"}}},
              argument = model.Term{
                variable = model.Name{"_hydra_destructure_record"}}}},
          typeScheme = none⟨model.TypeScheme⟩}],
      body = model.Term{variable = model.Name{"firstName"}}}}
```

#### typed-record lambda: λPoint{x, y}. x

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "λexample.Point{x, y}. x")
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"_hydra_destructure_arg"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        let = model.Let{
          bindings = [
            model.Binding{
              name = model.Name{"_hydra_destructure_record"},
              term = model.Term{variable = model.Name{"_hydra_destructure_arg"}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"x"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = model.Name{"example.Point"},
                      fieldName = model.Name{"x"}}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_record"}}}},
              typeScheme = none⟨model.TypeScheme⟩},
            model.Binding{
              name = model.Name{"y"},
              term = model.Term{
                application = model.Application{
                  function = model.Term{
                    project = model.Projection{
                      typeName = model.Name{"example.Point"},
                      fieldName = model.Name{"y"}}},
                  argument = model.Term{
                    variable = model.Name{"_hydra_destructure_record"}}}},
              typeScheme = none⟨model.TypeScheme⟩}],
          body = model.Term{variable = model.Name{"x"}}}}}}
```

### monadic do sugar

#### do either: two binds + result

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do either { x := readFile path, y := decode x, y }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.eithers.bind"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"readFile"}},
              argument = model.Term{
                variable = model.Name{"path"}}}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.eithers.bind"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"decode"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              argument = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"y"}}}}}}}}}}
```

#### do either: multi-line (newlines insignificant)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do either {\n  x := readFile path,\n  y := decode x,\n  y\n}")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.eithers.bind"}},
          argument = model.Term{
            application = model.Application{
              function = model.Term{
                variable = model.Name{"readFile"}},
              argument = model.Term{
                variable = model.Name{"path"}}}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            application = model.Application{
              function = model.Term{
                application = model.Application{
                  function = model.Term{
                    variable = model.Name{"hydra.core.lib.eithers.bind"}},
                  argument = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"decode"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              argument = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"y"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"y"}}}}}}}}}}
```

#### do optional: single bind

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do optional { x := e, x }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.optionals.bind"}},
          argument = model.Term{
            variable = model.Name{"e"}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"x"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"x"}}}}}}
```

#### do effect: bare non-final clause uses wildcard binder

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do effect { eff, r }")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"hydra.core.lib.effects.bind"}},
          argument = model.Term{
            variable = model.Name{"eff"}}}},
      argument = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"_"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            variable = model.Name{"r"}}}}}}
```

#### do list: single result clause (no bind)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "do list { r }")
expected: print.model.term model.Term{variable = model.Name{"r"}}
```

### forall multi-binder syntax

#### single binder: prints as 'forall a.' (unaffected by collapsing)

```
actual: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
expected: "forall a. a"
```

#### single binder: round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}))
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### three directly-nested foralls collapse into one 'forall a, b, c.'

```
actual: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
expected: "forall a, b, c. a"
```

#### three directly-nested foralls round-trip

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        forall = model.ForallType{
          parameter = model.Name{"a"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"c"},
                  body = model.Type{
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### forall nested under an annotation does NOT collapse across the annotation

```
actual: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
expected: "forall a. (forall b. b)@{tag = \"x\"}"
```

#### forall nested under an annotation round-trips

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType
    (print.model.type
      model.Type{
        forall = model.ForallType{
          parameter = model.Name{"a"},
          body = model.Type{
            annotated = model.AnnotatedType{
              body = model.Type{
                forall = model.ForallType{
                  parameter = model.Name{"b"},
                  body = model.Type{
                    variable = model.Name{"b"}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}))
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"b"},
              body = model.Type{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
```

#### 'forall' with one binder parses to Type.forall

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "forall a. a")
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### '∀' with one binder parses to the same Type.forall

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "∀a. a")
expected: print.model.type
  model.Type{forall = model.ForallType{parameter = model.Name{"a"}, body = model.Type{variable = model.Name{"a"}}}}
```

#### 'forall' with several binders parses to a nested Type.forall chain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "forall a, b, c. a")
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### '∀' with several binders parses to the same chain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Type. print.model.type t2)
  (core.parseType "∀a, b, c. a")
expected: print.model.type
  model.Type{
    forall = model.ForallType{
      parameter = model.Name{"a"},
      body = model.Type{
        forall = model.ForallType{
          parameter = model.Name{"b"},
          body = model.Type{
            forall = model.ForallType{
              parameter = model.Name{"c"},
              body = model.Type{
                variable = model.Name{"a"}}}}}}}}
```

#### a type definition's '∀a.' header parses to the same Type.forall as 'forall a.'

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = forall a. record{id: a, items: list a}")
```

#### a type definition's '∀a.' header parses to the same Type.forall as a declared parameter

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track = ∀a. record{id: a, items: list a}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Track a = record{id: a, items: list a}")
```

#### declared parameters stay outermost before a '∀' header's variables

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Pair a = ∀b. record{first: a, second: b}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.forall\n\ntype Pair = forall a, b. record{first: a, second: b}")
```

### keyword-prefixed variables

#### variable starting with 'true'

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "trueExpr")
expected: print.model.term model.Term{variable = model.Name{"trueExpr"}}
```

#### variable starting with 'false'

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "falseExpr")
expected: print.model.term model.Term{variable = model.Name{"falseExpr"}}
```

#### both as application arguments

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f trueExpr falseExpr")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{
        application = model.Application{
          function = model.Term{
            variable = model.Name{"f"}},
          argument = model.Term{
            variable = model.Name{"trueExpr"}}}},
      argument = model.Term{variable = model.Name{"falseExpr"}}}}
```

#### the 'true' literal is still a literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f true")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{literal = model.Literal{boolean = true}}}}
```

#### the 'false' literal is still a literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f false")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{literal = model.Literal{boolean = false}}}}
```

### lambda/type-lambda multi-binder syntax

#### three directly-nested λ's collapse into one 'λa, b, c.'

```
actual: print.model.term
  model.Term{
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
                variable = model.Name{"a"}}}}}}}}
expected: "λa, b, c. a"
```

#### three directly-nested λ's round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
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
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.term
  model.Term{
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
                variable = model.Name{"a"}}}}}}}}
```

#### typed binders collapse with each binder keeping its own domain type

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = given model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"b"},
          domain = given model.Type{
              literal = model.LiteralType{
                `string`}},
          body = model.Term{
            variable = model.Name{"a"}}}}}}
expected: "λa:int32, b:string. a"
```

#### typed binders round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"a"},
          domain = given model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = given model.Type{
                  literal = model.LiteralType{
                    `string`}},
              body = model.Term{
                variable = model.Name{"a"}}}}}}))
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = given model.Type{
          literal = model.LiteralType{
            integer = model.IntegerType{
              `int32`}}},
      body = model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"b"},
          domain = given model.Type{
              literal = model.LiteralType{
                `string`}},
          body = model.Term{
            variable = model.Name{"a"}}}}}}
```

#### λ nested under an annotation does NOT collapse across the annotation

```
actual: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
expected: "λa. (λb. b)@{description = \"inner\"}"
```

#### λ nested under an annotation round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        lambda = model.Lambda{
          parameter = model.Name{"a"},
          domain = none⟨model.Type⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"b"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    variable = model.Name{"b"}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}))
expected: print.model.term
  model.Term{
    lambda = model.Lambda{
      parameter = model.Name{"a"},
      domain = none⟨model.Type⟩,
      body = model.Term{
        annotated = model.AnnotatedTerm{
          body = model.Term{
            lambda = model.Lambda{
              parameter = model.Name{"b"},
              domain = none⟨model.Type⟩,
              body = model.Term{
                variable = model.Name{"b"}}}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner"}})⟨model.Term⟩⟨model.Term⟩]}}}}}
```

#### three directly-nested Λ's collapse into one 'Λa, b, c.'

```
actual: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"b"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"c"},
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
expected: "Λa, b, c. a"
```

#### three directly-nested Λ's round-trip

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"a"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"b"},
              body = model.Term{
                typeLambda = model.TypeLambda{
                  parameter = model.Name{"c"},
                  body = model.Term{
                    variable = model.Name{"a"}}}}}}}}))
expected: print.model.term
  model.Term{
    typeLambda = model.TypeLambda{
      parameter = model.Name{"a"},
      body = model.Term{
        typeLambda = model.TypeLambda{
          parameter = model.Name{"b"},
          body = model.Term{
            typeLambda = model.TypeLambda{
              parameter = model.Name{"c"},
              body = model.Term{
                variable = model.Name{"a"}}}}}}}}
```

### lazy parameter syntax

#### ifElse: lazy then/else branches print with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"t"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x. boolean → lazy x → lazy x → x"
```

#### ifElse: lazy then/else branches round-trip

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"p"},
            description = none⟨string⟩,
            type = model.Type{literal = model.LiteralType{`boolean`}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"t"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"f"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"x"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"t"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### findWithDefault: lazy default value prints with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"v"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"key"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"k"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Map"}},
                argument = model.Type{
                  variable = model.Name{"k"}}}},
            argument = model.Type{
              variable = model.Name{"v"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"v"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀k, v. lazy v → k → Map k v → v"
```

#### findWithDefault: lazy default value round-trips

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [
          typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨TypeClassConstraint⟩},
          typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"def"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"v"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"key"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"k"}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"m"},
            description = none⟨string⟩,
            type = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  application = model.ApplicationType{
                    function = model.Type{
                      variable = model.Name{"Map"}},
                    argument = model.Type{
                      variable = model.Name{"k"}}}},
                argument = model.Type{
                  variable = model.Name{"v"}}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"v"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"k"}, constraints = []⟨TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"v"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"v"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"key"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"k"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{
          application = model.ApplicationType{
            function = model.Type{
              application = model.ApplicationType{
                function = model.Type{
                  variable = model.Name{"Map"}},
                argument = model.Type{
                  variable = model.Name{"k"}}}},
            argument = model.Type{
              variable = model.Name{"v"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"v"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### optionals.match: lazy default value prints with 'lazy' keyword

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"y"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"x"}},
            codomain = model.Type{variable = model.Name{"y"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"y"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x, y. optional x → lazy y → (x → y) → y"
```

#### optionals.match: lazy default value round-trips

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [
          typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩},
          typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"m"},
            description = none⟨string⟩,
            type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"def"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"y"}},
            isLazy = true,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"f"},
            description = none⟨string⟩,
            type = model.Type{
              function = model.FunctionType{
                domain = model.Type{variable = model.Name{"x"}},
                codomain = model.Type{variable = model.Name{"y"}}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"y"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [
      typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩},
      typing.TypeParameter{name = model.Name{"y"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"m"},
        description = none⟨string⟩,
        type = model.Type{optional = model.Type{variable = model.Name{"x"}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"def"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"y"}},
        isLazy = true,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"f"},
        description = none⟨string⟩,
        type = model.Type{
          function = model.FunctionType{
            domain = model.Type{variable = model.Name{"x"}},
            codomain = model.Type{variable = model.Name{"y"}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"y"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### no lazy parameters: no 'lazy' keyword appears

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"q"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "∀x. boolean → x → x"
```

#### no lazy parameters: round-trips cleanly

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
        parameters = [
          typing.Parameter{
            name = given model.Name{"p"},
            description = none⟨string⟩,
            type = model.Type{literal = model.LiteralType{`boolean`}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩},
          typing.Parameter{
            name = given model.Name{"q"},
            description = none⟨string⟩,
            type = model.Type{variable = model.Name{"x"}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{variable = model.Name{"x"}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = [typing.TypeParameter{name = model.Name{"x"}, constraints = []⟨TypeClassConstraint⟩}],
    parameters = [
      typing.Parameter{
        name = given model.Name{"p"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{`boolean`}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩},
      typing.Parameter{
        name = given model.Name{"q"},
        description = none⟨string⟩,
        type = model.Type{variable = model.Name{"x"}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{variable = model.Name{"x"}},
      annotations = none⟨map model.Name model.Term⟩}}
```

### map/set literal disambiguation

#### empty map prints as 'map{}' (#857 R7)

```
actual: print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}
expected: "map{}"
```

#### empty map round-trips to a map, not a set

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}))
expected: print.model.term model.Term{map = maps.empty⟨model.Term⟩⟨model.Term⟩}
```

#### nonempty map prints as 'map{k = v}' (#857 R7)

```
actual: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}
expected: "map{\"k\" = \"v\"}"
```

#### nonempty map round-trips

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm
    (print.model.term
      model.Term{
        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
            [
              (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}))
expected: print.model.term
  model.Term{
    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
        [
          (model.Term{literal = model.Literal{string = "k"}}, model.Term{literal = model.Literal{string = "v"}})⟨model.Term⟩⟨model.Term⟩]}
```

#### empty set prints as 'set{}' (#857 R7)

```
actual: print.model.term model.Term{set = sets.empty⟨model.Term⟩}
expected: "set{}"
```

#### empty set round-trips to a set, not a map

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm (print.model.term model.Term{set = sets.empty⟨model.Term⟩}))
expected: print.model.term model.Term{set = sets.empty⟨model.Term⟩}
```

### missing import alias

#### a bare import does not make its last segment an alias: the error names the missing alias

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math\n\nterm foo = math.cos\n")
expected: "math.cos: no binding; did you mean `import hydra.core.lib.math as math`?"
```

#### an 'as math' import still resolves math.cos

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math as math\n\nterm foo = math.cos\n")
expected: "ok"
```

#### an absolute name that resolves in a module in scope is not flagged

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. "ok")
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.core.lib.math"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.core.lib.math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"math"}, sets.fromList⟨model.Name⟩ [model.Name{"math.cos"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    "module test.alias\n\nimport hydra.core.lib.math\nimport math\n\nterm foo = math.cos\n")
expected: "ok"
```

### import aliases

#### no local-name collision: imports are still aliased (round-trip identity)

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.error.file"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.app.Thing"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.core.file.FilePath"}},
                second = model.Type{
                  variable = model.Name{"hydra.core.error.file.FileError"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.example.app\n\nimport hydra.core.error.file as error.file\nimport hydra.core.file as file\n\ntype Thing = (file.FilePath, error.file.FileError)"
```

#### local-name collision: both sides are aliased, never bare

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Foo"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.b.Foo"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.app\n\nimport hydra.a as a\nimport hydra.b as b\n\ntype T1 = a.Foo\n\ntype T2 = (a.Foo, b.Foo)"
```

#### three non-colliding dependencies: all three are still aliased

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.aa"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.bb"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.cc"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.aa.X"}},
                second = model.Type{
                  variable = model.Name{"hydra.bb.X"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.bb.Y"}},
                second = model.Type{
                  variable = model.Name{"hydra.cc.Y"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.D3"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.aa.X"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.app\n\nimport hydra.aa as aa\nimport hydra.bb as bb\nimport hydra.cc as cc\n\ntype D1 = (aa.X, bb.X)\n\ntype D2 = (bb.Y, cc.Y)\n\ntype D3 = aa.X"
```

#### no-collision module round-trips to an identical module (module->print->parse)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.error.file"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.app.Thing"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.core.file.FilePath"}},
                    second = model.Type{
                      variable = model.Name{"hydra.core.error.file.FileError"}}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.error.file"}, package = none⟨PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.app.Thing"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.core.file.FilePath"}},
                      second = model.Type{
                        variable = model.Name{"hydra.core.error.file.FileError"}}}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.error.file"}, package = none⟨PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.core.file"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.app.Thing"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.core.file.FilePath"}},
                        second = model.Type{
                          variable = model.Name{"hydra.core.error.file.FileError"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

#### collision module round-trips to an identical module (module->print->parse, #805)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T2"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.b.Foo"}}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Foo"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T2"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.b.Foo"}}}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T2"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.b.Foo"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

#### a bare variable inside an annotation map payload resolves through the universe (#711/#837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"test.annPayloadDep"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadDep.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"test.annPayloadUser"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadUser.impl"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"test.annPayloadDep"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadDep.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"test.annPayloadUser"}, sets.fromList⟨model.Name⟩ [model.Name{"test.annPayloadUser.impl"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"test.annPayloadUser"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"test.annPayloadUser.impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"test.annPayloadDep.Thing"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.annPayloadUser"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.annPayloadUser.impl"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  annotated = model.AnnotatedTerm{
                    body = model.Term{
                      variable = model.Name{"test.annPayloadDep.Thing"}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.annPayloadUser"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"test.annPayloadDep"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.annPayloadUser.impl"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    annotated = model.AnnotatedTerm{
                      body = model.Term{
                        variable = model.Name{"test.annPayloadDep.Thing"}},
                      annotation = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (model.Term{variable = model.Name{"variable"}}, model.Term{variable = model.Name{"test.annPayloadDep.Thing"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))]
```

#### without a collision every import and reference prints bare (#906)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.c.Bar"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.app\n\nimport hydra.a\nimport hydra.c\n\ntype T1 = (Foo, Bar)"
```

#### a module with no collisions round-trips through per-reference printing (#906)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"hydra.c"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.c.Bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.c.Bar"}}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.c.Bar"}}}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.c"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.c.Bar"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

#### only the ambiguous references carry the alias prefix (#906)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T1"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Foo"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T2"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              pair = model.PairType{
                first = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                second = model.Type{
                  variable = model.Name{"hydra.b.Foo"}}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.app.T3"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.a.Solo"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.app\n\nimport hydra.a as a\nimport hydra.b as b\n\ntype T1 = a.Foo\n\ntype T2 = (a.Foo, b.Foo)\n\ntype T3 = Solo"
```

#### a module with colliding and unique imports round-trips through per-reference printing (#906)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.a"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.a.Foo"}, model.Name{"hydra.a.Solo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (packaging.ModuleName{"hydra.b"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.b.Foo"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T1"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Foo"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T2"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  pair = model.PairType{
                    first = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    second = model.Type{
                      variable = model.Name{"hydra.b.Foo"}}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.app.T3"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.a.Solo"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.app"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T1"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Foo"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T2"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    pair = model.PairType{
                      first = model.Type{
                        variable = model.Name{"hydra.a.Foo"}},
                      second = model.Type{
                        variable = model.Name{"hydra.b.Foo"}}}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.app.T3"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.a.Solo"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.app"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.a"}, package = none⟨PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.b"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T1"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Foo"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T2"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      pair = model.PairType{
                        first = model.Type{
                          variable = model.Name{"hydra.a.Foo"}},
                        second = model.Type{
                          variable = model.Name{"hydra.b.Foo"}}}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.app.T3"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.a.Solo"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

### multi-line doc comments

#### multi-line term description hoists to one '##' line per source line

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"unifyTypeConstraints"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          variable = model.Name{"impl"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"description"}},
                  model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Robinson's algorithm.\n## See the reference.\nterm unifyTypeConstraints = impl"
```

#### multi-line term description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"y"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (
                            model.Term{variable = model.Name{"description"}},
                            model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"impl"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"y"}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (
                        model.Term{variable = model.Name{"description"}},
                        model.Term{literal = model.Literal{string = "Robinson's algorithm.\nSee the reference."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### multi-line type description hoists to one '##' line per source line

```
actual: print.packaging.typeDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TypeDefinition{
    name = model.Name{"Config"},
    metadata = none⟨packaging.EntityMetadata⟩,
    body = model.TypeScheme{
      variables = []⟨model.Name⟩,
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            literal = model.LiteralType{
              `string`}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (
                    model.Term{variable = model.Name{"description"}},
                    model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
      constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}
expected: "## Configuration options.\n## See the manual.\ntype Config = string"
```

#### multi-line type description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.type"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Config"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  annotated = model.AnnotatedType{
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (
                              model.Term{variable = model.Name{"description"}},
                              model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.type"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Config"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (
                          model.Term{variable = model.Name{"description"}},
                          model.Term{literal = model.Literal{string = "Configuration options.\nSee the manual."}})⟨model.Term⟩⟨model.Term⟩]}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
```

#### multi-line module description hoists to one '##' line per source line

```
actual: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline"},
    metadata = given packaging.EntityMetadata{
        description = given "Utilities for X.\nSee the reference.",
        comments = []⟨string⟩,
        seeAlso = []⟨EntityReference⟩,
        lifecycle = none⟨LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
expected: "# hydra-syntax: 2\n## Utilities for X.\n## See the reference.\nmodule test.multiline\n\nterm x = y"
```

#### multi-line module description round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.multiline.module"},
        metadata = given packaging.EntityMetadata{
            description = given "Utilities for X.\nSee the reference.",
            comments = []⟨string⟩,
            seeAlso = []⟨EntityReference⟩,
            lifecycle = none⟨LifecycleInfo⟩,
            provisions = []⟨packaging.Provision⟩},
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"x"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{variable = model.Name{"y"}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.multiline.module"},
    metadata = given packaging.EntityMetadata{
        description = given "Utilities for X.\nSee the reference.",
        comments = []⟨string⟩,
        seeAlso = []⟨EntityReference⟩,
        lifecycle = none⟨LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
```

#### multi-paragraph type description prints a bare '##' between paragraphs (#878)

```
actual: print.packaging.typeDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TypeDefinition{
    name = model.Name{"Config"},
    metadata = none⟨packaging.EntityMetadata⟩,
    body = model.TypeScheme{
      variables = []⟨model.Name⟩,
      body = model.Type{
        annotated = model.AnnotatedType{
          body = model.Type{
            literal = model.LiteralType{
              `string`}},
          annotation = model.Term{
            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                [
                  (
                    model.Term{variable = model.Name{"description"}},
                    model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}},
      constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}
expected: "## First paragraph.\n##\n## Second paragraph.\ntype Config = string"
```

#### multi-paragraph type description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.type"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Config"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  annotated = model.AnnotatedType{
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    annotation = model.Term{
                      map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                          [
                            (
                              model.Term{variable = model.Name{"description"}},
                              model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph.\nStill second."}})⟨model.Term⟩⟨model.Term⟩]}}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.type"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Config"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (
                          model.Term{variable = model.Name{"description"}},
                          model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph.\nStill second."}})⟨model.Term⟩⟨model.Term⟩]}}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
```

#### multi-paragraph term description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"y"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (
                            model.Term{variable = model.Name{"description"}},
                            model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"impl"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"y"}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (
                        model.Term{variable = model.Name{"description"}},
                        model.Term{literal = model.Literal{string = "First paragraph.\n\nSecond paragraph."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### module description and multi-line comments round-trip (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.module"},
        metadata = given packaging.EntityMetadata{
            description = given "First paragraph.\n\nSecond paragraph.",
            comments = ["A one-line comment.", "A comment,\nover two lines."],
            seeAlso = []⟨EntityReference⟩,
            lifecycle = none⟨LifecycleInfo⟩,
            provisions = []⟨packaging.Provision⟩},
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"x"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{variable = model.Name{"y"}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.module"},
    metadata = given packaging.EntityMetadata{
        description = given "First paragraph.\n\nSecond paragraph.",
        comments = ["A one-line comment.", "A comment,\nover two lines."],
        seeAlso = []⟨EntityReference⟩,
        lifecycle = none⟨LifecycleInfo⟩,
        provisions = []⟨packaging.Provision⟩},
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"x"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{variable = model.Name{"y"}}}}]}
```

#### multi-paragraph field description round-trips (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.paragraphs.field"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"Pet"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  record = [
                    model.FieldType{
                      name = model.Name{"name"},
                      type = model.Type{
                        annotated = model.AnnotatedType{
                          body = model.Type{
                            literal = model.LiteralType{
                              `string`}},
                          annotation = model.Term{
                            map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                                [
                                  (
                                    model.Term{variable = model.Name{"description"}},
                                    model.Term{literal = model.Literal{string = "Name, line one\n\nName, line two"}})⟨model.Term⟩⟨model.Term⟩]}}}}]},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.paragraphs.field"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"Pet"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"name"},
                  type = model.Type{
                    annotated = model.AnnotatedType{
                      body = model.Type{
                        literal = model.LiteralType{
                          `string`}},
                      annotation = model.Term{
                        map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                            [
                              (
                                model.Term{variable = model.Name{"description"}},
                                model.Term{literal = model.Literal{string = "Name, line one\n\nName, line two"}})⟨model.Term⟩⟨model.Term⟩]}}}}]},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
```

#### a hand-written multi-line field doc parses (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.fielddoc\n\ntype Pet = record{\n\n  ## Name, line one\n  ## Name, line two\n  name: string}")
expected: "# hydra-syntax: 2\nmodule test.fielddoc\n\ntype Pet = record{\n\n  ## Name, line one\n  ## Name, line two\n  name: string}"
```

#### a hand-written multi-paragraph type doc keeps its paragraph order (#878)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.typedoc\n\n## A pet, first paragraph.\n##\n## A pet, second paragraph.\ntype Pet = record{\n\n  ## Name\n  name: string}")
expected: "# hydra-syntax: 2\nmodule test.typedoc\n\n## A pet, first paragraph.\n##\n## A pet, second paragraph.\ntype Pet = record{\n\n  ## Name\n  name: string}"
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

### optional field omission

#### omit: none-valued optional fields of a known record type are left out

```
actual: print.model.term
  (print.packaging.omitNoneFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Pet"},
        fields = [
          model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
          model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
          model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
          model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}})
expected: "demo.pets.Pet{name = \"Rex\", toys = []}"
```

#### omit: schema-free printing keeps none-valued fields

```
actual: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"demo.pets.Pet"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
        model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}
expected: "demo.pets.Pet{name = \"Rex\", nickname = none, birthYear = none, toys = []}"
```

#### omit: an annotated none is kept

```
actual: case model.Term (print.packaging.omitNoneFieldsInTerm
  (maps.fromList⟨model.Name⟩⟨model.Type⟩
    [
      (
        model.Name{"demo.pets.Pet"},
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"nickname"},
              type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
            model.FieldType{
              name = model.Name{"birthYear"},
              type = model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
      (
        model.Name{"demo.pets.Box"},
        model.Type{
          forall = model.ForallType{
            parameter = model.Name{"a"},
            body = model.Type{
              record = [
                model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                model.FieldType{
                  name = model.Name{"label"},
                  type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
      (
        model.Name{"demo.pets.Nested"},
        model.Type{
          record = [
            model.FieldType{
              name = model.Name{"value"},
              type = model.Type{
                optional = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
  model.Term{
    record = model.Record{
      typeName = model.Name{"demo.pets.Pet"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
        model.Field{
          name = model.Name{"nickname"},
          term = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{optional = none⟨model.Term⟩},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "no nickname"}})⟨model.Term⟩⟨model.Term⟩]}}}},
        model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}) {
  record = λr:model.Record. strings.join
        ","
        (lists.map⟨model.Field⟩⟨string⟩
          (λf:model.Field. model.Name/ (model.Field/name f))
          (model.Record/fields r)),
  _ = "not-a-record"}
expected: "name,nickname,toys"
```

#### omit: a none-valued nested optional field is kept, as in JSON

```
actual: case model.Term (print.packaging.omitNoneFieldsInTerm
  (maps.fromList⟨model.Name⟩⟨model.Type⟩
    [
      (
        model.Name{"demo.pets.Pet"},
        model.Type{
          record = [
            model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
            model.FieldType{
              name = model.Name{"nickname"},
              type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
            model.FieldType{
              name = model.Name{"birthYear"},
              type = model.Type{
                optional = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}}}},
            model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
      (
        model.Name{"demo.pets.Box"},
        model.Type{
          forall = model.ForallType{
            parameter = model.Name{"a"},
            body = model.Type{
              record = [
                model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                model.FieldType{
                  name = model.Name{"label"},
                  type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
      (
        model.Name{"demo.pets.Nested"},
        model.Type{
          record = [
            model.FieldType{
              name = model.Name{"value"},
              type = model.Type{
                optional = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
  model.Term{
    record = model.Record{
      typeName = model.Name{"demo.pets.Nested"},
      fields = [model.Field{name = model.Name{"value"}, term = model.Term{optional = none⟨model.Term⟩}}]}}) {
  record = λr:model.Record. strings.join
        ","
        (lists.map⟨model.Field⟩⟨string⟩
          (λf:model.Field. model.Name/ (model.Field/name f))
          (model.Record/fields r)),
  _ = "not-a-record"}
expected: "value"
```

#### omit: a record of a type not in the env is left as written

```
actual: case model.Term (print.packaging.omitNoneFieldsInTerm
  maps.empty⟨model.Name⟩⟨model.Type⟩
  model.Term{
    record = model.Record{
      typeName = model.Name{"demo.pets.Pet"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
        model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}) {
  record = λr:model.Record. strings.join
        ","
        (lists.map⟨model.Field⟩⟨string⟩
          (λf:model.Field. model.Name/ (model.Field/name f))
          (model.Record/fields r)),
  _ = "not-a-record"}
expected: "name,nickname,birthYear,toys"
```

#### fill: missing optional fields become none, in the type's field order

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (parse.packaging.fillOptionalFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Pet"},
        fields = [
          model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}},
          model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}}]}})
expected: "demo.pets.Pet{name = \"Rex\", nickname = none, birthYear = none, toys = []}"
```

#### fill: a missing required field is an error naming the field and the record type

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (parse.packaging.fillOptionalFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Pet"},
        fields = [model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}})
expected: "record term of type demo.pets.Pet is missing required field name"
```

#### fill: a polymorphic record type is filled through its forall

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (parse.packaging.fillOptionalFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Box"},
        fields = [
          model.Field{
            name = model.Name{"value"},
            term = model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 1:int32}}}}]}})
expected: "demo.pets.Box{value = 1:int32, label = none}"
```

#### fill: a record with a field its type lacks is left as written

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (parse.packaging.fillOptionalFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Pet"},
        fields = [
          model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
          model.Field{name = model.Name{"color"}, term = model.Term{literal = model.Literal{string = "red"}}}]}})
expected: "demo.pets.Pet{name = \"Rex\", color = \"red\"}"
```

#### fill: a record with every field present is left as written

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (parse.packaging.fillOptionalFieldsInTerm
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    model.Term{
      record = model.Record{
        typeName = model.Name{"demo.pets.Pet"},
        fields = [
          model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
          model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
          model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
          model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}})
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"demo.pets.Pet"},
      fields = [
        model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
        model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
        model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}
```

#### parseModule fills missing optional fields of the module's own record types

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.head⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λbody:model.Term. case model.Term body {
          record = λr:model.Record. strings.join
                ","
                (lists.map⟨model.Field⟩⟨string⟩
                  (λf:model.Field. model.Name/ (model.Field/name f))
                  (model.Record/fields r)),
          _ = "not-a-record"}))
  (parse.packaging.parseModule
    "module demo.pets\n\ntype Pet = record{name: string, nickname: optional<string>, toys: list<string>}\n\nterm rex = demo.pets.Pet{name = \"Rex\", toys = []}")
expected: "name,nickname,toys"
```

#### parseModuleWithTypes fills missing optional fields of another module's record types

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.head⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λbody:model.Term. case model.Term body {
          record = λr:model.Record. strings.join
                ","
                (lists.map⟨model.Field⟩⟨string⟩
                  (λf:model.Field. model.Name/ (model.Field/name f))
                  (model.Record/fields r)),
          _ = "not-a-record"}))
  (parse.packaging.parseModuleWithTypes
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"demo.pets"},
          sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    "module demo.app\n\nimport demo.pets\n\nterm rex = demo.pets.Pet{name = \"Rex\", toys = []}")
expected: "name,nickname,birthYear,toys"
```

#### moduleDefinitionWithTypes leaves none-valued fields out of the printed text

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.head⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λbody:model.Term. case model.Term body {
          record = λr:model.Record. strings.join
                ","
                (lists.map⟨model.Field⟩⟨string⟩
                  (λf:model.Field. model.Name/ (model.Field/name f))
                  (model.Record/fields r)),
          _ = "not-a-record"}))
  (parse.packaging.parseModule
    (print.packaging.moduleDefinitionWithTypes
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"demo.pets"},
            sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"demo.pets.Pet"},
            model.Type{
              record = [
                model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                model.FieldType{
                  name = model.Name{"nickname"},
                  type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
                model.FieldType{
                  name = model.Name{"birthYear"},
                  type = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
                model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"demo.pets.Box"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"a"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                    model.FieldType{
                      name = model.Name{"label"},
                      type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"demo.pets.Nested"},
            model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"value"},
                  type = model.Type{
                    optional = model.Type{
                      optional = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
      packaging.Module{
        name = packaging.ModuleName{"demo.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"demo.app.rex"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"demo.pets.Pet"},
                  fields = [
                    model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
                    model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}}}]}))
expected: "name,toys"
```

#### compact module text parses back to the module with every field (#877 round trip)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"demo.pets"},
            sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      m)
  (parse.packaging.parseModuleWithTypes
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"demo.pets"},
          sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    (print.packaging.moduleDefinitionWithTypes
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"demo.pets"},
            sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      (maps.fromList⟨model.Name⟩⟨model.Type⟩
        [
          (
            model.Name{"demo.pets.Pet"},
            model.Type{
              record = [
                model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
                model.FieldType{
                  name = model.Name{"nickname"},
                  type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
                model.FieldType{
                  name = model.Name{"birthYear"},
                  type = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}},
                model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"demo.pets.Box"},
            model.Type{
              forall = model.ForallType{
                parameter = model.Name{"a"},
                body = model.Type{
                  record = [
                    model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                    model.FieldType{
                      name = model.Name{"label"},
                      type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
          (
            model.Name{"demo.pets.Nested"},
            model.Type{
              record = [
                model.FieldType{
                  name = model.Name{"value"},
                  type = model.Type{
                    optional = model.Type{
                      optional = model.Type{
                        literal = model.LiteralType{
                          integer = model.IntegerType{
                            `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
      packaging.Module{
        name = packaging.ModuleName{"demo.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"demo.app.rex"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"demo.pets.Pet"},
                  fields = [
                    model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
                    model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}}}]}))
expected: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"demo.pets"},
        sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"demo.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"demo.app.rex"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"demo.pets.Pet"},
              fields = [
                model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
                model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
                model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
                model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}}}]}
```

#### full module text parses back to the same module (#877 round trip)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"demo.pets"},
            sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      m)
  (parse.packaging.parseModuleWithTypes
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"demo.pets"},
          sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    (maps.fromList⟨model.Name⟩⟨model.Type⟩
      [
        (
          model.Name{"demo.pets.Pet"},
          model.Type{
            record = [
              model.FieldType{name = model.Name{"name"}, type = model.Type{literal = model.LiteralType{`string`}}},
              model.FieldType{
                name = model.Name{"nickname"},
                type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}},
              model.FieldType{
                name = model.Name{"birthYear"},
                type = model.Type{
                  optional = model.Type{
                    literal = model.LiteralType{
                      integer = model.IntegerType{
                        `int32`}}}}},
              model.FieldType{name = model.Name{"toys"}, type = model.Type{list = model.Type{literal = model.LiteralType{`string`}}}}]})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Box"},
          model.Type{
            forall = model.ForallType{
              parameter = model.Name{"a"},
              body = model.Type{
                record = [
                  model.FieldType{name = model.Name{"value"}, type = model.Type{variable = model.Name{"a"}}},
                  model.FieldType{
                    name = model.Name{"label"},
                    type = model.Type{optional = model.Type{literal = model.LiteralType{`string`}}}}]}}})⟨model.Name⟩⟨model.Type⟩,
        (
          model.Name{"demo.pets.Nested"},
          model.Type{
            record = [
              model.FieldType{
                name = model.Name{"value"},
                type = model.Type{
                  optional = model.Type{
                    optional = model.Type{
                      literal = model.LiteralType{
                        integer = model.IntegerType{
                          `int32`}}}}}}]})⟨model.Name⟩⟨model.Type⟩])
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"demo.pets"},
            sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"demo.app"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"demo.app.rex"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"demo.pets.Pet"},
                  fields = [
                    model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
                    model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
                    model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}}}]}))
expected: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"demo.pets"},
        sets.fromList⟨model.Name⟩ [model.Name{"demo.pets.Pet"}, model.Name{"demo.pets.Box"}, model.Name{"demo.pets.Nested"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"demo.app"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"demo.app.rex"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            record = model.Record{
              typeName = model.Name{"demo.pets.Pet"},
              fields = [
                model.Field{name = model.Name{"name"}, term = model.Term{literal = model.Literal{string = "Rex"}}},
                model.Field{name = model.Name{"nickname"}, term = model.Term{optional = none⟨model.Term⟩}},
                model.Field{name = model.Name{"birthYear"}, term = model.Term{optional = none⟨model.Term⟩}},
                model.Field{name = model.Name{"toys"}, term = model.Term{list = []⟨model.Term⟩}}]}}}}]}
```

### parameter and result annotations

#### a parameter's and the result's annotations print after their types

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = given "the input",
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = given "the output",
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "int32 @{description = \"the input\", tag = \"x\"} → string @{description = \"the output\"}"
```

#### a parameter's and the result's annotations round-trip

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = []⟨typing.TypeParameter⟩,
        parameters = [
          typing.Parameter{
            name = given model.Name{"x"},
            description = given "the input",
            type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
            isLazy = false,
            annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
                [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
        result = typing.Result{
          description = given "the output",
          type = model.Type{literal = model.LiteralType{`string`}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = given "the input",
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = given "the output",
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### an annotated parameter type prints in parentheses

```
actual: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
expected: "(int32@{tag = \"x\"}) → string"
```

#### an annotated parameter type round-trips as the type's annotation

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig2:typing.TermSignature. print.model.termSignature sig2)
  (core.parseTermSignature
    (print.model.termSignature
      typing.TermSignature{
        typeParameters = []⟨typing.TypeParameter⟩,
        parameters = [
          typing.Parameter{
            name = given model.Name{"x"},
            description = none⟨string⟩,
            type = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
            isLazy = false,
            annotations = none⟨map model.Name model.Term⟩}],
        result = typing.Result{
          description = none⟨string⟩,
          type = model.Type{literal = model.LiteralType{`string`}},
          annotations = none⟨map model.Name model.Term⟩}}))
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          annotated = model.AnnotatedType{
            body = model.Type{
              literal = model.LiteralType{
                integer = model.IntegerType{
                  `int32`}}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a trailing annotation after a type argument annotates the parameter

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "list int32 @{tag = \"x\"} -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          list = model.Type{
            literal = model.LiteralType{
              integer = model.IntegerType{
                `int32`}}}},
        isLazy = false,
        annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
            [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "x"}})⟨model.Name⟩⟨model.Term⟩])}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a parenthesized trailing annotation annotates the type

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "(list int32 @{tag = \"x\"}) -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          list = model.Type{
            annotated = model.AnnotatedType{
              body = model.Type{
                literal = model.LiteralType{
                  integer = model.IntegerType{
                    `int32`}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### an annotation followed by another type argument annotates that argument

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "map int32 @{tag = \"x\"} string -> string")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{
          map = model.MapType{
            keys = model.Type{
              annotated = model.AnnotatedType{
                body = model.Type{
                  literal = model.LiteralType{
                    integer = model.IntegerType{
                      `int32`}}},
                annotation = model.Term{
                  map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                      [
                        (model.Term{variable = model.Name{"tag"}}, model.Term{literal = model.Literal{string = "x"}})⟨model.Term⟩⟨model.Term⟩]}}},
            values = model.Type{literal = model.LiteralType{`string`}}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = none⟨map model.Name model.Term⟩}}
```

#### a trailing annotation on the result annotates the result

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature. print.model.termSignature sig)
  (core.parseTermSignature "int32 -> string @{tag = \"y\"}")
expected: print.model.termSignature
  typing.TermSignature{
    typeParameters = []⟨typing.TypeParameter⟩,
    parameters = [
      typing.Parameter{
        name = given model.Name{"x"},
        description = none⟨string⟩,
        type = model.Type{literal = model.LiteralType{integer = model.IntegerType{`int32`}}},
        isLazy = false,
        annotations = none⟨map model.Name model.Term⟩}],
    result = typing.Result{
      description = none⟨string⟩,
      type = model.Type{literal = model.LiteralType{`string`}},
      annotations = given (maps.fromList⟨model.Name⟩⟨model.Term⟩
          [(model.Name{"tag"}, model.Term{literal = model.Literal{string = "y"}})⟨model.Name⟩⟨model.Term⟩])}}
```

#### the description key is lifted into the parameter's description field

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. e)
  (λsig:typing.TermSignature.
    let mp:(optional typing.Parameter) := lists.head⟨typing.Parameter⟩
        (typing.TermSignature/parameters sig)
    in strings.concat
      [
        optionals.withDefault⟨string⟩
          "none"
          (optionals.bind⟨typing.Parameter⟩⟨string⟩ mp (λp:typing.Parameter. typing.Parameter/description p)),
        ", ",
        optionals.match⟨map model.Name model.Term⟩⟨string⟩
          (optionals.bind⟨typing.Parameter⟩⟨map model.Name model.Term⟩ mp (λp:typing.Parameter. typing.Parameter/annotations p))
          "no other annotations"
          (λm:map model.Name model.Term. "other annotations")])
  (core.parseTermSignature "int32 @{description = \"d\"} -> string")
expected: "d, no other annotations"
```

#### a parameter annotation which is not a map is rejected

```
actual: eithers.either⟨string⟩⟨typing.TermSignature⟩⟨string⟩
  (λe:string. "rejected")
  (λsig:typing.TermSignature. "accepted")
  (core.parseTermSignature "int32 @foo -> string")
expected: "rejected"
```

#### a primitive's parameter and result annotations round-trip

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.pann\n\nprimitive f (x: int32 @{tag = \"x\"}) : string @{tag = \"y\"}")
expected: "# hydra-syntax: 2\nmodule test.pann\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive f : (x: int32 @{tag = \"x\"}) → string @{tag = \"y\"}"
```

### parseModules

#### parseModules rejects a bare reference that two imports define, naming both (#906)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.a as x\nimport test.b\n\nterm t = foo\n")⟨string⟩⟨string⟩])
expected: "v.hydra: ambiguous bare name reference: 'foo' is declared by 2 imported modules: test.a, test.b; write `a.foo` or `b.foo` (aliasing the module with `import <module> as <alias>` if it has no alias)"
```

#### parseModules resolves bare references between the caller's own files (#842)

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
      ("a.hydra", "module test.a\n\nimport test.b\n\nterm base = 1:int32\nterm useB = helper\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nimport test.a\n\nterm helper = base\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    strings.concat
      [
        packaging.ModuleName/
          (packaging.Module/name
            packaging.Module{
              name = packaging.ModuleName{"test.a"},
              metadata = none⟨packaging.EntityMetadata⟩,
              dependencies = []⟨packaging.ModuleDependency⟩,
              definitions = [
                packaging.Definition{
                  term = packaging.TermDefinition{
                    name = model.Name{"test.a.base"},
                    metadata = none⟨packaging.EntityMetadata⟩,
                    signature = none⟨typing.TermSignature⟩,
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}},
                packaging.Definition{
                  term = packaging.TermDefinition{
                    name = model.Name{"test.a.useB"},
                    metadata = none⟨packaging.EntityMetadata⟩,
                    signature = none⟨typing.TermSignature⟩,
                    body = model.Term{variable = model.Name{"test.b.helper"}}}}]}),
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
            (packaging.Module/definitions
              packaging.Module{
                name = packaging.ModuleName{"test.a"},
                metadata = none⟨packaging.EntityMetadata⟩,
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"test.a.base"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 1:int32}}}}},
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"test.a.useB"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{variable = model.Name{"test.b.helper"}}}}]}))],
    "\n",
    strings.concat
      [
        packaging.ModuleName/
          (packaging.Module/name
            packaging.Module{
              name = packaging.ModuleName{"test.b"},
              metadata = none⟨packaging.EntityMetadata⟩,
              dependencies = []⟨packaging.ModuleDependency⟩,
              definitions = [
                packaging.Definition{
                  term = packaging.TermDefinition{
                    name = model.Name{"test.b.helper"},
                    metadata = none⟨packaging.EntityMetadata⟩,
                    signature = none⟨typing.TermSignature⟩,
                    body = model.Term{variable = model.Name{"test.a.base"}}}}]}),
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
            (packaging.Module/definitions
              packaging.Module{
                name = packaging.ModuleName{"test.b"},
                metadata = none⟨packaging.EntityMetadata⟩,
                dependencies = []⟨packaging.ModuleDependency⟩,
                definitions = [
                  packaging.Definition{
                    term = packaging.TermDefinition{
                      name = model.Name{"test.b.helper"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{variable = model.Name{"test.a.base"}}}}]}))]]
```

#### parseModules rejects a duplicate module name across inputs (#842)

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
      ("a.hydra", "module test.dup\n\nterm x = 1\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.dup\n\nterm y = 2\n")⟨string⟩⟨string⟩])
expected: "b.hydra: duplicate module name across inputs (or clashing with a dependency module): test.dup"
```

#### parseModules rejects an input clashing with a dependency module name (#842)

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
    [
      packaging.Module{
        name = packaging.ModuleName{"test.dep"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = []⟨packaging.Definition⟩}]
    [("a.hydra", "module test.dep\n\nterm x = 1\n")⟨string⟩⟨string⟩])
expected: "a.hydra: duplicate module name across inputs (or clashing with a dependency module): test.dep"
```

#### parseModules corrects an injection over a documented union in another file (#672)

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
        (lists.drop⟨packaging.Module⟩ 1:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("u.hydra", "module test.u\n\n## A documented union\ntype Choice = union{\n  yes: unit,\n  no: unit}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm pick = Choice{yes}\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.pick"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  inject = model.Injection{
                    typeName = model.Name{"test.u.Choice"},
                    field = model.Field{
                      name = model.Name{"yes"},
                      term = model.Term{
                        `unit`}}}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.pick"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    inject = model.Injection{
                      typeName = model.Name{"test.u.Choice"},
                      field = model.Field{
                        name = model.Name{"yes"},
                        term = model.Term{
                          `unit`}}}}}}]}))]
```

#### parseModules resolves a fully qualified reference to an ambiguous name (#906)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.a\nimport test.b\n\nterm t = test.b.foo\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.t"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{variable = model.Name{"test.b.foo"}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.t"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"test.b.foo"}}}}]}))]
```

#### parseModules lets a local binder shadow the module's own definition (#906)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nterm foo = 4:int32\nterm t = λfoo. foo\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.foo"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 4:int32}}}}},
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.t"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"foo"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      variable = model.Name{"foo"}}}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.foo"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 4:int32}}}}},
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.t"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"foo"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        variable = model.Name{"foo"}}}}}}]}))]
```

#### parseModules lets a module's own definition shadow its imports (#906)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.a\nimport test.b\n\nterm foo = 4:int32\nterm t = foo\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.foo"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  literal = model.Literal{
                    integer = model.IntegerValue{
                      int32 = 4:int32}}}}},
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.t"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{variable = model.Name{"test.v.foo"}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.foo"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    literal = model.Literal{
                      integer = model.IntegerValue{
                        int32 = 4:int32}}}}},
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.t"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"test.v.foo"}}}}]}))]
```

#### parseModules leaves T{x} over a record type as a record (#887)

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
        (lists.drop⟨packaging.Module⟩ 1:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("u.hydra", "module test.u\n\ntype Pt = record{x: unit}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm p = Pt{x}\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.p"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  record = model.Record{
                    typeName = model.Name{"test.u.Pt"},
                    fields = [model.Field{name = model.Name{"x"}, term = model.Term{`unit`}}]}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.p"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    record = model.Record{
                      typeName = model.Name{"test.u.Pt"},
                      fields = [model.Field{name = model.Name{"x"}, term = model.Term{`unit`}}]}}}}]}))]
```

#### parseModules resolves a bare reference that one import defines, aliased or not (#906)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("a.hydra", "module test.a\n\nterm foo = 1:int32\nterm solo = 2:int32\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm foo = 3:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.a as a\nimport test.b\n\nterm t = solo\nterm u = a.foo\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.t"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{variable = model.Name{"test.a.solo"}}}},
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.u"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{variable = model.Name{"test.a.foo"}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.t"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"test.a.solo"}}}},
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.u"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{variable = model.Name{"test.a.foo"}}}}]}))]
```

#### parseModules resolves the wrapped name of T{x} through the imports and aliases (#887)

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
        (lists.drop⟨packaging.Module⟩ 2:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("u.hydra", "module test.u\n\ntype Age = wrap int32\n")⟨string⟩⟨string⟩,
      ("d.hydra", "module test.d\n\nterm base = 1:int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u as u\nimport test.d\n\nterm a = u.Age{base}\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.a"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"test.u.Age"},
                    body = model.Term{
                      variable = model.Name{"test.d.base"}}}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.a"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"test.u.Age"},
                      body = model.Term{
                        variable = model.Name{"test.d.base"}}}}}}]}))]
```

#### parseModules turns T{x} over a wrapper type into a wrap of the variable (#887)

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
        (lists.drop⟨packaging.Module⟩ 1:int32 mods)))
  (parse.packaging.parseModules
    []⟨packaging.Module⟩
    [
      ("u.hydra", "module test.u\n\ntype Age = wrap int32\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λx. Age{x}\n")⟨string⟩⟨string⟩])
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"test.v"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = []⟨packaging.ModuleDependency⟩,
          definitions = [
            packaging.Definition{
              term = packaging.TermDefinition{
                name = model.Name{"test.v.mk"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"x"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"test.u.Age"},
                        body = model.Term{
                          variable = model.Name{"x"}}}}}}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"test.v"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = []⟨packaging.ModuleDependency⟩,
            definitions = [
              packaging.Definition{
                term = packaging.TermDefinition{
                  name = model.Name{"test.v.mk"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"test.u.Age"},
                          body = model.Term{
                            variable = model.Name{"x"}}}}}}}}]}))]
```

### primitive provision qualification

#### a primitive's @requirement provision name qualifies as '<module>.<primitive>.<name>' (#711/#837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module.
    let defs:(list packaging.Definition) := packaging.Module/definitions m in
    let metas:(list packaging.EntityMetadata) := optionals.givens⟨packaging.EntityMetadata⟩
        (lists.map⟨packaging.Definition⟩⟨optional packaging.EntityMetadata⟩
          (λd:packaging.Definition. case packaging.Definition d {
              primitive = λpd:packaging.PrimitiveDefinition. packaging.PrimitiveDefinition/metadata
                    pd})
          defs) in
    optionals.match⟨packaging.EntityMetadata⟩⟨string⟩
      (lists.head⟨packaging.EntityMetadata⟩ metas)
      ""
      (λem:packaging.EntityMetadata.
        let provs:(list packaging.Provision) := packaging.EntityMetadata/provisions em
        in optionals.match⟨packaging.Provision⟩⟨string⟩
          (lists.head⟨packaging.Provision⟩ provs)
          ""
          (λp:packaging.Provision. model.Name/ (packaging.Provision/name p))))
  (parse.packaging.parseModule
    "module test.prov\n\n## A test primitive.\n##\n## @requirement appliesThing: the thing is applied\nprimitive apply (arg: int32) : int32")
expected: "test.prov.apply.appliesThing"
```

### primitive signature syntax

#### a primitive's named-parameter signature with '@param'/'@return' doc lines round-trips (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.alpha\n\n## Test whether a character is alphabetic.\n##\n## @param char: the character to test, as a Unicode code point\n## @return true if the character is alphabetic\nprimitive isAlpha (char: int32) : boolean")
expected: "# hydra-syntax: 2\nmodule test.alpha\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\n## Test whether a character is alphabetic.\n##\n## @param char: the character to test, as a Unicode code point\n## @return true if the character is alphabetic\nprimitive isAlpha : (char: int32) → boolean"
```

#### a primitive's multi-parameter named signature round-trips with no doc comment (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.multi\n\nprimitive add (x: int32, y: int32) : int32")
expected: "# hydra-syntax: 2\nmodule test.multi\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive add : (x: int32) → (y: int32) → int32"
```

#### a primitive's zero-parameter named signature round-trips (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.noparam\n\nprimitive currentTime () : int32")
expected: "# hydra-syntax: 2\nmodule test.noparam\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive currentTime : int32"
```

#### a primitive's '@param' doc line sets the parameter's description

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨packaging.Definition⟩⟨string⟩
      (lists.head⟨packaging.Definition⟩ (packaging.Module/definitions m))
      "no definitions"
      (λd:packaging.Definition. case packaging.Definition d {
          primitive = λpd:packaging.PrimitiveDefinition. optionals.withDefault⟨string⟩
                "no description"
                (optionals.bind⟨typing.Parameter⟩⟨string⟩
                  (lists.head⟨typing.Parameter⟩
                    (typing.TermSignature/parameters
                      (packaging.PrimitiveDefinition/signature
                        pd)))
                  (λp:typing.Parameter. typing.Parameter/description p)),
          _ = "not a primitive"}))
  (parse.packaging.parseModule
    "module test.alpha\n\n## Test whether a character is alphabetic.\n##\n## @param char: the character to test, as a Unicode code point\nprimitive isAlpha : (char: int32) → boolean")
expected: "the character to test, as a Unicode code point"
```

### source spans

#### literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "42:int32")
expected: "[0,8)"
```

#### span excludes leading whitespace

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "  x")
expected: "[2,3)"
```

#### span excludes trailing whitespace

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "x   ")
expected: "[0,1)"
```

#### span excludes trailing comment

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "x # note\n")
expected: "[0,1)"
```

#### application spans function through argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,3)"
```

#### chained application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x y")
expected: "[0,5)"
```

#### application function

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{applicationFunction}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,1)"
```

#### application argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{applicationArgument}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[2,3)"
```

#### nested application argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationArgument}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f g x")
expected: "[2,3)"
```

#### list element

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{listElement = 1:int32}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "[1:int32, 22:int32]")
expected: "[10,18)"
```

#### lambda body

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{lambdaBody}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "λx . x")
expected: "[5,6)"
```

#### path that cannot be followed yields the last node reached

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[paths.SubtermStep{lambdaBody}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "f x")
expected: "[0,3)"
```

#### parenthesized term

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "(x)")
expected: "[0,3)"
```

#### do block spans the whole construct

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath paths.SubtermPath{[]⟨paths.SubtermStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[0,27)"
```

#### do clause expression keeps its own span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationArgument}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[17,20)"
```

#### do result expression keeps its own span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationArgument}, paths.SubtermStep{lambdaBody}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[22,25)"
```

#### do bind primitive falls back to the do block's span

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtPath
        paths.SubtermPath{[paths.SubtermStep{applicationFunction}, paths.SubtermStep{applicationFunction}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: "[0,27)"
```

#### strip spans: do block

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "do either { x := f a, g x }")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "do either { x := f a, g x }")
```

#### strip spans: application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "f x y")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f x y")
```

#### strip spans: lambda

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "λx . f x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx . f x")
```

#### strip spans: list

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "[1:int32, 2:int32]")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "[1:int32, 2:int32]")
```

#### plain parse records no spans

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.termSpan t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTerm "f x")
expected: "none"
```

### source positions

#### start of text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 0:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 0:int32))]
expected: "0:0"
```

#### within first line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 2:int32))]
expected: "0:2"
```

#### end of text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "abc" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "abc" 3:int32))]
expected: "0:3"
```

#### after LF

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 3:int32))]
expected: "1:0"
```

#### within second line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 4:int32))]
expected: "1:1"
```

#### at the LF itself

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\ncd" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\ncd" 2:int32))]
expected: "0:2"
```

#### after CR LF counts one line break

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\r\ncd" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\r\ncd" 4:int32))]
expected: "1:0"
```

#### between CR and LF

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\r\ncd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\r\ncd" 3:int32))]
expected: "0:3"
```

#### lone CR is a line break

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab\rcd" 3:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab\rcd" 3:int32))]
expected: "1:0"
```

#### blank lines

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "a\n\n\nb" 4:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "a\n\n\nb" 4:int32))]
expected: "3:0"
```

#### BMP non-ASCII is one UTF-16 unit

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "éa" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "éa" 2:int32))]
expected: "0:2"
```

#### astral codepoint is two UTF-16 units

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "😀a" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "😀a" 2:int32))]
expected: "0:3"
```

#### astral codepoint then next line

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "😀\na" 2:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "😀\na" 2:int32))]
expected: "1:0"
```

#### offset beyond end is clamped

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "ab" 10:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "ab" 10:int32))]
expected: "0:2"
```

#### empty text

```
actual: strings.concat
  [
    literals.printInt32 (parsing.SourcePosition/line (positions.offsetToPosition "" 0:int32)),
    ":",
    literals.printInt32 (parsing.SourcePosition/column (positions.offsetToPosition "" 0:int32))]
expected: "0:0"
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
      constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}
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

### term doc comments

#### single-line description hoists to a leading '##'

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"capitalize"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          variable = model.Name{"mapFirstLetter"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"description"}},
                  model.Term{literal = model.Literal{string = "Capitalize the first letter of a string"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Capitalize the first letter of a string\nterm capitalize = mapFirstLetter"
```

#### no description: no leading '##', body prints unchanged

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"identity"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{variable = model.Name{"x"}}}
expected: "term identity = x"
```

#### description plus another key: description hoists, other key stays trailing

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"charAt"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      annotated = model.AnnotatedTerm{
        body = model.Term{
          variable = model.Name{"impl"}},
        annotation = model.Term{
          map = maps.fromList⟨model.Term⟩⟨model.Term⟩
              [
                (
                  model.Term{variable = model.Name{"description"}},
                  model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}
expected: "## Get a character by index\nterm charAt = impl@{availableSince = \"0.17.6\"}"
```

#### inner (non-outermost) description is NOT hoisted

```
actual: print.packaging.termDefinition
  (maps.empty⟨packaging.ModuleName⟩⟨string⟩, sets.empty⟨string⟩)⟨map packaging.ModuleName string⟩⟨set string⟩
  packaging.TermDefinition{
    name = model.Name{"wrapped"},
    metadata = none⟨packaging.EntityMetadata⟩,
    signature = none⟨typing.TermSignature⟩,
    body = model.Term{
      application = model.Application{
        function = model.Term{
          variable = model.Name{"f"}},
        argument = model.Term{
          annotated = model.AnnotatedTerm{
            body = model.Term{
              variable = model.Name{"x"}},
            annotation = model.Term{
              map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                  [
                    (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "inner desc"}})⟨model.Term⟩⟨model.Term⟩]}}}}}}
expected: "term wrapped = f x@{description = \"inner desc\"}"
```

#### self-recursive term description round-trips (whole module, #837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.selfrec.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"loop"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"x"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"test.selfrec.term.loop"}},
                          argument = model.Term{
                            variable = model.Name{"x"}}}}}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "Loop until done."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.selfrec.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"loop"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                lambda = model.Lambda{
                  parameter = model.Name{"x"},
                  domain = none⟨model.Type⟩,
                  body = model.Term{
                    application = model.Application{
                      function = model.Term{
                        variable = model.Name{"test.selfrec.term.loop"}},
                      argument = model.Term{
                        variable = model.Name{"x"}}}}}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (model.Term{variable = model.Name{"description"}}, model.Term{literal = model.Literal{string = "Loop until done."}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

#### term description plus another annotation key round-trips (whole module)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm2:packaging.Module. print.packaging.moduleDefinition m2)
  (parse.packaging.parseModule
    (print.packaging.moduleDefinition
      packaging.Module{
        name = packaging.ModuleName{"test.descplusann.term"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = []⟨packaging.ModuleDependency⟩,
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"impl"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                annotated = model.AnnotatedTerm{
                  body = model.Term{
                    variable = model.Name{"y"}},
                  annotation = model.Term{
                    map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                        [
                          (
                            model.Term{variable = model.Name{"description"}},
                            model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                          (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}))
expected: print.packaging.moduleDefinition
  packaging.Module{
    name = packaging.ModuleName{"test.descplusann.term"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = []⟨packaging.ModuleDependency⟩,
    definitions = [
      packaging.Definition{
        term = packaging.TermDefinition{
          name = model.Name{"impl"},
          metadata = none⟨packaging.EntityMetadata⟩,
          signature = none⟨typing.TermSignature⟩,
          body = model.Term{
            annotated = model.AnnotatedTerm{
              body = model.Term{
                variable = model.Name{"y"}},
              annotation = model.Term{
                map = maps.fromList⟨model.Term⟩⟨model.Term⟩
                    [
                      (
                        model.Term{variable = model.Name{"description"}},
                        model.Term{literal = model.Literal{string = "Get a character by index"}})⟨model.Term⟩⟨model.Term⟩,
                      (model.Term{variable = model.Name{"availableSince"}}, model.Term{literal = model.Literal{string = "0.17.6"}})⟨model.Term⟩⟨model.Term⟩]}}}}}]}
```

### type source spans

#### variable

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a")
expected: "[0,1)"
```

#### span excludes leading whitespace

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "  a")
expected: "[2,3)"
```

#### span excludes trailing whitespace

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a   ")
expected: "[0,1)"
```

#### span excludes trailing comment

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a # note\n")
expected: "[0,1)"
```

#### function type spans domain through codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,11)"
```

#### function domain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{functionDomain}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,1)"
```

#### function codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{functionCodomain}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[4,11)"
```

#### list element within codomain

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath
        paths.SubtypePath{[paths.SubtypeStep{functionCodomain}, paths.SubtypeStep{listElement}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[9,10)"
```

#### path that cannot be followed yields the last type reached

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath
        paths.SubtypePath{[paths.SubtypeStep{functionDomain}, paths.SubtypeStep{listElement}]}
        t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "a → list<b>")
expected: "[0,1)"
```

#### type application spans function through argument

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[]⟨paths.SubtypeStep⟩} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "f x")
expected: "[0,3)"
```

#### type application argument

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. optionals.match⟨parsing.SourceSpan⟩⟨string⟩
      (positions.spanAtTypePath paths.SubtypePath{[paths.SubtypeStep{applicationArgument}]} t)
      "none"
      (λsp:parsing.SourceSpan. strings.concat
          ["[", literals.printInt32 (parsing.SourceSpan/start sp), ",", literals.printInt32 (parsing.SourceSpan/end sp), ")"]))
  (core.parseTypeWithSpans "f x")
expected: "[2,3)"
```

#### strip type spans: function

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "a → list<b>")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "a → list<b>")
```

#### strip type spans: application

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "f x y")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "f x y")
```

#### strip type spans: record

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseTypeWithSpans "record{x: int32, y: list<string>}")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "record{x: int32, y: list<string>}")
```

#### plain type parse records no spans

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "a → list<b>")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseType "a → list<b>")
```

#### plain type parse records no spans in nested types

```
actual: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type t)
  (core.parseType "record{x: list<a → b>}")
expected: eithers.either⟨string⟩⟨model.Type⟩⟨string⟩
  (λe:string. e)
  (λt:model.Type. print.model.type (positions.stripTypeSpans t))
  (core.parseType "record{x: list<a → b>}")
```

#### strip spans: lambda domain

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "λx:list<int32>.x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx:list<int32>.x")
```

#### strip spans: type application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTermWithSpans "f⟨int32 → int32⟩")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f⟨int32 → int32⟩")
```

#### plain term parse records no spans in a lambda domain

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "λx:list<int32>.x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "λx:list<int32>.x")
```

#### plain term parse records no spans in a type application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "f⟨int32 → int32⟩")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "f⟨int32 → int32⟩")
```

#### plain term parse records no spans in a binding type scheme

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term t)
  (core.parseTerm "let x:(int32) := 1:int32 in x")
expected: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt:model.Term. print.model.term (positions.stripSpans t))
  (core.parseTerm "let x:(int32) := 1:int32 in x")
```

### unqualified names

#### an UNREFERENCED import's declared name never forces qualification (collision scope = referenced modules only, 2026-11-12)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.logic"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.foo"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.ambiguous"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.logic.ifElse"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.example.ambiguous\n\nimport hydra.logic\n\ntype UsesIfElse = ifElse"
```

#### the unreferenced-import case round-trips (module->print->parse with the same universe)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.logic"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.foo"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.logic"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.foo"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.foo.ifElse"}, model.Name{"hydra.foo.bar"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.ambiguous"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.logic.ifElse"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.ambiguous"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩},
            packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.logic.ifElse"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.ambiguous"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩},
              packaging.ModuleDependency{module = packaging.ModuleName{"hydra.foo"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ambiguous.UsesIfElse"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.logic.ifElse"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

#### a cross-module one-field construct over a KNOWN union type name parses as an injection, not a record (#5/#837)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. optionals.match⟨packaging.Definition⟩⟨string⟩
      (lists.head⟨packaging.Definition⟩ (packaging.Module/definitions mod2))
      "no-definitions"
      (λd:packaging.Definition. case packaging.Definition d {
          term = λtd:packaging.TermDefinition. case model.Term (packaging.TermDefinition/body td) {
                record = λ_:model.Record. "record",
                inject = λ_:model.Injection. "inject",
                _ = "not-record-or-inject"},
          _ = "not-a-term"}))
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (packaging.ModuleName{"hydra.shapes"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    (sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (packaging.ModuleName{"hydra.shapes"}, sets.fromList⟨model.Name⟩ [model.Name{"hydra.shapes.Shape"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.crossmoduleinject"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.shapes"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            term = packaging.TermDefinition{
              name = model.Name{"hydra.example.crossmoduleinject.makeCircle"},
              metadata = none⟨packaging.EntityMetadata⟩,
              signature = none⟨typing.TermSignature⟩,
              body = model.Term{
                record = model.Record{
                  typeName = model.Name{"hydra.shapes.Shape"},
                  fields = [model.Field{name = model.Name{"circle"}, term = model.Term{`unit`}}]}}}}]}))
expected: "inject"
```

#### a declared-but-unreferenced dependency colliding with a referenced one does not break print->parse->print idempotence (2026-11-12)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.used"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unreferencedclash"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      mod2)
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.used"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.unreferencedclash"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.used"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unreferencedclash"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.idempotenceclash"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.used"}, package = none⟨PackageName⟩},
          packaging.ModuleDependency{module = packaging.ModuleName{"hydra.unreferencedclash"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.idempotenceclash.UsesShared"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.used.shared"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.used"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.used.shared"}, model.Name{"hydra.used.other"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.unreferencedclash"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.unreferencedclash.shared"}, model.Name{"hydra.unreferencedclash.unrelated"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.idempotenceclash"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.used"}, package = none⟨PackageName⟩},
      packaging.ModuleDependency{module = packaging.ModuleName{"hydra.unreferencedclash"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.idempotenceclash.UsesShared"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.used.shared"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
```

#### an import's local name colliding with the module's OWN definition forces qualification

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.lib"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.ownclash"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ownclash.Widget"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              literal = model.LiteralType{
                `string`}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.lib.Widget"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.example.ownclash\n\nimport hydra.lib as lib\n\ntype Widget = string\n\ntype UsesLibWidget = lib.Widget"
```

#### own-definition/import local-name collision round-trips, resolving the bare name to the module's own definition

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.lib"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.lib"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.lib.Widget"}, model.Name{"hydra.lib.Thing"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.ownclash"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ownclash.Widget"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  literal = model.LiteralType{
                    `string`}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.lib.Widget"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.ownclash"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ownclash.Widget"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    literal = model.LiteralType{
                      `string`}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.lib.Widget"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.ownclash"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.lib"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ownclash.Widget"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      literal = model.LiteralType{
                        `string`}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}},
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.ownclash.UsesLibWidget"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.lib.Widget"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```

#### a same-local-name module that is NOT imported does not block bareness (scoped collision check)

```
actual: print.packaging.moduleDefinitionWith
  (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
    [
      (
        packaging.ModuleName{"hydra.logic"},
        sets.fromList⟨model.Name⟩
          [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
      (
        packaging.ModuleName{"hydra.unrelated"},
        sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
  packaging.Module{
    name = packaging.ModuleName{"hydra.example.unimported"},
    metadata = none⟨packaging.EntityMetadata⟩,
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩}],
    definitions = [
      packaging.Definition{
        type = packaging.TypeDefinition{
          name = model.Name{"hydra.example.unimported.UsesIfElse"},
          metadata = none⟨packaging.EntityMetadata⟩,
          body = model.TypeScheme{
            variables = []⟨model.Name⟩,
            body = model.Type{
              variable = model.Name{"hydra.logic.ifElse"}},
            constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}
expected: "# hydra-syntax: 2\nmodule hydra.example.unimported\n\nimport hydra.logic\n\ntype UsesIfElse = ifElse"
```

#### scoped-collision bare module round-trips (module->print->parse with the same universe)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λmod2:packaging.Module. strings.concat
      [
        packaging.ModuleName/ (packaging.Module/name mod2),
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
            (packaging.Module/definitions mod2))])
  (parse.packaging.parseModuleWith
    (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
      [
        (
          packaging.ModuleName{"hydra.logic"},
          sets.fromList⟨model.Name⟩
            [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
        (
          packaging.ModuleName{"hydra.unrelated"},
          sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
    sets.empty⟨model.Name⟩
    (print.packaging.moduleDefinitionWith
      (maps.fromList⟨packaging.ModuleName⟩⟨set model.Name⟩
        [
          (
            packaging.ModuleName{"hydra.logic"},
            sets.fromList⟨model.Name⟩
              [model.Name{"hydra.logic.ifElse"}, model.Name{"hydra.logic.and"}, model.Name{"hydra.logic.or"}])⟨packaging.ModuleName⟩⟨set model.Name⟩,
          (
            packaging.ModuleName{"hydra.unrelated"},
            sets.fromList⟨model.Name⟩ [model.Name{"hydra.unrelated.ifElse"}, model.Name{"hydra.unrelated.somethingElse"}])⟨packaging.ModuleName⟩⟨set model.Name⟩])
      packaging.Module{
        name = packaging.ModuleName{"hydra.example.unimported"},
        metadata = none⟨packaging.EntityMetadata⟩,
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩}],
        definitions = [
          packaging.Definition{
            type = packaging.TypeDefinition{
              name = model.Name{"hydra.example.unimported.UsesIfElse"},
              metadata = none⟨packaging.EntityMetadata⟩,
              body = model.TypeScheme{
                variables = []⟨model.Name⟩,
                body = model.Type{
                  variable = model.Name{"hydra.logic.ifElse"}},
                constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))
expected: strings.concat
  [
    packaging.ModuleName/
      (packaging.Module/name
        packaging.Module{
          name = packaging.ModuleName{"hydra.example.unimported"},
          metadata = none⟨packaging.EntityMetadata⟩,
          dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩}],
          definitions = [
            packaging.Definition{
              type = packaging.TypeDefinition{
                name = model.Name{"hydra.example.unimported.UsesIfElse"},
                metadata = none⟨packaging.EntityMetadata⟩,
                body = model.TypeScheme{
                  variables = []⟨model.Name⟩,
                  body = model.Type{
                    variable = model.Name{"hydra.logic.ifElse"}},
                  constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}),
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
        (packaging.Module/definitions
          packaging.Module{
            name = packaging.ModuleName{"hydra.example.unimported"},
            metadata = none⟨packaging.EntityMetadata⟩,
            dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"hydra.logic"}, package = none⟨PackageName⟩}],
            definitions = [
              packaging.Definition{
                type = packaging.TypeDefinition{
                  name = model.Name{"hydra.example.unimported.UsesIfElse"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  body = model.TypeScheme{
                    variables = []⟨model.Name⟩,
                    body = model.Type{
                      variable = model.Name{"hydra.logic.ifElse"}},
                    constraints = maps.empty⟨model.Name⟩⟨TypeVariableConstraints⟩}}}]}))]
```
