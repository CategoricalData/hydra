<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / optional field omission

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
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨packaging.PackageName⟩}],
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
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨packaging.PackageName⟩}],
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
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨packaging.PackageName⟩}],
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
        dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨packaging.PackageName⟩}],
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
    dependencies = [packaging.ModuleDependency{module = packaging.ModuleName{"demo.pets"}, package = none⟨packaging.PackageName⟩}],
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
