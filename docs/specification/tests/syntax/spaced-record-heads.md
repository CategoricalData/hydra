<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / spaced record heads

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

### spaced record heads

#### a spaced head over a record type is a record, fields in the type's order

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.last⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λb0:model.Term.
        let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
              lambda = λl:model.Lambda. peel (model.Lambda/body l),
              _ = p} in
        let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
              record = λr:model.Record. strings.concat
                    [
                      "record ",
                      model.Name/ (model.Record/typeName r),
                      " ",
                      strings.join
                        ","
                        (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
              inject = λi:model.Injection. strings.concat
                    ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
              application = λ_:model.Application. "application",
              annotated = λ_:model.AnnotatedTerm. "annotated",
              _ = "other"} in
        leaf (peel b0)))
  (parse.packaging.parseModuleWithTypes
    maps.empty⟨packaging.ModuleName⟩⟨set model.Name⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    "module demo.pets\n\ntype Pet = record{name: string, age: int32}\n\ntype Color = union{red: unit, green: unit}\n\nterm t = Pet {age = 3:int32, name = \"Rex\"}")
expected: "record demo.pets.Pet name,age"
```

#### a spaced head over a union type is an injection

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.last⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λb0:model.Term.
        let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
              lambda = λl:model.Lambda. peel (model.Lambda/body l),
              _ = p} in
        let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
              record = λr:model.Record. strings.concat
                    [
                      "record ",
                      model.Name/ (model.Record/typeName r),
                      " ",
                      strings.join
                        ","
                        (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
              inject = λi:model.Injection. strings.concat
                    ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
              application = λ_:model.Application. "application",
              annotated = λ_:model.AnnotatedTerm. "annotated",
              _ = "other"} in
        leaf (peel b0)))
  (parse.packaging.parseModuleWithTypes
    maps.empty⟨packaging.ModuleName⟩⟨set model.Name⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    "module demo.pets\n\ntype Pet = record{name: string, age: int32}\n\ntype Color = union{red: unit, green: unit}\n\nterm t = Color {red = unit}")
expected: "inject demo.pets.Color red"
```

#### a spaced head whose name is locally bound stays an application

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.last⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λb0:model.Term.
        let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
              lambda = λl:model.Lambda. peel (model.Lambda/body l),
              _ = p} in
        let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
              record = λr:model.Record. strings.concat
                    [
                      "record ",
                      model.Name/ (model.Record/typeName r),
                      " ",
                      strings.join
                        ","
                        (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
              inject = λi:model.Injection. strings.concat
                    ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
              application = λ_:model.Application. "application",
              annotated = λ_:model.AnnotatedTerm. "annotated",
              _ = "other"} in
        leaf (peel b0)))
  (parse.packaging.parseModuleWithTypes
    maps.empty⟨packaging.ModuleName⟩⟨set model.Name⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    "module demo.pets\n\ntype Pet = record{name: string, age: int32}\n\ntype Color = union{red: unit, green: unit}\n\nterm t = λPet, age. Pet {age = age}")
expected: "application"
```

#### a spaced head over a term name stays an application

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.last⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λb0:model.Term.
        let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
              lambda = λl:model.Lambda. peel (model.Lambda/body l),
              _ = p} in
        let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
              record = λr:model.Record. strings.concat
                    [
                      "record ",
                      model.Name/ (model.Record/typeName r),
                      " ",
                      strings.join
                        ","
                        (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
              inject = λi:model.Injection. strings.concat
                    ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
              application = λ_:model.Application. "application",
              annotated = λ_:model.AnnotatedTerm. "annotated",
              _ = "other"} in
        leaf (peel b0)))
  (parse.packaging.parseModuleWithTypes
    maps.empty⟨packaging.ModuleName⟩⟨set model.Name⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    "module demo.pets\n\ntype Pet = record{name: string, age: int32}\n\ntype Color = union{red: unit, green: unit}\n\nterm age = 3:int32\n\nterm foo = λx. x\n\nterm t = foo {age = age}")
expected: "application"
```

#### a spaced brace that is not field-shaped stays an application

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. optionals.match⟨model.Term⟩⟨string⟩
      (lists.last⟨model.Term⟩
        (optionals.givens⟨model.Term⟩
          (lists.map⟨packaging.Definition⟩⟨optional model.Term⟩
            (λd:packaging.Definition. case packaging.Definition d {
                term = λtd:packaging.TermDefinition. given (packaging.TermDefinition/body td),
                _ = none⟨model.Term⟩})
            (packaging.Module/definitions m))))
      "no-term-definitions"
      (λb0:model.Term.
        let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
              lambda = λl:model.Lambda. peel (model.Lambda/body l),
              _ = p} in
        let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
              record = λr:model.Record. strings.concat
                    [
                      "record ",
                      model.Name/ (model.Record/typeName r),
                      " ",
                      strings.join
                        ","
                        (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
              inject = λi:model.Injection. strings.concat
                    ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
              application = λ_:model.Application. "application",
              annotated = λ_:model.AnnotatedTerm. "annotated",
              _ = "other"} in
        leaf (peel b0)))
  (parse.packaging.parseModuleWithTypes
    maps.empty⟨packaging.ModuleName⟩⟨set model.Name⟩
    maps.empty⟨model.Name⟩⟨model.Type⟩
    "module demo.pets\n\ntype Pet = record{name: string, age: int32}\n\ntype Color = union{red: unit, green: unit}\n\nterm t = Pet {1:int32, 2:int32}")
expected: "application"
```

#### without a schema the spaced head stays an application

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λb0:model.Term.
    let peel:(model.Term → model.Term) := λp:model.Term. case model.Term p {
          lambda = λl:model.Lambda. peel (model.Lambda/body l),
          _ = p} in
    let leaf:(model.Term → string) := λb:model.Term. case model.Term b {
          record = λr:model.Record. strings.concat
                [
                  "record ",
                  model.Name/ (model.Record/typeName r),
                  " ",
                  strings.join
                    ","
                    (lists.map⟨model.Field⟩⟨string⟩ (λf:model.Field. model.Name/ (model.Field/name f)) (model.Record/fields r))],
          inject = λi:model.Injection. strings.concat
                ["inject ", model.Name/ (model.Injection/typeName i), " ", model.Name/ (model.Field/name (model.Injection/field i))],
          application = λ_:model.Application. "application",
          annotated = λ_:model.AnnotatedTerm. "annotated",
          _ = "other"} in
    leaf (peel b0))
  (core.parseTerm "Pet {name = \"Ann\"}")
expected: "application"
```
