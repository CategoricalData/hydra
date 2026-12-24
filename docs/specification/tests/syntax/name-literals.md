<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / name literals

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

### name literals

#### qualified name literal

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "&hydra.core.model.Term")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"hydra.core.model.Name"},
      body = model.Term{literal = model.Literal{string = "hydra.core.model.Term"}}}}
```

#### unqualified name literal outside a module is taken verbatim (nothing to resolve against)

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "&cx")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"hydra.core.model.Name"},
      body = model.Term{literal = model.Literal{string = "cx"}}}}
```

#### string-literal name literal is always verbatim

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "&\"weird name\"")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"hydra.core.model.Name"},
      body = model.Term{literal = model.Literal{string = "weird name"}}}}
```

#### backticked name literal admits any name

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "&`weird name`")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"hydra.core.model.Name"},
      body = model.Term{literal = model.Literal{string = "weird name"}}}}
```

#### backticked name literal admits a reserved word

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "&`type`")
expected: print.model.term
  model.Term{
    wrap = model.WrappedTerm{
      typeName = model.Name{"hydra.core.model.Name"},
      body = model.Term{literal = model.Literal{string = "type"}}}}
```

#### name literal as a function argument

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "f &x")
expected: print.model.term
  model.Term{
    application = model.Application{
      function = model.Term{variable = model.Name{"f"}},
      argument = model.Term{
        wrap = model.WrappedTerm{
          typeName = model.Name{"hydra.core.model.Name"},
          body = model.Term{
            literal = model.Literal{
              string = "x"}}}}}}
```

#### name literal as a record field value

```
actual: eithers.either⟨string⟩⟨model.Term⟩⟨string⟩
  (λe:string. e)
  (λt2:model.Term. print.model.term t2)
  (core.parseTerm "hydra.core.model.Type{variable = &hydra.core.graph.Graph}")
expected: print.model.term
  model.Term{
    record = model.Record{
      typeName = model.Name{"hydra.core.model.Type"},
      fields = [
        model.Field{
          name = model.Name{"variable"},
          term = model.Term{
            wrap = model.WrappedTerm{
              typeName = model.Name{"hydra.core.model.Name"},
              body = model.Term{
                literal = model.Literal{
                  string = "hydra.core.graph.Graph"}}}}}]}}
```

#### name literal resolves to the module's own definition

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
    [("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = &base\n")⟨string⟩⟨string⟩])
expected: strings.concat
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
                name = model.Name{"test.a.n"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "test.a.base"}}}}}}]}),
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
                  name = model.Name{"test.a.n"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"hydra.core.model.Name"},
                      body = model.Term{
                        literal = model.Literal{
                          string = "test.a.base"}}}}}}]}))]
```

#### name literal resolves through an import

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
      ("a.hydra", "module test.a\n\nimport test.b\n\nterm n = &helper\n")⟨string⟩⟨string⟩,
      ("b.hydra", "module test.b\n\nterm helper = 1:int32\n")⟨string⟩⟨string⟩])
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
                    name = model.Name{"test.a.n"},
                    metadata = none⟨packaging.EntityMetadata⟩,
                    signature = none⟨typing.TermSignature⟩,
                    body = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "test.b.helper"}}}}}}]}),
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
                      name = model.Name{"test.a.n"},
                      metadata = none⟨packaging.EntityMetadata⟩,
                      signature = none⟨typing.TermSignature⟩,
                      body = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "test.b.helper"}}}}}}]}))],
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
                    body = model.Term{
                      literal = model.Literal{
                        integer = model.IntegerValue{
                          int32 = 1:int32}}}}}]}),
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
                      body = model.Term{
                        literal = model.Literal{
                          integer = model.IntegerValue{
                            int32 = 1:int32}}}}}]}))]]
```

#### name literal is not captured by a local binder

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
    [("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = λbase. &base\n")⟨string⟩⟨string⟩])
expected: strings.concat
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
                name = model.Name{"test.a.n"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  lambda = model.Lambda{
                    parameter = model.Name{"base"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      wrap = model.WrappedTerm{
                        typeName = model.Name{"hydra.core.model.Name"},
                        body = model.Term{
                          literal = model.Literal{
                            string = "test.a.base"}}}}}}}}]}),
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
                  name = model.Name{"test.a.n"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    lambda = model.Lambda{
                      parameter = model.Name{"base"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        wrap = model.WrappedTerm{
                          typeName = model.Name{"hydra.core.model.Name"},
                          body = model.Term{
                            literal = model.Literal{
                              string = "test.a.base"}}}}}}}}]}))]
```

#### string-literal name literal is verbatim inside a module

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
    [("a.hydra", "module test.a\n\nterm base = 1:int32\nterm n = &\"base\"\n")⟨string⟩⟨string⟩])
expected: strings.concat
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
                name = model.Name{"test.a.n"},
                metadata = none⟨packaging.EntityMetadata⟩,
                signature = none⟨typing.TermSignature⟩,
                body = model.Term{
                  wrap = model.WrappedTerm{
                    typeName = model.Name{"hydra.core.model.Name"},
                    body = model.Term{
                      literal = model.Literal{
                        string = "base"}}}}}}]}),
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
                  name = model.Name{"test.a.n"},
                  metadata = none⟨packaging.EntityMetadata⟩,
                  signature = none⟨typing.TermSignature⟩,
                  body = model.Term{
                    wrap = model.WrappedTerm{
                      typeName = model.Name{"hydra.core.model.Name"},
                      body = model.Term{
                        literal = model.Literal{
                          string = "base"}}}}}}]}))]
```

#### unresolvable name literal is an error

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
  (parse.packaging.parseModules []⟨packaging.Module⟩ [("a.hydra", "module test.a\n\nterm n = &nope\n")⟨string⟩⟨string⟩])
expected: "a.hydra: unresolved bare name reference: 'nope' is not a local binder, not one of the module's own definitions, and not declared by any module in scope"
```
