<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / parseModules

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

#### parseModules desugars a projection chain through an imported type (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u as u\n\nterm mk = λp. u.Person/info/email p\n")⟨string⟩⟨string⟩])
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
                    parameter = model.Name{"p"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = model.Name{"test.u.Info"},
                            fieldName = model.Name{"email"}}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = model.Name{"test.u.Person"},
                                fieldName = model.Name{"info"}}},
                            argument = model.Term{
                              variable = model.Name{"p"}}}}}}}}}}]}),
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
                      parameter = model.Name{"p"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            project = model.Projection{
                              typeName = model.Name{"test.u.Info"},
                              fieldName = model.Name{"email"}}},
                          argument = model.Term{
                            application = model.Application{
                              function = model.Term{
                                project = model.Projection{
                                  typeName = model.Name{"test.u.Person"},
                                  fieldName = model.Name{"info"}}},
                              argument = model.Term{
                                variable = model.Name{"p"}}}}}}}}}}]}))]
```

#### parseModules rejects a projection chain through a list (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λp. Person/tags/x p\n")⟨string⟩⟨string⟩])
expected: "v.hydra: test.v.mk: projection chain step test.u.Person/tags has list type; a chain steps only through record types"
```

#### parseModules rejects a projection chain through an optional (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λp. Person/maybe/email p\n")⟨string⟩⟨string⟩])
expected: "v.hydra: test.v.mk: projection chain step test.u.Person/maybe has optional type; a chain steps only through record types"
```

#### parseModules rejects a projection chain whose step names a missing field (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λp. Person/nope/email p\n")⟨string⟩⟨string⟩])
expected: "v.hydra: test.v.mk: projection chain: type test.u.Person has no field nope"
```

#### parseModules desugars an applied three-step projection chain (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λp. Person/info/owner/name p\n")⟨string⟩⟨string⟩])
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
                    parameter = model.Name{"p"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = model.Name{"test.u.Owner"},
                            fieldName = model.Name{"name"}}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = model.Name{"test.u.Info"},
                                fieldName = model.Name{"owner"}}},
                            argument = model.Term{
                              application = model.Application{
                                function = model.Term{
                                  project = model.Projection{
                                    typeName = model.Name{"test.u.Person"},
                                    fieldName = model.Name{"info"}}},
                                argument = model.Term{
                                  variable = model.Name{"p"}}}}}}}}}}}}]}),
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
                      parameter = model.Name{"p"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            project = model.Projection{
                              typeName = model.Name{"test.u.Owner"},
                              fieldName = model.Name{"name"}}},
                          argument = model.Term{
                            application = model.Application{
                              function = model.Term{
                                project = model.Projection{
                                  typeName = model.Name{"test.u.Info"},
                                  fieldName = model.Name{"owner"}}},
                              argument = model.Term{
                                application = model.Application{
                                  function = model.Term{
                                    project = model.Projection{
                                      typeName = model.Name{"test.u.Person"},
                                      fieldName = model.Name{"info"}}},
                                  argument = model.Term{
                                    variable = model.Name{"p"}}}}}}}}}}}}]}))]
```

#### parseModules desugars an applied two-step projection chain (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = λp. Person/info/email p\n")⟨string⟩⟨string⟩])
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
                    parameter = model.Name{"p"},
                    domain = none⟨model.Type⟩,
                    body = model.Term{
                      application = model.Application{
                        function = model.Term{
                          project = model.Projection{
                            typeName = model.Name{"test.u.Info"},
                            fieldName = model.Name{"email"}}},
                        argument = model.Term{
                          application = model.Application{
                            function = model.Term{
                              project = model.Projection{
                                typeName = model.Name{"test.u.Person"},
                                fieldName = model.Name{"info"}}},
                            argument = model.Term{
                              variable = model.Name{"p"}}}}}}}}}}]}),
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
                      parameter = model.Name{"p"},
                      domain = none⟨model.Type⟩,
                      body = model.Term{
                        application = model.Application{
                          function = model.Term{
                            project = model.Projection{
                              typeName = model.Name{"test.u.Info"},
                              fieldName = model.Name{"email"}}},
                          argument = model.Term{
                            application = model.Application{
                              function = model.Term{
                                project = model.Projection{
                                  typeName = model.Name{"test.u.Person"},
                                  fieldName = model.Name{"info"}}},
                              argument = model.Term{
                                variable = model.Name{"p"}}}}}}}}}}]}))]
```

#### parseModules desugars an unapplied projection chain to functions.compose (#949)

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
      (
        "u.hydra",
        "module test.u\n\ntype Person = record{info: Info, tags: list string, maybe: optional Info}\n\ntype Info = record{email: string, owner: Owner}\n\ntype Owner = record{name: string}\n")⟨string⟩⟨string⟩,
      ("v.hydra", "module test.v\n\nimport test.u\n\nterm mk = Person/info/email\n")⟨string⟩⟨string⟩])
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
                  application = model.Application{
                    function = model.Term{
                      application = model.Application{
                        function = model.Term{
                          variable = model.Name{"hydra.core.lib.functions.compose"}},
                        argument = model.Term{
                          project = model.Projection{
                            typeName = model.Name{"test.u.Info"},
                            fieldName = model.Name{"email"}}}}},
                    argument = model.Term{
                      project = model.Projection{
                        typeName = model.Name{"test.u.Person"},
                        fieldName = model.Name{"info"}}}}}}}]}),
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
                    application = model.Application{
                      function = model.Term{
                        application = model.Application{
                          function = model.Term{
                            variable = model.Name{"hydra.core.lib.functions.compose"}},
                          argument = model.Term{
                            project = model.Projection{
                              typeName = model.Name{"test.u.Info"},
                              fieldName = model.Name{"email"}}}}},
                      argument = model.Term{
                        project = model.Projection{
                          typeName = model.Name{"test.u.Person"},
                          fieldName = model.Name{"info"}}}}}}}]}))]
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
