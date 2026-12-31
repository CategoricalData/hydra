<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / primitive signature syntax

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

### primitive signature syntax

#### a primitive's named-parameter signature with '@param'/'@return' doc lines round-trips (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "module test.alpha\n\n## Test whether a character is alphabetic.\n##\n## @param char: the character to test, as a Unicode code point\n## @return true if the character is alphabetic\nprimitive isAlpha (char: int32) : boolean")
expected: "# hydra-syntax: 3\nmodule test.alpha\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\n## Test whether a character is alphabetic.\n##\n## @param char: the character to test, as a Unicode code point\n## @return true if the character is alphabetic\nprimitive isAlpha : (char: int32) → boolean"
```

#### a primitive's multi-parameter named signature round-trips with no doc comment (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.multi\n\nprimitive add (x: int32, y: int32) : int32")
expected: "# hydra-syntax: 3\nmodule test.multi\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive add : (x: int32) → (y: int32) → int32"
```

#### a primitive's zero-parameter named signature round-trips (#837 card 87)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.noparam\n\nprimitive currentTime () : int32")
expected: "# hydra-syntax: 3\nmodule test.noparam\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive currentTime : int32"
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

#### a primitive parameter named like a reserved word round-trips (#999)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.reserved\n\nprimitive f (`type`: int32, `list`: string) : string")
expected: "# hydra-syntax: 2\nmodule test.reserved\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive f : (`type`: int32) → (`list`: string) → string"
```

#### a primitive signature with a type variable named 'lazy' round-trips (#999)

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "module test.lazyvar\n\nprimitive i : ∀lazy. (x: `lazy`) → `lazy`")
expected: "# hydra-syntax: 2\nmodule test.lazyvar\n\nimport hydra.core.model as model\nimport hydra.core.packaging as packaging\nimport hydra.core.typing as typing\n\nprimitive i : ∀lazy. (x: `lazy`) → `lazy`"
```
