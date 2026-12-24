<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / comment discarding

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

### comment discarding

#### a '#' comment before a term definition's body is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.term\n\nterm greeting =\n  # Say hello to the given name\n  \"Hello\"")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.term\n\nterm greeting =\n  \"Hello\"")
```

#### a '#' comment before a type definition's body is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.type\n\ntype Age =\n  # A person's age in whole years, never negative\n  int32")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.type\n\ntype Age =\n  int32")
```

#### a '#' comment before a let body is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    # Return the bound value unchanged\n    x")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.let\n\nterm compute =\n  let x := 1 in\n    x")
```

#### a '#' comment before a lambda body is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.lambda\n\nterm double = λx.\n  # Return the parameter unchanged\n  x")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.lambda\n\nterm double = λx.\n  x")
```

#### a '#' comment before a case alternative's body is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    # The boolean true case\n    \"yes\",\n  false = \"no\"}")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.case\n\nterm describe = cases(Bool){\n  true =\n    \"yes\",\n  false = \"no\"}")
```

#### a '#' comment between list elements is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.list\n\nterm xs = [1, # one\n  2]")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule "# hydra-syntax: 2\nmodule test.comment.list\n\nterm xs = [1, 2]")
```

#### a '##' doc comment is kept while a '#' body comment is discarded

```
actual: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  # Returns a greeting string\n  \"Hello\"")
expected: eithers.either⟨string⟩⟨packaging.Module⟩⟨string⟩
  (λe:string. e)
  (λm:packaging.Module. print.packaging.moduleDefinition m)
  (parse.packaging.parseModule
    "# hydra-syntax: 2\nmodule test.comment.withdoc\n\n## Says hello\nterm greeting =\n  \"Hello\"")
```
