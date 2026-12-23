<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.syntax / comment preservation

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
