<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.formatting

Generated from the kernel test module `hydra.core.test.formatting` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/formatting.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.formatting as formatting
import hydra.core.model as model
import hydra.core.names as names
import hydra.core.testing as testing
import hydra.core.util as util
```

## formatting

### case conversion

#### #1 (lower_snake_case -> UPPER_SNAKE_CASE)

```
actual: formatting.convertCase util.CaseConvention{lowerSnake} util.CaseConvention{upperSnake} "a_hello_world_42_a42_42a_b"
expected: "A_HELLO_WORLD_42_A42_42A_B"
```

#### #2 (lower_snake_case -> camelCase)

```
actual: formatting.convertCase util.CaseConvention{lowerSnake} util.CaseConvention{camel} "a_hello_world_42_a42_42a_b"
expected: "aHelloWorld42A4242aB"
```

#### #3 (lower_snake_case -> PascalCase)

```
actual: formatting.convertCase util.CaseConvention{lowerSnake} util.CaseConvention{pascal} "a_hello_world_42_a42_42a_b"
expected: "AHelloWorld42A4242aB"
```

#### #4 (lower_snake_case -> lower_snake_case)

```
actual: formatting.convertCase util.CaseConvention{lowerSnake} util.CaseConvention{lowerSnake} "a_hello_world_42_a42_42a_b"
expected: "a_hello_world_42_a42_42a_b"
```

#### #17 (lower_snake_case -> UPPER-DASHED-CASE)

```
actual: formatting.convertCase util.CaseConvention{lowerSnake} util.CaseConvention{upperDashed} "a_hello_world_42_a42_42a_b"
expected: "A-HELLO-WORLD-42-A42-42A-B"
```

#### #5 (UPPER_SNAKE_CASE -> lower_snake_case)

```
actual: formatting.convertCase util.CaseConvention{upperSnake} util.CaseConvention{lowerSnake} "A_HELLO_WORLD_42_A42_42A_B"
expected: "a_hello_world_42_a42_42a_b"
```

#### #6 (UPPER_SNAKE_CASE -> camelCase)

```
actual: formatting.convertCase util.CaseConvention{upperSnake} util.CaseConvention{camel} "A_HELLO_WORLD_42_A42_42A_B"
expected: "aHelloWorld42A4242aB"
```

#### #7 (UPPER_SNAKE_CASE -> PascalCase)

```
actual: formatting.convertCase util.CaseConvention{upperSnake} util.CaseConvention{pascal} "A_HELLO_WORLD_42_A42_42A_B"
expected: "AHelloWorld42A4242aB"
```

#### #8 (UPPER_SNAKE_CASE -> UPPER_SNAKE_CASE)

```
actual: formatting.convertCase util.CaseConvention{upperSnake} util.CaseConvention{upperSnake} "A_HELLO_WORLD_42_A42_42A_B"
expected: "A_HELLO_WORLD_42_A42_42A_B"
```

#### #18 (UPPER_SNAKE_CASE -> UPPER-DASHED-CASE)

```
actual: formatting.convertCase util.CaseConvention{upperSnake} util.CaseConvention{upperDashed} "A_HELLO_WORLD_42_A42_42A_B"
expected: "A-HELLO-WORLD-42-A42-42A-B"
```

#### #9 (camelCase -> lower_snake_case)

```
actual: formatting.convertCase util.CaseConvention{camel} util.CaseConvention{lowerSnake} "aHelloWorld42A4242aB"
expected: "a_hello_world42_a4242a_b"
```

#### #10 (camelCase -> UPPER_SNAKE_CASE)

```
actual: formatting.convertCase util.CaseConvention{camel} util.CaseConvention{upperSnake} "aHelloWorld42A4242aB"
expected: "A_HELLO_WORLD42_A4242A_B"
```

#### #11 (camelCase -> PascalCase)

```
actual: formatting.convertCase util.CaseConvention{camel} util.CaseConvention{pascal} "aHelloWorld42A4242aB"
expected: "AHelloWorld42A4242aB"
```

#### #12 (camelCase -> camelCase)

```
actual: formatting.convertCase util.CaseConvention{camel} util.CaseConvention{camel} "aHelloWorld42A4242aB"
expected: "aHelloWorld42A4242aB"
```

#### #19 (camelCase -> UPPER-DASHED-CASE)

```
actual: formatting.convertCase util.CaseConvention{camel} util.CaseConvention{upperDashed} "aHelloWorld42A4242aB"
expected: "A-HELLO-WORLD42-A4242A-B"
```

#### #13 (PascalCase -> lower_snake_case)

```
actual: formatting.convertCase util.CaseConvention{pascal} util.CaseConvention{lowerSnake} "AHelloWorld42A4242aB"
expected: "a_hello_world42_a4242a_b"
```

#### #14 (PascalCase -> UPPER_SNAKE_CASE)

```
actual: formatting.convertCase util.CaseConvention{pascal} util.CaseConvention{upperSnake} "AHelloWorld42A4242aB"
expected: "A_HELLO_WORLD42_A4242A_B"
```

#### #15 (PascalCase -> camelCase)

```
actual: formatting.convertCase util.CaseConvention{pascal} util.CaseConvention{camel} "AHelloWorld42A4242aB"
expected: "aHelloWorld42A4242aB"
```

#### #16 (PascalCase -> PascalCase)

```
actual: formatting.convertCase util.CaseConvention{pascal} util.CaseConvention{pascal} "AHelloWorld42A4242aB"
expected: "AHelloWorld42A4242aB"
```

#### #20 (PascalCase -> UPPER-DASHED-CASE)

```
actual: formatting.convertCase util.CaseConvention{pascal} util.CaseConvention{upperDashed} "AHelloWorld42A4242aB"
expected: "A-HELLO-WORLD42-A4242A-B"
```

#### #21 (UPPER-DASHED-CASE -> lower_snake_case)

```
actual: formatting.convertCase util.CaseConvention{upperDashed} util.CaseConvention{lowerSnake} "A-HELLO-WORLD-42-A42-42A-B"
expected: "a_hello_world_42_a42_42a_b"
```

#### #22 (UPPER-DASHED-CASE -> UPPER_SNAKE_CASE)

```
actual: formatting.convertCase util.CaseConvention{upperDashed} util.CaseConvention{upperSnake} "A-HELLO-WORLD-42-A42-42A-B"
expected: "A_HELLO_WORLD_42_A42_42A_B"
```

#### #23 (UPPER-DASHED-CASE -> camelCase)

```
actual: formatting.convertCase util.CaseConvention{upperDashed} util.CaseConvention{camel} "A-HELLO-WORLD-42-A42-42A-B"
expected: "aHelloWorld42A4242aB"
```

#### #24 (UPPER-DASHED-CASE -> PascalCase)

```
actual: formatting.convertCase util.CaseConvention{upperDashed} util.CaseConvention{pascal} "A-HELLO-WORLD-42-A42-42A-B"
expected: "AHelloWorld42A4242aB"
```

#### #25 (UPPER-DASHED-CASE -> UPPER-DASHED-CASE)

```
actual: formatting.convertCase util.CaseConvention{upperDashed} util.CaseConvention{upperDashed} "A-HELLO-WORLD-42-A42-42A-B"
expected: "A-HELLO-WORLD-42-A42-42A-B"
```

### name to upper-dashed

#### #1 (hydra.core.lib.lists.concat.emptyLists)

```
actual: names.nameToUpperDashed model.Name{"hydra.core.lib.lists.concat.emptyLists"}
expected: "HYDRA-CORE-LIB-LISTS-CONCAT-EMPTY-LISTS"
```

#### #2 (hydra.core.model.Name)

```
actual: names.nameToUpperDashed model.Name{"hydra.core.model.Name"}
expected: "HYDRA-CORE-MODEL-NAME"
```

#### #3 (singlePart)

```
actual: names.nameToUpperDashed model.Name{"singlePart"}
expected: "SINGLE-PART"
```
