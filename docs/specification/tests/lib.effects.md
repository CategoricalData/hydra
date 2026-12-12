<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.effects

Generated from the kernel test module `hydra.core.test.lib.effects` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/effects.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.file as file
import hydra.core.lib.effects as effects
import hydra.core.lib.eithers as eithers
import hydra.core.lib.files as files
import hydra.core.lib.optionals as optionals
import hydra.core.lib.strings as strings
import hydra.core.lib.text as text
import hydra.core.model as model
import hydra.core.testing as testing
```

## hydra.core.lib.effects primitives

### appliesEffectfulFunctionToEffectfulArgument

#### apply applies an effectful function to an effectful argument

**Provisions**: `model.Name{"hydra.core.lib.effects.apply.appliesEffectfulFunctionToEffectfulArgument"}`

```
actual: effects.apply⟨string⟩⟨string⟩
  (effects.pure⟨string → string⟩ (λs:string. strings.concat2 ">" s))
  (effects.pure⟨string⟩ "y")
expected: ">y"
```

### threadsResultIntoNextEffect

#### bind threads a pure value into the next effect

**Provisions**: `model.Name{"hydra.core.lib.effects.bind.threadsResultIntoNextEffect"}`

```
actual: effects.bind⟨string⟩⟨string⟩ (effects.pure⟨string⟩ "abc") (λs:string. effects.pure⟨string⟩ (strings.concat2 s "!"))
expected: "abc!"
```

### performsEffectsInOrderExactlyOnce

#### bind performs the first effect before the second, each once

**Provisions**: `model.Name{"hydra.core.lib.effects.bind.performsEffectsInOrderExactlyOnce"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/bind-order.txt"} "":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
      (files.appendFile
        file.FilePath{"/tmp/hydra-testing/bind-order.txt"}
        "QQ==":binary)
      (λ`_a`:either hydra.core.error.file.FileError unit. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
          (files.appendFile
            file.FilePath{"/tmp/hydra-testing/bind-order.txt"}
            "Qg==":binary)
          (λ`_b`:either hydra.core.error.file.FileError unit. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
              (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
                  (λ`_e`:hydra.core.error.file.FileError. "ERR")
                  (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                      (λ`_e`:string. "<decode error>")
                      (λs:string. s)
                      (text.decodeUtf8 b))
                  r)
              (files.readFile
                file.FilePath{"/tmp/hydra-testing/bind-order.txt"}))))
expected: "AB"
```

### sequencesTwoKleisliArrows

#### compose runs two Kleisli arrows in sequence

**Provisions**: `model.Name{"hydra.core.lib.effects.compose.sequencesTwoKleisliArrows"}`

```
actual: effects.compose⟨string⟩⟨string⟩⟨string⟩
  (λa:string. effects.pure⟨string⟩ (strings.concat2 a "1"))
  (λb:string. effects.pure⟨string⟩ (strings.concat2 b "2"))
  "n"
expected: "n12"
```

### sequencesEffectReturningStepOverList

#### foldl sequences an effect-returning step over a list

**Provisions**: `model.Name{"hydra.core.lib.effects.foldList.sequencesEffectReturningStepOverList"}`

```
actual: effects.foldList⟨string⟩⟨string⟩
  (λacc:string, x:string. effects.pure⟨string⟩ (strings.concat2 acc x))
  ""
  ["a", "b", "c"]
expected: "abc"
```

### performsElementEffectsLeftToRightExactlyOnce

#### foldList performs element effects left-to-right, each once

**Provisions**: `model.Name{"hydra.core.lib.effects.foldList.performsElementEffectsLeftToRightExactlyOnce"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/fold-order.txt"} "":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨string⟩⟨string⟩
      (effects.foldList⟨string⟩⟨binary⟩
        (λacc:string, x:binary. effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
            (files.appendFile
              file.FilePath{"/tmp/hydra-testing/fold-order.txt"}
              x)
            (λ`_a`:either hydra.core.error.file.FileError unit. effects.pure⟨string⟩ acc))
        ""
        ["QQ==":binary, "Qg==":binary, "Qw==":binary])
      (λ`_f`:string. effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/fold-order.txt"})))
expected: "ABC"
```

### appliesPureFunctionToEffectResult

#### map applies a pure function to an effect result

**Provisions**: `model.Name{"hydra.core.lib.effects.map.appliesPureFunctionToEffectResult"}`

```
actual: effects.map⟨string⟩⟨string⟩ (λs:string. strings.concat2 s "-mapped") (effects.pure⟨string⟩ "x")
expected: "x-mapped"
```

### appliesEffectReturningFunctionAndCollectsResults

#### mapList applies an effect-returning function across a list and collects results

**Provisions**: `model.Name{"hydra.core.lib.effects.mapList.appliesEffectReturningFunctionAndCollectsResults"}`

```
actual: effects.map⟨list string⟩⟨string⟩
  (λxs:list string. strings.concat xs)
  (effects.mapList⟨string⟩⟨string⟩ (λx:string. effects.pure⟨string⟩ (strings.concat2 x ".")) ["a", "b"])
expected: "a.b."
```

### performsElementEffectsLeftToRightExactlyOnce

#### mapList performs element effects left-to-right, each once

**Provisions**: `model.Name{"hydra.core.lib.effects.mapList.performsElementEffectsLeftToRightExactlyOnce"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/maplist-order.txt"} "":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨list (either hydra.core.error.file.FileError unit)⟩⟨string⟩
      (effects.mapList⟨binary⟩⟨either hydra.core.error.file.FileError unit⟩
        (λx:binary. files.appendFile
            file.FilePath{"/tmp/hydra-testing/maplist-order.txt"}
            x)
        ["QQ==":binary, "Qg==":binary, "Qw==":binary])
      (λ`_m`:list (either hydra.core.error.file.FileError unit). effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/maplist-order.txt"})))
expected: "ABC"
```

### appliesFunctionWhenPresentPassesThroughNoneWhenAbsent

#### mapOptional over a given value applies the function

**Provisions**: `model.Name{"hydra.core.lib.effects.mapOptional.appliesFunctionWhenPresentPassesThroughNoneWhenAbsent"}`

```
actual: effects.map⟨optional string⟩⟨string⟩
  (λm:optional string. optionals.withDefault⟨string⟩ "<none>" m)
  (effects.mapOptional⟨string⟩⟨string⟩ (λx:string. effects.pure⟨string⟩ (strings.concat2 x "!")) (given "present"))
expected: "present!"
```

#### mapOptional over none yields none

**Provisions**: `model.Name{"hydra.core.lib.effects.mapOptional.appliesFunctionWhenPresentPassesThroughNoneWhenAbsent"}`

```
actual: effects.map⟨optional string⟩⟨string⟩
  (λm:optional string. optionals.withDefault⟨string⟩ "<none>" m)
  (effects.mapOptional⟨string⟩⟨string⟩ (λx:string. effects.pure⟨string⟩ x) none⟨string⟩)
expected: "<none>"
```

### performsExactlyZeroOrOneEffect

#### mapOptional over none performs no effect

**Provisions**: `model.Name{"hydra.core.lib.effects.mapOptional.performsExactlyZeroOrOneEffect"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/mapopt-none.txt"} "c2VlZA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨optional (either hydra.core.error.file.FileError unit)⟩⟨string⟩
      (effects.mapOptional⟨unit⟩⟨either hydra.core.error.file.FileError unit⟩
        (λ`_x`:unit. files.appendFile
            file.FilePath{"/tmp/hydra-testing/mapopt-none.txt"}
            "WA==":binary)
        none⟨unit⟩)
      (λ`_m`:optional (either hydra.core.error.file.FileError unit). effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/mapopt-none.txt"})))
expected: "seed"
```

#### mapOptional over a given value performs exactly one effect

**Provisions**: `model.Name{"hydra.core.lib.effects.mapOptional.performsExactlyZeroOrOneEffect"}`

```
actual: effects.bind⟨either hydra.core.error.file.FileError unit⟩⟨string⟩
  (files.writeFile file.FilePath{"/tmp/hydra-testing/mapopt-given.txt"} "c2VlZA==":binary)
  (λ`_w`:either hydra.core.error.file.FileError unit. effects.bind⟨optional (either hydra.core.error.file.FileError unit)⟩⟨string⟩
      (effects.mapOptional⟨binary⟩⟨either hydra.core.error.file.FileError unit⟩
        (λ`_x`:binary. files.appendFile
            file.FilePath{"/tmp/hydra-testing/mapopt-given.txt"}
            "WA==":binary)
        (given "YW55dGhpbmc=":binary))
      (λ`_m`:optional (either hydra.core.error.file.FileError unit). effects.map⟨either hydra.core.error.file.FileError binary⟩⟨string⟩
          (λr:either hydra.core.error.file.FileError binary. eithers.either⟨hydra.core.error.file.FileError⟩⟨binary⟩⟨string⟩
              (λ`_e`:hydra.core.error.file.FileError. "ERR")
              (λb:binary. eithers.either⟨string⟩⟨string⟩⟨string⟩
                  (λ`_e`:string. "<decode error>")
                  (λs:string. s)
                  (text.decodeUtf8 b))
              r)
          (files.readFile
            file.FilePath{"/tmp/hydra-testing/mapopt-given.txt"})))
expected: "seedX"
```

### liftsValueWithoutHostInteraction

#### pure of a string yields the string

**Provisions**: `model.Name{"hydra.core.lib.effects.pure.liftsValueWithoutHostInteraction"}`

```
actual: effects.pure⟨string⟩ "hello"
expected: "hello"
```
