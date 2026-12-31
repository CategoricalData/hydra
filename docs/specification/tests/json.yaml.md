<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.json.yaml

Generated from the kernel test module `hydra.core.test.json.yaml` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/json/yaml.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.json.model as json.model
import hydra.core.json.writer as writer
import hydra.core.json.yaml.decode as decode
import hydra.core.json.yaml.encode as encode
import hydra.core.lib.eithers as eithers
import hydra.core.model as model
import hydra.core.testing as testing
```

## JSON<->YAML bridge

### decimal round-trip

#### zero

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = 0}))
expected: writer.printJson json.model.Value{number = 0}
```

#### positive whole

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = 42}))
expected: writer.printJson json.model.Value{number = 42}
```

#### negative whole

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = -17}))
expected: writer.printJson json.model.Value{number = -17}
```

#### fraction

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = 3.14}))
expected: writer.printJson json.model.Value{number = 3.14}
```

#### negative fraction

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = -2.5}))
expected: writer.printJson json.model.Value{number = -2.5}
```

#### tiny exponent

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = 1.0e-20}))
expected: writer.printJson json.model.Value{number = 1.0e-20}
```

#### huge exponent

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{number = 100000000000000000000}))
expected: writer.printJson json.model.Value{number = 100000000000000000000}
```

#### null

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{null}))
expected: writer.printJson json.model.Value{null}
```

#### true

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{boolean = true}))
expected: writer.printJson json.model.Value{boolean = true}
```

#### false

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{boolean = false}))
expected: writer.printJson json.model.Value{boolean = false}
```

#### simple string

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson (encode.jsonToYaml json.model.Value{string = "hello"}))
expected: writer.printJson json.model.Value{string = "hello"}
```

#### mixed array

```
actual: eithers.either⟨string⟩⟨json.model.Value⟩⟨string⟩
  (λe:string. e)
  (λback:json.model.Value. writer.printJson back)
  (decode.yamlToJson
    (encode.jsonToYaml
      json.model.Value{
        array = [json.model.Value{number = 1}, json.model.Value{number = 1.0e-20}, json.model.Value{string = "note"}]}))
expected: writer.printJson
  json.model.Value{
    array = [json.model.Value{number = 1}, json.model.Value{number = 1.0e-20}, json.model.Value{string = "note"}]}
```
