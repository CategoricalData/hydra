<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.json.writer

Generated from the kernel test module `hydra.core.test.json.writer` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/json/writer.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.json.model as json.model
import hydra.core.json.writer as writer
import hydra.core.model as model
import hydra.core.testing as testing
```

## JSON serialization

### primitives

#### null

```
actual: writer.printJson json.model.Value{null}
expected: "null"
```

#### true

```
actual: writer.printJson json.model.Value{boolean = true}
expected: "true"
```

#### false

```
actual: writer.printJson json.model.Value{boolean = false}
expected: "false"
```

#### zero

```
actual: writer.printJson json.model.Value{number = 0}
expected: "0"
```

#### positive integer

```
actual: writer.printJson json.model.Value{number = 42}
expected: "42"
```

#### negative integer

```
actual: writer.printJson json.model.Value{number = -17}
expected: "-17"
```

#### large integer

```
actual: writer.printJson json.model.Value{number = 1000000}
expected: "1000000"
```

#### decimal

```
actual: writer.printJson json.model.Value{number = 3.14}
expected: "3.14"
```

#### negative decimal

```
actual: writer.printJson json.model.Value{number = -2.5}
expected: "-2.5"
```

#### hundredth

```
actual: writer.printJson json.model.Value{number = 0.01}
expected: "0.01"
```

#### small decimal

```
actual: writer.printJson json.model.Value{number = 0.001}
expected: "0.001"
```

### decimal precision

#### tiny exponent

```
actual: writer.printJson json.model.Value{number = 1.0e-20}
expected: "1.0e-20"
```

#### huge exponent

```
actual: writer.printJson json.model.Value{number = 100000000000000000000}
expected: "100000000000000000000"
```

### strings

#### empty string

```
actual: writer.printJson json.model.Value{string = ""}
expected: "\"\""
```

#### simple string

```
actual: writer.printJson json.model.Value{string = "hello"}
expected: "\"hello\""
```

#### string with spaces

```
actual: writer.printJson json.model.Value{string = "hello world"}
expected: "\"hello world\""
```

#### string with double quote

```
actual: writer.printJson json.model.Value{string = "say \"hi\""}
expected: "\"say \\\"hi\\\"\""
```

#### string with backslash

```
actual: writer.printJson json.model.Value{string = "path\\to\\file"}
expected: "\"path\\\\to\\\\file\""
```

#### string with newline

```
actual: writer.printJson json.model.Value{string = "line1\nline2"}
expected: "\"line1\\nline2\""
```

#### string with carriage return

```
actual: writer.printJson json.model.Value{string = "line1\rline2"}
expected: "\"line1\\rline2\""
```

#### string with tab

```
actual: writer.printJson json.model.Value{string = "col1\tcol2"}
expected: "\"col1\\tcol2\""
```

#### string with mixed escapes

```
actual: writer.printJson json.model.Value{string = "a\"b\\c\nd"}
expected: "\"a\\\"b\\\\c\\nd\""
```

### arrays

#### empty array

```
actual: writer.printJson json.model.Value{array = []⟨json.model.Value⟩}
expected: "[]"
```

#### single element

```
actual: writer.printJson json.model.Value{array = [json.model.Value{number = 1}]}
expected: "[1]"
```

#### multiple numbers

```
actual: writer.printJson
  json.model.Value{
    array = [json.model.Value{number = 1}, json.model.Value{number = 2}, json.model.Value{number = 3}]}
expected: "[1, 2, 3]"
```

#### multiple strings

```
actual: writer.printJson json.model.Value{array = [json.model.Value{string = "a"}, json.model.Value{string = "b"}]}
expected: "[\"a\", \"b\"]"
```

#### mixed types

```
actual: writer.printJson
  json.model.Value{
    array = [
      json.model.Value{number = 1},
      json.model.Value{string = "two"},
      json.model.Value{boolean = true},
      json.model.Value{null}]}
expected: "[1, \"two\", true, null]"
```

### objects

#### empty object

```
actual: writer.printJson json.model.Value{object = []⟨(string, json.model.Value)⟩}
expected: "{}"
```

#### single key-value

```
actual: writer.printJson json.model.Value{object = [("name", json.model.Value{string = "Alice"})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"name\": \"Alice\"}"
```

#### multiple keys

```
actual: writer.printJson
  json.model.Value{
    object = [
      ("a", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩,
      ("b", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"a\": 1, \"b\": 2}"
```

#### mixed value types

```
actual: writer.printJson
  json.model.Value{
    object = [
      ("count", json.model.Value{number = 42})⟨string⟩⟨json.model.Value⟩,
      ("name", json.model.Value{string = "test"})⟨string⟩⟨json.model.Value⟩,
      ("active", json.model.Value{boolean = true})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"count\": 42, \"name\": \"test\", \"active\": true}"
```

### nested structures

#### nested arrays

```
actual: writer.printJson
  json.model.Value{
    array = [
      json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]},
      json.model.Value{array = [json.model.Value{number = 3}, json.model.Value{number = 4}]}]}
expected: "[[1, 2], [3, 4]]"
```

#### object with array

```
actual: writer.printJson
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"items\": [1, 2]}"
```

#### array of objects

```
actual: writer.printJson
  json.model.Value{
    array = [
      json.model.Value{object = [("id", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
      json.model.Value{object = [("id", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}]}
expected: "[{\"id\": 1}, {\"id\": 2}]"
```

#### nested object

```
actual: writer.printJson
  json.model.Value{
    object = [
      ("user", json.model.Value{object = [("name", json.model.Value{string = "Bob"})⟨string⟩⟨json.model.Value⟩]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"user\": {\"name\": \"Bob\"}}"
```

### layout options

#### default options match printJson: nested object with array

```
actual: writer.printJsonWith
  writer.defaultJsonWriterOptions
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"items\": [1, 2]}"
```

#### compact: empty array

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = true,
    indent = "  ",
    maxLineWidth = 120:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{array = []⟨json.model.Value⟩}
expected: "[]"
```

#### compact: empty object

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = true,
    indent = "  ",
    maxLineWidth = 120:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{object = []⟨(string, json.model.Value)⟩}
expected: "{}"
```

#### compact: array

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = true,
    indent = "  ",
    maxLineWidth = 120:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{
    array = [json.model.Value{number = 1}, json.model.Value{number = 2}, json.model.Value{number = 3}]}
expected: "[1,2,3]"
```

#### compact: object

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = true,
    indent = "  ",
    maxLineWidth = 120:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{
    object = [
      ("a", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩,
      ("b", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"a\":1,\"b\":2}"
```

#### compact: nested

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = true,
    indent = "  ",
    maxLineWidth = 120:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"items\":[1,2]}"
```

#### narrow line width forces block layout

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = false,
    indent = "  ",
    maxLineWidth = 5:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{
    array = [json.model.Value{number = 1}, json.model.Value{number = 2}, json.model.Value{number = 3}]}
expected: "[\n  1,\n  2,\n  3]"
```

#### custom indent string, forced block

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = false,
    indent = "    ",
    maxLineWidth = 5:int32,
    maxIndentDepth = none⟨int32⟩}
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\n    \"items\": [\n        1,\n        2]}"
```

#### maxIndentDepth 0 forces top-level inline

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = false,
    indent = "  ",
    maxLineWidth = 5:int32,
    maxIndentDepth = given 0:int32}
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\"items\": [1, 2]}"
```

#### maxIndentDepth 1 forces children inline under a narrow width

```
actual: writer.printJsonWith
  json.model.JsonWriterOptions{
    compact = false,
    indent = "  ",
    maxLineWidth = 10:int32,
    maxIndentDepth = given 1:int32}
  json.model.Value{
    object = [
      ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]}
expected: "{\n  \"items\": [1, 2]}"
```
