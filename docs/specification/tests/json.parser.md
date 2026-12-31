<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.json.parser

Generated from the kernel test module `hydra.core.test.json.parser` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/json/parser.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.json.model as json.model
import hydra.core.json.parser as parser
import hydra.core.json.writer as writer
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.parsers as parsers
import hydra.core.parsing as parsing
import hydra.core.testing as testing
```

## JSON parsing

### primitives

#### null

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "null")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{null},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### true

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "true")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{boolean = true},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### false

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "false")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{boolean = false},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### zero

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "0")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 0},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### positive integer

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "42")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 42},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### negative integer

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "-17")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = -17},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### large integer

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1000000")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 1000000},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### decimal

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "3.14")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 3.14},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### negative decimal

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "-2.5")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = -2.5},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### scientific notation

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1e3")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 1000},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### scientific with decimal

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1.5e2")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 150},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### negative exponent

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1e-2")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 0.01},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### decimal precision

#### tiny exponent

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1e-20")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 1.0e-20},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### huge exponent

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "1e20")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{number = 100000000000000000000},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### strings

#### empty string

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = ""},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### simple string

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"hello\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "hello"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### string with spaces

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"hello world\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "hello world"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped double quote

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"say \\\"hi\\\"\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "say \"hi\""},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped backslash

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"path\\\\to\\\\file\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "path\\to\\file"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped newline

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"line1\\nline2\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "line1\nline2"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped carriage return

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"line1\\rline2\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "line1\rline2"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped tab

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"col1\\tcol2\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "col1\tcol2"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### escaped forward slash

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"a\\/b\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "a/b"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape basic letter

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\u0041A\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "AA"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape non-ascii

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\u00e9\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "é"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape uppercase hex digits

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\u00E9\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "é"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape null control char

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\u0000\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "\u0000"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape surrogate pair

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\ud83c\\udf89\"")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{string = "🎉"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### unicode escape lone high surrogate

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\ud83c\"")
expected: "failure(parse error)"
```

#### unicode escape lone low surrogate

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\udf89\"")
expected: "failure(parse error)"
```

#### unicode escape short (too few hex digits)

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "\"\\u12\"")
expected: "failure(parse error)"
```

### arrays

#### empty array

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{array = []⟨json.model.Value⟩},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### single element

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[1]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{array = [json.model.Value{number = 1}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### multiple numbers

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[1, 2, 3]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [json.model.Value{number = 1}, json.model.Value{number = 2}, json.model.Value{number = 3}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### multiple strings

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[\"a\", \"b\"]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [json.model.Value{string = "a"}, json.model.Value{string = "b"}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### mixed types

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[1, \"two\", true, null]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [
            json.model.Value{number = 1},
            json.model.Value{string = "two"},
            json.model.Value{boolean = true},
            json.model.Value{null}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### objects

#### empty object

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{object = []⟨(string, json.model.Value)⟩},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### single key-value

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{\"name\": \"Alice\"}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [("name", json.model.Value{string = "Alice"})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### multiple keys

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{\"a\": 1, \"b\": 2}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [
            ("a", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩,
            ("b", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### mixed value types

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{\"active\": true, \"count\": 42, \"name\": \"test\"}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [
            ("active", json.model.Value{boolean = true})⟨string⟩⟨json.model.Value⟩,
            ("count", json.model.Value{number = 42})⟨string⟩⟨json.model.Value⟩,
            ("name", json.model.Value{string = "test"})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### nested structures

#### nested arrays

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[[1, 2], [3, 4]]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [
            json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]},
            json.model.Value{array = [json.model.Value{number = 3}, json.model.Value{number = 4}]}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### object with array

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{\"items\": [1, 2]}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [
            ("items", json.model.Value{array = [json.model.Value{number = 1}, json.model.Value{number = 2}]})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### array of objects

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[{\"id\": 1}, {\"id\": 2}]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [
            json.model.Value{object = [("id", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
            json.model.Value{object = [("id", json.model.Value{number = 2})⟨string⟩⟨json.model.Value⟩]}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### nested object

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{\"user\": {\"name\": \"Bob\"}}")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [
            ("user", json.model.Value{object = [("name", json.model.Value{string = "Bob"})⟨string⟩⟨json.model.Value⟩]})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### whitespace handling

#### trailing whitespace

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "null  ")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{null},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### array with whitespace

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[ 1 , 2 , 3 ]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [json.model.Value{number = 1}, json.model.Value{number = 2}, json.model.Value{number = 3}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### object with whitespace

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "{ \"a\" : 1 }")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          object = [("a", json.model.Value{number = 1})⟨string⟩⟨json.model.Value⟩]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

#### multiline array

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩ parser.jsonValue "[\n  1,\n  2\n]")
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          array = [json.model.Value{number = 1}, json.model.Value{number = 2}]},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```

### writer round-trip

#### parseJson (printJson v) == v for all C0 control characters

```
actual: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  (parsers.runParser⟨json.model.Value⟩
    parser.jsonValue
    (writer.printJson
      json.model.Value{
        string = "\u0000\u0001\u0002\u0003\u0004\u0005\u0006\u0007\b\t\n\u000b\f\r\u000e\u000f\u0010\u0011\u0012\u0013\u0014\u0015\u0016\u0017\u0018\u0019\u001a\u001b\u001c\u001d\u001e\u001f"}))
expected: cases(parsing.ParseResult){
  success = λps:parsing.ParseSuccess json.model.Value. strings.concat2
        "success("
        (strings.concat2
          (writer.printJson
            (parsing.ParseSuccess/value⟨json.model.Value⟩
              ps))
          (strings.concat2
            ", "
            (strings.concat2
              (strings.fromList
                (parsing.ParseInput/codepoints
                  (parsing.ParseSuccess/remainder⟨json.model.Value⟩
                    ps)))
              ")"))),
  failure = λpe:parsing.ParseError. strings.concat2
        "failure("
        (strings.concat2 "parse error" ")")}⟨json.model.Value⟩
  parsing.ParseResult{
    success = parsing.ParseSuccess{
        value = json.model.Value{
          string = "\u0000\u0001\u0002\u0003\u0004\u0005\u0006\u0007\b\t\n\u000b\f\r\u000e\u000f\u0010\u0011\u0012\u0013\u0014\u0015\u0016\u0017\u0018\u0019\u001a\u001b\u001c\u001d\u001e\u001f"},
        remainder = parsing.ParseInput{
          offset = 0:int32,
          tokenEnd = 0:int32,
          codepoints = []⟨int32⟩}}⟨json.model.Value⟩}⟨json.model.Value⟩
```
