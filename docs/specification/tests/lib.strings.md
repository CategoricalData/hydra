<!-- Note: this is an automatically generated file. Do not edit. -->

# hydra.core.test.lib.strings

Generated from the kernel test module `hydra.core.test.lib.strings` (`packages/hydra-kernel/src/main/hydra/hydra/core/test/lib/strings.hydra`), which is the normative source.

Names in the cases below are printed using these imports:

```
import hydra.core.lib.eithers as eithers
import hydra.core.lib.lists as lists
import hydra.core.lib.literals as literals
import hydra.core.lib.strings as strings
import hydra.core.model as model
import hydra.core.print.model as print.model
import hydra.core.reduction as reduction
import hydra.core.test.testGraph as testGraph
import hydra.core.testing as testing
```

## hydra.core.lib.strings primitives

### concat

#### flattensPreservingOrderAndContent

##### basic concatenation

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["one", "two", "three"])
expected: (λs:string. s) "onetwothree"
```

##### single string

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["hello"])
expected: (λs:string. s) "hello"
```

##### unicode strings

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["ñ", "世", "🌍"])
expected: (λs:string. s) "ñ世🌍"
```

##### combining characters

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["e", "́"])
expected: (λs:string. s) "é"
```

##### control characters

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["\n", "\t", "\r"])
expected: (λs:string. s) "\n\t\r"
```

##### null character

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.flattensPreservingOrderAndContent"}`

```
actual: (λs:string. s) (strings.concat ["hello", "\u0000", "world"])
expected: (λs:string. s) "hello\u0000world"
```

#### emptyInputs

##### empty list

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.emptyInputs"}`

```
actual: (λs:string. s) (strings.concat []⟨string⟩)
expected: (λs:string. s) ""
```

##### with empty strings

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.emptyInputs"}`

```
actual: (λs:string. s) (strings.concat ["", "one", "", ""])
expected: (λs:string. s) "one"
```

##### all empty strings

**Provisions**: `model.Name{"hydra.core.lib.strings.concat.emptyInputs"}`

```
actual: (λs:string. s) (strings.concat ["", "", "", ""])
expected: (λs:string. s) ""
```

### concat2

#### appendsPreservingContent

##### basic concatenation

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.appendsPreservingContent"}`

```
actual: (λs:string. s) (strings.concat2 "hello" "world")
expected: (λs:string. s) "helloworld"
```

##### unicode characters

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.appendsPreservingContent"}`

```
actual: (λs:string. s) (strings.concat2 "ñ" "世")
expected: (λs:string. s) "ñ世"
```

##### special characters

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.appendsPreservingContent"}`

```
actual: (λs:string. s) (strings.concat2 "\n" "\t")
expected: (λs:string. s) "\n\t"
```

##### null characters

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.appendsPreservingContent"}`

```
actual: (λs:string. s) (strings.concat2 "hello\u0000" "world")
expected: (λs:string. s) "hello\u0000world"
```

#### identityOnEmpty

##### empty first string

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.identityOnEmpty"}`

```
actual: (λs:string. s) (strings.concat2 "" "world")
expected: (λs:string. s) "world"
```

##### empty second string

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.identityOnEmpty"}`

```
actual: (λs:string. s) (strings.concat2 "hello" "")
expected: (λs:string. s) "hello"
```

##### both empty strings

**Provisions**: `model.Name{"hydra.core.lib.strings.concat2.identityOnEmpty"}`

```
actual: (λs:string. s) (strings.concat2 "" "")
expected: (λs:string. s) ""
```

### fromList

#### buildsStringFromCodePoints

##### basic ascii string

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [104:int32, 101:int32, 108:int32, 108:int32, 111:int32])
expected: (λs:string. s) "hello"
```

##### single character

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [97:int32])
expected: (λs:string. s) "a"
```

##### unicode characters

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [241:int32, 19990:int32, 127757:int32])
expected: (λs:string. s) "ñ世🌍"
```

##### combining character sequence

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [101:int32, 769:int32])
expected: (λs:string. s) "é"
```

##### special characters

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [10:int32, 9:int32, 13:int32])
expected: (λs:string. s) "\n\t\r"
```

##### null character

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.buildsStringFromCodePoints"}`

```
actual: (λs:string. s) (strings.fromList [104:int32, 0:int32, 105:int32])
expected: (λs:string. s) "h\u0000i"
```

#### emptyInput

##### empty code point list

**Provisions**: `model.Name{"hydra.core.lib.strings.fromList.emptyInput"}`

```
actual: (λs:string. s) (strings.fromList []⟨int32⟩)
expected: (λs:string. s) ""
```

### join

#### insertsSeparatorBetweenStrings

##### comma separator

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join "," ["one", "two", "three"])
expected: (λs:string. s) "one,two,three"
```

##### empty separator

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join "" ["a", "b", "c"])
expected: (λs:string. s) "abc"
```

##### multi-character separator

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join " | " ["A", "B", "C"])
expected: (λs:string. s) "A | B | C"
```

##### empty strings in list

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join "," ["", "a", ""])
expected: (λs:string. s) ",a,"
```

##### unicode separator

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join "🌍" ["link1", "link2"])
expected: (λs:string. s) "link1🌍link2"
```

##### newline separator

**Provisions**: `model.Name{"hydra.core.lib.strings.join.insertsSeparatorBetweenStrings"}`

```
actual: (λs:string. s) (strings.join "\n" ["line1", "line2"])
expected: (λs:string. s) "line1\nline2"
```

#### boundaryInputs

##### empty string list

**Provisions**: `model.Name{"hydra.core.lib.strings.join.boundaryInputs"}`

```
actual: (λs:string. s) (strings.join "," []⟨string⟩)
expected: (λs:string. s) ""
```

##### single item list

**Provisions**: `model.Name{"hydra.core.lib.strings.join.boundaryInputs"}`

```
actual: (λs:string. s) (strings.join "," ["only"])
expected: (λs:string. s) "only"
```

### countsCodePoints

#### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "")
expected: (λn:int32. literals.printInt32 n) 0:int32
```

#### single character

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "a")
expected: (λn:int32. literals.printInt32 n) 1:int32
```

#### basic word

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "hello")
expected: (λn:int32. literals.printInt32 n) 5:int32
```

#### unicode characters

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "ñ世🌍")
expected: (λn:int32. literals.printInt32 n) 3:int32
```

#### combining character sequence

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "é")
expected: (λn:int32. literals.printInt32 n) 2:int32
```

#### special characters

**Provisions**: `model.Name{"hydra.core.lib.strings.length.countsCodePoints"}`

```
actual: (λn:int32. literals.printInt32 n) (strings.length "\n\t\r")
expected: (λn:int32. literals.printInt32 n) 3:int32
```

### charAt

#### returnsCodePointAtIndex

##### first character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 104:int32}}}}
```

##### middle character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 2:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 108:int32}}}}
```

##### last character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 4:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 111:int32}}}}
```

##### single character string

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "a"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 97:int32}}}}
```

##### unicode character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "ñ"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 241:int32}}}}
```

##### multi-byte unicode

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "世"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 19990:int32}}}}
```

##### second of combining pair

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "é"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 769:int32}}}}
```

##### before an astral character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "🌍a"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 127757:int32}}}}
```

##### after an astral character

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.returnsCodePointAtIndex"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 1:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "🌍a"}}}})
expected: print.model.term
  model.Term{optional = given model.Term{literal = model.Literal{integer = model.IntegerValue{int32 = 97:int32}}}}
```

#### noneWhenOutOfRange

##### out of bounds

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 5:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### negative index

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = -1:int32}}}}},
        argument = model.Term{literal = model.Literal{string = "hello"}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

##### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.charAt.noneWhenOutOfRange"}`

```
actual: eithers.either⟨hydra.core.errors.Error⟩⟨model.Term⟩⟨string⟩
  (λe:hydra.core.errors.Error. "<<eval error>>")
  (λt:model.Term. print.model.term t)
  (reduction.reduceTerm⟨hydra.core.typing.InferenceContext⟩
    testGraph.testContext
    testGraph.testGraph
    true
    model.Term{
      application = model.Application{
        function = model.Term{
          application = model.Application{
            function = model.Term{
              variable = model.Name{"hydra.core.lib.strings.charAt"}},
            argument = model.Term{
              literal = model.Literal{
                integer = model.IntegerValue{
                  int32 = 0:int32}}}}},
        argument = model.Term{literal = model.Literal{string = ""}}}})
expected: print.model.term model.Term{optional = none⟨model.Term⟩}
```

### testsZeroLength

#### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty "")
expected: (λb:boolean. literals.printBoolean b) true
```

#### single character

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty "a")
expected: (λb:boolean. literals.printBoolean b) false
```

#### space

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty " ")
expected: (λb:boolean. literals.printBoolean b) false
```

#### unicode space

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty " ")
expected: (λb:boolean. literals.printBoolean b) false
```

#### newline

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty "\n")
expected: (λb:boolean. literals.printBoolean b) false
```

#### null character

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty "\u0000")
expected: (λb:boolean. literals.printBoolean b) false
```

#### multi-character

**Provisions**: `model.Name{"hydra.core.lib.strings.isEmpty.testsZeroLength"}`

```
actual: (λb:boolean. literals.printBoolean b) (strings.isEmpty "hello")
expected: (λb:boolean. literals.printBoolean b) false
```

### splitOn

#### splitsOnEveryOccurrence

##### basic separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "ss" "Mississippi")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["Mi", "i", "ippi"]
```

##### single char separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn " " "one two three")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["one", "two", "three"]
```

##### multi-char separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "  " "a  b  c")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["a", "b", "c"]
```

##### separator at start

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "h" "hello")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", "ello"]
```

##### separator at end

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "o" "hello")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["hell", ""]
```

##### leading and trailing separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn " " " one two ")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", "one", "two", ""]
```

##### whole string as separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "Mississippi" "Mississippi")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", ""]
```

##### consecutive separators

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn " " "a  b")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["a", "", "b"]
```

##### multiple occurrences

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "l" "hello")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["he", "", "o"]
```

##### overlapping pattern

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "aa" "aaa")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", "a"]
```

##### single char both

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "a" "a")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", ""]
```

##### unicode separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "世" "hello世world")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["hello", "world"]
```

##### unicode content

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "," "ñ,世,🌍")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["ñ", "世", "🌍"]
```

##### newline separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.splitsOnEveryOccurrence"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "\n" "line1\nline2\nline3")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["line1", "line2", "line3"]
```

#### noSplitWhenAbsent

##### separator not found

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.noSplitWhenAbsent"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "x" "hello")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["hello"]
```

#### emptyStringOperands

##### empty separator

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.emptyStringOperands"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "" "abc")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", "a", "b", "c"]
```

##### separator on empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.emptyStringOperands"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "x" "")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) [""]
```

##### both empty

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.emptyStringOperands"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "" "")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) [""]
```

##### empty separator with astral character

**Provisions**: `model.Name{"hydra.core.lib.strings.splitOn.emptyStringOperands"}`

```
actual: (λxs:list string. literals.printString (strings.join ", " xs)) (strings.splitOn "" "a🌍b")
expected: (λxs:list string. literals.printString (strings.join ", " xs)) ["", "a", "🌍", "b"]
```

### toList

#### decomposesIntoCodePoints

##### single character

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "a")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs)) [97:int32]
```

##### basic word

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "hello")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  [104:int32, 101:int32, 108:int32, 108:int32, 111:int32]
```

##### unicode characters

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "ñ世🌍")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  [241:int32, 19990:int32, 127757:int32]
```

##### combining character sequence

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "é")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  [101:int32, 769:int32]
```

##### control characters

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "\n\t\r")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  [10:int32, 9:int32, 13:int32]
```

##### null character

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.decomposesIntoCodePoints"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "h\u0000i")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  [104:int32, 0:int32, 105:int32]
```

#### emptyInput

##### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.toList.emptyInput"}`

```
actual: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs))
  (strings.toList "")
expected: (λxs:list int32. strings.join ", " (lists.map⟨int32⟩⟨string⟩ (λn:int32. literals.printInt32 n) xs)) []⟨int32⟩
```

### toLower

#### appliesSimpleLowercaseMapping

##### mixed case

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "Hello World")
expected: (λs:string. s) "hello world"
```

##### all uppercase

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "HELLO")
expected: (λs:string. s) "hello"
```

##### all lowercase

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "hello")
expected: (λs:string. s) "hello"
```

##### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "")
expected: (λs:string. s) ""
```

##### with numbers and punctuation

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "Abc123, XYZ!")
expected: (λs:string. s) "abc123, xyz!"
```

##### control characters

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "\n\t\r")
expected: (λs:string. s) "\n\t\r"
```

##### unicode accented chars

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.appliesSimpleLowercaseMapping"}`

```
actual: (λs:string. s) (strings.toLower "ÑÁÉÍÓÚ")
expected: (λs:string. s) "ñáéíóú"
```

#### noFullCaseFoldingExpansion

##### dotted capital I has a simple, single-codepoint mapping

**Provisions**: `model.Name{"hydra.core.lib.strings.toLower.noFullCaseFoldingExpansion"}`

```
actual: (λs:string. s) (strings.toLower "İ")
expected: (λs:string. s) "i"
```

### toUpper

#### appliesSimpleUppercaseMapping

##### mixed case

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "hello World")
expected: (λs:string. s) "HELLO WORLD"
```

##### all lowercase

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "hello")
expected: (λs:string. s) "HELLO"
```

##### all uppercase

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "HELLO")
expected: (λs:string. s) "HELLO"
```

##### empty string

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "")
expected: (λs:string. s) ""
```

##### with numbers and punctuation

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "abc123, xyz!")
expected: (λs:string. s) "ABC123, XYZ!"
```

##### control characters

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "\n\t\r")
expected: (λs:string. s) "\n\t\r"
```

##### unicode accented chars

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.appliesSimpleUppercaseMapping"}`

```
actual: (λs:string. s) (strings.toUpper "ñáéíóú")
expected: (λs:string. s) "ÑÁÉÍÓÚ"
```

#### noFullCaseFoldingExpansion

##### sharp s is not expanded to SS

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.noFullCaseFoldingExpansion"}`

```
actual: (λs:string. s) (strings.toUpper "straße")
expected: (λs:string. s) "STRAßE"
```

##### n preceded by apostrophe is unchanged

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.noFullCaseFoldingExpansion"}`

```
actual: (λs:string. s) (strings.toUpper "ŉ")
expected: (λs:string. s) "ŉ"
```

##### greek alpha with psili and ypogegrammeni

**Provisions**: `model.Name{"hydra.core.lib.strings.toUpper.noFullCaseFoldingExpansion"}`

```
actual: (λs:string. s) (strings.toUpper "ᾀ")
expected: (λs:string. s) "ᾈ"
```
